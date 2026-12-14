(defpackage #:dexador.backend.winhttp
  (:nicknames :dex.winhttp)
  (:use #:cl
        #:dexador.restarts
        #:dexador.util
        #:winhttp)
  (:import-from #:dexador.body
                #:decode-body
                #:write-multipart-content
                #:decompress-body)
  (:import-from #:dexador.error
                #:http-request-failed)
  (:import-from #:winhttp
                #:set-ignore-certificates
                #:set-timeouts)
  (:import-from #:fast-io
                #:fast-output-stream
                #:with-fast-output
                #:fast-write-byte
                #:fast-write-sequence
                #:finish-output-stream)
  (:import-from #:babel)
  (:import-from #:flexi-streams)
  (:import-from #:cl-cookie
                #:cookie-jar-host-cookies
                #:write-cookie-header
                #:parse-set-cookie-header
                #:merge-cookies)
  (:import-from #:alexandria
                #:read-file-into-byte-vector
                #:ensure-list
                #:when-let)
  (:import-from #:split-sequence
                #:split-sequence)
  (:export :request))
(in-package #:dexador.backend.winhttp)

(defconstant +WINHTTP_OPTION_DISABLE_FEATURE+ 63)
(defconstant +WINHTTP_DISABLE_COOKIES+    #x00000001)
(defconstant +WINHTTP_DISABLE_REDIRECTS+  #x00000002)
(defconstant +WINHTTP_DISABLE_KEEP_ALIVE+ #x00000008)

(defun set-option (req var value &optional (type :uint32))
  (cffi:with-foreign-object (buf type)
    (setf (cffi:mem-aref buf type) value)
    (let ((ret (winhttp::%set-option req
                                     var
                                     buf
                                     (cffi:foreign-type-size type))))
      (unless ret
        (winhttp::get-last-error)))))

(defun query-headers* (req)
  (loop with hash = (make-hash-table :test 'equal)
        for (name-camelcased value) in (query-headers req)
        for name = (string-downcase name-camelcased)
        if (gethash name hash)
          do (setf (gethash name hash)
                   (format nil "~A, ~A" (gethash name hash) value))
        else
          do (setf (gethash name hash) value)
        finally (return hash)))

(defun convert-content (content multipart-p form-urlencoded-p preferred-content-type)
  (etypecase content
    (cons
     (cond (multipart-p
            (let ((boundary (make-random-string 12)))
              (values
               (let ((stream (make-instance 'fast-output-stream)))
                 (write-multipart-content content boundary stream)
                 (finish-output-stream stream))
               (format nil "~A; boundary=~A"
                       (or preferred-content-type "multipart/form-data")
                       boundary))))
           (form-urlencoded-p
            (values
             (babel:string-to-octets (quri:url-encode-params content))
             "application/x-www-form-urlencoded"))
           (t
            (error "Can't convert a CONS content"))))
    (string
     (values (babel:string-to-octets content)
             (or preferred-content-type
                 "text/plain")))
    (pathname
     (values (read-file-into-byte-vector content)
             (or preferred-content-type
                 (mimes:mime content))))
    ((array (unsigned-byte 8) (*))
     (values content
             (or preferred-content-type
                 "application/octet-stream")))
    (null
     (values (make-array 0 :element-type '(unsigned-byte 8))
             preferred-content-type))))

;;; WinHTTP runs in asynchronous mode (WINHTTP_FLAG_ASYNC), so READ-TIMEOUT
;;; is a deadline Lisp keeps on each read. WinHTTP's own receive timeout
;;; fires seconds late, and a synchronous call cannot be cancelled; an
;;; asynchronous one ends when its request handle is closed.

(defconstant +WINHTTP_FLAG_ASYNC+ #x10000000)
(defconstant +WINHTTP_ACCESS_TYPE_NO_PROXY+ 1)
(defconstant +ERROR_WINHTTP_TIMEOUT+ 12002)
(defconstant +WINHTTP_CALLBACK_FLAGS+
  (logior #x00000008                    ; CONNECTED_TO_SERVER
          #x00000800                    ; HANDLE_CLOSING
          #x00020000                    ; HEADERS_AVAILABLE
          #x00040000                    ; DATA_AVAILABLE
          #x00080000                    ; READ_COMPLETE
          #x00200000                    ; REQUEST_ERROR
          #x00400000))                  ; SENDREQUEST_COMPLETE                  ; SENDREQUEST_COMPLETE
(defconstant +read-buffer-size+ 8192)

(defstruct (async-request (:constructor make-async-request ()))
  "What WinHTTP's callback reports for one request handle."
  (lock (bt:make-lock "dexador winhttp request"))
  (condvar (bt:make-condition-variable))
  (event nil)                           ; the last completion
  (value nil)                           ; its bytes read, or its error code
  (connected nil)
  (closing nil)                         ; WinHttpCloseHandle was called
  (closed nil)                         ; HANDLE_CLOSING came: no more callbacks
  (foreign '()))

(defvar *async-requests* (make-hash-table)
  "Request handle address -> its ASYNC-REQUEST, until HANDLE_CLOSING.")

(defvar *async-requests-lock* (bt:make-lock "dexador winhttp requests"))

(defun find-async-request (handle)
  (bt:with-lock-held (*async-requests-lock*)
    (gethash (cffi:pointer-address handle) *async-requests*)))

(define-status-callback async-status-callback (handle context status info info-length)
  context                                 ; unused: a request is found by its handle
  ;; Runs on a WinHTTP thread: nothing may unwind out of it.
  (ignore-errors
    (let ((state (find-async-request handle)))
      (when state
        (bt:with-lock-held ((async-request-lock state))
          (case status
            (:connected-to-server
             (setf (async-request-connected state) t))
            (:handle-closing
             (setf (async-request-closed state) t))
            ((:sendrequest-complete :headers-available :data-available :read-complete :request-error)
             (setf (async-request-event state) status
                   (async-request-value state)
                   (case status
                     (:data-available (cffi:mem-ref info :uint32))
                     (:read-complete info-length)
                     ;; WINHTTP_ASYNC_RESULT: DWORD_PTR dwResult, DWORD dwError
                     (:request-error
                      (cffi:mem-ref info :uint32 (cffi:foreign-type-size :pointer)))))))
          (bt:condition-notify (async-request-condvar state)))
        (when (eq status :handle-closing)
          (bt:with-lock-held (*async-requests-lock*)
            (remhash (cffi:pointer-address handle) *async-requests*)))))))

(defun open-async-session (user-agent)
  (winhttp::with-wide-string (agent user-agent)
    (let ((session (winhttp::%http-open agent +WINHTTP_ACCESS_TYPE_NO_PROXY+
                                        (cffi:null-pointer) (cffi:null-pointer)
                                        +WINHTTP_FLAG_ASYNC+)))
      (when (cffi:null-pointer-p session)
        (winhttp::get-last-error))
      session)))

(defun watch-async-request (req)
  "Register REQ for ASYNC-STATUS-CALLBACK. -> its ASYNC-REQUEST"
  (let ((state (make-async-request)))
    (bt:with-lock-held (*async-requests-lock*)
      (setf (gethash (cffi:pointer-address req) *async-requests*) state))
    (when (= (cffi:pointer-address
              (winhttp::%set-status-callback req (cffi:callback async-status-callback)
                                             +WINHTTP_CALLBACK_FLAGS+ (cffi:null-pointer)))
             ;; WINHTTP_INVALID_STATUS_CALLBACK
             (ldb (byte (* 8 (cffi:foreign-type-size :pointer)) 0) -1))
      (winhttp::get-last-error))
    state))

(defun deadline (seconds)
  (and seconds
       (+ (get-internal-real-time)
          (round (* seconds internal-time-units-per-second)))))

(defun wait-on (state end)
  "Wait for STATE's next callback, until END (NIL: no end), holding its lock.
   -> NIL when END has passed"
  (if (null end)
      (progn (bt:condition-wait (async-request-condvar state) (async-request-lock state))
        t)
      (let ((left (/ (- end (get-internal-real-time))
                     (float internal-time-units-per-second))))
        (when (plusp left)
          (bt:condition-wait (async-request-condvar state) (async-request-lock state)
                             :timeout left)
          t))))

(defun close-async-request (req state &optional (wait 5))
  "Close REQ, once; this cancels a pending call. Then wait up to WAIT seconds
   for HANDLE_CLOSING, after which WinHTTP no longer touches the request's
   buffers. -> true when it came"
  (let ((first nil))
    (bt:with-lock-held ((async-request-lock state))
      (unless (async-request-closing state)
        (setf (async-request-closing state) t
              first t)))
    (when first
      (winhttp::%close-handle req))
    (let ((end (deadline wait)))
      (bt:with-lock-held ((async-request-lock state))
        (loop until (async-request-closed state)
              unless (wait-on state end)
                do (return nil)
              finally (return t))))))

(defun async-call (req state wanted call read-timeout &key connect-phase connect-timeout)
  "Start CALL, a WinHTTP call on REQ that completes with the WANTED callback,
   and wait for it. -> its value (bytes read for :READ-COMPLETE). Waits
   READ-TIMEOUT seconds; with CONNECT-PHASE, CONNECT-TIMEOUT until the
   connection is made and READ-TIMEOUT from then. NIL: no limit. A
   REQUEST_ERROR signals WIN-ERROR with its code. When the time is up, REQ
   is closed and WIN-ERROR signalled with ERROR_WINHTTP_TIMEOUT, as WinHTTP's
   own timeout does."
  (bt:with-lock-held ((async-request-lock state))
    (setf (async-request-event state) nil
          (async-request-value state) nil))
  (unless (funcall call)
    (winhttp::get-last-error))
  (let ((end (deadline (if connect-phase connect-timeout read-timeout))))
    (bt:with-lock-held ((async-request-lock state))
      (loop
        (let ((event (async-request-event state)))
          (cond ((eq event wanted)
                 (return-from async-call (async-request-value state)))
                ((eq event :request-error)
                 (error 'winhttp::win-error :code (async-request-value state)))))
        (when (and connect-phase (async-request-connected state))
          (setf connect-phase nil
                end (deadline read-timeout)))
        (unless (wait-on state end)
          (return)))))
  (close-async-request req state)
  (error 'winhttp::win-error :code +ERROR_WINHTTP_TIMEOUT+))

(defun foreign-octets (octets)
  "A foreign copy of OCTETS, or NIL when there are none."
  (let ((n (length octets)))
    (when (plusp n)
      (let ((pointer (cffi:foreign-alloc :uint8 :count n)))
        (dotimes (i n pointer)
          (setf (cffi:mem-aref pointer :uint8 i) (aref octets i)))))))

(defun async-send-request (req state content connect-timeout read-timeout)
  "WinHttpSendRequest with CONTENT, an octet vector, as the body."
  (let* ((length (length content))
         (payload (foreign-octets content)))
    (when payload
      (push payload (async-request-foreign state)))
    (async-call req state :sendrequest-complete
                (lambda ()
                  (winhttp::%send-request req (cffi:null-pointer) 0
                                          (or payload (cffi:null-pointer))
                                          length length (cffi:null-pointer)))
                read-timeout
                :connect-phase t :connect-timeout connect-timeout)))

(defun async-receive-response (req state read-timeout)
  (async-call req state :headers-available
              (lambda () (winhttp::%receive-response req (cffi:null-pointer)))
              read-timeout))

(defun async-read-body (req state read-timeout)
  "The response body, each wait for data no longer than READ-TIMEOUT seconds.
   WinHttpReadData waits for all the octets it is asked for, so it only asks
   for what WinHttpQueryDataAvailable has seen arrive."
  (let ((buffer (cffi:foreign-alloc :uint8 :count +read-buffer-size+)))
    (push buffer (async-request-foreign state))
    (with-fast-output (body :vector)
      (loop for available = (async-call req state :data-available
                                        (lambda ()
                                          (winhttp::%query-data-available
                                           req (cffi:null-pointer)))
                                        read-timeout)
            until (zerop available)
            do (loop while (plusp available)
                     do (let* ((wanted (min available +read-buffer-size+))
                               (bytes (async-call req state :read-complete
                                                  (lambda ()
                                                    (winhttp::%read-data req buffer wanted
                                                                         (cffi:null-pointer)))
                                                  read-timeout)))
                          (when (zerop bytes)
                            (return))
                          (dotimes (i bytes)
                            (fast-write-byte (cffi:mem-aref buffer :uint8 i) body))
                          (decf available bytes)))))))

(defmacro with-async-http ((var user-agent) &body body)
  "Like WITH-HTTP, for an asynchronous session."
  `(let ((,var (open-async-session ,user-agent)))
     (unwind-protect (progn ,@body)
       (close-handle ,var))))

(defmacro with-async-request ((var state hconn &key verb url https-p) &body body)
  "Like WITH-REQUEST, on an asynchronous session; STATE is bound to the
   request's ASYNC-REQUEST. Its foreign buffers are freed once WinHTTP has
   closed the request."
  `(let ((,var (http-open-request ,hconn :verb ,verb :url ,url :https-p ,https-p))
         (,state nil))
     (unwind-protect
          (progn
            (setf ,state (watch-async-request ,var))
            ,@body)
       (if ,state
           (when (close-async-request ,var ,state)
             (mapc #'cffi:foreign-free (async-request-foreign ,state)))
           (close-handle ,var)))))

(defun request (uri &rest args
                            &key (method :get) (version 1.1)
                            content headers
                            basic-auth bearer-auth
                            cookie-jar
                            (connect-timeout *default-connect-timeout*) (read-timeout *default-read-timeout*)
                            (keep-alive t) (use-connection-pool t)
                            (max-redirects 5)
                            ssl-key-file ssl-cert-file ssl-key-password
                            stream (verbose *verbose*)
                            force-binary force-string
                            want-stream
                            proxy
                            (insecure *not-verify-ssl*)
                            ca-path)
  (declare (ignore version use-connection-pool
                   ssl-key-file ssl-cert-file ssl-key-password
                   stream verbose
                   proxy
                   ca-path))
  (let* ((uri (quri:uri uri))
         (content-type
           (find :content-type headers :key #'car :test #'string-equal))
         ;; A Content-Type header with a NIL value: send the body with none.
         (no-content-type (and content-type (null (cdr content-type))))
         (multipart-p (or (and content-type
                               (stringp (cdr content-type))
                               (<= 10 (length (cdr content-type)))
                               (string= (cdr content-type) "multipart/" :end1 10))
                          (and (null (cdr content-type))
                               (consp content)
                               (find-if #'pathnamep content :key #'cdr))))
         (form-urlencoded-p (or (string= (cdr content-type) "application/x-www-form-urlencoded")
                                (and (null (cdr content-type))
                                     (consp content)
                                     (not multipart-p))))
         (user-agent
           (cdr (find :user-agent headers :key #'car :test #'string-equal))))
    (multiple-value-bind (content detected-content-type)
        (convert-content content multipart-p form-urlencoded-p (cdr content-type))
      (when no-content-type
        (setf headers (remove content-type headers :test #'eq))
        (unless (or multipart-p form-urlencoded-p)
          (setf detected-content-type nil)))
      (when detected-content-type
        (if (and content-type (not no-content-type))
            (setf (cdr (assoc :content-type headers :test #'string-equal)) detected-content-type)
            (setf headers (append `(("Content-Type" . ,detected-content-type)) headers))))

      (when cookie-jar
        (let ((cookies
                (cookie-jar-host-cookies cookie-jar (quri:uri-host uri) (or (quri:uri-path uri) "/")
                                         :securep (string= (quri:uri-scheme uri) "https"))))
          (when cookies
            (setf headers
                  (append headers
                          `(("Cookie" . ,(write-cookie-header cookies))))))))
      (with-async-http (session (or user-agent *default-user-agent*))
        (with-connect (conn session (quri:uri-host uri) (quri:uri-port uri))
          (with-async-request (req state conn :verb method
                                        :url (format nil "~@[~A~]~@[?~A~]"
                                                     (quri:uri-path uri)
                                                     (quri:uri-query uri))
                                        :https-p (equalp (quri:uri-scheme uri) "https"))
            (cond
              ((quri:uri-userinfo uri)
               (destructuring-bind (user pass) (split-sequence #\: (quri:uri-userinfo uri))
                 (set-credentials req user pass)))
	      ((and basic-auth bearer-auth)
	       (error "You should only use one Authorization header."))
	      (bearer-auth
	       (setf headers
		     (append headers
			     (list (cons "Authorization" (concatenate 'string "Bearer " bearer-auth))))))
              (basic-auth
               (set-credentials req (car basic-auth) (cdr basic-auth))))

            ;; TODO: SSL arguments
            ;; TODO: proxy support
            (set-option req
                        +WINHTTP_OPTION_DISABLE_FEATURE+
                        (logior +WINHTTP_DISABLE_COOKIES+
                                +WINHTTP_DISABLE_REDIRECTS+
                                (if keep-alive 0 +WINHTTP_DISABLE_KEEP_ALIVE+)))

            (dolist (header headers)
              (add-request-headers req
                                   (format nil "~:(~A~): ~A" (car header) (cdr header))))

            (when (and (equalp (quri:uri-scheme uri) "https")
                       insecure)
              (set-ignore-certificates req))

            (when connect-timeout
              (set-timeouts req
                            :connect (round (* 1000 connect-timeout))
                            :recv (and read-timeout (round (* 1000 read-timeout)))))

            (async-send-request req state content connect-timeout read-timeout)

            (async-receive-response req state read-timeout)

            (let ((status (query-status-code req))
                  (response-headers (query-headers* req)))
              (when cookie-jar
                (when-let (set-cookies (append (ensure-list (gethash "set-cookie" response-headers))
                                               (ensure-list (gethash "set-cookie2" response-headers))))
                  (merge-cookies cookie-jar
                                 (remove nil (mapcar (lambda (cookie)
                                                       (declare (type string cookie))
                                                       (unless (= (length cookie) 0)
                                                         (parse-set-cookie-header cookie
                                                                                  (quri:uri-host uri)
                                                                                  (quri:uri-path uri))))
                                                     set-cookies)))))

              ;; Redirect
              (when (and (member status '(301 302 303 307 308))
                         (gethash "location" response-headers)
                         (/= max-redirects 0))
                (let* ((location-uri (quri:uri (gethash "location" response-headers)))
                       (same-server-p (or (null (quri:uri-host location-uri))
                                          (and (string= (quri:uri-scheme location-uri)
                                                        (quri:uri-scheme uri))
                                               (string-equal (quri:uri-host location-uri)
                                                             (quri:uri-host uri))
                                               (eql (quri:uri-port location-uri)
                                                    (quri:uri-port uri)))))
                       (method
                         (if (or (= status 307) (= status 308)
                                 (member method '(:get :head) :test #'eq))
                             method
                             :get)))
                  (setf (quri:uri-userinfo location-uri) nil)
                  ;; TODO: slurp the body
                  (unless same-server-p
                    (remf args :basic-auth)
                    (remf args :bearer-auth)
                    ; Do not forward credentials to a different host — prevents leaking auth tokens to redirect targets.
                    (setf (getf args :headers)
                          (remove-if (lambda (h)
                                       (let ((name (car h)))
                                         (or (string-equal name :authorization)
                                             (string-equal name "proxy-authorization")
                                             (string-equal name "cookie"))))
                                     (getf args :headers))))
                  (return-from request
                               (apply #'request (quri:merge-uris location-uri uri)
                                      :max-redirects (1- max-redirects)
                                      :method method
                                      args))))

              (let ((body (async-read-body req state read-timeout)))
                (when (gethash "content-encoding" response-headers)
                  (setf body
                        (decompress-body
                          (gethash "content-encoding" response-headers)
                          body)))

                (let ((body (if force-binary
                                body
                                (decode-body (gethash "content-type" response-headers) body
                                             :default-charset (if force-string
                                                                  babel:*default-character-encoding*
                                                                  nil)))))
                  ;; Raise an error when the HTTP response status is 4xx or 5xx.
                  (when (<= 400 status)
                    (restart-case
                        (http-request-failed status
                                             :body body
                                             :headers response-headers
                                             :uri uri
                                             :method method)
                      (retry-request ()
                        :report "Retry the same request."
                        (return-from request
                          (apply #'request uri args)))
                      (retry-insecure ()
                        :report "Retry the same request without checking for SSL certificate validity."
                        (return-from request
                          (apply #'request uri :insecure t args)))
                      (ignore-and-continue ()
                        :report "Ignore the error and continue.")))

                  ;; TODO: This obviously isn't streaming.
                  ;;   Wrapping 'req' object by gray streams would be better,
                  ;;   but freeing it could be a problem for the next.
                  (when want-stream
                    (setf body
                          (etypecase body
                            (string (make-string-input-stream body))
                            (vector (flex:make-in-memory-input-stream body)))))

                  (values body
                          status
                          response-headers
                          uri))))))))))
