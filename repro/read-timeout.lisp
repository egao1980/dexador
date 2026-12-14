;;; dexador on Windows (WinHTTP backend): how long (dex:get url :read-timeout N)
;;; takes against a loopback server that goes silent.
;;; sbcl --non-interactive --load quicklisp/setup.lisp --load read-timeout.lisp

(ql:quickload '(:dexador :usocket :bordeaux-threads) :silent t)

(defun serve (reply)
  "Accept one connection on a loopback port, read the request head, then
call REPLY with the stream. Returns the port."
  (let* ((server (usocket:socket-listen "127.0.0.1" 0 :reuse-address t
                                                      :element-type '(unsigned-byte 8)))
         (port (usocket:get-local-port server)))
    (bt:make-thread
     (lambda ()
       (let ((client (usocket:socket-accept server)))
         (ignore-errors
          (let ((s (usocket:socket-stream client)))
            (loop with tail = 0
                  until (= tail #x0d0a0d0a)
                  do (setf tail (ldb (byte 32 0) (logior (ash tail 8) (read-byte s)))))
            (funcall reply s)))
         (usocket:socket-close client)
         (usocket:socket-close server))))
    port))

(defun try (label reply read-timeout)
  (let* ((port (serve reply))
         (start (get-internal-real-time))
         (result (handler-case
                     (format nil "no error, body ~S"
                             (dex:get (format nil "http://127.0.0.1:~D/" port)
                                      :read-timeout read-timeout :force-string t))
                   (error (e) (format nil "~A: ~A" (type-of e) e)))))
    (format t "~A, :read-timeout ~A: ~,2F s, ~A~%" label read-timeout
            (/ (- (get-internal-real-time) start) internal-time-units-per-second)
            (string-trim '(#\Space #\Return #\Newline) result))
    (finish-output)))

(defun silent (s)
  "Say nothing for 20 s."
  (declare (ignore s))
  (sleep 20))

(defun stalled (s)
  "Send the head and 3 of 10 body octets, then say nothing for 20 s."
  (write-sequence (map '(vector (unsigned-byte 8)) #'char-code
                       (format nil "HTTP/1.1 200 OK~C~CContent-Length: 10~C~C~C~Cabc"
                               #\Return #\Newline #\Return #\Newline #\Return #\Newline))
                  s)
  (finish-output s)
  (sleep 20))

(format t "~A ~A, ~A ~A~%" (lisp-implementation-type) (lisp-implementation-version)
        (software-type) (software-version))
(dotimes (i 3) (try "silent server" #'silent 1))
(dotimes (i 3) (try "stalled body" #'stalled 1))
(try "silent server" #'silent 1.5)

(try "silent server" #'silent 2)

(try "silent server" #'silent 3)
