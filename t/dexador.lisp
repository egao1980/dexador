(in-package :cl-user)
(defpackage dexador-test
  (:use :cl
        :rove)
  (:import-from :clack.test
                :*clack-test-port*
                :*clack-test-access-port*
                :port-available-p
                :localhost))
(in-package :dexador-test)

(defun random-port ()
  "Return a port number not in use from 50000 to 60000."
  (loop for port from (+ 50000 (random 1000)) upto 60000
        if (clack.test::port-available-p port)
          return port))

(defmacro testing-app ((desc &key use-connection-pool) app &body body)
  `(let ((*clack-test-port* (random-port)))
     (clack.test:testing-app ,desc ,app
       ;; Clack's TESTING-APP sets dex:*use-connection-pool* to NIL,
       ;; but we need to change it in some tests
       (let ((dex:*use-connection-pool* ,use-connection-pool))
         (dex:clear-connection-pool)
         ,@body))))

(deftest normal-case-tests
  (testing-app ("normal case")
      (lambda (env)
        `(200 (:content-length ,(length (getf env :request-uri))) (,(getf env :request-uri))))
    (testing "GET"
      (multiple-value-bind (body code headers)
          (dex:get (localhost "/foo")
                   :headers '((:x-foo . "ppp")))
        (ok (eql code 200))
        (ok (equal body "/foo"))
        (ok (equal (gethash "content-length" headers) "4"))))
    (testing "HEAD"
      (multiple-value-bind (body code)
          (dex:head (localhost "/foo"))
        (ok (eql code 200))
        (ok (equal body ""))))
    (testing "PUT"
      (multiple-value-bind (body code)
          (dex:put (localhost "/foo"))
        (ok (eql code 200))
        (ok (equal body "/foo"))))
    (testing "DELETE"
      (multiple-value-bind (body code)
          (dex:delete (localhost "/foo"))
        (ok (eql code 200))
        (ok (equal body "/foo"))))))

(deftest proxy-http-tests
  #+windows
  (skip "Skipped proxy tests on Windows")
  #-windows
  (testing-app ("proxy (http) case")
      ;; The app plays the proxy: it echoes the Host header and the request
      ;; target. A plain-HTTP request to a proxy carries the target in
      ;; absolute-form (RFC 9112 section 3.2.2), which forward proxies need.
      (lambda (env)
        (let ((body (format nil "~A~%~A"
                            (gethash "host" (getf env :headers))
                            (getf env :request-uri))))
          `(200 (:content-length ,(length body)) (,body))))
    (testing "GET"
      (multiple-value-bind (body code)
          (dex:get "http://lisp.org/foo"
                   :headers '((:x-foo . "ppp"))
                   :proxy (localhost))
        (ok (eql code 200))
        (ok (equal body (format nil "lisp.org~%http://lisp.org/foo")))))
    (testing "GET with a port, a query and userinfo"
      (multiple-value-bind (body code)
          (dex:get "http://user:pass@lisp.org:8080/foo?a=1&b=2"
                   :proxy (localhost))
        (ok (eql code 200))
        (ok (equal (subseq body (1+ (position #\Newline body)))
                   "http://lisp.org:8080/foo?a=1&b=2")
            "the absolute-form keeps the port and the query, not the userinfo")
        (ok (equal (subseq body 0 (position #\Newline body)) "lisp.org:8080")
            "Host is host:port, never the userinfo (RFC 9110 section 7.2)")))
    (testing "a direct request keeps the origin-form"
      (multiple-value-bind (body code)
          (dex:get (localhost "/foo?a=1"))
        (ok (eql code 200))
        (ok (equal (subseq body (1+ (position #\Newline body))) "/foo?a=1"))))
    (testing "HEAD"
      (multiple-value-bind (body code)
          (dex:head "http://lisp.org/foo"
                    :proxy (localhost))
        (ok (eql code 200))
        (ok (equal body ""))))
    (testing "PUT"
      (multiple-value-bind (body code)
          (dex:put "http://lisp.org/foo"
                   :proxy (localhost))
        (ok (eql code 200))
        (ok (equal body (format nil "lisp.org~%http://lisp.org/foo")))))
    (testing "DELETE"
      (multiple-value-bind (body code)
          (dex:delete "http://lisp.org/foo"
                      :proxy (localhost))
        (ok (eql code 200))
        (ok (equal body (format nil "lisp.org~%http://lisp.org/foo")))))))

(deftest proxy-socks5-tests
  #+windows
  (skip "SOCKS5 proxy tests are skipped")
  #-windows
  (testing-app ("proxy (socks5) case")
      (flet ((check (uri in out)
               (flexi-streams:with-input-from-sequence (in in)
                 (equalp
                  (flexi-streams:with-output-to-sequence (out :element-type '(unsigned-byte 8))
                    (dexador.backend.usocket::ensure-socks5-connected in out (quri:uri uri) :get))
                  out))))
        (ok (check "http://example.com/"
               #(5 0
                 5 0 0  1  0 0 0 0  0 0)
               #(5 1 0
                 5 1 0  3 11 101 120 97 109 112 108 101 46 99 111 109  0 80)))
        (ok (check "https://example.com/"
               #(5 0
                 5 0 0  1  0 0 0 0  0 0)
               #(5 1 0
                 5 1 0  3 11 101 120 97 109 112 108 101 46 99 111 109  1 187)))
        (ok (check "http://example.com:8080/"
               #(5 0
                 5 0 0  1  0 0 0 0  0 0)
               #(5 1 0
                 5 1 0  3 11 101 120 97 109 112 108 101 46 99 111 109  31 144)))
        (ok (check "https://example.com:8080/"
               #(5 0
                 5 0 0  1  0 0 0 0  0 0)
               #(5 1 0
                 5 1 0  3 11 101 120 97 109 112 108 101 46 99 111 109  31 144)))
        (ok (check "http://example.com/"
                   #(5 0
                     5 0 0  4  0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0  0 0)
                   #(5 1 0
                     5 1 0  3 11 101 120 97 109 112 108 101 46 99 111 109  0 80)))
        (ok (check "http://example.com/"
                   #(5 0
                     5 0 0  3  1 0  0 0)
                   #(5 1 0
                     5 1 0  3 11 101 120 97 109 112 108 101 46 99 111 109  0 80)))
        (handler-case
            (check "http://example.com/"
                   #(4)
                   #())
          (dex:socks5-proxy-request-failed ()
            (ok t)))
        (handler-case
            (check "http://example.com/"
                   #(5 255)
                   #())
          (dex:socks5-proxy-request-failed ()
            (ok t))))

      #+needs-Tor-running-on-localhost
      (let ((proxy "socks5://127.0.0.1:9150"))
        (testing "SOCKS5 GET"
          (multiple-value-bind (body code)
              (dex:get "http://duskgytldkxiuqc6.onion/" :proxy proxy)
            (declare (ignore body))
            (ok (eql code 200))))
        (testing "SOCKS5 GET with SSL"
          (multiple-value-bind (body code)
              (dex:get "https://www.facebookcorewwwi.onion/" :proxy proxy)
            (declare (ignore body))
            (ok (eql code 200)))))))

(deftest redirection-tests
  (testing-app ("redirection")
      (lambda (env)
        (let ((id (parse-integer (subseq (getf env :path-info) 1))))
          (cond
            ((= id 3)
             '(200 (:content-length 2) ("OK")))
            ((<= 300 id 399)
             `(,id (:location "/200") ()))
            ((= id 200)
             (let ((method (princ-to-string (getf env :request-method))))
               `(200 (:content-length ,(length method))
                     (,method))))
            (t
             `(302 (:location ,(format nil "/~D" (1+ id))) ())))))
    (testing "redirect"
      (multiple-value-bind (body code headers)
          (dex:get (localhost "/1"))
        (ok (eql code 200))
        (ok (equal body "OK"))
        (ok (equal (gethash "content-length" headers)
                   (princ-to-string 2)))))
    (testing "not enough redirect"
      (multiple-value-bind (body code headers)
          (dex:get (localhost "/1") :max-redirects 0)
        (declare (ignore body))
        (ok (eql code 302))
        (ok (equal (gethash "location" headers) "/2"))))
    (testing "exceed max redirect"
      (multiple-value-bind (body code headers)
          (dex:get (localhost "/4") :max-redirects 7)
        (declare (ignore body))
        (ok (eql code 302))
        (ok (equal (gethash "location" headers) "/12"))))
    (testing "POST redirects as GET"
      (multiple-value-bind (body code headers uri)
          (dex:post (localhost "/301"))
        (declare (ignore headers))
        (ok (eql code 200))
        (ok (equal body "GET"))
        (ok (equal (quri:uri-path uri) "/200"))))
    (testing "POST redirects as POST for 307"
      (multiple-value-bind (body code headers uri)
          (dex:post (localhost "/307"))
        (declare (ignore headers))
        (ok (eql code 200))
        (ok (equal body "POST"))
        (ok (equal (quri:uri-path uri) "/200"))))))

(deftest cross-host-redirect-credential-stripping-tests
  #+windows
  (skip "Cross-host redirect credential tests use usocket backend only")
  #-windows
  ;; Outer server: target that echoes back the Authorization header (or empty string)
  (testing-app ("cross-host redirect target")
      (lambda (env)
        (let ((auth (or (gethash "authorization" (getf env :headers)) "")))
          `(200 (:content-length ,(length auth)) (,auth))))
    (let ((target-port *clack-test-port*))
      ;; Inner server: redirects all requests to the target server (different port = different host)
      (testing-app ("cross-host redirect origin")
          (lambda (env)
            (declare (ignore env))
            `(302 (:location ,(format nil "http://127.0.0.1:~A/" target-port)) ()))
        (let ((dexador.util:*default-proxy* nil))
          (testing "basic-auth is stripped on cross-host redirect"
            (multiple-value-bind (body code)
                (dex:get (localhost "/") :basic-auth '("user" . "pass"))
              (ok (eql code 200))
              (ok (equal body "") "Authorization header must not reach the target")))
          (testing "bearer-auth is stripped on cross-host redirect"
            (multiple-value-bind (body code)
                (dex:get (localhost "/") :bearer-auth "my-secret-token")
              (ok (eql code 200))
              (ok (equal body "") "Authorization header must not reach the target")))
          (testing "keyword :authorization header is stripped on cross-host redirect"
            (multiple-value-bind (body code)
                (dex:get (localhost "/") :headers '((:authorization . "Bearer explicit")))
              (ok (eql code 200))
              (ok (equal body "") "Authorization header must not reach the target")))
          (testing "string Authorization header is stripped on cross-host redirect"
            (multiple-value-bind (body code)
                (dex:get (localhost "/") :headers '(("Authorization" . "Bearer string-key")))
              (ok (eql code 200))
              (ok (equal body "") "Authorization header must not reach the target"))))))))

(deftest same-host-redirect-credential-preservation-tests
  #+windows
  (skip "Same-host redirect credential preservation tests use usocket backend only")
  #-windows
  ;; Single server: /redirect-post returns 301 to /echo-auth; /echo-auth echoes Authorization header
  (testing-app ("same-host redirect credential preservation")
      (lambda (env)
        (cond
          ((string= (getf env :path-info) "/redirect-post")
           '(301 (:location "/echo-auth") ()))
          ((string= (getf env :path-info) "/echo-auth")
           (let ((auth (or (gethash "authorization" (getf env :headers)) "")))
             `(200 (:content-length ,(length auth)) (,auth))))
          (t '(404 () ()))))
    (let ((dexador.util:*default-proxy* nil))
      (testing "basic-auth preserved on same-host POST 301 redirect (method-change case)"
        (multiple-value-bind (body code)
            (dex:post (localhost "/redirect-post") :basic-auth '("user" . "pass"))
          (ok (eql code 200))
          (ok (not (equal body "")) "Authorization header must be preserved on same-host redirect"))))))

(deftest content-disposition-tests
  #+windows
  (skip "Content-Disposition tests are skipped")
  #-windows
  (testing "content-disposition"
    (ok (equal (dexador.backend.usocket::content-disposition "upload" #P"data/plain-file.txt")
               (format nil "Content-Disposition: form-data; name=\"upload\"; filename=\"plain-file.txt\"~C~C"
                       #\Return #\Newline))
        "ASCII file name")
    (ok (equal (dexador.backend.usocket::content-disposition "upload" #P"data/plain file.txt")
               (format nil "Content-Disposition: form-data; name=\"upload\"; filename=\"plain file.txt\"~C~C"
                       #\Return #\Newline))
        "ASCII file name with space")
    #+ecl
    (skip "Skipped because UTF-8 pathname is not allowed on ECL")
    #-ecl
    (ok (equal (dexador.backend.usocket::content-disposition "upload" #P"data/foo-あいうえお.txt")
               (format nil "Content-Disposition: form-data; name=\"upload\"; filename*=UTF-8''foo-%E3%81%82%E3%81%84%E3%81%86%E3%81%88%E3%81%8A.txt~C~C"
                       #\Return #\Newline))
        "UTF-8 file name")
    (ok (equal (dexador.backend.usocket::content-disposition "title" "ignore")
               (format nil "Content-Disposition: form-data; name=\"title\"~C~C"
                       #\Return #\Newline))
        "string value")))

;; SBCL replaces LF with CRLF when reading from a stream on Windows
(defun replace-crlf-to-lf (string)
  (ppcre:regex-replace-all (format nil "~C~C" #\Return #\Newline)
                           string
                           (format nil "~C" #\Newline)))

(deftest post-request-tests
  (testing-app ("POST request")
      (lambda (env)
        (cond
          ((string= (getf env :path-info) "/upload")
           (let ((buf (make-array (getf env :content-length)
                                  :element-type '(unsigned-byte 8))))
             (read-sequence buf (getf env :raw-body))
             `(200 ()
                   (,(replace-crlf-to-lf (babel:octets-to-string buf))))))
          (t
           (let ((req (lack.request:make-request env)))
             `(200 ()
                   (,(with-output-to-string (s)
                       (loop for (k . v) in (lack.request:request-body-parameters req)
                             do (format s "~&~A: ~A~%"
                                        k
                                        (cond
                                          ((and (consp v)
                                                (streamp (car v)))
                                           (let* ((buf (make-array 1024 :element-type '(unsigned-byte 8)))
                                                  (n (read-sequence buf (car v))))
                                             (replace-crlf-to-lf (babel:octets-to-string (subseq buf 0 n)))))
                                          ((consp v)
                                           (car v))
                                          (t v)))))))))))
    (testing "content in alist"
      (multiple-value-bind (body code headers)
          (dex:post (localhost)
                    :content '(("name" . "Eitaro")
                               ("email" . "e.arrows@gmail.com")))
        (declare (ignore headers))
        (ok (eql code 200))
        (ok (equal body (format nil "name: Eitaro~%email: e.arrows@gmail.com~%")))))
    (testing "string content"
      (multiple-value-bind (body code headers)
          (dex:post (localhost "/upload")
                    :content "this is string data")
        (declare (ignore headers))
        (ok (eql code 200))
        (ok (equal body "this is string data"))))
    (testing "octets content"
      (multiple-value-bind (body code headers)
          (dex:post (localhost "/upload")
                    :content (babel:string-to-octets "this is octet data"))
        (declare (ignore headers))
        (ok (eql code 200))
        (ok (equal body "this is octet data"))))
    (testing "multipart"
      (multiple-value-bind (body code)
          (dex:post (localhost)
                    :content `(("title" . "Road to Lisp")
                               ("body" . ,(asdf:system-relative-pathname :dexador #P"t/data/quote.txt"))))
        (ok (eql code 200))
        (ok (equal body
                   (format nil "title: Road to Lisp~%body: \"Within a couple weeks of learning Lisp I found programming in any other language unbearably constraining.\" -- Paul Graham, Road to Lisp~2%")))))
    (testing "multipart-boundary-added"
      (multiple-value-bind (body code)
          (dex:post (localhost)
                    :content `(("title" . "Road to Lisp")
			       ("body" . ,(asdf:system-relative-pathname :dexador #P"t/data/quote.txt"))))
        (ok (eql code 200))
        (ok (equal body
                   (format nil "title: Road to Lisp~%body: \"Within a couple weeks of learning Lisp I found programming in any other language unbearably constraining.\" -- Paul Graham, Road to Lisp~2%")))))
    (testing "multipart-boundary-test-added-even-if-content-type-specified"
      (multiple-value-bind (body code)
          (dex:post (localhost)
		    :headers '((:content-type . "multipart/form-data"))
                    :content `(("title" . "Road to Lisp")
			       ("body" . ,(asdf:system-relative-pathname :dexador #P"t/data/quote.txt"))))
        (ok (eql code 200))
        (ok (equal body
                   (format nil "title: Road to Lisp~%body: \"Within a couple weeks of learning Lisp I found programming in any other language unbearably constraining.\" -- Paul Graham, Road to Lisp~2%")))))
    (testing "upload"
      (multiple-value-bind (body code)
          (dex:post (localhost "/upload")
                    :content (asdf:system-relative-pathname :dexador #P"t/data/quote.txt"))
        (ok (eql code 200))
        (ok (equal body
                   (format nil "\"Within a couple weeks of learning Lisp I found programming in any other language unbearably constraining.\" -- Paul Graham, Road to Lisp~%")))))))

(deftest http-request-failed-tests
  (testing-app ("HTTP request failed")
      (lambda (env)
        (if (string= (getf env :path-info) "/404")
            '(404 (:x-foo 0) ("Not Found"))
            '(500 (:x-bar 1) ("Internal Server Error"))))
    (handler-case
        (progn
          (dex:get (localhost))
          (fail "Must raise an error DEX:HTTP-REQUEST-FAILED"))
      (dex:http-request-failed (e)
        (pass "Raise DEX:HTTP-REQUEST-FAILED error")
        (ok (eql (dex:response-status e) 500)
            "response status is 500")
        (ok (equal (dex:response-body e) "Internal Server Error")
            "response body is \"Internal Server Error\"")
        (ok (equal (gethash "x-bar" (dex:response-headers e))
                   "1"))))
    (handler-case
        (progn
          (dex:get (localhost "/404"))
          (fail "Must raise an error DEX:HTTP-REQUEST-NOT-FOUND"))
      (dex:http-request-not-found (e)
        (pass "Raise DEX:HTTP-REQUEST-FAILED error")
        (ok (eql (dex:response-status e) 404)
            "response status is 404")
        (ok (equal (dex:response-body e) "Not Found")
            "response body is \"Not Found\"")
        (ok (equal (gethash "x-foo" (dex:response-headers e))
                   "0"))))))

(deftest using-cookies-tests
  (testing-app ("Using cookies")
      (lambda (env)
        (list (if (string= (getf env :path-info) "/302")
                  302
                  200)
              ;; mixi.jp
              '(:set-cookie "_auid=a8acafbaef245a806f6a308506dc95c8; path=/; expires=Mon, 10-Jul-2017 12:32:47 GMT"
                ;; sourceforge
                :set-cookie2 "VISITOR=55a11217d3179d198af1d003; expires=\"Tue, 08-Jul-2025 12:54:47 GMT\"; httponly; Max-Age=315360000; Path=/")
              '("ok")))
    (let ((cookie-jar (cl-cookie:make-cookie-jar)))
      (ok (eql (length (cl-cookie:cookie-jar-cookies cookie-jar)) 0) "0 cookies")
      (dex:head (localhost) :cookie-jar cookie-jar)
      (ok (eql (length (cl-cookie:cookie-jar-cookies cookie-jar)) 2) "2 cookies")
      (dex:head (localhost) :cookie-jar cookie-jar))

    ;; 302
    (let ((cookie-jar (cl-cookie:make-cookie-jar)))
      (ok (eql (length (cl-cookie:cookie-jar-cookies cookie-jar)) 0) "0 cookies")
      (dex:head (localhost "/302") :cookie-jar cookie-jar)
      (ok (eql (length (cl-cookie:cookie-jar-cookies cookie-jar)) 2) "2 cookies")
      (dex:head (localhost "/302") :cookie-jar cookie-jar))))

(deftest verbose-tests
  (testing-app ("verbose")
      (lambda (env)
        (declare (ignore env))
        '(200 () ("ok")))
    (ok (dex:get (localhost) :verbose t))))

(deftest want-stream-tests
  (testing-app ("want-stream")
      (lambda (env)
        (declare (ignore env))
        '(200 (:content-type "text/plain") ("hi")))
    ;; decoding stream
    (let ((body (dex:get (localhost) :want-stream t :keep-alive nil)))
      #+windows
      (ok (typep body 'stream))
      #-windows
      (ok (typep body 'dexador.decoding-stream:decoding-stream)
          "body is a decoding stream")
      (ok (subtypep (stream-element-type body) 'babel:unicode-char)
          "body is a character stream")
      (let ((buf (make-string 2)))
        (read-sequence buf body)
        (ok (equal buf "hi"))))
    ;; binary stream
    (let ((body (dex:get (localhost) :want-stream t :force-binary t :keep-alive nil)))
      (ok (typep body 'stream) "body is a stream")
      (ok (open-stream-p body) "body is open")
      (ok (subtypep (stream-element-type body) '(unsigned-byte 8))
          "body is a octets stream")
      (let ((buf (make-array 2 :element-type '(unsigned-byte 8))))
        (read-sequence buf body)
        (ok (equal (babel:octets-to-string buf) "hi"))))))

(deftest big-body-with-want-stream-tests
  (testing-app ("big body with want-stream")
      (lambda (env)
        (declare (ignore env))
        `(200 (:content-type "application/json; charset=utf-8"
               :content-length 748)
              ("[{\"name\":\"allow-statement-in-has-a\",\"commit\":{\"sha\":\"d58b3c96503786c64eb2dba22980ebb14010bdbf\",\"url\":\"https://api.github.com/repos/fukamachi/datafly/commits/d58b3c96503786c64eb2dba22980ebb14010bdbf\"}},{\"name\":\"fix-has-a\",\"commit\":{\"sha\":\"4bcea61e84402317ab49605918972983a1511e6a\",\"url\":\"https://api.github.com/repos/fukamachi/datafly/commits/4bcea61e84402317ab49605918972983a1511e6a\"}},{\"name\":\"jojo\",\"commit\":{\"sha\":\"d2b753e7fdd0dbeada9721380cf410186a85535b\",\"url\":\"https://api.github.com/repos/fukamachi/datafly/commits/d2b753e7fdd0dbeada9721380cf410186a85535b\"}},{\"name\":\"master\",\"commit\":{\"sha\":\"d2b753e7fdd0dbeada9721380cf410186a85535b\",\"url\":\"https://api.github.com/repos/fukamachi/datafly/commits/d2b753e7fdd0dbeada9721380cf410186a85535b\"}}]")))
    ;; decoding stream
    (let ((body (dex:get (localhost) :want-stream t)))
      #+windows
      (ok (typep body 'stream))
      #-windows
      (ok (typep body 'dexador.decoding-stream:decoding-stream)
          "body is a decoding stream")
      (ok (subtypep (stream-element-type body) 'babel:unicode-char)
          "body is a character stream")
      (let ((buf (make-string 1024)))
        (ok (eql (read-sequence buf body) 748))))))

(deftest redirection-for-want-stream-tests
  (testing-app ("redirection for want-stream")
      (lambda (env)
        (if (string= (getf env :path-info) "/index.html")
            '(200 () ("ok"))
            '(307 (:location "/index.html"
                   :transfer-encoding "chunked") (""))))
    (let ((body (dex:get (localhost) :want-stream t)))
      (ok body))))

(deftest no-body-tests
  (testing-app ("no body")
    (lambda (env)
      (let ((path (getf env :path-info)))
        (if (string= path "/204")
            '(204 () ())
            '(200 () ()))))
  ;; no Content-Length and no Transfer-Encoding
  (multiple-value-bind (body status headers)
      (dex:get (localhost))
    (ok (equal body ""))
    (ok (eql status 200))
    (ok (null (gethash "content-length" headers)))
    (ok (null (gethash "transfer-encoding" headers))))
  ;; 204 No Content
  (multiple-value-bind (body status headers)
      (dex:get (localhost "/204"))
    (ok (eql status 204))
    (ok (equal body ""))
    (ok (null (gethash "content-length" headers)))
    (ok (null (gethash "transfer-encoding" headers))))))

(defvar *json* "{\"name\":\"Eitaro Fukamachi\",\"name_ja\":\"深町英太郎\",\"login\":true}")
(deftest json-tests
  (testing-app ("JSON")
      (lambda (env)
        (declare (ignore env))
        `(200 (:content-type "application/json") (,*json*)))
    (multiple-value-bind (body status)
        (dex:get (localhost))
      (ok (equal body *json*)
          "JSON is returned as a string")
      (ok (eql status 200)))
    (let ((babel:*default-character-encoding* :cp932))
      ;; Test if the JSON encoding
      (multiple-value-bind (body status)
          (dex:get (localhost))
        (ok (equal body *json*)
            "The default encoding is UTF-8 though babel:*default-character-encoding* is different")
        (ok (eql status 200))))))

(deftest keep-alive-tests
  (testing-app ("keep-alive")
      (lambda (env)
        (declare (ignore env))
        '(200 () ("hi")))
    (let ((headers (nth-value 2 (dex:get (localhost)))))
      (ok (or (null (gethash "connection" headers))
              (string-equal (gethash "connection" headers) "keep-alive"))))
    (let ((headers (nth-value 2 (dex:get (localhost) :keep-alive nil))))
      (ok (equalp (gethash "connection" headers) "close")))
    (multiple-value-bind (b status response-headers uri opaque-socket-stream)
        (dex:get (localhost) :keep-alive t :use-connection-pool nil)
      (declare (ignorable b status response-headers uri opaque-socket-stream))
      #+windows
      (ok (null opaque-socket-stream) "no socket stream")
      #-windows
      (ok (open-stream-p opaque-socket-stream) "stream is kept alive")
      (ok (= status 200) "success")
      #-windows
      (multiple-value-bind (b2 status2 response-headers2 uri2 opaque-socket-stream2)
          (dex:get (localhost) :keep-alive t :use-connection-pool nil :stream opaque-socket-stream)
        (declare (ignorable b2 response-headers2 uri2))
        (ok (eql opaque-socket-stream opaque-socket-stream2) "stream is re-used")
        (ok (open-stream-p opaque-socket-stream2) "stream is kept alive")
        (ok (close opaque-socket-stream) "stream can be closed")
        (ok (= status2 200) "success")
        (multiple-value-bind (b3 status3 response-headers3 uri3 opaque-socket-stream3)
            (dex:get (localhost) :keep-alive t :use-connection-pool nil :stream opaque-socket-stream2)
          (declare (ignorable b3 uri3))
          (member (gethash "connection" response-headers3) '(nil "keep-alive") :test #'equalp)
          (ok (= status3 200) "success")
          (ok (not (eql opaque-socket-stream3 opaque-socket-stream2)) "passing in closed stream works"))))))

(defun assert-pool-items-count-is (expected-count)
  (let ((count (dexador.connection-cache::lru-pool-num-elts dexador:*connection-pool*)))
    (ok (= count
           expected-count)
        (format nil "Pool items count should be equal to ~A (real value is ~A)"
                expected-count
                count))))

(defun assert-connection-header-is (headers expected-value)
  (let ((value (gethash "connection" headers)))
    (ok (equalp value expected-value)
        (format nil "\"Connection\" header should be equal to ~S (real value is ~S)"
                expected-value
                value))))


(deftest connection-pool-and-errors
  ;; Here we are checking the situation when server returns 400 error and
  ;; in the second case also requests connection interruption.
  ;; Previously, this second case lead to an error when closed connection
  ;; was returned to the pool.
  #+windows
  (skip "Skipped because connection pool is not used on Windows.")
  #-windows
  (let ((success-count 0)
        (error-count 0)
        (error-and-close-count 0))
    (flet ((assert-success-count (expected)
             (ok (= success-count expected)
                 (format nil "Expected success-count to be ~S (real value is ~S)"
                         expected success-count)))
           (assert-error-count (expected)
             (ok (= error-count expected)
                 (format nil "Expected error-count to be ~S (real value is ~S)"
                         expected error-count)))
           (assert-error-and-close-count (expected)
             (ok (= error-and-close-count expected)
                 (format nil "Expected error-and-close-count to be ~S (real value is ~S)"
                         expected error-and-close-count))))
      (testing-app ("connection-pool-and-errors" :use-connection-pool t)
          (lambda (env)
            (let ((path (getf env :path-info)))
              (cond
                ((string= path "/error-and-close")
                 (incf error-and-close-count)
                 '(400
                   (:connection "close")
                   ("")))
                ((string= path "/error")
                 (incf error-count)
                 '(400
                   nil
                   ("")))
                (t
                 (incf success-count)
                 '(200
                   nil
                   (""))))))
        (testing "Initial pool state"
          (assert-pool-items-count-is 0))

        (testing "Successful requests leave one connect in the pool"
          (loop repeat 10
                do (dex:get (localhost "/")))
          (assert-pool-items-count-is 1)
          (assert-success-count 10)
          (assert-error-count 0)
          (assert-error-and-close-count 0))

        (testing "Repetitive success and error requests should not populate pool with connections"
          (loop repeat 10
                do (dex:get (localhost "/"))
                   (ok (rove:signals (dex:get (localhost "/error"))
                           'dex:http-request-bad-request)))
          (assert-success-count 20)
          (assert-error-count 10)
          (assert-error-and-close-count 0)
          ;; Previously, because of the bug, connections count was 8 (maximum)
          (assert-pool-items-count-is 1))

        (testing "If server requests connection close on error, connection should not be returned to the pool."
          (loop repeat 10
                do (dex:get (localhost "/"))
                   ;; Previously, because of the another bug, other error was signaled,
                   ;; because dexador retried and error with a new connection,
                   ;; but closed it before the second attempt, because server response
                   ;; has "Connection: close" header:
                   (ok (rove:signals (dex:get (localhost "/error-and-close"))
                           'dex:http-request-bad-request)))

          (assert-success-count 30)
          (assert-error-count 10)
          (assert-error-and-close-count 10)
          (assert-pool-items-count-is 0))))))


(deftest deflate-compression-tests
  (testing-app ("deflate compression")
      (lambda (env)
        (declare (ignore env))
        `(200 (:content-encoding "deflate" :content-type "text/plain")
              ,(asdf:system-relative-pathname :dexador #p"t/data/test.zlib")))
    (let ((body (dex:get (localhost))))
      (ok (equal body "Deflate test string.")))))

(deftest gzip-compression-tests
  (testing-app ("gzip compression")
      (lambda (env)
        (declare (ignore env))
        `(200 (:content-encoding "gzip" :content-type "text/plain")
              ,(asdf:system-relative-pathname :dexador #p"t/data/test.gz")))
    (let ((body (dex:get (localhost))))
      (ok (equal body "Gzip test string.")))))

(deftest unread-character-tests
  (ok (eql #\u2602
           (with-open-file (stream (asdf:system-relative-pathname
                                     :dexador #p"t/data/umb.bin")
                                   :element-type '(unsigned-byte 8))
             (let ((decoding-stream
                     (dexador.decoding-stream:make-decoding-stream stream)))
               (peek-char nil decoding-stream)
               (read-char decoding-stream))))))

(deftest keep-alive-stream/decoding-stream
    (with-open-file (stream0 (asdf:system-relative-pathname
                              :dexador #p"t/data/bug139.txt")
                             :element-type '(unsigned-byte 8))
      (let* ((len (file-length stream0))
             (stream1 (dexador.keep-alive-stream:make-keep-alive-stream stream0 :end len
                                                                                :chunked-stream nil))
             (stream2 (dexador.decoding-stream:make-decoding-stream stream1)))
        (ok (= (length
                (loop for c = (read-char stream2 nil :eof)
                      until (eq c :eof)
                      collect c)) len)))))

(deftest connection-cache-test
  (let ((dexador.connection-cache:*connection-pool* (dexador.connection-cache:make-connection-pool 2)))
    ;; Make sure empty cache works
    (ok (null (dexador.connection-cache:steal-connection "some-host")))
    (dexador.connection-cache:clear-connection-pool)
    ;; Make sure push / steal works
    (dexador.connection-cache:push-connection "host1" "host1-socket")
    (ok (string= (dexador.connection-cache:steal-connection "host1") "host1-socket"))
    ;; Make sure steal actually removed the connection
    (ok (null (dexador.connection-cache:steal-connection "host1")))
    ;; Check to make sure multiple elements with the same key work
    (dexador.connection-cache:push-connection "host1" "host1-socket1")
    (dexador.connection-cache:push-connection "host1" "host1-socket2")
    (let ((result1 (dexador.connection-cache:steal-connection "host1"))
          (result2 (dexador.connection-cache:steal-connection "host1")))
      (ok (and (stringp result1) (stringp result2) (not (string= result1 result2)))))
    ;; make sure hash table stays clean
    (ok (zerop (hash-table-count (dexador.connection-cache::lru-pool-hash-table dexador.connection-cache::*connection-pool*))))
    ;; make sure maximum connections is obeyed and least recently used element is evicted
    (dexador.connection-cache:push-connection "host1" "host1-socket1")
    (dexador.connection-cache:push-connection "host2" "host2-socket")
    (dexador.connection-cache:push-connection "host2" "host2-socket")
    (ok (null (dexador.connection-cache:steal-connection "host1")))
    (ok (string= (dexador.connection-cache:steal-connection "host2") "host2-socket"))
    (ok (string= (dexador.connection-cache:steal-connection "host2") "host2-socket"))
    (ok (null (dexador.connection-cache:steal-connection "host2")))
    ;; Make sure clear-connection-pool works and callbacks are called
    (let ((called nil))
      (dexador.connection-cache:push-connection "host1" "host1-socket1" (lambda (s) (declare (ignore s)) (setf called t)))
      (dexador.connection-cache:clear-connection-pool)
      (ok called)
      (setf called nil)
      (dexador.connection-cache:push-connection "host1" "host1-socket" (lambda (s) (declare (ignore s))  (setf called "host1")))
      (dexador.connection-cache:push-connection "host2" "host2-socket" (lambda (s) (declare (ignore s)) (setf called "host2")))
      (dexador.connection-cache:push-connection "host3" "host3-socket" (lambda (s) (declare (ignore s)) (setf called "host3")))
      (ok (string= called "host1"))
      (dexador.connection-cache:push-connection "host4" "host4-socket" (lambda (s) (declare (ignore s)) (setf called "host4")))
      (ok (string= called "host2")))))

(deftest keep-alive-stream-close
    "Issue #150, close on keep alive stream does"
    (with-open-file (stream0 (asdf:system-relative-pathname
                              :dexador #p"t/data/bug139.txt")
                             :element-type '(unsigned-byte 8))
      (let* ((len (file-length stream0))
	     (fake-cache nil)
             (stream (dexador.keep-alive-stream:make-keep-alive-stream
		      stream0 :end len :chunked-stream nil
			      :on-close-or-eof (lambda (underlying-stream abort)
						 (declare (ignorable abort))
						 (when underlying-stream
						   (push underlying-stream fake-cache))))))
	(ok (not (null (open-stream-p stream))))
	(ok (null fake-cache))
	(close stream)
	(ok (open-stream-p (car fake-cache)))
	(ok (null (open-stream-p stream))))))

(deftest multipart-content
  "When not using chunked encoding, multipart-content-length should be correct!"
  (let ((test `(("var" "hello")
		("var2" ,(make-array 15 :element-type '(unsigned-byte 8))
			:content-type "application/octet-stream"))))
    (ok (= (length
	    (flexi-streams:with-output-to-sequence (str)
	      (dexador.body:write-multipart-content test "BLARG" str)))
	   (dexador.body:multipart-content-length test "BLARG")))))

(deftest restarts
  (let ((call 0))
    (testing-app ("ok for every 5 times")
        (lambda (env)
          (cond
            ((equal (getf env :path-info) "/404")
             `(404 () ("not found")))
            ((zerop (mod (incf call) 5))
             `(200 () ("ok")))
            (t `(422 () ("ng")))))
      (testing "retry-request"
        (let ((retry (dex:retry-request 2 :interval 0)))
          (handler-case
              (handler-bind ((dex:http-request-failed retry))
                (dex:get (localhost "/")))
            (dex:http-request-failed ()
              (ok (= call 3)))))
        (handler-bind ((dex:http-request-failed #'dex:retry-request))
          (multiple-value-bind (body code headers)
              (dex:get (localhost "/"))
            (declare (ignore body headers))
            (ok (eql code 200))
            (ok (= call 5)))))
      (testing "ignore-and-continue"
        (handler-bind ((dex:http-request-not-found #'dex:ignore-and-continue))
          (multiple-value-bind (body code headers)
              (dex:get (localhost "/404"))
            (declare (ignore body headers))
            (ok (eql code 404))
            (ok (= call 5)))
          (ok (signals (dex:get (localhost "/"))
                       'dex:http-request-failed)))))))

;;; LISTEN on keep-alive body streams. WIRE-STREAM holds the octets the
;;; server has sent so far; a read past them would block on a socket, so
;;; it signals WOULD-BLOCK instead.

(define-condition would-block (error) ())

(defclass wire-stream (trivial-gray-streams:fundamental-binary-input-stream)
  ((octets :initarg :octets :accessor wire-octets)
   (pos :initform 0 :accessor wire-pos)
   (closed :initform nil :accessor wire-closed)))

(defun make-wire (string)
  (make-instance 'wire-stream :octets (babel:string-to-octets string)))

(defun wire-send (wire string)
  (setf (wire-octets wire)
        (concatenate '(vector (unsigned-byte 8))
                     (wire-octets wire) (babel:string-to-octets string))))

(defmethod stream-element-type ((stream wire-stream)) '(unsigned-byte 8))

(defmethod open-stream-p ((stream wire-stream)) (not (wire-closed stream)))

(defmethod close ((stream wire-stream) &key abort)
  (declare (ignore abort))
  (setf (wire-closed stream) t))

(defmethod trivial-gray-streams:stream-listen ((stream wire-stream))
  (< (wire-pos stream) (length (wire-octets stream))))

(defmethod trivial-gray-streams:stream-read-byte ((stream wire-stream))
  (unless (< (wire-pos stream) (length (wire-octets stream)))
    (error 'would-block))
  (prog1 (aref (wire-octets stream) (wire-pos stream))
    (incf (wire-pos stream))))

(defmethod trivial-gray-streams:stream-read-sequence ((stream wire-stream) seq start end &key)
  (loop for i from start below end
        do (setf (elt seq i) (read-byte stream))
        finally (return end)))

(defun read-string (stream n)
  (let ((buf (make-array n :element-type '(unsigned-byte 8))))
    (babel:octets-to-string buf :end (read-sequence buf stream))))

(deftest keep-alive-stream-listen
  (testing "Content-Length body"
    (let* ((wire (make-wire "hello"))
           (body (dexador.keep-alive-stream:make-keep-alive-stream wire :end 10)))
      (ok (listen body) "octets on the wire")
      (ok (equal "hello" (read-string body 5)))
      (ok (not (listen body)) "server holds back the rest")
      (wire-send wire "world")
      (ok (listen body))
      (ok (equal "world" (read-string body 5)))
      (ok (not (listen body)) "false after END octets")))
  #-windows
  (testing "chunked body"
    (let* ((crlf (format nil "~C~C" #\Return #\Newline))
           (wire (make-wire (format nil "5~Ahello~A" crlf crlf)))
           (body (dexador.backend.usocket::convert-body
                  wire nil nil nil t t nil t
                  #'dexador.keep-alive-stream:keep-alive-stream-close-underlying-stream)))
      ;; LISTEN only sees chunga's buffer: true once a read parsed the chunk.
      (ok (eql (char-code #\h) (read-byte body)))
      (ok (listen body) "rest of the chunk is buffered")
      (ok (equal "ello" (read-string body 4)))
      (ok (not (handler-case (listen body)
                 (would-block () :blocked)))
          "server holds back the next chunk: false, no read")
      (wire-send wire (format nil "5~Aworld~A0~A~A" crlf crlf crlf crlf))
      (ok (equal "world" (read-string body 5)))
      (ok (eql :eof (read-byte body nil :eof)))
      (ok (not (listen body)) "false at EOF")))
  #-windows
  (testing "chunked body without keep-alive"
    (let* ((crlf (format nil "~C~C" #\Return #\Newline))
           (wire (make-wire (format nil "2~Ahi~A" crlf crlf)))
           (body (dexador.backend.usocket::convert-body
                  wire nil nil nil t t nil nil
                  #'dexador.keep-alive-stream:keep-alive-stream-close-underlying-stream)))
      (ok (equal "hi" (read-string body 2)))
      (ok (not (handler-case (listen body)
                 (would-block () :blocked)))
          "false, no read")
      (wire-send wire (format nil "0~A~A" crlf crlf))
      (ok (eql :eof (read-byte body nil :eof)))
      (ok (wire-closed wire) "connection closed at EOF"))))

;;; Loopback servers on raw usocket sockets: no clack, so the wire is exact.

(defun crlf-text (&rest lines)
  (format nil "~{~A~C~C~}~C~C"
          (loop for l in lines collect l collect #\Return collect #\Newline)
          #\Return #\Newline))

(defun read-request-head (stream)
  "Octets up to CRLFCRLF as a string, or NIL at EOF."
  (let ((out (make-string-output-stream)) (tail '()))
    (loop for b = (read-byte stream nil nil)
          do (unless b (return-from read-request-head nil))
             (write-char (code-char b) out)
             (setf tail (last (append tail (list b)) 4))
             (when (equal tail '(13 10 13 10))
               (return (get-output-stream-string out))))))

(defun call-with-raw-server (respond fn)
  "Run a loopback server: each connection's requests (heads only) go to
   RESPOND, a function of (head connection-number) → a response string (or
   octet vector); :silent to say nothing for 3 s, or a number of seconds to
   say nothing for; :close to hang up; or a list of strings (octet vectors)
   to send and seconds to wait in between. FN gets the port and the request
   log (newest first, (connection-number . head) pairs) as a cons cell."
  (let* ((server (usocket:socket-listen "127.0.0.1" 0 :reuse-address t
                                                      :element-type '(unsigned-byte 8)))
         (port (usocket:get-local-port server))
         (log (list nil))
         (n 0)
         (acceptor
           (bt:make-thread
            (lambda ()
              (ignore-errors
                (loop (let ((client (usocket:socket-accept server))
                            (conn (incf n)))
                        (bt:make-thread
                         (lambda ()
                           (ignore-errors
                             (unwind-protect
                                  (let ((s (usocket:socket-stream client)))
                                    (flet ((send (text)
                                             (write-sequence (if (stringp text) (babel:string-to-octets text) text) s)
                                             (finish-output s)))
                                      (loop for head = (read-request-head s)
                                            while head
                                            do (push (cons conn head) (car log))
                                               (let ((answer (funcall respond head conn)))
                                                 (cond ((eq answer :silent) (sleep 3) (return))
                                                       ((eq answer :close) (return))
                                                       ((realp answer) (sleep answer) (return))
                                                       ((listp answer)
                                                        (dolist (part answer)
                                                          (cond ((realp part) (sleep part))
                                                                ((eq part :close) (return))
                                                                (t (send part))))
                                                        (when (member :close answer) (return)))
                                                       (t (send answer)))))))
                               (usocket:socket-close client))))))))))))
    (unwind-protect (funcall fn port log)
      (usocket:socket-close server)
      (ignore-errors (bt:destroy-thread acceptor)))))

(deftest proxy-connect-refused
  #+windows
  (skip "Windows: WinHTTP backend, no CONNECT handling here")
  #-windows
  (dolist (status '("502 Bad Gateway" "407 Proxy Authentication Required"))
    (testing (format nil "the proxy answers CONNECT with ~A" status)
      (call-with-raw-server
       (lambda (head conn)
         (declare (ignore head conn))
         (concatenate (quote string) (crlf-text (format nil "HTTP/1.1 ~A" status) "Content-Length: 4") "nope"))
       (lambda (port log)
         (let ((c (handler-case
                      (dex:get "https://origin.test/" :proxy (format nil "http://127.0.0.1:~D" port)
                                                       :use-connection-pool nil)
                    (error (e) e))))
           (ok (typep c 'dex:http-proxy-connect-failed) (format nil "~A: ~A" (type-of c) c))
           (ok (and (typep c 'dex:http-proxy-connect-failed)
                    (= (parse-integer status :junk-allowed t) (dex:response-status c))))
           (ok (search "CONNECT origin.test:443" (cdr (first (car log)))))))))))

(deftest read-timeout-not-resent-on-a-reused-connection
  #+windows
  (skip "Windows: WinHTTP backend")
  #-windows
  (testing "GET /, then GET /slow (:read-timeout 1, silent 3 s) on the pooled connection"
    (call-with-raw-server
     (lambda (head conn)
       (declare (ignore conn))
       (if (search "/slow" head)
           :silent
           (concatenate (quote string) (crlf-text "HTTP/1.1 200 OK" "Content-Length: 2") "ok")))
     (lambda (port log)
       (let ((dex:*connection-pool* (dex:make-connection-pool))
             (base (format nil "http://127.0.0.1:~D" port)))
         (ok (equal "ok" (dex:get (format nil "~A/" base) :read-timeout 1 :force-string t)))
         (let* ((start (get-internal-real-time))
                (c (handler-case (dex:get (format nil "~A/slow" base) :read-timeout 1)
                     (error (e) e)))
                (secs (/ (- (get-internal-real-time) start) internal-time-units-per-second)))
           (ok (typep c 'error) (format nil "~A" (type-of c)))
           (ok (< secs 1.8) (format nil "after ~,1F s" secs))
           (ok (= 1 (length (remove-duplicates (mapcar (function car) (car log)))))
               "/slow went out on the pooled connection")
           (ok (= 1 (count-if (lambda (e) (search "/slow" (cdr e))) (car log)))
               (format nil "/slow seen ~D time(s)"
                       (count-if (lambda (e) (search "/slow" (cdr e))) (car log))))))))))

(deftest nil-content-type-sends-none
  (testing "a Content-Type header with a NIL value: the body goes out without one"
    (call-with-raw-server
     (lambda (head conn)
       (declare (ignore head conn))
       (concatenate 'string
                    (crlf-text "HTTP/1.1 200 OK" "Content-Length: 2" "Connection: close")
                    "ok"))
     (lambda (port log)
       (dex:post (format nil "http://127.0.0.1:~D/post" port)
                 :content (babel:string-to-octets "raw bytes")
                 :headers '(("content-type" . nil))
                 :use-connection-pool nil :keep-alive nil)
       (let ((head (cdr (first (car log)))))
         (ok (and head (not (search "content-type" head :test #'char-equal)))
             (format nil "request head: ~S" head))
         (ok (and head (search "Content-Length: 9" head :test #'char-equal))))))))

(deftest hang-up-before-the-response-is-end-of-file
  #+windows
  (skip "Windows: WinHTTP backend")
  #-windows
  (testing "the server reads the request and closes: END-OF-FILE"
    (call-with-raw-server
     (lambda (head conn)
       (declare (ignore head conn))
       :close)
     (lambda (port log)
       (declare (ignore log))
       (let ((c (handler-case (dex:get (format nil "http://127.0.0.1:~D/" port)
                                       :use-connection-pool nil :keep-alive nil)
                  (error (e) e))))
         (ok (typep c 'end-of-file) (format nil "~A: ~A" (type-of c) c)))))))

(defun timed-get (url &rest args)
  "DEX:GET URL with ARGS. → (values response-body-or-condition seconds)"
  (let* ((start (get-internal-real-time))
         (result (handler-case (apply #'dex:get url args)
                   (error (e) e))))
    (values result
            (/ (- (get-internal-real-time) start)
               (float internal-time-units-per-second)))))

(deftest read-timeout-on-a-silent-server
  (dolist (read-timeout '(1 1.5))
    (testing (format nil "no response for 4 s, :read-timeout ~A: an error after ~A s"
                     read-timeout read-timeout)
      (call-with-raw-server
       (lambda (head conn)
         (declare (ignore head conn))
         4)
       (lambda (port log)
         (declare (ignore log))
         (multiple-value-bind (result secs)
             (timed-get (format nil "http://127.0.0.1:~D/" port)
                        :connect-timeout 5 :read-timeout read-timeout
                        :use-connection-pool nil :keep-alive nil)
           (ok (typep result 'error) (format nil "got ~A after ~,2F s" (type-of result) secs))
           (ok (< (- read-timeout 0.2) secs (+ read-timeout 0.6))
               (format nil "after ~,2F s" secs))))))))

(deftest read-timeout-on-a-stalled-body
  (testing "the head and 3 of 10 body octets, then 4 s of silence, :read-timeout 1"
    (call-with-raw-server
     (lambda (head conn)
       (declare (ignore head conn))
       (list (concatenate 'string
                          (crlf-text "HTTP/1.1 200 OK" "Content-Length: 10" "Connection: close")
                          "abc")
             4))
     (lambda (port log)
       (declare (ignore log))
       (multiple-value-bind (result secs)
           (timed-get (format nil "http://127.0.0.1:~D/" port)
                      :connect-timeout 5 :read-timeout 1
                      :use-connection-pool nil :keep-alive nil)
         (ok (typep result 'error) (format nil "got ~A after ~,2F s" (type-of result) secs))
         (ok (< secs 1.8) (format nil "after ~,2F s" secs)))))))

(deftest read-timeout-is-per-read
  (testing "a body that arrives an octet each 0.6 s for 2.4 s, :read-timeout 1: all of it"
    (call-with-raw-server
     (lambda (head conn)
       (declare (ignore head conn))
       (list (crlf-text "HTTP/1.1 200 OK" "Content-Length: 5" "Connection: close")
             "a" 0.6 "b" 0.6 "c" 0.6 "d" 0.6 "e"))
     (lambda (port log)
       (declare (ignore log))
       (multiple-value-bind (result secs)
           (timed-get (format nil "http://127.0.0.1:~D/" port)
                      :connect-timeout 5 :read-timeout 1 :force-string t
                      :use-connection-pool nil :keep-alive nil)
         (ok (equal "abcde" result) (format nil "got ~A after ~,2F s" result secs)))))))

(defun short-body-result (response &rest args)
  "Ask a loopback server that answers RESPONSE and closes; read the whole
   body (a stream body too). → the body or the condition."
  (call-with-raw-server
   (lambda (head conn)
     (declare (ignore head conn))
     (list response :close))
   (lambda (port log)
     (declare (ignore log))
     (handler-case
         (let ((body (apply #'dex:get (format nil "http://127.0.0.1:~D/" port)
                            :force-binary t args)))
           (if (streamp body)
               (with-open-stream (s body)
                 (let ((buf (make-array 200 :element-type '(unsigned-byte 8))))
                   (subseq buf 0 (read-sequence buf s))))
               body))
       (error (e) e)))))

(deftest short-body-is-end-of-file
  #+windows
  (skip "Windows: WinHTTP backend")
  #-windows
  (let ((length-close (concatenate 'string
                                   (crlf-text "HTTP/1.1 200 OK" "Content-Length: 100" "Connection: close")
                                   "0123456789"))
        (length-keep-alive (concatenate 'string
                                        (crlf-text "HTTP/1.1 200 OK" "Content-Length: 100")
                                        "0123456789"))
        (chunked (format nil "~Aa~C~C0123456789~C~C64~C~C0123"
                         (crlf-text "HTTP/1.1 200 OK" "Transfer-Encoding: chunked")
                         #\Return #\Newline #\Return #\Newline #\Return #\Newline)))
    (loop for (name response want-stream keep-alive)
            in `(("Content-Length, close" ,length-close nil nil)
                 ("Content-Length, close, stream" ,length-close t nil)
                 ("Content-Length, keep-alive, stream" ,length-keep-alive t t)
                 ("chunked" ,chunked nil nil)
                 ("chunked, stream" ,chunked t nil))
          do (testing (format nil "~A: the server closes before the end of the body: END-OF-FILE" name)
               (let ((result (short-body-result response :want-stream want-stream
                                                         :keep-alive keep-alive
                                                         :use-connection-pool keep-alive)))
                 (ok (typep result 'end-of-file) (format nil "~A: ~A" (type-of result) result)))))))

(deftest whole-body-reads-in-full
  #+windows
  (skip "Windows: WinHTTP backend")
  #-windows
  (let ((length-close (concatenate 'string
                                   (crlf-text "HTTP/1.1 200 OK" "Content-Length: 10" "Connection: close")
                                   "0123456789"))
        (chunked (concatenate 'string
                              (crlf-text "HTTP/1.1 200 OK" "Transfer-Encoding: chunked")
                              (crlf-text "a" "0123456789" "0"))))
    (loop for (name response want-stream)
            in `(("Content-Length" ,length-close nil)
                 ("Content-Length, stream" ,length-close t)
                 ("chunked" ,chunked nil)
                 ("chunked, stream" ,chunked t))
          do (testing (format nil "~A: a body that arrives whole reads in full" name)
               (let ((result (short-body-result response :want-stream want-stream
                                                         :keep-alive nil :use-connection-pool nil)))
                 (ok (equalp (babel:string-to-octets "0123456789") result)
                     (format nil "~S" result)))))))

;;; Response size limits: *MAX-RESPONSE-HEADER-OCTETS*,
;;; *MAX-RESPONSE-BODY-OCTETS* → RESPONSE-TOO-LARGE. Small inputs only.

(defun gzip-bomb ()
  "gzip -9n of 256 KiB of zeros: 289 octets."
  (let ((prefix "1f8b0800000000000203edc13101000000c2a0f54fed6d07a0")
        (suffix "de0022ea0ee200000400"))
    (flet ((hex (s) (loop for i from 0 below (length s) by 2
                          collect (parse-integer s :start i :end (+ i 2) :radix 16))))
      (coerce (append (hex prefix) (make-list 254 :initial-element 0) (hex suffix))
              '(simple-array (unsigned-byte 8) (*))))))

(defun limit-result (response &key header body)
  "SHORT-BODY-RESULT for RESPONSE under the limits HEADER and BODY."
  (let ((dex:*max-response-header-octets* header)
        (dex:*max-response-body-octets* body))
    (short-body-result response :keep-alive nil :use-connection-pool nil)))

(defun too-large-p (result name limit)
  (and (typep result 'dex:response-too-large)
       (eq name (dex:response-too-large-limit-name result))
       (eql limit (dex:response-too-large-limit result))))

(deftest response-size-limits
  #+windows
  (skip "Windows: WinHTTP backend")
  #-windows
  (let ((ok-10 (concatenate 'string (crlf-text "HTTP/1.1 200 OK" "Content-Length: 10") "0123456789")))
    (testing "no limits: as before"
      (ok (equalp (babel:string-to-octets "0123456789") (limit-result ok-10))))
    (testing "a head over *max-response-header-octets*"
      (let ((long (concatenate 'string "HTTP/1.1 200 OK" (string #\Return) (string #\Newline)
                               "X-Long: " (make-string 20000 :initial-element #\x))))
        (ok (too-large-p (limit-result long :header 8192) :header 8192)))
      (ok (equalp (babel:string-to-octets "0123456789") (limit-result ok-10 :header 8192))
          "a head under it"))
    (testing "a declared Content-Length over *max-response-body-octets*: refused before allocating it"
      (let* ((before #+sbcl (sb-ext:get-bytes-consed) #-sbcl 0)
             (result (limit-result (crlf-text "HTTP/1.1 200 OK" "Content-Length: 50000000") :body 1000))
             (consed (- #+sbcl (sb-ext:get-bytes-consed) #-sbcl 0 before)))
        (ok (too-large-p result :body 1000) (format nil "~A" result))
        (ok (eql 50000000 (dex:response-too-large-size result)))
        (ok (< consed 20000000) (format nil "~:D octets consed" consed)))
      (ok (equalp (babel:string-to-octets "0123456789") (limit-result ok-10 :body 10))
          "exactly at the limit"))
    (testing "a chunked body over the limit, counted on the wire"
      (let ((chunk (format nil "3e8~C~C~A~C~C" #\Return #\Newline (make-string 1000 :initial-element #\a)
                           #\Return #\Newline)))
        (ok (too-large-p (limit-result (concatenate 'string
                                                    (crlf-text "HTTP/1.1 200 OK" "Transfer-Encoding: chunked")
                                                    chunk chunk chunk
                                                    (crlf-text "0"))
                                       :body 1000)
                         :body 1000))
        (ok (= 3000 (length (limit-result (concatenate 'string
                                                       (crlf-text "HTTP/1.1 200 OK" "Transfer-Encoding: chunked")
                                                       chunk chunk chunk
                                                       (crlf-text "0"))
                                          :body 3100)))
            "under it, read in pieces: the whole body")))
    (testing "a gzip body that inflates past the limit"
      (let ((response (concatenate '(vector (unsigned-byte 8))
                                   (babel:string-to-octets
                                    (crlf-text "HTTP/1.1 200 OK" "Content-Encoding: gzip" "Content-Length: 289"))
                                   (gzip-bomb))))
        (ok (too-large-p (limit-result response :body 1000) :body 1000))
        (ok (= 262144 (length (limit-result response :body 262144))) "exactly at the limit")
        (ok (= 262144 (length (limit-result response))) "no limit")))))

(deftest no-body-after-a-304-whatever-content-length-says
  #+windows
  (skip "Windows: WinHTTP backend")
  #-windows
  (testing "304 with Content-Length 100 and no body, then close: an empty body"
    (let ((response (crlf-text "HTTP/1.1 304 Not Modified" "Content-Length: 100" "Connection: close")))
      (ok (equalp #() (short-body-result response :keep-alive nil :use-connection-pool nil)))
      (ok (equalp #() (short-body-result response :want-stream t :keep-alive nil
                                                  :use-connection-pool nil))))))
