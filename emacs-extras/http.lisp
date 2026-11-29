;;;; HTTP and HTTPS for the editor's Web browser (eww.lisp).
;;;;
;;;;   (http-fetch "https://example.com/")          => an HTTP-REPLY
;;;;   (http-fetch url :method "POST" :body "q=lisp"
;;;;                   :content-type "application/x-www-form-urlencoded")
;;;;
;;;; One request, one connection: HTTP/1.1 with "Connection: close".  For
;;;; https the socket is handed, with the server's name, to MAKE-TLS-STREAM
;;;; (examples/tls.lisp).  Redirections are followed, cookies are kept for
;;;; as long as the editor runs and sent back where they belong, and a body
;;;; sent in chunks is put together.  The body is returned as bytes: what
;;;; they mean is the caller's business.
;;;;
;;;; There is one thread, and a server may never answer.  So nothing is read
;;;; until it has arrived: while it waits, the request looks at the keyboard
;;;; -- Esc gives up -- and a server that says nothing for *HTTP-PATIENCE*
;;;; seconds is given up on.  (Looking a name up, connecting, and the TLS
;;;; handshake are not like that: those wait as long as they wait.)
;;;;
;;;; Part of DOSLIB: Common Lisp on DOS.

(in-package #:doslib-emacs)

(defstruct http-reply url (status 0) (reason "") headers body tls)
(defvar *http-patience* 30 "Seconds to wait for a server that has gone quiet.")
(defvar *http-limit* (* 4 1024 1024) "The most bytes of one reply that are read.")
(defvar *http-user-agent* "Mozilla/5.0 (compatible; DOSLIB-eww/0.2; DOS; text mode)")
(defvar *http-insecure-hosts* '()
  "Hosts whose certificates are not checked: the ones the user said to go on with.")
(defvar *http-insecure-config* nil)
(defvar *http-last-host* nil "The host the last request was made to, or tried to be.")
(defvar *http-progress* nil
  "A function called with the number of bytes read so far, while a reply arrives.")

(defun http-header (reply name)
  "The value of the header NAME (in lower case) of REPLY, or NIL."
  (cdr (assoc name (http-reply-headers reply) :test #'string=)))

;;; ---- cookies
;;; (domain path name value secure host-only): kept until the editor exits.
(defvar *http-cookies* '())
(defun cookie-domain-match-p (host domain host-only)
  (or (string= host domain)
      (and (not host-only) (> (length host) (length domain))
           (string= host domain :start1 (- (length host) (length domain)))
           (char= (char host (- (length host) (length domain) 1)) #\.))))
(defun http-cookies-for (u)
  "The Cookie header for a request to the address U, or NIL."
  (let* ((host (uri-host u)) (path (if (string= (uri-path u) "") "/" (uri-path u)))
         (secure (equal (uri-scheme u) "https"))
         (mine (remove-if-not
                (lambda (cookie)
                  (destructuring-bind (domain cookie-path name value needs-secure host-only) cookie
                    (declare (ignore name value))
                    (and (cookie-domain-match-p host domain host-only)
                         (or secure (not needs-secure))
                         (eql (search cookie-path path) 0))))
                *http-cookies*)))
    (and mine (format nil "~{~A~^; ~}"
                      (mapcar (lambda (cookie) (format nil "~A=~A" (third cookie) (fourth cookie)))
                              (reverse mine))))))
(defun http-store-cookie (u text)
  "Keep (or, if it says it has expired, forget) the cookie of a Set-Cookie header."
  (let* ((parts (mapcar (lambda (part) (string-trim " " part))
                        (loop with start = 0
                              for semi = (position #\; text :start start)
                              collect (subseq text start semi)
                              while semi do (setf start (1+ semi)))))
         (pair (first parts)) (equals (position #\= pair)))
    (when (and equals (plusp equals))
      (let ((name (subseq pair 0 equals)) (value (subseq pair (1+ equals)))
            (domain (uri-host u)) (host-only t) (secure nil) (expired nil)
            (path (let* ((path (uri-path u)) (slash (position #\/ path :from-end t)))
                    (if (and slash (plusp slash)) (subseq path 0 slash) "/"))))
        (dolist (part (rest parts))
          (let* ((equals (position #\= part))
                 (key (string-downcase (subseq part 0 equals)))
                 (argument (if equals (subseq part (1+ equals)) "")))
            (cond ((string= key "domain")
                   (let ((wanted (string-downcase (string-left-trim "." argument))))
                     ;; (a site may set a cookie for itself and its parents, not for strangers)
                     (when (and (find #\. wanted) (cookie-domain-match-p (uri-host u) wanted nil))
                       (setf domain wanted host-only nil))))
                  ((string= key "path") (when (eql (search "/" argument) 0) (setf path argument)))
                  ((string= key "secure") (setf secure t))
                  ((string= key "max-age")
                   (let ((seconds (parse-integer argument :junk-allowed t)))
                     (when (and seconds (<= seconds 0)) (setf expired t))))
                  ((string= key "expires")
                   ;; "Thu, 01 Jan 1970 ...": a year long gone is how a cookie is taken back
                   (let* ((digits (position-if #'digit-char-p argument))
                          (year (loop for at = digits then (position-if #'digit-char-p argument
                                                                         :start (1+ end))
                                      for end = (and at (or (position-if-not #'digit-char-p argument
                                                                             :start at)
                                                            (length argument)))
                                      while at
                                      when (= (- end at) 4)
                                        return (parse-integer argument :start at :end end))))
                     (when (and year (< year 2020)) (setf expired t)))))))
        (setf *http-cookies*
              (remove-if (lambda (cookie)
                           (and (string= (first cookie) domain) (string= (second cookie) path)
                                (string= (third cookie) name)))
                         *http-cookies*))
        (unless expired
          (push (list domain path name value secure host-only) *http-cookies*))))))

;;; ---- one request
(defun http-address (host)
  (if (every (lambda (c) (or (digit-char-p c) (char= c #\.))) host)
      (doslib-sockets:make-inet-address host)
      (doslib-sockets:host-ent-address (doslib-sockets:get-host-by-name host))))
(defun http-tls-stream (socket host)
  (if (member host *http-insecure-hosts* :test #'string=)
      (doslib-sockets:make-tls-stream
       socket :hostname host
              :config (or *http-insecure-config*
                          (setf *http-insecure-config* (doslib-sockets:make-tls-config :verify nil))))
      (doslib-sockets:make-tls-stream socket :hostname host)))

;;; What has arrived so far: the bytes, how many, and what the head -- once
;;; it is all there -- says about how the body will end.
(defstruct (incoming (:conc-name in-))
  (bytes (make-array 16384 :element-type '(unsigned-byte 8))) (fill 0)
  body                                  ; where the body starts, once the head has all arrived
  length chunked                        ; from the head: Content-Length, or that the body is in chunks
  (chunk 0)                             ; chunked: where the next chunk's size line starts
  bodiless done)
(defun in-append (in buffer count)
  (let ((need (+ (in-fill in) count)))
    (when (> need (length (in-bytes in)))
      (let ((bigger (make-array (max need (* 2 (length (in-bytes in)))) :element-type '(unsigned-byte 8))))
        (replace bigger (in-bytes in) :end2 (in-fill in))
        (setf (in-bytes in) bigger)))
    (replace (in-bytes in) buffer :start1 (in-fill in) :end2 count)
    (setf (in-fill in) need)))
(defun bytes-string (bytes start end)
  (let ((string (make-string (- end start))))
    (loop for i from start below end for k from 0 do (setf (char string k) (code-char (aref bytes i))))
    string))
(defun find-line-end (bytes start end)
  "Where the next line feed is between START and END, or NIL."
  (position 10 bytes :start start :end end))
(defun parse-head (text)
  "The head of a reply as its status, its reason, and its headers: an alist
of lower-case names and values, in the order they came."
  (let* ((lines (mapcar (lambda (line) (string-right-trim '(#\Return) line)) (split-lines text)))
         (status (or (first lines) ""))
         (space (position #\Space status)))
    (values (or (and space (parse-integer status :start (1+ space) :junk-allowed t)) 0)
            (let ((after (and space (position #\Space status :start (1+ space)))))
              (if after (subseq status (1+ after)) ""))
            (loop for line in (rest lines)
                  for colon = (position #\: line)
                  when (and colon (plusp colon))
                    collect (cons (string-downcase (subseq line 0 colon))
                                  (string-trim " " (subseq line (1+ colon))))))))
(defun in-look (in)
  "See how far the reply has got: sets DONE when all of it has arrived."
  (let ((bytes (in-bytes in)) (fill (in-fill in)))
    (unless (in-body in)
      ;; the head ends at an empty line
      (let ((at (loop for from = 0 then (1+ end)
                      for end = (find-line-end bytes from fill)
                      while end
                      when (or (and (< (1+ end) fill) (= (aref bytes (1+ end)) 10))
                               (and (< (+ end 2) fill) (= (aref bytes (1+ end)) 13)
                                    (= (aref bytes (+ end 2)) 10)))
                        return (if (= (aref bytes (1+ end)) 10) (+ end 2) (+ end 3)))))
        (when at
          (multiple-value-bind (status reason headers) (parse-head (bytes-string bytes 0 at))
            (declare (ignore reason))
            (cond ((<= 100 status 199)  ; "100 Continue": not the reply; the reply follows
                   (replace bytes (subseq bytes at fill))
                   (setf (in-fill in) (- fill at))
                   (return-from in-look (in-look in)))
                  (t (setf (in-body in) at (in-chunk in) at
                           (in-bodiless in) (member status '(204 304))
                           (in-length in) (let ((length (cdr (assoc "content-length" headers
                                                                    :test #'string=))))
                                            (and length (parse-integer length :junk-allowed t)))
                           (in-chunked in) (let ((coding (cdr (assoc "transfer-encoding" headers
                                                                     :test #'string=))))
                                             (and coding (search "chunked" coding :test #'char-equal)
                                                  t)))))))))
    (when (in-body in)
      (cond ((in-bodiless in) (setf (in-done in) t))
            ((in-chunked in)
             ;; step over the chunks that are complete; the one of size 0 is the last
             (loop
               (let ((end (find-line-end bytes (in-chunk in) fill)))
                 (unless end (return))
                 (let ((size (parse-integer (bytes-string bytes (in-chunk in) end) :radix 16
                                                                                 :junk-allowed t)))
                   (cond ((or (null size) (zerop size)) (setf (in-done in) t) (return))
                         ((> (+ end 1 size) fill) (return))
                         (t (let ((next (+ end 1 size)))        ; then the CR LF that ends the chunk
                              (cond ((>= next fill) (return))
                                    ((= (aref bytes next) 10) (setf (in-chunk in) (1+ next)))
                                    ((< (1+ next) fill) (setf (in-chunk in) (+ next 2)))
                                    (t (return))))))))))
            ((in-length in)
             (when (>= (- fill (in-body in)) (in-length in)) (setf (in-done in) t)))))
    (in-done in)))
(defun in-body-bytes (in)
  "The body of the reply that has arrived, out of its chunks if it came in them."
  (let* ((bytes (in-bytes in)) (fill (in-fill in)) (start (or (in-body in) fill)))
    (cond ((in-chunked in)
           (let ((body (make-array (max 0 (- fill start)) :element-type '(unsigned-byte 8))) (count 0)
                 (at start))
             (loop
               (let ((end (find-line-end bytes at fill)))
                 (unless end (return))
                 (let ((size (parse-integer (bytes-string bytes at end) :radix 16 :junk-allowed t)))
                   (when (or (null size) (zerop size)) (return))
                   (let ((take (min size (- fill (1+ end)))))       ; (the last may be cut short)
                     (replace body bytes :start1 count :start2 (1+ end) :end2 (+ end 1 take))
                     (incf count take)
                     (setf at (+ end 1 size))
                     (when (>= at fill) (return))
                     (setf at (if (= (aref bytes at) 10) (1+ at) (+ at 2)))))))
             (subseq body 0 count)))
          (t (subseq bytes start (if (in-length in) (min fill (+ start (in-length in))) fill))))))

(defun http-receive (socket stream)
  "Read a whole reply from SOCKET (or, for https, from the TLS stream STREAM)."
  (let ((in (make-incoming)) (buffer (make-array 4096 :element-type '(unsigned-byte 8)))
        (quiet-since (get-internal-real-time)))
    (loop
      (cond ((if stream
                 (doslib-sockets:tls-stream-ready-p stream 250)
                 (doslib-sockets:socket-ready-p socket 250))
             (let ((count (if stream
                              (doslib-sockets:tls-stream-receive stream buffer)
                              (or (nth-value 1 (doslib-sockets:socket-receive socket buffer nil)) 0))))
               (when (<= count 0) (return))
               (in-append in buffer count)
               (when *http-progress* (funcall *http-progress* (in-fill in)))
               (when (or (in-look in) (> (in-fill in) *http-limit*)) (return))
               (setf quiet-since (get-internal-real-time))))
            ((and (key-pressed-p) (eql (get-key) (code-char 27)))
             (error "Stopped: you pressed Esc."))
            ((> (- (get-internal-real-time) quiet-since)
                (* *http-patience* internal-time-units-per-second))
             (error "The server has said nothing for ~D seconds." *http-patience*))))
    in))

(defun http-request (u method body content-type)
  "Send one request to the address U and return the reply."
  (let* ((scheme (uri-scheme u)) (host (uri-host u)) (port (uri-port-number u))
         (tls (equal scheme "https")) (stream nil) (info nil)
         (socket nil))
    (unless (member scheme '("http" "https") :test #'equal)
      (error "I don't know how to fetch ~A addresses." (or scheme "such")))
    (when (string= host "") (error "There is no host in the address ~A" (uri-string u)))
    (setf *http-last-host* host)
    (when (and tls (not (doslib-sockets:tls-available-p)))
      (error "There is no TLS in this Lisp, so an https address cannot be fetched."))
    (setf socket (make-instance 'doslib-sockets:inet-socket :type :stream :protocol :tcp))
    (unwind-protect
         (progn
           (doslib-sockets:socket-connect socket (http-address host) port)
           (when tls
             (setf stream (http-tls-stream socket host)
                   info (append (doslib-sockets:tls-stream-info stream)
                                (list :checked (not (member host *http-insecure-hosts*
                                                            :test #'string=))))))
           (let ((out (or stream
                          (doslib-sockets:socket-make-stream socket :output t :external-format :latin-1
                                                                    :buffering :full)))
                 (cookies (http-cookies-for u))
                 (end (coerce '(#\Return #\Newline) 'string)))
             (format out "~A ~A~@[?~A~] HTTP/1.1~A" method
                     (if (string= (uri-path u) "") "/" (uri-path u)) (uri-query u) end)
             (format out "Host: ~A~:[:~D~;~*~]~A" host (= port (uri-default-port scheme)) port end)
             (format out "User-Agent: ~A~A" *http-user-agent* end)
             (format out "Accept: text/html,application/xhtml+xml,text/plain;q=0.9,*/*;q=0.5~A" end)
             (format out "Accept-Language: en~A" end)
             (format out "Accept-Encoding: identity~A" end)
             (format out "Connection: close~A" end)
             (when cookies (format out "Cookie: ~A~A" cookies end))
             (when body
               (format out "Content-Type: ~A~A" (or content-type "application/x-www-form-urlencoded") end)
               (format out "Content-Length: ~D~A" (length body) end))
             (write-string end out)
             (when body (write-string body out))
             (finish-output out))
           (let ((in (http-receive socket stream)))
             (unless (in-body in)
               (error (if (zerop (in-fill in))
                          "~A sent nothing back."
                          "~A did not answer as a Web server does.")
                      host))
             (multiple-value-bind (status reason headers)
                 (parse-head (bytes-string (in-bytes in) 0 (in-body in)))
               (make-http-reply :status status :reason reason :headers headers :tls info
                                :body (in-body-bytes in)))))
      (if stream
          (ignore-errors (close stream))
          (ignore-errors (doslib-sockets:socket-close socket))))))

(defun http-fetch (url &key (method "GET") body content-type)
  "Fetch the address URL, following redirections: an HTTP-REPLY, whose URL
is the address the reply at last came from."
  (let ((redirections 0))
    (loop
      (let* ((u (uri-parse url))
             (reply (http-request u method body content-type))
             (status (http-reply-status reply))
             (location (http-header reply "location")))
        (loop for (name . value) in (http-reply-headers reply)
              when (string= name "set-cookie") do (http-store-cookie u value))
        (cond ((and (member status '(301 302 303 307 308)) location)
               (when (> (incf redirections) 10) (error "~A sends us round in circles." (uri-host u)))
               (let ((next (uri-parse (uri-join url (clean-link location)))))
                 ;; (the place in the page that was asked for is still wanted)
                 (unless (uri-fragment next) (setf (uri-fragment next) (uri-fragment u)))
                 (setf url (uri-string next)))
               (unless (member status '(307 308)) (setf method "GET" body nil content-type nil)))
              (t (setf (http-reply-url reply) url)
                 (return reply)))))))
