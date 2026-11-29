;;;; A Web browser in the editor, after the eww of GNU Emacs.
;;;;
;;;;   M-x eww            asks for an address or for words to search for, and
;;;;                      shows the page in the buffer *eww*
;;;;   M-x eww-open-file  shows an HTML file that is on the disk
;;;;
;;;; https:// and http:// pages, Gopher, and files.  A page is laid out as
;;;; text: headings, paragraphs, lists, preformatted text, tables with
;;;; their columns side by side, and forms that can be filled in and sent.
;;;; Links are in a brighter colour; pictures are their descriptions.  In
;;;; the buffer:
;;;;
;;;;   TAB, S-TAB   to the next link or field, to the one before
;;;;   RET          follow the link at point; in a form: type into the field,
;;;;                tick the box, choose from the list, press the button
;;;;   M-RET        follow the link in a new browser buffer
;;;;   l, r         back to the page before; forward again
;;;;   g            fetch this page again        G    go to another address
;;;;   H            the pages this buffer has shown
;;;;   b, B         bookmark this page; list the bookmarks (C-k there removes one)
;;;;   d            save what the link at point leads to in a file
;;;;   w            copy the address of the link at point, or of the page
;;;;   v            the page's source            R    only the part worth reading
;;;;   E            say what character encoding the page is in
;;;;   n, p, u, t   the next, previous, upper and top page, if the page names them
;;;;   s, S         another browser buffer       C    the cookies there are
;;;;   =            about this page: its address, its size, its certificate
;;;;   M-c          colours on and off
;;;;   SPC, DEL     a screenful on, and back     q    put the buffer away
;;;;
;;;; and everything else is the editor's: move about, search with C-s, copy
;;;; text out with M-w.  The first two lines of the buffer are the page's
;;;; title and its address.
;;;;
;;;; Words typed where an address is asked for are searched for (see
;;;; *EWW-SEARCH-PREFIX*).  Cookies are kept until the editor exits.
;;;; Bookmarks are kept in the file EWWMARKS.LSP in the current directory.
;;;; A server whose certificate cannot be verified is not talked to unless
;;;; you say so, and then the echo area and = say that it was not checked.
;;;;
;;;; What it is not: there is no JavaScript and no style sheets, so a page
;;;; that is built by its scripts shows little; pictures are not shown; text
;;;; is in the PC's 256 characters, so writing that is not in Latin letters
;;;; or Greek comes out as question marks.  While a page is being fetched
;;;; the editor waits: Esc gives up.
;;;;
;;;; The pieces: html.lisp reads HTML, layout.lisp lays it out, http.lisp
;;;; fetches; Gopher is fetched by the "browse" example.
;;;;
;;;; Part of DOSLIB: Common Lisp on DOS.

(in-package #:doslib-emacs)

(defvar *eww-search-prefix* "https://lite.duckduckgo.com/lite/?q="
  "What words typed instead of an address are added to, to search for them.")
(defvar *eww-bookmarks-file* "ewwmarks.lsp")
(defvar *eww-history-limit* 12 "How many pages back a browser buffer remembers.")

;;; A page that has been fetched.  KIND is :HTML, :TEXT or :BINARY (which is
;;; not shown but saved).  DOM is its tree (html.lisp); INPUTS holds what has
;;; been typed into its forms and FORMS says which form each field is in.
(defstruct web-page
  url title (kind :html) bytes (content-type "") (charset :utf-8) (status 200) (reason "") tls
  dom base readable
  (inputs (make-hash-table :test 'eq)) (forms (make-hash-table :test 'eq)))
;;; What a browser buffer is showing.  BACK and FORWARD are lists of (page
;;; line col).  For drawing: ATTRS is the colours of each line of the buffer,
;;; MARKS the links and fields on each line as (start end thing), REGIONS
;;; all of those in order as (line start end thing); ANCHORS is an alist of
;;; the names in the page and the lines they are at.
(defstruct web-view page back forward attrs marks regions anchors)
(defvar *web-views* (make-hash-table :test 'eq) "Browser buffer -> its WEB-VIEW.")
(defun web-view (&optional (b *buf*))
  (or (gethash b *web-views*) (editor-error "~A is not a browser buffer" (buf-name b))))
(defun web-page (&optional (b *buf*)) (web-view-page (web-view b)))

;;; ---- what a page is
(defun charset-named (name)
  (let ((name (string-downcase (string-trim "\"' " (or name "")))))
    (cond ((member name '("iso-8859-1" "latin1" "latin-1" "windows-1252" "cp1252" "us-ascii" "ascii"
                          "iso-8859-15")
                   :test #'string=)
           :latin-1)
          ((member name '("ibm437" "cp437" "437") :test #'string=) :cp437)
          ((string= name "") nil)
          (t :utf-8))))
(defun charset-in (text)
  "The encoding that TEXT names after charset=, or NIL."
  (let ((at (search "charset=" text :test #'char-equal)))
    (and at (let* ((start (+ at 8))
                   (start (if (and (< start (length text)) (find (char text start) "\"'")) (1+ start) start))
                   (end (or (position-if (lambda (c) (find c "\"'; />")) text :start start) (length text))))
              (charset-named (subseq text start end))))))
(defun content-kind (type bytes)
  "What to do with a reply of the content type TYPE: :HTML, :TEXT or :BINARY."
  (let ((start (string-downcase (bytes-string bytes 0 (min 1024 (length bytes))))))
    (cond ((or (string= type "text/html") (string= type "application/xhtml+xml")) :html)
          ((or (search "<html" start) (search "<!doctype html" start)) :html)
          ((or (eql (search "text/" type) 0)
               (member type '("application/json" "application/xml" "application/javascript"
                              "application/x-javascript" "application/x-sh")
                       :test #'string=)
               (let ((plus (position #\+ type)))
                 (and plus (member (subseq type plus) '("+xml" "+json") :test #'string=))))
           :text)
          ((string/= type "") :binary)
          ((find 0 bytes :end (min 512 (length bytes))) :binary)
          (t :text))))
(defun eww-index-forms (page)
  "Note which <form> each field of PAGE is in."
  (let ((forms (web-page-forms page)))
    (clrhash forms)
    (labels ((walk (node form)
               (when (consp node)
                 (let ((form (if (eq (first node) :form) node form)))
                   (when (and form (member (first node) '(:input :button :select :textarea)))
                     (setf (gethash node forms) form))
                   (dolist (child (cddr node)) (walk child form))))))
      (walk (web-page-dom page) nil))))
(defun eww-set-dom (page dom)
  (setf (web-page-dom page) dom)
  (let ((title (html-find dom :title)) (base (html-find dom :base)))
    (when title (setf (web-page-title page) (html-text title)))
    (when (and base (plusp (length (html-attr base "href"))))
      (setf (web-page-base page) (uri-join (web-page-url page) (clean-link (html-attr base "href"))))))
  (eww-index-forms page)
  page)
(defun eww-parse (page)
  "Make the tree of PAGE from its bytes, unless it has one."
  (unless (web-page-dom page)
    (let ((text (decode-text (web-page-bytes page) (web-page-charset page))))
      (eww-set-dom page (if (eq (web-page-kind page) :html)
                            (html-parse text)
                            (list :document nil (list :pre nil text))))))
  page)
(defun eww-html-page (url html)
  "A page of the browser's own making."
  (eww-set-dom (make-web-page :url url) (html-parse html)))

;;; ---- fetching
(defun eww-shown-url (url) (substitute #\Space #\Tab url))
(defun eww-http-page (url method body content-type)
  (let* ((shown (let ((text (eww-shown-url url))) (subseq text 0 (min 44 (length text)))))
         (*http-progress* (lambda (count)
                            (draw-echo (format nil "Fetching ~A ... ~DK  (Esc gives up)" shown
                                               (ceiling count 1024)))))
         (reply (loop
                  (handler-case (return (http-fetch url :method method :body body
                                                        :content-type content-type))
                    (doslib-sockets:tls-error (e)
                      ;; a certificate that cannot be verified: it is for the user to say
                      (let ((text (one-line (princ-to-string e))))
                        (unless (and (search "certificate" text) *http-last-host*
                                     (not (member *http-last-host* *http-insecure-hosts* :test #'string=))
                                     (ask-y-or-n (format nil "~A: ~A  Go on without checking?"
                                                         *http-last-host* text)))
                          (error e))
                        (push *http-last-host* *http-insecure-hosts*)
                        (draw-echo (format nil "Fetching ~A ..." shown)))))))
         (header (or (http-header reply "content-type") ""))
         (type (string-downcase (string-trim " " (subseq header 0 (position #\; header)))))
         (bytes (http-reply-body reply))
         (kind (content-kind type bytes)))
    (make-web-page :url (http-reply-url reply) :bytes bytes :kind kind :content-type type
                   :status (http-reply-status reply) :reason (http-reply-reason reply)
                   :tls (http-reply-tls reply)
                   :charset (or (charset-in header)
                                (and (eq kind :html)
                                     (charset-in (bytes-string bytes 0 (min 2048 (length bytes)))))
                                :utf-8))))
(defun read-file-bytes (name)
  (with-open-file (in name :element-type '(unsigned-byte 8))
    (let ((bytes (make-array (file-length in) :element-type '(unsigned-byte 8))))
      (read-sequence bytes in)
      bytes)))
(defun eww-file-page (url)
  (let* ((path (uri-path (uri-parse url)))
         (name (url-decode (if (and (> (length path) 2) (char= (char path 0) #\/) (char= (char path 2) #\:))
                               (subseq path 1)
                               path))))
    (unless (probe-file name) (editor-error "There is no file ~A" name))
    (let ((bytes (read-file-bytes name)))
      (make-web-page :url url :bytes bytes
                     :kind (if (member (pathname-type name) '("htm" "html") :test #'equalp)
                               :html
                               (content-kind "" bytes))
                     :charset (or (charset-in (bytes-string bytes 0 (min 2048 (length bytes)))) :utf-8)))))
(defun eww-gopher-page (url)
  "A Gopher menu or text file as a page: a menu is a line for each item."
  (let* ((u (uri-parse url)) (path (uri-path u))
         (type (if (> (length path) 1) (char path 1) #\1))
         (selector (if (> (length path) 2) (subseq path 2) ""))
         (text (progn
                 (draw-echo (format nil "Fetching ~A ...  (Esc gives up)" (eww-shown-url url)))
                 (doslib-examples.browse::fetch (uri-host u) (uri-port-number u)
                                                (format nil "~A~C~C" selector #\Return #\Newline))))
         (text (decode-text (map '(vector (unsigned-byte 8)) (lambda (c) (logand 255 (char-code c))) text)
                            :utf-8))
         (lines (mapcar (lambda (line) (string-right-trim '(#\Return) line)) (split-lines text)))
         (lines (subseq lines 0 (position "." lines :test #'string= :from-end t)))
         (page (make-web-page :url url :title (format nil "Gopher: ~A" (uri-host u)))))
    (eww-set-dom
     page
     (list :document nil
           (cons :pre
                 (cons nil
                       (if (not (find type "17"))
                           (list (format nil "~{~A~%~}" lines))
                           (loop for line in lines
                                 unless (string= line "")
                                   append
                                   (destructuring-bind (label &optional (selector "") (host "") (port "70")
                                                        &rest more)
                                       (doslib-examples.browse::split-tabs (subseq line 1))
                                     (declare (ignore more))
                                     (let ((kind (char line 0)))
                                       (cond ((char= kind #\i) (list (format nil "  ~A~%" label)))
                                             ((find kind "01h7")
                                              (list (list :a
                                                          (list (cons "href"
                                                                      (if (and (char= kind #\h)
                                                                               (> (length selector) 4)
                                                                               (string-equal "URL:" selector
                                                                                             :end2 4))
                                                                          (subseq selector 4)
                                                                          (format nil "gopher://~A~:[:~A~;~*~]/~C~A"
                                                                                  host (string= port "70")
                                                                                  port kind selector))))
                                                          (format nil "~A~A" label
                                                                  (case kind (#\1 "/") (#\7 " (search)")
                                                                    (t ""))))
                                                    (string #\Newline)))
                                             (t (list (format nil "  ~A~:[  (type ~C: not shown)~;~*~]~%"
                                                              label (char= kind #\3) kind))))))))))))))

(defun eww-read-bookmarks ()
  "The bookmarks: a list of (address title)."
  (and (probe-file *eww-bookmarks-file*)
       (ignore-errors
        (with-open-file (in *eww-bookmarks-file* :external-format :latin-1)
          (let ((*read-eval* nil)) (read in nil nil))))))
(defun eww-write-bookmarks (bookmarks)
  (with-open-file (out *eww-bookmarks-file* :direction :output :if-exists :supersede
                                            :external-format :latin-1)
    (with-standard-io-syntax (prin1 bookmarks out))
    (terpri out)))
(defun eww-about-page (url)
  "One of the browser's own pages: about:bookmarks, about:history, about:cookies."
  (let ((what (uri-path (uri-parse url))))
    (flet ((links (heading entries nothing)
             (eww-html-page url (format nil "<title>~A</title><h1>~A</h1>~:[<p>~A</p>~;~:*<ol>~{~A~}</ol>~*~]"
                                        heading heading
                                        (mapcar (lambda (entry)
                                                  (format nil "<li><a href=\"~A\">~A</a><br>~A~@[ ~A~]</li>"
                                                          (html-escape (first entry))
                                                          (html-escape (or (second entry) (first entry)))
                                                          (html-escape (first entry)) (third entry)))
                                                entries)
                                        nothing))))
      (cond ((string= what "bookmarks")
             (links "Bookmarks" (eww-read-bookmarks)
                    "There are none.  b, on a page, bookmarks it."))
            ((string= what "history")
             (let ((view (gethash *buf* *web-views*)))
               (flet ((entry (page &optional note)
                        (list (web-page-url page) (web-page-title page) note)))
                 (links "The pages of this buffer"
                        (and view
                             (remove-if (lambda (entry) (eql (search "about:" (first entry)) 0))
                                        (append (mapcar (lambda (e) (entry (first e)))
                                                        (reverse (web-view-back view)))
                                                (list (entry (web-view-page view) "<b>(this page)</b>"))
                                                (mapcar (lambda (e) (entry (first e)))
                                                        (web-view-forward view)))))
                        "There are none yet."))))
            ((string= what "cookies")
             (eww-html-page url (format nil "<title>Cookies</title><h1>Cookies</h1>~:[<p>There are none.</p>~;~:*<table><tr><th>Site<th>Path<th>Name<th>Value</tr>~{~A~}</table><p>M-x eww-clear-cookies forgets them all.</p>~]"
                                        (mapcar (lambda (cookie)
                                                  (format nil "<tr><td>~A<td>~A<td>~A<td>~A</tr>"
                                                          (html-escape (first cookie))
                                                          (html-escape (second cookie))
                                                          (html-escape (third cookie))
                                                          (html-escape
                                                           (let ((value (fourth cookie)))
                                                             (if (> (length value) 30)
                                                                 (concatenate 'string (subseq value 0 27) "...")
                                                                 value)))))
                                                (reverse *http-cookies*)))))
            ((string= what "blank") (eww-html-page url "<title>Nothing</title>"))
            (t (editor-error "There is no page ~A" url))))))
(defun eww-fetch (url &key (method "GET") body content-type)
  "The page at URL, fetched."
  (let ((scheme (uri-scheme (uri-parse url))))
    (cond ((equal scheme "about") (eww-about-page url))
          ((equal scheme "file") (eww-file-page url))
          ((equal scheme "gopher") (eww-gopher-page url))
          ((member scheme '("http" "https") :test #'equal)
           (draw-echo (format nil "Contacting ~A ..." (uri-host (uri-parse url))))
           (eww-http-page url method body content-type))
          (t (editor-error "I don't know how to fetch ~A addresses" (or scheme "such"))))))

;;; ---- the page as the text of a buffer
(defun eww-readable-nodes (dom)
  "The part of a page that is its text, without what surrounds it: a list of nodes."
  (let ((article (or (html-find dom :article) (html-find dom :main))))
    (if article
        (list article)
        ;; else whatever holds the most words in paragraphs of its own
        (let ((best nil) (most 200))
          (labels ((walk (node)
                     (when (and (consp node) (not (html-hidden-p node)))
                       (let ((words (loop for child in (cddr node)
                                          when (and (consp child) (eq (first child) :p))
                                            sum (length (html-text child)))))
                         (when (> words most) (setf best node most words)))
                       (mapc #'walk (cddr node)))))
            (walk dom))
          (if best (list best) (cddr dom))))))
(defun eww-render (b &key (line 0) (col 0) keep)
  "Lay the page B is showing out as its text, and put point at LINE, COL.
With KEEP, the windows showing it stay where they are."
  (let* ((view (web-view b)) (page (web-view-page view)) (lines (buf-lines b))
         (width (max 20 (1- *columns*)))
         (rlines (let ((*web-base* (or (web-page-base page) (web-page-url page)))
                       (*web-values* (web-page-inputs page))
                       (*web-forms* (web-page-forms page)))
                   (render-nodes (if (web-page-readable page)
                                     (eww-readable-nodes (web-page-dom page))
                                     (cddr (web-page-dom page)))
                                 width)))
         (count (+ 3 (max 1 (length rlines))))
         (attrs (make-array count :initial-element nil))
         (marks (make-array count :initial-element nil))
         (regions '()) (anchors '()))
    (setf (fill-pointer lines) 0)
    (vector-push-extend (let ((title (or (web-page-title page) "")))
                          (if (string= title "") "(no title)" title))
                        lines)
    (vector-push-extend (format nil "~A~:[  [~D ~A]~;~2*~]~:[~;  (readable)~]"
                                (eww-shown-url (web-page-url page))
                                (<= 200 (web-page-status page) 299)
                                (web-page-status page) (web-page-reason page)
                                (web-page-readable page))
                        lines)
    (vector-push-extend "" lines)
    (when (zerop (length rlines)) (vector-push-extend "(There is nothing on this page to show.)" lines))
    (loop for rline across rlines
          for i from 3
          do (vector-push-extend (rline-text rline) lines)
             (setf (aref attrs i) (rline-attrs rline))
             (dolist (name (rline-anchors rline)) (push (cons name i) anchors))
             (let ((ids (rline-ids rline)))
               (when ids
                 (let ((start 0) (n (length ids)))
                   (loop while (< start n)
                         do (let ((thing (aref ids start)))
                              (if (null thing)
                                  (incf start)
                                  (let ((end (or (position thing ids :start start :test-not #'eq) n)))
                                    (push (list i start end thing) regions)
                                    (setf start end)))))))))
    (setf regions (nreverse regions))
    (dolist (region regions) (push (rest region) (aref marks (first region))))
    (setf (web-view-attrs view) attrs (web-view-marks view) marks
          (web-view-regions view) (coerce regions 'vector) (web-view-anchors view) anchors
          (buf-undo b) nil (buf-redo b) nil (buf-modified b) nil
          (buf-mark b) nil (buf-mark-active b) nil
          (buf-line b) (max 0 (min line (1- (length lines))))
          (buf-col b) (max 0 (min col (length (aref lines (buf-line b))))))
    (dolist (w *windows*)
      (when (eq (win-buf w) b)
        (setf (win-point w) nil)
        (unless keep (setf (win-top w) 0 (win-hscroll w) 0))))))
(defun eww-line-attributes (b i text)
  "Colour line I of B as it is drawn: the page's colours, and the link or
field that point is on in white on blue."
  (let ((view (gethash b *web-views*)) (n (length text)))
    (when (and view (web-view-attrs view) (< i (length (web-view-attrs view))))
      (cond ((= i 0) (fill *attrs* 15 :end n))
            ((= i 1) (fill *attrs* 3 :end n))
            (t (let ((attrs (aref (web-view-attrs view) i)))
                 (when attrs
                   (if *web-colours*
                       (replace *attrs* attrs :end1 n)
                       ;; in one colour, the boxes and buttons of a form are still boxes
                       (loop for k below (min n (length attrs))
                             when (> (aref attrs k) 15) do (setf (aref *attrs* k) (aref attrs k))))))))
      (dolist (mark (aref (web-view-marks view) i))
        (destructuring-bind (start end thing) mark
          (let ((end (min end n)))
            (cond ((and (= i (buf-line b)) (<= start (buf-col b)) (< (buf-col b) end))
                   (fill *attrs* #x1F :start start :end end))
                  ((and (not *web-colours*) (link-p thing))
                   (fill *attrs* 15 :start start :end end)))))))))
(defun eww-kill (b) (remhash b *web-views*))
(defun eww-rerender-all ()
  "Lay every page out again: the screen has changed size."
  (maphash (lambda (b view)
             (declare (ignore view))
             (when (member b *buffers*)
               (ignore-errors (eww-render b :line (buf-line b) :col (buf-col b)))))
           *web-views*))
(pushnew 'eww-rerender-all *screen-size-hooks*)

;;; ---- showing a page
(defun eww-buffer-p (b) (and (eq (buf-mode b) 'eww-mode) (gethash b *web-views*) t))
(defun eww-goto-anchor (name)
  (let* ((view (web-view))
         (place (or (assoc name (web-view-anchors view) :test #'string=)
                    (assoc (url-decode name) (web-view-anchors view) :test #'string=))))
    (cond (place (goto (cdr place) 0)
                 (setf (win-top *window*) (max 0 (- (cdr place) 1)))
                 t)
          (t nil))))
(defun eww-page-message (page)
  (let ((view (web-view)) (tls (web-page-tls page)))
    (message "~D line~:P, ~D link~:P~@[  ~A~]~:[~;  -- its certificate was NOT checked~]"
             (- (nlines) 3)
             (count-if #'link-p (web-view-regions view) :key #'fourth)
             (and tls (getf tls :protocol))
             (and tls (not (getf tls :checked))))))
(defun eww-show-page (page &key new-buffer)
  "Show PAGE: in this buffer if it is a browser's, else in *eww*."
  (eww-parse page)
  (unless (or new-buffer (eww-buffer-p *buf*))
    (let ((old (find-if #'eww-buffer-p *buffers*)))
      (when old (select-buffer old))))
  (cond ((and (eww-buffer-p *buf*) (not new-buffer))
         (let ((view (web-view)))
           (push (list (web-view-page view) (point-line) (point-col)) (web-view-back view))
           (when (> (length (web-view-back view)) *eww-history-limit*)
             (setf (web-view-back view) (subseq (web-view-back view) 0 *eww-history-limit*)))
           (setf (web-view-forward view) nil (web-view-page view) page)))
        (t (let ((b (make-buf (loop for k from 1
                                    for name = (if (= k 1) "*eww*" (format nil "*eww*<~D>" k))
                                    unless (find-buf name) return name))))
             (setf (buf-read-only b) t
                   (gethash b *web-views*) (make-web-view :page page))
             (set-major-mode 'eww-mode b)
             (select-buffer b))))
  (eww-render *buf*)
  (let ((fragment (uri-fragment (uri-parse (web-page-url page)))))
    (when (plusp (length fragment)) (eww-goto-anchor fragment)))
  (eww-page-message page))
(defun eww-dos-name (url)
  "A name a DOS file can have, for what is at URL."
  (let* ((path (uri-path (uri-parse url)))
         (last (url-decode (subseq path (1+ (or (position #\/ path :from-end t) -1)))))
         (dot (position #\. last :from-end t))
         (clean (lambda (text most)
                  (let ((text (remove-if-not (lambda (c) (and (< (char-code c) 128)
                                                              (or (alphanumericp c) (find c "_-"))))
                                             text)))
                    (string-upcase (subseq text 0 (min most (length text)))))))
         (name (funcall clean (subseq last 0 dot) 8))
         (type (if dot (funcall clean (subseq last (1+ dot)) 3) "")))
    (format nil "~A~@[.~A~]" (if (string= name "") "DOWNLOAD" name) (and (string/= type "") type))))
(defun eww-save-bytes (bytes url)
  (let ((name (string-trim " " (read-string (format nil "Save ~D byte~:P as: " (length bytes))
                                            :initial (eww-dos-name url) :complete #'complete-file))))
    (when (string= name "") (error 'quit-command))
    (with-open-file (out name :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
      (write-sequence bytes out))
    (message "Wrote ~D byte~:P to ~A" (length bytes) name)))
(defun eww-with-search (url)
  "URL -- with the words to look for, asked for now, if it is a Gopher search."
  (let ((u (uri-parse url)))
    (if (and (equal (uri-scheme u) "gopher") (not (find #\Tab url))
             (> (length (uri-path u)) 1) (char= (char (uri-path u) 1) #\7))
        (let ((words (string-trim " " (read-string "Search for: "))))
          (when (string= words "") (error 'quit-command))
          (format nil "~A~C~A" url #\Tab words))
        url)))
(defun eww-visit (url &key (method "GET") body content-type new-buffer)
  "Fetch URL and show it."
  (let* ((u (uri-parse (eww-with-search url)))
         (url (uri-string u))           ; (as it is written in full: https://host is https://host/)
         (current (and (eww-buffer-p *buf*) (not new-buffer) (web-page))))
    (if (and current (string= method "GET") (plusp (length (uri-fragment u)))
             (string= (uri-string u nil) (uri-string (uri-parse (web-page-url current)) nil)))
        ;; a place in the page we are on
        (unless (eww-goto-anchor (uri-fragment u))
          (message "This page has no place called ~A" (uri-fragment u)))
        (let ((page (eww-fetch url :method method :body body :content-type content-type)))
          (if (eq (web-page-kind page) :binary)
              (eww-save-bytes (web-page-bytes page) (web-page-url page))
              (eww-show-page page :new-buffer new-buffer))))))

;;; ---- links and fields
(defun eww-region-at-point (&optional after)
  "The link or field point is on, as (line start end thing) -- or, with
AFTER, failing that the first one after point on the same line."
  (let ((regions (web-view-regions (web-view))) (line (point-line)) (col (point-col)))
    (or (find-if (lambda (region) (and (= (first region) line) (<= (second region) col)
                                       (< col (third region))))
                 regions)
        (and after (find-if (lambda (region) (and (= (first region) line) (> (second region) col)))
                            regions)))))
(defun eww-describe-thing (thing)
  (cond ((link-p thing) (eww-shown-url (link-url thing)))
        (t (let ((node (field-node thing)))
             (format nil "~(~A~)~@[ ~A~]: RET ~A" (field-kind thing) (html-attr node "name")
                     (case (field-kind thing)
                       ((:text :password :textarea) "to type into it")
                       ((:checkbox :radio) "to tick it")
                       (:select "to choose")
                       (t "to press it")))))))
(defun eww-goto-region (region)
  (unless region (editor-error "There are no links on this page"))
  (goto (first region) (second region))
  (message "~A" (eww-describe-thing (fourth region))))
(define-command eww-next-link ()
  "Move to the next link or field; after the last, to the first."
  (let* ((regions (web-view-regions (web-view))) (here (eww-region-at-point))
         (line (point-line)) (col (point-col)))
    (eww-goto-region (or (find-if (lambda (region)
                                    (and (or (> (first region) line)
                                             (and (= (first region) line) (> (second region) col)))
                                         ;; (a link that runs over two lines is one link)
                                         (not (and here (eq (fourth region) (fourth here))))))
                                  regions)
                         (and (plusp (length regions)) (aref regions 0))))))
(define-command eww-previous-link ()
  "Move to the link or field before point; before the first, to the last."
  (let* ((regions (web-view-regions (web-view))) (here (eww-region-at-point))
         (line (point-line)) (col (point-col))
         (at (or (position-if (lambda (region)
                                (and (or (< (first region) line)
                                         (and (= (first region) line) (< (second region) col)))
                                     (not (and here (eq (fourth region) (fourth here))))))
                              regions :from-end t)
                 (and (plusp (length regions)) (1- (length regions))))))
    ;; to where the link begins, if it runs over lines
    (loop while (and at (plusp at) (eq (fourth (aref regions (1- at))) (fourth (aref regions at))))
          do (decf at))
    (eww-goto-region (and at (aref regions at)))))

(defun eww-form-fields (page form)
  "The field nodes of FORM, in the order of the page."
  (let ((forms (web-page-forms page)))
    (html-find-all (web-page-dom page) (lambda (node) (eq (gethash node forms) form)))))
(defun eww-form-pairs (page form submitter)
  "What FORM sends: a list of (name . value).  SUBMITTER is the button pressed."
  (let ((*web-values* (web-page-inputs page)) (pairs '()))
    (dolist (node (eww-form-fields page form))
      (let ((name (html-attr node "name")) (kind (field-kind-of node)))
        (when (and name (string/= name "") (not (assoc "disabled" (second node) :test #'string=)))
          (case kind
            ((:hidden :text :password :textarea)
             (push (cons name (substitute #\Space (code-char 255) (field-value node kind))) pairs))
            ((:checkbox :radio)
             (when (field-value node kind) (push (cons name (or (html-attr node "value") "on")) pairs)))
            (:select
             (let ((option (nth (field-value node kind) (select-options node))))
               (when option (push (cons name (second option)) pairs))))
            (:submit
             (when (and (eq node submitter) (not (equalp (html-attr node "type") "image")))
               (push (cons name (or (html-attr node "value") "")) pairs)))))))
    (nreverse pairs)))
(defun eww-submit (form submitter)
  "Send FORM, as if the button SUBMITTER (a node, or NIL) had been pressed."
  (unless form (editor-error "This is not in a form, so there is nowhere to send it"))
  (let* ((page (web-page))
         (data (format nil "~{~A~^&~}"
                       (mapcar (lambda (pair)
                                 (format nil "~A=~A" (url-encode (car pair) :form t)
                                         (url-encode (cdr pair) :form t)))
                               (eww-form-pairs page form submitter))))
         (action (uri-join (or (web-page-base page) (web-page-url page))
                           (clean-link (or (and submitter (html-attr submitter "formaction"))
                                           (html-attr form "action") "")))))
    (if (string-equal (or (and submitter (html-attr submitter "formmethod"))
                          (html-attr form "method") "get")
                      "post")
        (eww-visit action :method "POST" :body data :content-type "application/x-www-form-urlencoded")
        (let ((u (uri-parse action)))
          (setf (uri-query u) data (uri-fragment u) nil)
          (eww-visit (uri-string u))))))
(defun eww-default-button (page form)
  (find-if (lambda (node) (eq (field-kind-of node) :submit)) (eww-form-fields page form)))
(defun eww-use-field (field)
  "Do what RET does on a field of a form."
  (let* ((page (web-page)) (node (field-node field)) (form (field-form field)) (kind (field-kind field))
         (inputs (web-page-inputs page))
         (*web-values* inputs)
         (line (point-line)) (col (point-col)) (send nil))
    (ecase kind
      ((:text :password :textarea)
       (let ((text (read-string (format nil "~A: " (or (html-attr node "placeholder") (html-attr node "name")
                                                      "Text"))
                                :initial (substitute #\Space #\Newline (field-value node kind)))))
         (setf (gethash node inputs) text)
         ;; a form with one place to type in -- a search box -- is sent at once
         (when (and form (= 1 (count-if (lambda (other)
                                          (member (field-kind-of other) '(:text :password :textarea)))
                                        (eww-form-fields page form))))
           (setf send t))))
      (:checkbox (setf (gethash node inputs) (not (field-value node kind))))
      (:radio
       (when form
         (dolist (other (eww-form-fields page form))
           (when (and (eq (field-kind-of other) :radio)
                      (equal (html-attr other "name") (html-attr node "name")))
             (setf (gethash other inputs) nil))))
       (setf (gethash node inputs) t))
      (:select
       (let* ((options (select-options node)) (names (mapcar #'first options))
              (answer (string-trim " " (read-string "Choose (TAB lists them): "
                                                    :complete (complete-from names))))
              (at (or (position answer names :test #'string-equal)
                      (let ((starts (remove-if-not (lambda (label)
                                                     (and (>= (length label) (length answer))
                                                          (string-equal answer label :end2 (length answer))))
                                                   names)))
                        (and (plusp (length answer)) (= (length starts) 1)
                             (position (first starts) names :test #'string=))))))
         (unless at (editor-error "~A is not one of the choices" answer))
         (setf (gethash node inputs) at)))
      (:submit (eww-submit form node) (return-from eww-use-field))
      (:reset
       (dolist (other (eww-form-fields page form)) (remhash other inputs))
       (message "The form is as it was"))
      (:button (message "This button only does something where there is JavaScript")))
    (eww-render *buf* :line line :col col :keep t)
    (when send (eww-submit form (eww-default-button page form)))))

;;; ---- the commands
(defun eww-address (text)
  "What was typed where an address was asked for, as an address: with
https:// before a bare host name, or as a search if it is words."
  (let ((text (string-trim " " text)))
    (cond ((string= text "") (error 'quit-command))
          ((or (search "://" text) (eql (search "about:" text) 0)) text)
          ((or (find #\Space text)
               (not (or (find #\. text) (find #\: text) (string-equal text "localhost"))))
           (concatenate 'string *eww-search-prefix* (url-encode text :form t)))
          (t (let ((host (subseq text 0 (position-if (lambda (c) (find c "/?#")) text))))
               (concatenate 'string
                            (if (or (find #\: host) (string-equal host "localhost")
                                    (every (lambda (c) (or (digit-char-p c) (char= c #\.))) host)
                                    (not (doslib-sockets:tls-available-p)))
                                "http://"
                                "https://")
                            text))))))
(define-command eww ()
  "Fetch a Web page -- or search the Web for some words -- and show it in a buffer."
  (eww-visit (eww-address (read-string "Enter URL or keywords: "))))
(define-command browse-url ()
  "Fetch a Web page (https, http), a Gopher menu or a file, and show it in a buffer."
  (eww))
(define-command eww-open-file ()
  "Show an HTML or text file from the disk in the browser."
  (let ((name (string-trim " " (read-string "Open file in the browser: " :complete #'complete-file))))
    (when (string= name "") (error 'quit-command))
    (eww-visit (format nil "file:///~A" (substitute #\/ #\\ (namestring (or (probe-file name) name)))))))
(define-command eww-follow-link ()
  "Follow the link at point; on a field of a form, fill it in or press it."
  (let ((region (eww-region-at-point t)))
    (unless region (editor-error "There is no link here"))
    (let ((thing (fourth region)))
      (if (link-p thing)
          (eww-visit (link-url thing))
          (progn (goto (first region) (second region))
                 (eww-use-field thing))))))
(define-command eww-open-in-new-buffer ()
  "Follow the link at point in a browser buffer of its own."
  (let ((region (eww-region-at-point t)))
    (unless (and region (link-p (fourth region))) (editor-error "There is no link here"))
    (eww-visit (link-url (fourth region)) :new-buffer t)))
(define-command eww-back-url ()
  "Show the page that was in this buffer before, where you left it."
  (let ((view (web-view)))
    (unless (web-view-back view) (editor-error "This is the first page"))
    (push (list (web-view-page view) (point-line) (point-col)) (web-view-forward view))
    (destructuring-bind (page line col) (pop (web-view-back view))
      (setf (web-view-page view) page)
      (eww-render *buf* :line line :col col))))
(define-command eww-forward-url ()
  "After going back: show the page you came back from."
  (let ((view (web-view)))
    (unless (web-view-forward view) (editor-error "This is the last page"))
    (push (list (web-view-page view) (point-line) (point-col)) (web-view-back view))
    (destructuring-bind (page line col) (pop (web-view-forward view))
      (setf (web-view-page view) page)
      (eww-render *buf* :line line :col col))))
(define-command eww-reload ()
  "Fetch the page in this buffer again."
  (let* ((view (web-view)) (line (point-line)) (col (point-col))
         (page (eww-fetch (web-page-url (web-view-page view)))))
    (when (eq (web-page-kind page) :binary) (editor-error "It is not a page any more"))
    (eww-parse page)
    (setf (web-view-page view) page)
    (eww-render *buf* :line line :col col)
    (eww-page-message page)))
(define-command eww-list-histories ()
  "List the pages this buffer has shown: RET on one goes to it."
  (web-view)
  (eww-visit "about:history"))
(define-command eww-add-bookmark ()
  "Bookmark this page."
  (let* ((page (web-page)) (url (web-page-url page)) (bookmarks (eww-read-bookmarks)))
    (when (eql (search "about:" url) 0) (editor-error "That is not a page to bookmark"))
    (if (assoc url bookmarks :test #'string=)
        (message "It is bookmarked already")
        (progn (eww-write-bookmarks (append bookmarks (list (list url (or (web-page-title page) url)))))
               (message "Bookmarked ~A" (eww-shown-url url))))))
(define-command eww-list-bookmarks ()
  "Show the bookmarks: RET on one goes to it, C-k removes it."
  (eww-visit "about:bookmarks"))
(define-command eww-bookmark-kill ()
  "In the list of bookmarks: remove the one point is on."
  (unless (string= (web-page-url (web-page)) "about:bookmarks")
    (editor-error "This is not the list of bookmarks"))
  (let* ((line (point-line))
         (region (or (find line (web-view-regions (web-view)) :key #'first)
                     (find (1- line) (web-view-regions (web-view)) :key #'first))))
    (unless region (editor-error "There is no bookmark on this line"))
    (eww-write-bookmarks (remove (link-url (fourth region)) (eww-read-bookmarks)
                                 :key #'first :test #'string=))
    (let ((view (web-view)))
      (setf (web-view-page view) (eww-about-page "about:bookmarks"))
      (eww-render *buf* :line line :keep t))
    (message "Removed")))
(define-command eww-download ()
  "Save what the link at point leads to -- or, with no link there, this page -- in a file."
  (let* ((region (eww-region-at-point t))
         (page (web-page))
         (url (if (and region (link-p (fourth region))) (link-url (fourth region)) (web-page-url page))))
    (if (and (string= url (web-page-url page)) (web-page-bytes page))
        (eww-save-bytes (web-page-bytes page) url)
        (let ((fetched (eww-fetch url)))
          (unless (web-page-bytes fetched) (editor-error "There is nothing there to save"))
          (eww-save-bytes (web-page-bytes fetched) (web-page-url fetched))))))
(define-command eww-copy-page-url ()
  "Copy the address of the link at point -- or, with no link there, of this page."
  (let* ((region (eww-region-at-point))
         (url (if (and region (link-p (fourth region)))
                  (link-url (fourth region))
                  (web-page-url (web-page)))))
    (kill-new url)
    (message "Copied ~A" (eww-shown-url url))))
(define-command eww-view-source ()
  "Show the source of this page in a buffer of its own."
  (let ((page (web-page)))
    (unless (web-page-bytes page) (editor-error "This page was made here: it has no source"))
    (show-in-help "*eww-source*"
                  (remove #\Return (decode-text (web-page-bytes page) (web-page-charset page))))
    (message "The source of ~A" (eww-shown-url (web-page-url page)))))
(define-command eww-readable ()
  "Show only the part of this page that is its text -- or, again, all of it."
  (let ((page (web-page)))
    (setf (web-page-readable page) (not (web-page-readable page)))
    (eww-render *buf*)
    (message (if (web-page-readable page) "The part worth reading" "The whole page"))))
(define-command eww-set-character-encoding ()
  "Say what encoding this page's characters are in, and read it again as that."
  (let* ((page (web-page))
         (name (string-trim " " (read-string "Encoding (utf-8, latin-1 or cp437): "
                                             :complete (complete-from '("utf-8" "latin-1" "cp437")))))
         (charset (cond ((string-equal name "utf-8") :utf-8) ((string-equal name "latin-1") :latin-1)
                        ((string-equal name "cp437") :cp437)
                        (t (editor-error "I know utf-8, latin-1 and cp437")))))
    (unless (web-page-bytes page) (editor-error "This page was made here"))
    (setf (web-page-charset page) charset (web-page-dom page) nil)
    (clrhash (web-page-inputs page))
    (eww-parse page)
    (eww-render *buf* :line (point-line))
    (message "Read as ~A" name)))
(define-command eww-toggle-colors ()
  "Show pages in colours, or in one colour with only the links brighter."
  (setf *web-colours* (not *web-colours*))
  (message "Pages are in ~:[one colour~;colours~]" *web-colours*))
(defun eww-rel-url (rels)
  "The address that this page says is its RELS (next, prev, ...), or NIL."
  (let* ((page (web-page))
         (node (html-find (web-page-dom page)
                          (lambda (node)
                            (and (member (first node) '(:link :a)) (html-attr node "href")
                                 (let ((rel (html-attr node "rel")))
                                   (and rel (intersection rels (split-keys (string-downcase rel))
                                                          :test #'string=))))))))
    (and node (uri-join (or (web-page-base page) (web-page-url page))
                        (clean-link (html-attr node "href"))))))
(define-command eww-next-url ()
  "Go to the page this one says comes after it."
  (eww-visit (or (eww-rel-url '("next")) (editor-error "This page does not say what comes next"))))
(define-command eww-previous-url ()
  "Go to the page this one says comes before it."
  (eww-visit (or (eww-rel-url '("prev" "previous")) (editor-error "This page does not say what comes before"))))
(define-command eww-up-url ()
  "Go to the page above this one: the one it names, or else one step up its address."
  (eww-visit (or (eww-rel-url '("up"))
                 (let* ((u (uri-parse (web-page-url (web-page)))) (path (string-right-trim "/" (uri-path u)))
                        (slash (position #\/ path :from-end t)))
                   (unless (and (uri-hier u) slash) (editor-error "There is nothing above this page"))
                   (setf (uri-path u) (subseq path 0 (1+ slash)) (uri-query u) nil (uri-fragment u) nil)
                   (uri-string u)))))
(define-command eww-top-url ()
  "Go to the first page of this site: the one this page names, or else the site's own."
  (eww-visit (or (eww-rel-url '("start" "home" "contents" "index"))
                 (let ((u (uri-parse (web-page-url (web-page)))))
                   (unless (uri-hier u) (editor-error "There is nothing above this page"))
                   (setf (uri-path u) "/" (uri-query u) nil (uri-fragment u) nil)
                   (uri-string u)))))
(define-command eww-switch-to-buffer ()
  "Show another browser buffer."
  (let* ((others (remove *buf* (remove-if-not #'eww-buffer-p *buffers*)))
         (name (progn
                 (unless others (editor-error "There is no other browser buffer"))
                 (string-trim " " (read-string (format nil "Browser buffer (default ~A): "
                                                       (buf-name (first others)))
                                               :complete (complete-from (mapcar #'buf-name others))))))
         (b (if (string= name "") (first others) (find name others :key #'buf-name :test #'string-equal))))
    (unless b (editor-error "There is no browser buffer ~A" name))
    (select-buffer b)
    (message "~A" (or (web-page-title (web-page)) ""))))
(define-command eww-list-cookies ()
  "Show the cookies that sites have set."
  (eww-visit "about:cookies"))
(define-command eww-clear-cookies ()
  "Forget every cookie."
  (setf *http-cookies* '())
  (message "The cookies are forgotten"))
(define-command eww-page-info ()
  "About this page: its address, what it is, how big, and who vouches for it."
  (let* ((page (web-page)) (tls (web-page-tls page)))
    (message "~A" (eww-shown-url (web-page-url page)))
    (show-in-help
     "*help*"
     (with-output-to-string (out)
       (format out "~A~%~%Address:  ~A~%" (or (web-page-title page) "(no title)")
               (eww-shown-url (web-page-url page)))
       (when (web-page-bytes page)
         (format out "Answer:   ~D ~A~%Type:     ~A, read as ~(~A~)~%Size:     ~D byte~:P~%"
                 (web-page-status page) (web-page-reason page)
                 (if (string= (web-page-content-type page) "") "not said" (web-page-content-type page))
                 (web-page-charset page) (length (web-page-bytes page))))
       (cond (tls (format out "~%Fetched in private: ~A, ~A~%Certificate of:  ~A~%Issued by:       ~A~%Valid until:     ~A~%~:[~%The certificate was NOT checked: you said to go on without.~%~;~]"
                          (getf tls :protocol) (getf tls :cipher) (getf tls :subject) (getf tls :issuer)
                          (getf tls :expires) (getf tls :checked)))
             ((web-page-bytes page) (format out "~%Not fetched in private: anybody on the way could read it.~%")))))))
(define-command eww-quit ()
  "Put the browser buffer away: show another buffer, and keep this one at the end of the list."
  (let* ((b *buf*)
         (other (or (find-if-not (lambda (o) (or (eq o b) (find o *windows* :key #'win-buf))) *buffers*)
                    (find b *buffers* :test-not #'eq))))
    (unless other (editor-error "There is no other buffer to show"))
    (select-buffer other)
    (setf *buffers* (append (remove b *buffers*) (list b)))))

(define-major-mode eww-mode nil
    (:lighter "eww" :command nil
     :keys (("TAB" eww-next-link) ("<backtab>" eww-previous-link) ("M-TAB" eww-previous-link)
            ("RET" eww-follow-link) ("M-RET" eww-open-in-new-buffer)
            ("l" eww-back-url) ("r" eww-forward-url) ("g" eww-reload) ("G" eww)
            ("H" eww-list-histories) ("b" eww-add-bookmark) ("B" eww-list-bookmarks)
            ("C-k" eww-bookmark-kill) ("d" eww-download) ("w" eww-copy-page-url)
            ("v" eww-view-source) ("R" eww-readable) ("E" eww-set-character-encoding)
            ("M-c" eww-toggle-colors) ("M-C" eww-toggle-colors)
            ("n" eww-next-url) ("p" eww-previous-url) ("u" eww-up-url) ("t" eww-top-url)
            ("s" eww-switch-to-buffer) ("S" eww-switch-to-buffer) ("C" eww-list-cookies)
            ("=" eww-page-info) ("q" eww-quit)
            ("SPC" scroll-up) ("<backspace>" scroll-down) ("<" beginning-of-buffer) (">" end-of-buffer)
            ("?" describe-mode) ("h" describe-mode)))
  "A Web page.  TAB moves from link to link and RET follows one; l goes back
and r forward; g fetches the page again and G asks for another address.  In
a form, RET on a field types into it, ticks it, or presses it.")
(setf (get 'eww-mode 'line-attributes) 'eww-line-attributes
      (get 'eww-mode 'kill-function) 'eww-kill)
