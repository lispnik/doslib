;;;; What the editor's Web browser (eww.lisp) reads: the bytes of a page as
;;;; characters this screen can show, addresses, and HTML as a tree.
;;;;
;;;; Characters.  A PC's text screen has 256 characters, the set called code
;;;; page 437; the Web is written in Unicode, mostly as UTF-8.  DECODE-TEXT
;;;; turns the bytes of a page straight into what the screen has: a
;;;; character of code page 437 where there is one (accented letters, Greek,
;;;; box drawing), something near it where there is not ("--" for a long
;;;; dash, the plain letter for an accented one), and "?" failing that.  So
;;;; the text of a page is, everywhere in the browser, a string whose
;;;; characters have the screen's codes.  Going the other way -- what is
;;;; typed into a form -- URL-ENCODE writes such characters as UTF-8.
;;;;
;;;; HTML.  HTML-PARSE makes a tree of nodes, (tag attributes . children):
;;;; the tag a keyword, the attributes an alist of lower-case names and
;;;; values, a child a node or a string of text.  It is forgiving, as HTML
;;;; has to be read: tags that were never closed are closed where they must
;;;; have ended (a <p> at the next <p>, an <li> at the next <li>, a <td> at
;;;; the next cell), and an end tag for nothing is passed over.
;;;;
;;;; Part of DOSLIB: Common Lisp on DOS.

(in-package #:doslib-emacs)

;;; ---- characters
(defparameter *cp437-high*
  (coerce '(#xC7 #xFC #xE9 #xE2 #xE4 #xE0 #xE5 #xE7 #xEA #xEB #xE8 #xEF #xEE #xEC #xC4 #xC5
            #xC9 #xE6 #xC6 #xF4 #xF6 #xF2 #xFB #xF9 #xFF #xD6 #xDC #xA2 #xA3 #xA5 #x20A7 #x192
            #xE1 #xED #xF3 #xFA #xF1 #xD1 #xAA #xBA #xBF #x2310 #xAC #xBD #xBC #xA1 #xAB #xBB
            #x2591 #x2592 #x2593 #x2502 #x2524 #x2561 #x2562 #x2556 #x2555 #x2563 #x2551 #x2557
            #x255D #x255C #x255B #x2510
            #x2514 #x2534 #x252C #x251C #x2500 #x253C #x255E #x255F #x255A #x2554 #x2569 #x2566
            #x2560 #x2550 #x256C #x2567
            #x2568 #x2564 #x2565 #x2559 #x2558 #x2552 #x2553 #x256B #x256A #x2518 #x250C #x2588
            #x2584 #x258C #x2590 #x2580
            #x3B1 #xDF #x393 #x3C0 #x3A3 #x3C3 #xB5 #x3C4 #x3A6 #x398 #x3A9 #x3B4 #x221E #x3C6
            #x3B5 #x2229
            #x2261 #xB1 #x2265 #x2264 #x2320 #x2321 #xF7 #x2248 #xB0 #x2219 #xB7 #x221A #x207F
            #xB2 #x25A0 #xA0)
          'simple-vector)
  "The Unicode character that each of the screen's characters 128 to 255 is.")
(defparameter *cp1252-high*
  (coerce '(#x20AC #x81 #x201A #x192 #x201E #x2026 #x2020 #x2021 #x2C6 #x2030 #x160 #x2039 #x152
            #x8D #x17D #x8F #x90 #x2018 #x2019 #x201C #x201D #x2022 #x2013 #x2014 #x2DC #x2122
            #x161 #x203A #x153 #x9D #x17E #x178)
          'simple-vector)
  "What the bytes 80h to 9Fh mean in a page that says it is Latin-1 (and is Windows-1252).")
(defparameter *latin-plain*
  "AAAAAAACEEEEIIIIDNOOOOOxOUUUUYTsaaaaaaaceeeeiiiidnooooo/ouuuuyty"
  "The unaccented letter nearest each of the characters C0h to FFh.")
(defparameter *latin-a-plain*
  (concatenate 'string
               "AaAaAaCcCcCcCcDd" "DdEeEeEeEeEeGgGg" "GgGgHhHhIiIiIiIi" "IiIiJjKkkLlLlLlL"
               "lLlNnNnNnnNnOoOo" "OoOoRrRrRrSsSsSs" "SsTtTtTtUuUuUuUu" "UuUuWwYyYZzZzZzs")
  "The same for the characters 100h to 17Fh.")
(defvar *unicode-cp437*
  (let ((table (make-hash-table)))
    (loop for code across *cp437-high* for i from 128 do (setf (gethash code table) i))
    table))

(defun unicode-near (code)
  "For a character the screen has not got: a string to show in its place, or
the code of a character of the screen's."
  (case code
    ((#x2018 #x2019 #x201A #x201B #x2032 #xB4 #x2BC) "'")
    ((#x201C #x201D #x201E #x2033) "\"")
    ((#x2010 #x2011 #x2012 #x2013 #x2212 #xAF) "-")
    ((#x2014 #x2015) "--")
    (#x2026 "...")
    ((#x2022 #x2023 #x25CF #x25E6 #x2043 #x25AA #x25AB) 249)
    (#xA9 "(c)") (#xAE "(R)") (#x2122 "(TM)") (#x20AC "EUR") (#xD7 "x")
    ((#x2192 #x21D2 #x27A1) "->") ((#x2190 #x21D0) "<-") (#x2194 "<->")
    ((#x2191 #x25B2 #x2C6) "^") ((#x2193 #x25BC) "v")
    ((#x25B6 #x25BA #x25B8 #x203A #x276F) ">") ((#x25C0 #x25C4 #x2039 #x276E) "<")
    ((#x2002 #x2003 #x2004 #x2005 #x2006 #x2007 #x2008 #x2009 #x200A #x202F #x205F #x3000) " ")
    ((#xAD #x200B #x200C #x200D #x200E #x200F #x2028 #x2029 #x2060 #xFEFF) "")
    ((#x2713 #x2714) 251) ((#x2717 #x2718) "x") ((#x2605 #x2606 #x2217) "*")
    (#x2260 "!=") (#x3B2 225) (#x3BC 230) (#x22C5 250) (#x2030 "o/oo") (#x2020 "+") (#x2021 "++")
    (#xA6 "|") (#xA8 "\"") (#xB8 ",") (#xB9 "1") (#xB3 "3") (#xBE "3/4") (#xA4 "$") (#x2DC "~")
    (#x2665 3) (#x2666 4) (#x2663 5) (#x2660 6) (#xA7 21) (#xB6 20)
    (t (cond ((<= #xC0 code #xFF) (string (char *latin-plain* (- code #xC0))))
             ((<= #x100 code #x17F) (string (char *latin-a-plain* (- code #x100))))
             ((or (<= #xFE00 code #xFE0F) (>= code #x1F000)) "")     ; pictures of faces and the like
             ((<= #x80 code #x9F) "")
             (t "?")))))
(defun write-unicode (code out)
  "Write to OUT what the screen has for the Unicode character CODE."
  (cond ((< code 32) (when (or (= code 10) (= code 9) (= code 13)) (write-char (code-char code) out)))
        ((< code 127) (write-char (code-char code) out))
        ((= code 127))
        (t (let ((own (gethash code *unicode-cp437*)))
             (if own
                 (write-char (code-char own) out)
                 (let ((near (unicode-near code)))
                   (if (stringp near) (write-string near out) (write-char (code-char near) out))))))))
(defun screen-unicode (character)
  "The Unicode code of one of the screen's characters."
  (let ((code (char-code character)))
    (cond ((< code 128) code)
          ((< code 256) (svref *cp437-high* (- code 128)))
          (t 63))))

(defun decode-text (bytes charset &optional (start 0) (end (length bytes)))
  "The bytes of a page as a string of the screen's characters.  CHARSET is
:UTF-8, :LATIN-1 or :CP437.  A byte that is not UTF-8 in a page that should
be is read as Latin-1, which is what it nearly always is."
  (with-output-to-string (out)
    (let ((i start))
      (loop while (< i end)
            do (let ((b (aref bytes i)))
                 (incf i)
                 (cond ((< b 128) (write-unicode b out))
                       ((eq charset :cp437) (write-char (code-char b) out))
                       ((and (eq charset :utf-8) (<= #xC2 b #xF4))
                        (let* ((more (cond ((< b #xE0) 1) ((< b #xF0) 2) (t 3)))
                               (code (logand b (ash #xFF (- (+ more 2))))))
                          (cond ((and (<= (+ i more) end)
                                      (loop for k below more
                                            always (= (logand (aref bytes (+ i k)) #xC0) #x80)))
                                 (dotimes (k more)
                                   (setf code (logior (ash code 6) (logand (aref bytes (+ i k)) #x3F))))
                                 (incf i more)
                                 (write-unicode code out))
                                (t (write-unicode b out)))))
                       ((< b #xA0) (write-unicode (svref *cp1252-high* (- b #x80)) out))
                       (t (write-unicode b out))))))))

(defun url-encode (string &key (safe "") form)
  "STRING with everything but letters, digits, -._~ and the characters of
SAFE written as %XX, in UTF-8.  FORM: as a form is sent, a space is a +."
  (with-output-to-string (out)
    (loop for c across string
          for code = (char-code c)
          do (cond ((or (and (< code 128) (alphanumericp c)) (find c "-._~") (find c safe))
                    (write-char c out))
                   ((and form (char= c #\Space)) (write-char #\+ out))
                   (t (let ((u (screen-unicode c)))
                        (dolist (byte (cond ((< u #x80) (list u))
                                            ((< u #x800) (list (logior #xC0 (ash u -6))
                                                               (logior #x80 (logand u #x3F))))
                                            (t (list (logior #xE0 (ash u -12))
                                                     (logior #x80 (logand (ash u -6) #x3F))
                                                     (logior #x80 (logand u #x3F))))))
                          (format out "%~2,'0X" byte))))))))
(defun url-decode (string)
  "STRING with its %XX read back, for showing: bytes above 7Fh are left as they are."
  (with-output-to-string (out)
    (let ((i 0) (n (length string)))
      (loop while (< i n)
            do (let* ((c (char string i))
                      (code (and (char= c #\%) (<= (+ i 3) n)
                                 (parse-integer string :start (1+ i) :end (+ i 3) :radix 16
                                                       :junk-allowed t))))
                 (cond ((and code (< 31 code 127)) (write-char (code-char code) out) (incf i 3))
                       (t (write-char c out) (incf i))))))))

;;; ---- addresses
;;; scheme://host:port/path?query#fragment, in pieces.  HIER is true when the
;;; address had the two slashes: mailto:someone and about:bookmarks have not,
;;; and all there is of them after the scheme is PATH.
(defstruct uri scheme hier (host "") port (path "") query fragment)
(defun uri-parse (string)
  (let* ((string (string-trim '(#\Space #\Newline #\Return) string))
         (hash (position #\# string))
         (fragment (and hash (subseq string (1+ hash))))
         (string (subseq string 0 hash))
         (colon (let ((at (position-if-not (lambda (c) (or (alphanumericp c) (find c "+-."))) string)))
                  (and at (plusp at) (char= (char string at) #\:) (alpha-char-p (char string 0)) at)))
         (scheme (and colon (string-downcase (subseq string 0 colon))))
         (rest (if colon (subseq string (1+ colon)) string))
         (u (make-uri :scheme scheme :fragment fragment)))
    (flet ((path-and-query (text)
             ;; (a Gopher selector may hold a question mark of its own)
             (let ((mark (and (not (equal scheme "gopher")) (position #\? text))))
               (setf (uri-path u) (subseq text 0 mark)
                     (uri-query u) (and mark (subseq text (1+ mark)))))))
      (cond ((and (>= (length rest) 2) (string= rest "//" :end1 2))
             (let* ((end (or (position-if (lambda (c) (find c "/?")) rest :start 2) (length rest)))
                    (at (position #\@ rest :start 2 :end end :from-end t))
                    (start (if at (1+ at) 2))
                    (port (position #\: rest :start start :end end :from-end t)))
               ;; ([::1]:80 has colons that are not the port's)
               (when (and port (find #\] rest :start port :end end)) (setf port nil))
               (setf (uri-hier u) t
                     (uri-host u) (string-downcase (subseq rest start (or port end)))
                     (uri-port u) (and port (parse-integer rest :start (1+ port) :end end
                                                                :junk-allowed t)))
               (path-and-query (subseq rest end))))
            (t (path-and-query rest))))
    u))
(defun uri-default-port (scheme)
  (cond ((equal scheme "https") 443) ((equal scheme "gopher") 70) (t 80)))
(defun uri-port-number (u) (or (uri-port u) (uri-default-port (uri-scheme u))))
(defun uri-string (u &optional (fragment t))
  (with-output-to-string (out)
    (when (uri-scheme u) (format out "~A:" (uri-scheme u)))
    (when (uri-hier u)
      (format out "//~A" (uri-host u))
      (when (and (uri-port u) (/= (uri-port u) (uri-default-port (uri-scheme u))))
        (format out ":~D" (uri-port u))))
    (write-string (if (and (uri-hier u) (string= (uri-path u) "")) "/" (uri-path u)) out)
    (when (uri-query u) (format out "?~A" (uri-query u)))
    (when (and fragment (uri-fragment u)) (format out "#~A" (uri-fragment u)))))
(defun remove-dot-segments (path)
  "PATH without its . and .. steps: /a/b/../c.html is /a/c.html."
  (if (or (string= path "") (char/= (char path 0) #\/))
      path
      (let ((steps '()))
        (loop with start = 1
              for slash = (position #\/ path :start start)
              for step = (subseq path start slash)
              do (cond ((string= step ".") (unless slash (push "" steps)))
                       ((string= step "..") (pop steps) (unless slash (push "" steps)))
                       (t (push step steps)))
              while slash do (setf start (1+ slash)))
        (format nil "~{/~A~}" (nreverse steps)))))
(defun uri-join (base link)
  "LINK, as written in the page at BASE, as a whole address."
  (let ((b (uri-parse base)) (r (uri-parse link)))
    (cond ((uri-scheme r)
           (when (uri-hier r) (setf (uri-path r) (remove-dot-segments (uri-path r)))))
          ((uri-hier r)
           (setf (uri-scheme r) (uri-scheme b) (uri-path r) (remove-dot-segments (uri-path r))))
          (t (let ((path (uri-path r)))
               (setf (uri-scheme r) (uri-scheme b) (uri-hier r) (uri-hier b)
                     (uri-host r) (uri-host b) (uri-port r) (uri-port b))
               (cond ((string= path "")
                      (setf (uri-path r) (uri-path b))
                      (unless (uri-query r) (setf (uri-query r) (uri-query b))))
                     ((char= (char path 0) #\/) (setf (uri-path r) (remove-dot-segments path)))
                     (t (let* ((from (if (string= (uri-path b) "") "/" (uri-path b)))
                               (slash (position #\/ from :from-end t)))
                          (setf (uri-path r)
                                (remove-dot-segments
                                 (concatenate 'string (subseq from 0 (if slash (1+ slash) 0)) path)))))))))
    (uri-string r)))
(defun clean-link (link)
  "An address as a page wrote it, fit to be sent: no line breaks in it, and
spaces and the characters a request may not hold as %XX."
  (let ((link (string-trim " " (remove-if (lambda (c) (member c '(#\Tab #\Newline #\Return))) link))))
    (if (every (lambda (c) (and (< 32 (char-code c) 127) (not (find c "\"<>\\^`{|}")))) link)
        link
        (with-output-to-string (out)
          (loop for c across link
                do (if (and (< 32 (char-code c) 127) (not (find c "\"<>\\^`{|}")))
                       (write-char c out)
                       (write-string (url-encode (string c)) out)))))))

;;; ---- &entities;
(defvar *entities*
  (let ((table (make-hash-table :test 'equal)))
    (loop for name in '("nbsp" "iexcl" "cent" "pound" "curren" "yen" "brvbar" "sect" "uml" "copy" "ordf"
                        "laquo" "not" "shy" "reg" "macr" "deg" "plusmn" "sup2" "sup3" "acute" "micro"
                        "para" "middot" "cedil" "sup1" "ordm" "raquo" "frac14" "frac12" "frac34"
                        "iquest" "Agrave" "Aacute" "Acirc" "Atilde" "Auml" "Aring" "AElig" "Ccedil"
                        "Egrave" "Eacute" "Ecirc" "Euml" "Igrave" "Iacute" "Icirc" "Iuml" "ETH"
                        "Ntilde" "Ograve" "Oacute" "Ocirc" "Otilde" "Ouml" "times" "Oslash" "Ugrave"
                        "Uacute" "Ucirc" "Uuml" "Yacute" "THORN" "szlig" "agrave" "aacute" "acirc"
                        "atilde" "auml" "aring" "aelig" "ccedil" "egrave" "eacute" "ecirc" "euml"
                        "igrave" "iacute" "icirc" "iuml" "eth" "ntilde" "ograve" "oacute" "ocirc"
                        "otilde" "ouml" "divide" "oslash" "ugrave" "uacute" "ucirc" "uuml" "yacute"
                        "thorn" "yuml")
          for code from #xA0
          do (setf (gethash name table) code))
    (loop for (name code) in '(("amp" 38) ("lt" 60) ("gt" 62) ("quot" 34) ("apos" 39)
                               ("ndash" 8211) ("mdash" 8212) ("lsquo" 8216) ("rsquo" 8217)
                               ("sbquo" 8218) ("ldquo" 8220) ("rdquo" 8221) ("bdquo" 8222)
                               ("dagger" 8224) ("Dagger" 8225) ("bull" 8226) ("hellip" 8230)
                               ("permil" 8240) ("prime" 8242) ("Prime" 8243) ("lsaquo" 8249)
                               ("rsaquo" 8250) ("euro" 8364) ("trade" 8482) ("larr" 8592)
                               ("uarr" 8593) ("rarr" 8594) ("darr" 8595) ("harr" 8596) ("rArr" 8658)
                               ("lArr" 8656) ("minus" 8722) ("lowast" 8727) ("radic" 8730)
                               ("infin" 8734) ("cap" 8745) ("asymp" 8776) ("ne" 8800) ("equiv" 8801)
                               ("le" 8804) ("ge" 8805) ("sdot" 8901) ("ensp" 8194) ("emsp" 8195)
                               ("thinsp" 8201) ("zwnj" 8204) ("zwj" 8205) ("lrm" 8206) ("rlm" 8207)
                               ("Gamma" 915) ("Theta" 920) ("Sigma" 931) ("Phi" 934) ("Omega" 937)
                               ("alpha" 945) ("beta" 946) ("delta" 948) ("epsilon" 949) ("mu" 956)
                               ("pi" 960) ("sigma" 963) ("tau" 964) ("phi" 966) ("OElig" 338)
                               ("oelig" 339) ("Scaron" 352) ("scaron" 353) ("Yuml" 376) ("circ" 710)
                               ("tilde" 732) ("fnof" 402) ("hearts" 9829) ("diams" 9830)
                               ("clubs" 9827) ("spades" 9824) ("check" 10003) ("star" 9734)
                               ("nbsp" 160) ("hyphen" 8208) ("dash" 8208) ("lsqb" 91) ("rsqb" 93)
                               ("lbrace" 123) ("rbrace" 125) ("lpar" 40) ("rpar" 41) ("colon" 58)
                               ("comma" 44) ("period" 46) ("excl" 33) ("quest" 63) ("num" 35)
                               ("dollar" 36) ("percnt" 37) ("ast" 42) ("plus" 43) ("equals" 61)
                               ("sol" 47) ("bsol" 92) ("lowbar" 95) ("grave" 96) ("vert" 124)
                               ("commat" 64) ("semi" 59) ("Tab" 9) ("NewLine" 10))
          do (setf (gethash name table) code))
    table)
  "The names HTML has for characters, with their Unicode codes.")
(defun entity-code (name)
  "The Unicode code that &NAME; stands for, or NIL."
  (cond ((string= name "") nil)
        ((char= (char name 0) #\#)
         (let ((code (and (> (length name) 1)
                          (if (char-equal (char name 1) #\x)
                              (parse-integer name :start 2 :radix 16 :junk-allowed t)
                              (parse-integer name :start 1 :junk-allowed t)))))
           (and code (< 0 code #x110000)
                (if (<= #x80 code #x9F) (svref *cp1252-high* (- code #x80)) code))))
        (t (values (gethash name *entities*)))))
(defun decode-entities (text)
  "TEXT with its &amp; and &#8217; and the like as the characters they stand for."
  (if (not (find #\& text))
      text
      (with-output-to-string (out)
        (let ((i 0) (n (length text)))
          (loop while (< i n)
                do (let ((c (char text i)))
                     (if (char/= c #\&)
                         (progn (write-char c out) (incf i))
                         (let* ((end (or (position-if-not
                                          (lambda (ch) (or (char= ch #\#)
                                                           (and (< (char-code ch) 128) (alphanumericp ch))))
                                          text :start (1+ i) :end (min n (+ i 12)))
                                         (min n (+ i 12))))
                                (code (and (< end n) (char= (char text end) #\;)
                                           (entity-code (subseq text (1+ i) end)))))
                           (cond (code (write-unicode code out) (setf i (1+ end)))
                                 (t (write-char c out) (incf i)))))))))))
(defun html-escape (text)
  "TEXT as it has to be written in HTML to be read as itself."
  (with-output-to-string (out)
    (loop for c across text
          do (case c
               (#\& (write-string "&amp;" out)) (#\< (write-string "&lt;" out))
               (#\> (write-string "&gt;" out)) (#\" (write-string "&quot;" out))
               (t (write-char c out))))))

;;; ---- the tree
(defun html-tag (node) (and (consp node) (first node)))
(defun html-children (node) (cddr node))
(defun html-attr (node name)
  "The value of the attribute NAME (in lower case) of NODE, or NIL."
  (cdr (assoc name (second node) :test #'string=)))
(defun html-space-p (c) (member c '(#\Space #\Tab #\Newline #\Return #\Page)))
(defun html-text (node)
  "The words in and under NODE, with one space wherever there was any."
  (string-trim " " (one-line (with-output-to-string (out)
              (labels ((walk (node)
                         (cond ((stringp node) (write-string node out))
                               ((member (first node) '(:script :style)))
                               (t (when (member (first node) '(:br :p :div :li :td)) (write-char #\Space out))
                                  (mapc #'walk (cddr node))))))
                (walk node))))))
(defun html-find (node test)
  "The first node in or under NODE, in the order of the page, that TEST is
true of.  TEST may be a tag."
  (let ((test (if (keywordp test) (let ((tag test)) (lambda (n) (eq (first n) tag))) test)))
    (labels ((walk (node)
               (when (consp node)
                 (if (funcall test node)
                     (return-from html-find node)
                     (mapc #'walk (cddr node))))))
      (walk node)
      nil)))
(defun html-find-all (node test)
  "Every node in or under NODE that TEST is true of, in the order of the page."
  (let ((test (if (keywordp test) (let ((tag test)) (lambda (n) (eq (first n) tag))) test))
        (found '()))
    (labels ((walk (node)
               (when (consp node)
                 (when (funcall test node) (push node found))
                 (mapc #'walk (cddr node)))))
      (walk node))
    (nreverse found)))

(defvar *tag-names* (make-hash-table :test 'equal) "The name of a tag -> its keyword.")
(defun tag-keyword (name)
  (or (gethash name *tag-names*)
      (setf (gethash name *tag-names*) (intern (string-upcase name) "KEYWORD"))))
(defparameter *void-tags*
  '(:area :base :basefont :br :col :embed :frame :hr :img :input :link :meta :param :source :track :wbr)
  "Tags that have nothing in them, and so no end tag.")
(defparameter *text-tags* '(:script :style :textarea :title :xmp :iframe :noembed :noframes :svg :math)
  "Tags whose insides are not HTML: everything up to their end tag belongs to them.")
(defparameter *paragraph-enders*
  '(:address :article :aside :blockquote :center :details :dir :div :dl :fieldset :figcaption :figure
    :footer :form :h1 :h2 :h3 :h4 :h5 :h6 :header :hr :main :menu :nav :ol :p :pre :section :table :ul
    :li :dd :dt)
  "Tags that cannot be inside a paragraph: one of them ends a <p> left open.")
(defparameter *scope* '(:td :th :table :caption :html :body :button)
  "What an unclosed tag is not looked for beyond.")

(defun html-parse (html)
  "The tree of the HTML text HTML: a node (:document nil . children)."
  (let* ((root (list :document nil)) (stack (list root)) (depth 0) (i 0) (n (length html)))
    (labels ((add (item) (push item (cddr (first stack))))
             (text (from to)
               (when (< from to) (add (decode-entities (subseq html from to)))))
             (open-p (tag barriers)
               (loop for node in stack
                     for name = (first node)
                     do (cond ((eq name tag) (return t))
                              ((member name barriers) (return nil)))))
             (close-tag (tag)
               (loop (decf depth) (when (eq (first (pop stack)) tag) (return))))
             (close-open (tag barriers) (when (open-p tag barriers) (close-tag tag)))
             (skip-space (j) (or (position-if-not #'html-space-p html :start j) n))
             (attributes (j)
               ;; from J, inside a tag: the attributes, and where the tag's > is
               (let ((found '()))
                 (loop
                   (setf j (skip-space j))
                   (cond ((>= j n) (return))
                         ((char= (char html j) #\>) (return))
                         ((char= (char html j) #\/) (incf j))
                         (t (let* ((end (or (position-if (lambda (c) (or (html-space-p c) (find c "=>/")))
                                                         html :start (1+ j))
                                            n))
                                   (name (string-downcase (subseq html j end)))
                                   (value ""))
                              (setf j (skip-space end))
                              (when (and (< j n) (char= (char html j) #\=))
                                (setf j (skip-space (1+ j)))
                                (cond ((>= j n))
                                      ((find (char html j) "\"'")
                                       (let ((close (or (position (char html j) html :start (1+ j)) n)))
                                         (setf value (subseq html (1+ j) close) j (min n (1+ close)))))
                                      (t (let ((close (or (position-if (lambda (c) (or (html-space-p c)
                                                                                       (char= c #\>)))
                                                                       html :start j)
                                                          n)))
                                           (setf value (subseq html j close) j close)))))
                              (unless (assoc name found :test #'string=)
                                (push (cons name (decode-entities value)) found))))))
                 (values (nreverse found) j)))
             (start-tag (tag attributes)
               (case tag
                 (:li (close-open :li '(:ul :ol :menu :dir :td :th :table)))
                 ((:dt :dd) (close-open :dt '(:dl :td :th :table)) (close-open :dd '(:dl :td :th :table)))
                 (:tr (close-open :tr '(:table)))
                 ((:td :th) (close-open :td '(:tr :table)) (close-open :th '(:tr :table)))
                 ((:thead :tbody :tfoot)
                  (dolist (part '(:thead :tbody :tfoot)) (close-open part '(:table))))
                 (:option (close-open :option '(:select)))
                 (:optgroup (close-open :option '(:select)) (close-open :optgroup '(:select)))
                 (:a (close-open :a *scope*)))
               (when (member tag *paragraph-enders*) (close-open :p *scope*))
               (let ((node (list tag attributes)))
                 (add node)
                 node))
             (end-tag (tag)
               (unless (member tag '(:html :body))
                 (close-open tag (if (member tag '(:td :th :tr :table :tbody :thead :tfoot :caption))
                                     '()
                                     '(:td :th :table))))))
      (let ((from 0))
        (loop
          (let ((at (position #\< html :start i)))
            (unless at (text from n) (return))
            (let ((next (if (< (1+ at) n) (char html (1+ at)) #\Space)))
              (cond ((char= next #\!)
                     (text from at)
                     (setf i (if (and (< (+ at 3) n) (string= html "--" :start1 (+ at 2) :end1 (+ at 4)))
                                 (let ((end (search "-->" html :start2 (+ at 4))))
                                   (if end (+ end 3) n))
                                 (let ((end (position #\> html :start at)))
                                   (if end (1+ end) n)))
                           from i))
                    ((char= next #\?)
                     (text from at)
                     (setf i (let ((end (position #\> html :start at))) (if end (1+ end) n)) from i))
                    ((and (char= next #\/) (< (+ at 2) n) (alpha-char-p (char html (+ at 2))))
                     (text from at)
                     (let* ((end (or (position #\> html :start at) n))
                            (name-end (or (position-if (lambda (c) (or (html-space-p c) (char= c #\/)))
                                                       html :start (+ at 2) :end end)
                                          end)))
                       (end-tag (tag-keyword (string-downcase (subseq html (+ at 2) name-end))))
                       (setf i (min n (1+ end)) from i)))
                    ((and (alpha-char-p next) (< (char-code next) 128))
                     (text from at)
                     (let* ((name-end (or (position-if (lambda (c) (or (html-space-p c) (find c "/>")))
                                                       html :start (1+ at))
                                          n))
                            (tag (tag-keyword (string-downcase (subseq html (1+ at) name-end)))))
                       (multiple-value-bind (attributes end) (attributes name-end)
                         (let ((node (start-tag tag attributes)))
                           (setf i (min n (1+ end)) from i)
                           (cond ((member tag *void-tags*))
                                 ((member tag *text-tags*)
                                  (let* ((close (search (concatenate 'string "</" (string tag)) html
                                                        :start2 i :test #'char-equal))
                                         (content-end (or close n)))
                                    (case tag
                                      ((:textarea :title)
                                       (push (decode-entities (subseq html i content-end)) (cddr node)))
                                      (:xmp (push (subseq html i content-end) (cddr node))))
                                    (setf i (if close
                                                (let ((end (position #\> html :start close)))
                                                  (if end (1+ end) n))
                                                n)
                                          from i)))
                                 ;; (a page with thousands of tags left open is not a tree that deep)
                                 ((< depth 200) (push node stack) (incf depth)))))))
                    (t (setf i (1+ at))))))))    ; a < that begins nothing: text
      (labels ((finish (node)
                 (when (consp node)
                   (setf (cddr node) (nreverse (cddr node)))
                   (mapc #'finish (cddr node)))))
        (finish root))
      root)))
