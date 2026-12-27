;;;; SPDX-FileCopyrightText: 2021  Ben H. W.<foss@bhw.name>
;;;; SPDX-License-Identifier: AGPL-3.0-or-later

(uiop:define-package #:bhw/tests/main
  (:use #:common-lisp)
  (:import-from #:cl-ppcre)
  (:import-from #:cl-falsify #:defsuite #:deftest #:expect)
  (:import-from #:usocket)
  (:import-from #:bhw/tests/test-utils #:with-temp-data-root)
  (:local-nicknames (#:main #:bhw/main)
                    (#:layout #:bhw/site/layout))
  (:documentation
   "Tests for the application as a whole."))

(in-package #:bhw/tests/main)

(defsuite main)

(defun http-status (port request-line &rest header-lines)
  "Send REQUEST-LINE and HEADER-LINES, verbatim, as an HTTP/1.0 request with
no body to localhost:PORT, and return the status code of the reply.  Raw, so
that a path reaches the server exactly as written."
  (let ((socket (usocket:socket-connect "127.0.0.1" port)))
    (unwind-protect
         (let ((stream (usocket:socket-stream socket))
               (crlf (coerce '(#\Return #\Linefeed) 'string)))
           (format stream "~A~A~{~A~A~}~A" request-line crlf
                   (loop for line in header-lines collect line collect crlf)
                   crlf)
           (finish-output stream)
           (parse-integer (read-line stream) :start 9 :end 12))
      (usocket:socket-close socket))))

(defun http-get (port path &rest header-lines)
  "GET PATH from localhost:PORT over HTTP/1.1 with HEADER-LINES and
Connection: close, and return the reply's status code, its headers as an
alist of lowercase names to values, and its body's length in octets: every
octet after the headers, so that a 304 which ends with an empty chunk shows
it."
  (let ((socket (usocket:socket-connect "127.0.0.1" port
                                        :element-type '(unsigned-byte 8))))
    (unwind-protect
         (let* ((stream (usocket:socket-stream socket))
                (crlf (coerce '(#\Return #\Linefeed) 'string))
                (request (format nil "GET ~A HTTP/1.1~A~{~A~A~}~A" path crlf
                                 (loop for line in (list* "Host: localhost"
                                                          "Connection: close"
                                                          header-lines)
                                       collect line collect crlf)
                                 crlf))
                (reply (make-array 0 :element-type '(unsigned-byte 8)
                                     :adjustable t :fill-pointer 0)))
           (write-sequence (map '(vector (unsigned-byte 8)) #'char-code request) stream)
           (finish-output stream)
           (loop for octet = (read-byte stream nil)
                 while octet do (vector-push-extend octet reply))
           (let* ((end (search #(13 10 13 10) reply))
                  (lines (cl-ppcre:split "\\r\\n" (map 'string #'code-char (subseq reply 0 end)))))
             (values (parse-integer (first lines) :start 9 :end 12)
                     (loop for line in (rest lines)
                           for colon = (position #\: line)
                           collect (cons (string-downcase (subseq line 0 colon))
                                         (string-trim " " (subseq line (1+ colon)))))
                     (- (length reply) end 4))))
      (usocket:socket-close socket))))

(deftest safe-paths (:suite main)
  (dolist (path '("/" "/about" "/assets/global.css" "/assets/blog/archive.html"
                  "/bible/genesis-1-1/genesis-1-5" "/bible/47~4~2" "/bible/1.2.10/"
                  "/bible-search" "/js/boot.js" "/clog" "/slack/events"))
    (expect (main::safe-path-p path) path))
  (dolist (path (list "//etc/passwd" "/assets//etc/passwd" "/~/.bashrc" "/~root/x"
                      "/assets/../src/main.lisp" "/.git/config" "/assets/.hidden"
                      "/SYS:SRC;CODE;TARGET-PATHNAME.LISP" "/a\\b" "/a b" "/a*"
                      (format nil "/caf~C" (code-char 233)) "relative" nil))
    (expect (not (main::safe-path-p path)) path))
  ;; Up to *MAX-PATH-LENGTH*, however many segments, without exhausting
  ;; the stack (a path of 20,000 segments did, and ended the process).
  (let ((longest (format nil "~{/~A~}" (make-list (floor main::*max-path-length* 2)
                                                  :initial-element "a"))))
    (expect (main::safe-path-p longest))
    (expect (not (main::safe-path-p (concatenate 'string longest "/a"))))
    (expect (not (main::safe-path-p (format nil "~{/~A~}" (make-list 100000 :initial-element "a")))))))

;; What a page quotes from the URL cannot open a tag or leave an attribute.
(deftest html-escaping (:suite main)
  (expect (string= "&lt;img src=x onerror=&quot;a(&#39;1&#39;)&quot;&gt; &amp;amp;"
                   (layout:escape-html "<img src=x onerror=\"a('1')\"> &amp;")))
  (expect (string= "/bible/genesis-1-1" (layout:escape-html "/bible/genesis-1-1"))))

(deftest request-guard (:suite main)
  (flet ((status (&rest env) (first (or (main::guard-response env) '(200)))))
    (expect (= 200 (status :path-info "/about")))
    (expect (= 200 (status :path-info "/slack/events" :content-length 1024)))
    (expect (= 400 (status :path-info "//etc/passwd")))
    (expect (= 414 (status :path-info (format nil "~{/~A~}" (make-list 20000 :initial-element "a")))))
    (expect (= 413 (status :path-info "/about" :content-length (1+ main::*max-request-octets*))))
    (expect (= 413 (status :path-info "/about" :content-length -1)))
    (let ((headers (make-hash-table :test #'equal)))
      (setf (gethash "transfer-encoding" headers) "chunked")
      (expect (= 411 (status :path-info "/slack/events" :headers headers))))))

;; The theme comes from its cookie, defaulting to parchment; the toggle
;; cycles it and sends the reader back to a path on this site only.
(deftest colour-theme (:suite main)
  (flet ((env (&rest headers)
           (let ((table (make-hash-table :test #'equal)))
             (loop for (name value) on headers by #'cddr
                   do (setf (gethash name table) value))
             (list :headers table))))
    (expect (equal "light" (layout:theme-preference (env))))
    (expect (equal "dark" (layout:theme-preference (env "cookie" "a=1; theme=dark; b=2"))))
    (expect (equal "auto" (layout:theme-preference (env "cookie" "theme=auto"))))
    (expect (equal "light" (layout:theme-preference (env "cookie" "theme=purple"))))
    (expect (equal "light" (layout:theme-preference (env "cookie" "xtheme=dark"))))
    (flet ((toggle (&rest headers)
             (destructuring-bind (status headers body)
                 (layout:theme-toggle-response (apply #'env headers))
               (declare (ignore body))
               (list status (getf headers :location)
                     (subseq (getf headers :set-cookie) 0
                             (position #\; (getf headers :set-cookie)))))))
      (expect (equal '(303 "/" "theme=dark") (toggle)))
      (expect (equal '(303 "/bible/john-3-16?query=x" "theme=auto")
                     (toggle "cookie" "theme=dark"
                             "referer" "https://www.bhw.name/bible/john-3-16?query=x")))
      (expect (equal '(303 "/" "theme=light") (toggle "cookie" "theme=auto" "referer" "javascript:alert(1)")))
      (expect (equal "/x" (second (toggle "referer" "https://elsewhere.example/x")))
              "a foreign page's path is taken as a path here"))))

;; A static HTML file is given the theme the way a page made here states it.
(deftest theme-injection (:suite main)
  (let ((html "<!DOCTYPE html>
<HTML lang=\"en\"><head><title>x</title></head><body><p>&lt;html&gt; </head></p></body></html>"))
    (expect (string= "<!DOCTYPE html>
<HTML data-theme-pref=\"light\" lang=\"en\"><head><title>x</title></head><body><p>&lt;html&gt; </head></p></body></html>"
                     (layout:inject-theme html "light")))
    (expect (search "<link rel=\"stylesheet\" href=\"/assets/dark.css\"></head><body>"
                    (layout:inject-theme html "dark")))
    (expect (search "media=\"(prefers-color-scheme: dark)\"></head><body>"
                    (layout:inject-theme html "auto")))))

;; The greeting's characters share keyframes by how long they stay, and the
;; slideshow opens on its first slide.
(deftest index-animations (:suite main)
  (multiple-value-bind (html css)
      (bhw/site/pages::typewriter '("Hi" "Yo!") :per-character 1/10 :hold 1/2 :pause 1)
    (expect (search "<span class=\"greeting-static\">Hi</span>" html))
    (expect (= 5 (count-if (lambda (i) (string= "<span style" html :start2 i :end2 (min (length html) (+ i 11))))
                           (loop for i below (length html) collect i))))
    ;; Hi: H shows 0.0-0.7, i 0.1-0.7; Yo!: Y 0.7-2.5, o 0.8-2.5, ! 0.9-2.5.
    (expect (search "animation: none 2.50s" css))
    (dolist (window '("tw60 " "tw70 " "tw160 " "tw170 " "tw180 "))
      (expect (search (format nil "@keyframes ~A" window) css) window)))
  (multiple-value-bind (html css) (bhw/site/pages::slideshow)
    (expect (search "animation-delay:-1s" html))
    (expect (search "animation: slide 36s" css))))

;; If-None-Match is compared weakly, and may list several tags.
(deftest etag-matching (:suite main)
  (let ((etag "\"0123abcd\""))
    (expect (main::etag-matches-p "\"0123abcd\"" etag))
    (expect (main::etag-matches-p "W/\"0123abcd\"" etag))
    (expect (main::etag-matches-p "\"x\", W/\"0123abcd\"" etag))
    (expect (main::etag-matches-p " * " etag))
    (expect (not (main::etag-matches-p "\"0123abce\"" etag)))
    (expect (not (main::etag-matches-p "0123abcd" etag)))
    (expect (not (main::etag-matches-p "" etag)))))

;; A file's tag follows its contents, not its name.
(deftest file-etags (:suite main)
  (uiop:with-temporary-file (:pathname a :stream out :direction :output)
    (write-string "body { color: red; }" out)
    (finish-output out)
    (uiop:with-temporary-file (:pathname b :stream out :direction :output)
      (write-string "body { color: red; }" out)
      (finish-output out)
      (let ((tag (main::file-etag a)))
        (expect (cl-ppcre:scan "^\"[0-9a-f]{32}\"$" tag))
        (expect (string= tag (main::file-etag b)))
        (with-open-file (out b :direction :output :if-exists :supersede)
          (write-string "body { color: blue; }" out))
        (expect (not (string= tag (main::file-etag b))))))))

;; graph-db spells a stored symbol with its package's name, and the stores on
;; the VPS were written before the 2026-11-12 rename: these are records of
;; their type registry (system/type-registry.log), which it reads with READ.
(deftest stores-written-before-the-rename (:suite main)
  (dolist (record '("(:SYMBOL PROJECT-ISIDORE/BIBLE/DATABASE:BIBLE-METADATA :PARENT :VERTEX :ID 1)"
                    "(:SYMBOL PROJECT-ISIDORE/BIBLE/DATABASE:BIBLE :PARENT :VERTEX :ID 2)"
                    "(:SYMBOL PROJECT-ISIDORE/SLACK-BOT/DATABASE:SLACK-SUBSCRIPTION :PARENT :VERTEX :ID 3)"
                    "(:SYMBOL PROJECT-ISIDORE/SLACK-BOT/DATABASE:SLACK-IDENTITY :PARENT :VERTEX :ID 4)"))
    (let ((symbol (getf (read-from-string record) :symbol)))
      (expect (member (package-name (symbol-package symbol))
                      '("BHW/BIBLE/DATABASE" "BHW/SLACK-BOT/DATABASE") :test #'string=)
              record))))

;; The application starts and stops cleanly, under a data root of its own,
;; and serves no file of the checkout outside assets/.  Port 8293, as 8080 is the
;; production server's.
(deftest can-app-init-and-exit (:suite main)
    (with-temp-data-root ()
      (expect (main:initialize-application :port 8293))
      (unwind-protect
           (progn
             (expect (= 200 (http-status 8293 "GET /assets/global.css HTTP/1.0")))
             ;; CLOG's own file, which its boot page loads
             (expect (= 200 (http-status 8293 "GET /js/boot.js HTTP/1.0")))
             (expect (= 404 (http-status 8293 "GET /js/jquery.min.js HTTP/1.0")) "no jQuery")
             ;; The presenter: its pages, its stylesheet, and no waiting
             ;; image where the data root has none.
             (dolist (path '("/plp" "/plp/console/AB12CD" "/plp/screen/AB12CD"
                             "/assets/plp.css"
                             ;; the grocery list, and what its shopping page
                             ;; goes on with
                             "/grocery" "/grocery/for/BW" "/grocery/check"
                             "/grocery/shop/BW" "/grocery/items" "/grocery/print/blank"
                             "/grocery/past/1" "/assets/grocery.css" "/grocery-list.json"
                             "/clog-worker.js" "/clog-worker-grocery.js"))
               (expect (= 200 (http-status 8293 (format nil "GET ~A HTTP/1.0" path))) path))
             (expect (= 404 (http-status 8293 "GET /plp-images/chapel.jpg HTTP/1.0")))
             ;; No static root: the checkout's files outside assets/ are not served.
             (dolist (path '("/guix.scm" "/clog.asd" "/bhw.asd" "/README.org"))
               (expect (= 404 (http-status 8293 (format nil "GET ~A HTTP/1.0" path))) path))
             ;; and its websocket, which answers a version it does not
             ;; speak without opening a session
             (expect (= 426 (http-status 8293 "GET /clog HTTP/1.1" "Host: localhost"
                                         "Upgrade: websocket" "Connection: Upgrade"
                                         "Sec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ=="
                                         "Sec-WebSocket-Version: 8")))
             ;; Without the guard each of these is a file outside the static
             ;; root: an absolute path (this system's own .asd), the home
             ;; directory, and the checkout's .gitignore.
             (dolist (path (list (format nil "/~A" (namestring
                                                    (asdf:system-relative-pathname
                                                     :bhw "bhw.asd")))
                                 "/%2Fetc/passwd"
                                 "/~/.profile"
                                 "/.gitignore"))
               (expect (= 400 (http-status 8293 (format nil "GET ~A HTTP/1.0" path))) path))
             ;; CLOG would make a string of this many characters and exhaust
             ;; the heap, taking the process down with it.
             (expect (= 413 (http-status 8293 "POST /about HTTP/1.0"
                                         "Content-Type: application/x-www-form-urlencoded"
                                         "Content-Length: 1000000000000")))
             (expect (= 200 (http-status 8293 "GET /assets/global.css HTTP/1.0")))
             (expect (= 303 (http-status 8293 "POST /theme HTTP/1.0" "Content-Length: 0")))
             ;; a static HTML file is sent in the reader's theme
             (multiple-value-bind (status headers)
                 (http-get 8293 "/assets/blog/archive.html" "Cookie: theme=dark")
               (expect (= 200 status))
               (expect (equal "Cookie" (cdr (assoc "vary" headers :test #'string=))))
               (let ((etag (cdr (assoc "etag" headers :test #'string=))))
                 (expect (cl-ppcre:scan "^\"[0-9a-f]{32}-dark\"$" etag))
                 (expect (= 304 (http-get 8293 "/assets/blog/archive.html" "Cookie: theme=dark"
                                          (format nil "If-None-Match: ~A" etag))))
                 (expect (= 200 (http-get 8293 "/assets/blog/archive.html"
                                          (format nil "If-None-Match: ~A" etag)))
                         "another theme is another entity")))
             ;; a file is revalidated by its ETag, never by its 1970 write date
             (let ((length (with-open-file (in (asdf:system-relative-pathname
                                                :bhw "assets/global.css")
                                               :element-type '(unsigned-byte 8))
                             (file-length in))))
               (multiple-value-bind (status headers body)
                   (http-get 8293 "/assets/global.css"
                             "If-Modified-Since: Thu, 01 Jan 1970 00:00:01 GMT")
                 (expect (= 200 status))
                 (expect (= length body))
                 (expect (equal "no-cache" (cdr (assoc "cache-control" headers :test #'string=))))
                 (expect (not (assoc "last-modified" headers :test #'string=)))
                 (expect (cl-ppcre:scan "^text/css" (cdr (assoc "content-type" headers
                                                                :test #'string=))))
                 (let ((etag (cdr (assoc "etag" headers :test #'string=))))
                   (expect (stringp etag))
                   (dolist (tag (list etag (format nil "W/~A" etag)))
                     (multiple-value-bind (status headers body)
                         (http-get 8293 "/assets/global.css"
                                   (format nil "If-None-Match: ~A" tag)
                                   "If-Modified-Since: Thu, 01 Jan 1970 00:00:01 GMT")
                       (expect (= 304 status) tag)
                       (expect (= 0 body) tag)
                       (expect (equal etag (cdr (assoc "etag" headers :test #'string=))))
                       (expect (cl-ppcre:scan "^text/css" (cdr (assoc "content-type" headers
                                                                      :test #'string=))))
                       (expect (not (assoc "transfer-encoding" headers :test #'string=)))))
                   (multiple-value-bind (status headers body)
                       (http-get 8293 "/assets/global.css" "If-None-Match: \"stale\"")
                     (declare (ignore headers))
                     (expect (= 200 status))
                     (expect (= length body)))))))
        (expect (main:terminate-application)))))
