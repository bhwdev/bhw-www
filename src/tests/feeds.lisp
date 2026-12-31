;;;; SPDX-FileCopyrightText: 2026  Ben H. W.<foss@bhw.name>
;;;; SPDX-License-Identifier: AGPL-3.0-or-later

(uiop:define-package #:bhw/tests/feeds
  (:use #:common-lisp)
  (:import-from #:cl-base64)
  (:import-from #:cl-falsify #:defsuite #:deftest #:defexperiment #:expect #:expect-equal
                #:expect-signals #:with-factors #:one-of)
  (:import-from #:cl-ppcre)
  (:import-from #:bhw/tests/test-utils #:with-temp-data-root #:with-mocked-functions)
  (:local-nicknames (#:subs #:bhw/feeds/subscriptions)
                    (#:feed #:bhw/feeds/feed)
                    (#:mail #:bhw/feeds/mail)
                    (#:db #:bhw/feeds/database)
                    (#:poller #:bhw/feeds/poller))
  (:export #:header
           #:decoded-header
           #:message-html)
  (:documentation
   "Tests for the feeds: the list, the three formats, an item's message, the
Maildir, and what a poll delivers.  No test uses the network: the poller's FETCH
answers from a table."))

(in-package #:bhw/tests/feeds)

(defsuite feeds)

(defun octets (string &optional (format :utf-8))
  (sb-ext:string-to-octets string :external-format format))

;;; The list

(deftest the-list-of-feeds (:suite feeds)
  (let ((subscriptions (subs:parse-subscriptions
                        ";; Comments are not entries.
(group \"News\" (news)
  (feed \"http://example.org/a?x=1&y=2\" \"The A\")
  ;; \"https://example.org/commented-out\"
  )
(group \"Science & Technology\" (sci)
  \"https://example.org/b.xml\"
  (group \"Emacs\" (emacs sci)
    (feed \"https://example.org/c.xml\"))
  \"https://example.org/a-b:c.xml\")
(group \"AC/DC\" ()
  (feed \"https://example.org/d\" \"\"))
\"https://example.org/b.xml\"
\"https://example.org/e\"
")))
    (expect-equal '(("http://example.org/a?x=1&y=2" "The A" ("news"))
                    ("https://example.org/b.xml" nil ("sci"))
                    ("https://example.org/c.xml" nil ("sci" "emacs"))
                    ("https://example.org/a-b:c.xml" nil ("sci"))
                    ("https://example.org/d" nil ())
                    ("https://example.org/e" nil ()))
                  (loop for s in subscriptions
                        collect (list (subs:subscription-url s) (subs:subscription-title s)
                                      (subs:subscription-tags s))))))

(deftest lists-that-do-not-read (:suite feeds)
  ;; A paren missing, one too many; no tags; a title not a string; not an
  ;; entry; a feed only #. would make, which is not evaluated.
  (dolist (text '("(group \"News\" (news)
  \"http://example.org/a\""
                  "(group \"News\" (news) \"http://example.org/a\"))"
                  "(group \"News\" \"http://example.org/a\")"
                  "(feed \"http://example.org/a\" title)"
                  "(group \"News\" (news) 42)"
                  "#.\"http://example.org/a\""))
    (expect-signals error (subs:parse-subscriptions text))))

;;; Feeds

(defun parse (string &rest options)
  (apply #'feed:parse-feed (octets string) :url "https://example.org/blog/feed.xml" options))

(defun only-item (string)
  (first (feed:feed-items (parse string))))

(defparameter *rss*
  "
<?xml version=\"1.0\"?><?xml-stylesheet href=\"x.xsl\"?>
<rss version=\"2.0\" xmlns:content=\"c\" xmlns:dc=\"d\"><channel>
<title>Bread &amp;amp; Salt</title><link>https://example.org/blog/</link>
<atom:link rel=\"self\" href=\"https://example.org/wrong\"/>
<item><title>Two</title><link> /blog/two?a=1&amp;b=2 </link><guid isPermaLink=\"false\">tag:2</guid>
 <description>short</description><content:encoded><![CDATA[<p>Long <b>text</b></p>]]></content:encoded>
 <dc:creator>Ann</dc:creator><pubDate>Sat, 19 Dec 2026 01:02:03 -0500</pubDate>
 <enclosure url=\"https://example.org/two.mp3?t=1\" length=\"44100000\" type=\"audio/mpeg\"/></item>
<item><title>One</title><guid>https://example.org/one</guid><author>bob@example.org (Bob &amp; Co)</author>
 <description>&lt;p&gt;Plain&lt;/p&gt;</description></item>
</channel></rss>"
  "RSS 2.0, after a blank line, as one feed has it.")

(deftest rss-2-0 (:suite feeds)
  (let* ((feed (parse *rss*))
         (two (first (feed:feed-items feed)))
         (one (second (feed:feed-items feed))))
    (expect-equal "Bread & Salt" (feed:feed-title feed))
    (expect (= 2 (length (feed:feed-items feed))))
    (expect-equal "tag:2" (feed:item-id two))
    (expect-equal "https://example.org/blog/two?a=1&b=2" (feed:item-link two))
    (expect-equal "<p>Long <b>text</b></p>" (feed:item-content two))
    (expect-equal "Ann" (feed:item-author two))
    (expect (= (encode-universal-time 3 2 6 19 12 2026 0) (feed:item-date two)))
    (expect-equal '(("https://example.org/two.mp3?t=1" "audio/mpeg" 44100000))
                  (feed:item-enclosures two))
    ;; a guid that does not say otherwise is the link
    (expect-equal "https://example.org/one" (feed:item-link one))
    (expect-equal "Bob & Co" (feed:item-author one))
    (expect-equal "<p>Plain</p>" (feed:item-content one))
    (expect (null (feed:item-date one)))))

(deftest rss-1-0 (:suite feeds)
  (let ((item (only-item "<?xml version=\"1.0\"?><rdf:RDF xmlns:rdf=\"r\">
<channel rdf:about=\"x\"><title>V</title><link>http://example.org/</link></channel>
<item rdf:about=\"http://example.org/1\"><title>T</title><link>http://example.org/1.html</link>
<dc:date>2019-11-22T14:23:43-05:00</dc:date></item></rdf:RDF>")))
    (expect-equal "http://example.org/1" (feed:item-id item))
    (expect-equal "http://example.org/1.html" (feed:item-link item))
    (expect (= (encode-universal-time 43 23 19 22 11 2019 0) (feed:item-date item)))))

(deftest atom-1-0 (:suite feeds)
  (let* ((feed (parse "<?xml version=\"1.0\"?><feed xmlns=\"a\" xml:base=\"https://example.org/\">
<title type=\"html\">null &amp;amp; void</title><author><name>Ann</name></author>
<entry><id>tag:1</id><title type=\"html\">H&lt;sub&gt;2&lt;/sub&gt;O &amp;lt;T&amp;gt;</title>
 <link rel=\"self\" href=\"/self\"/><link href=\"posts/1\"/>
 <link rel=\"enclosure\" href=\"/1.ogg\" type=\"audio/ogg\"/>
 <updated>2026-12-19T00:00:00Z</updated><published>2026-12-18T10:00:00.25+01:00</published>
 <content type=\"xhtml\"><div xmlns=\"x\"><p title=\"a&amp;b\">one<br/>two &lt;</p></div></content></entry>
<entry><id>tag:2</id><title>Vec&lt;T&gt;</title><author><name>Bob</name></author>
 <summary>a &lt; b
see https://example.org/x?a=1&amp;b=2.</summary></entry>
<entry><id>tag:3</id><title>Video</title><media:group><media:thumbnail url=\"https://example.org/t.jpg\"/>
 <media:description>Words</media:description></media:group></entry></feed>"))
         (items (feed:feed-items feed)))
    (expect-equal "null & void" (feed:feed-title feed))
    (destructuring-bind (one two three) items
      (expect-equal "H2O <T>" (feed:item-title one))
      (expect-equal "https://example.org/posts/1" (feed:item-link one))
      (expect-equal '(("https://example.org/1.ogg" "audio/ogg" nil)) (feed:item-enclosures one))
      (expect-equal "Ann" (feed:item-author one))
      (expect (= (encode-universal-time 0 0 9 18 12 2026 0) (feed:item-date one)))
      (expect-equal "<div xmlns=\"x\"><p title=\"a&amp;b\">one<br/>two &lt;</p></div>"
                    (feed:item-content one))
      (expect-equal "Vec<T>" (feed:item-title two))
      (expect-equal "Bob" (feed:item-author two))
      (expect-equal (format nil "a &lt; b<br>~%see <a href=\"https://example.org/x?a=1&amp;b=2\">https://example.org/x?a=1&amp;b=2</a>.")
                    (feed:item-content two))
      (expect (search "<img src=\"https://example.org/t.jpg\">" (feed:item-content three)))
      (expect (search "<p>Words</p>" (feed:item-content three))))))

(deftest links-in-plain-text (:suite feeds)
  (flet ((link (url) (format nil "<a href=\"~A\">~:*~A</a>" url)))
    (loop for (text html)
            in `(("see \"https://example.com/a\" now"
                  ,(format nil "see &quot;~A&quot; now" (link "https://example.com/a")))
                 ("'https://example.com/a', <https://example.com/b>"
                  ,(format nil "&#39;~A&#39;, &lt;~A&gt;"
                           (link "https://example.com/a") (link "https://example.com/b")))
                 ("(https://example.com/a?b=1&c=2)."
                  ,(format nil "(~A)." (link "https://example.com/a?b=1&amp;c=2")))
                 (,(format nil "https://a.example/~C~%<b>" #\Return)
                  ,(format nil "~A<br>~%&lt;b&gt;" (link "https://a.example/")))
                 ("no link & none" "no link &amp; none")
                 ("" ""))
          do (expect-equal html (feed::text-html text) :description text))))

(deftest relative-urls (:suite feeds)
  (loop for (url absolute)
          in '(("a b.html" "https://x.org/d/a%20b.html")
               ("a%20b.html" "https://x.org/d/a%20b.html")
               ("/été.mp3?q=1&r=a b" "https://x.org/%C3%A9t%C3%A9.mp3?q=1&r=a%20b")
               ("%C3%A9t%C3%A9.mp3" "https://x.org/d/%C3%A9t%C3%A9.mp3")
               ("a%26b/100%" "https://x.org/d/a%26b/100%25")
               ("a[1]|\"2\".mp3" "https://x.org/d/a%5B1%5D%7C%222%22.mp3")
               ("../e#f g" "https://x.org/e#f%20g")
               ("//y.org/a b" "https://y.org/a%20b")
               ;; an absolute one is left as it is
               ("https://y.org/a b" "https://y.org/a b"))
        do (expect-equal absolute (feed::resolve url "https://x.org/d/index.html")
                         :description url))
  (expect-equal "https://x.org/a%20b/c" (feed::resolve "c" "https://x.org/a b/"))
  (expect-equal nil (feed::resolve "a b" nil)))

(deftest what-is-no-feed (:suite feeds)
  (dolist (text '("<!DOCTYPE html><html><head><title>503</title></head></html>" "" "not XML" "<opml/>"))
    (expect-signals error (parse text)))
  ;; a feed without items is a feed
  (expect-equal '() (feed:feed-items (parse "<rss><channel><title>x</title></channel></rss>"))))

(deftest deep-nesting-ends (:suite feeds)
  ;; It exhausts the stack, which POLL-FEED handles as any failure.
  (expect (handler-case
              (sb-ext:with-timeout 20
                (parse (format nil "<rss>~A" (apply #'concatenate 'string
                                                    (make-list 200000 :initial-element "<a>"))))
                t)
            (sb-ext:timeout () nil)
            (serious-condition () t))))

(defexperiment encodings (:suite feeds)
  (with-factors ((case (one-of '((:utf-8 "" nil)
                                 (:utf-8 "" "UTF-8")
                                 (:latin-1 "encoding='ISO-8859-1'" nil)
                                 (:latin-1 "" "iso-8859-1")
                                 ;; the header is believed before the document
                                 (:utf-8 "encoding=\"windows-1252\"" "utf-8")
                                 ;; a charset nobody has is none
                                 (:utf-8 "encoding='utf-8'" "x-unknown")))))
    (destructuring-bind (format declaration charset) case
      (let ((feed (feed:parse-feed
                   (octets (format nil "<?xml version='1.0' ~A?><rss><channel><title>Marín</title></channel></rss>"
                                   declaration)
                           format)
                   :charset charset)))
        (expect-equal "Marín" (feed:feed-title feed))))))

(deftest text-that-is-not-what-it-says (:suite feeds)
  ;; windows-1252's quotes in a document that says Latin-1
  (expect-equal "a’s"
                (feed:feed-title (feed:parse-feed
                                  (concatenate '(vector (unsigned-byte 8))
                                               (octets "<?xml version='1.0' encoding='iso-8859-1'?><rss><channel><title>a")
                                               #(#x92)
                                               (octets "s</title></channel></rss>")))))
  ;; a stray octet is U+FFFD, not an error
  (expect-equal (format nil "a~Cb" (code-char #xFFFD))
                (feed:feed-title (feed:parse-feed
                                  (concatenate '(vector (unsigned-byte 8))
                                               (octets "<rss><channel><title>a")
                                               #(#xFF)
                                               (octets "b</title></channel></rss>"))))))

(deftest dates (:suite feeds)
  (loop for (text . time) in '(("Sat, 19 Dec 2026 06:02:03 +0000" 3 2 6 19 12 2026)
                               ("Sat, 19 Dec 2026 06:02:03 GMT" 3 2 6 19 12 2026)
                               ("19 Dec 26 01:02 EST" 0 2 6 19 12 2026)
                               ("Mon, 27 Apr 2015 00:00 MST" 0 0 7 27 4 2015)
                               ("Sat, 5 December 2026 06:02:03 Z" 3 2 6 5 12 2026)
                               ("Sat, 19 Dec 2026" 0 0 0 19 12 2026)
                               ("2026-12-19T06:02:03Z" 3 2 6 19 12 2026)
                               ("2026-12-19T06:02:60.5Z" 59 2 6 19 12 2026)
                               ("2026-12-19T01:32:03-04:30" 3 2 6 19 12 2026)
                               ("2026-12-19" 0 0 0 19 12 2026)
                               ("2024-02-29T00:00:00Z" 0 0 0 29 2 2024))
        do (expect (eql (apply #'encode-universal-time (append time '(0)))
                        (feed:parse-date text))
                   text))
  (dolist (text '(nil "" "yesterday" "2026-13-01" "2026-02-29T00:00:00Z" "31 Foo 2026 00:00:00 GMT"
                  "Sat, 19 Dec 2026 25:00:00 GMT" "1970-01-01T00:00:00Z" "2026-12-32"))
    (expect (or (null (feed:parse-date text))
                ;; a time it cannot read leaves the day
                (and (stringp text) (search "25:00" text)))
            text)))

;;; Messages

(defun message-text (octets)
  (map 'string #'code-char octets))

(defun header (message name)
  "The value of the header NAME in MESSAGE, a string, unfolded, or NIL."
  (cl-ppcre:register-groups-bind (value)
      ((format nil "(?ms)^~A: (.*?)\\n(?![ \\t])" name)
       (subseq message 0 (1+ (search (format nil "~%~%") message))))
    (cl-ppcre:regex-replace-all "\\n([ \\t])" value "\\1")))

(defun decoded-header (message name)
  "As HEADER, its encoded words decoded, as RFC 2047 has a reader do."
  (let ((value (header message name)))
    (when value
      (with-output-to-string (out)
        (let ((end 0) (after-word nil))
          (cl-ppcre:do-matches (from to "=\\?utf-8\\?B\\?[A-Za-z0-9+/=]*\\?=" value)
            (let ((between (subseq value end from)))
              (unless (and after-word (string= "" (string-trim " " between)))
                (write-string between out)))
            (write-string (sb-ext:octets-to-string
                           (cl-base64:base64-string-to-usb8-array (subseq value (+ from 10) (- to 2)))
                           :external-format :utf-8)
                          out)
            (setf end to after-word t))
          (write-string (subseq value end) out))))))

(defun message-html (message)
  "The HTML of MESSAGE, a string."
  (sb-ext:octets-to-string
   (cl-base64:base64-string-to-usb8-array
    (subseq message (+ 2 (search (format nil "~%~%") message))))
   :external-format :utf-8))

(deftest an-items-message (:suite feeds)
  (let* ((item (first (feed:feed-items (parse *rss*))))
         (message (message-text (mail:item-message item :key "abc" :from "Bread & Salt"
                                                        :feed-url "https://example.org/feed.xml"
                                                        :tags '("news" "gbl")
                                                        :date (feed:item-date item))))
         (html (message-html message)))
    (expect-equal "\"Bread & Salt\" <bread-salt@feeds.invalid>" (header message "From"))
    (expect-equal "Two" (header message "Subject"))
    (expect-equal "Sat, 19 Dec 2026 06:02:03 +0000" (header message "Date"))
    (expect-equal "<abc@feeds.invalid>" (header message "Message-ID"))
    (expect-equal "<https://example.org/blog/two?a=1&b=2>" (header message "Archived-At"))
    (expect-equal "https://example.org/feed.xml" (header message "X-Feed-URL"))
    (expect-equal "news, gbl" (header message "Keywords"))
    ;; the link, the author, the enclosure, the content
    (expect (search "<base href=\"https://example.org/blog/two?a=1&amp;b=2\">" html))
    (expect (search "By Ann" html))
    (expect (search "<a href=\"https://example.org/two.mp3?t=1\">two.mp3</a> (audio/mpeg, 44 MB)" html))
    (expect (search "<p>Long <b>text</b></p>" html)))
  ;; an item with nothing still has a subject, and one without a title its words
  (flet ((subject (&rest item)
           (decoded-header (message-text (mail:item-message (apply #'feed:make-item item)
                                                            :key "k" :from "" :date 0))
                           "Subject")))
    (expect-equal "(no title)" (subject))
    (expect-equal "Hello there" (subject :content "<p>Hello <i>there</i></p>"))
    (expect-equal "Crème brûlée — été 🎄" (subject :title "Crème brûlée — été 🎄"))
    ;; no header of its own can be put in
    (expect-equal "a Bcc: x@example.org" (subject :title (format nil "a~C~%Bcc: x@example.org" #\Return)))))

;;; The Maildir

(defun names (maildir directory)
  (mapcar (lambda (file) (subseq (uiop:native-namestring file)
                                 (length (uiop:native-namestring
                                          (uiop:subpathname maildir directory)))))
          (uiop:directory-files (uiop:subpathname maildir directory))))

(deftest delivery (:suite feeds)
  (with-temp-data-root (root)
    (let* ((maildir (uiop:subpathname root "maildir/"))
           (file (mail:deliver maildir "aa" (octets "one"))))
      (mail:deliver maildir "bb" (octets "read") :flags "S")
      (expect (cl-ppcre:scan "/new/\\d+_\\d+\\.aa\\.feeds$" file))
      (expect (cl-ppcre:scan "^\\d+_\\d+\\.bb\\.feeds:2,S$" (first (names maildir "cur/"))))
      (expect-equal '() (names maildir "tmp/"))
      (expect-equal file (mail:find-message maildir "aa"))
      (expect (null (mail:find-message maildir "a")))
      ;; replaced, it keeps its place and flags, and the old one goes
      (expect (mail:replace-message maildir "bb" (octets "read again")))
      (expect (= 1 (length (names maildir "cur/"))))
      (expect-equal "S" (nth-value 2 (mail:find-message maildir "bb")))
      (expect-equal "read again"
                    (uiop:read-file-string
                     (uiop:parse-native-namestring (mail:find-message maildir "bb"))))
      ;; what is gone, or marked deleted, is not brought back
      (expect (null (mail:replace-message maildir "cc" (octets "x"))))
      (mail:deliver maildir "dd" (octets "x") :flags "ST")
      (expect (null (mail:replace-message maildir "dd" (octets "y"))))
      ;; deleting is idempotent
      (mail:delete-message file)
      (mail:delete-message file)
      (expect-equal '() (names maildir "new/")))))

;;; Polls

(defvar *site* nil
  "What FETCH answers: a function of the URL and the request's headers, to a
list of its values.")

(defun rss (&rest items)
  "The octets of an RSS feed of ITEMS, plists of :ID, :TITLE, :TEXT and :DATE."
  (octets (format nil "<rss><channel><title>Site</title>~{~A~}</channel></rss>"
                  (loop for item in items
                        collect (destructuring-bind (&key id (title "T") (text "") date) item
                                  (format nil "<item><guid>~A</guid><title>~A</title><description>~A</description>~@[<pubDate>~A</pubDate>~]</item>"
                                          id title text date))))))

(defmacro with-feeds ((maildir) &body body)
  "BODY, in a data root of its own with the feeds' store open and FETCH
answering from *SITE*, MAILDIR being the Maildir."
  `(with-temp-data-root ()
     (let ((*site* nil)
           (*error-output* (make-broadcast-stream))
           (,maildir (poller:maildir)))
       (declare (ignorable ,maildir))
       (with-mocked-functions ((bhw/http:fetch
                                (lambda (url &key headers &allow-other-keys)
                                  (apply #'values (funcall *site* url headers)))))
         (db:open-database)
         (unwind-protect (progn ,@body)
           (db:close-database))))))

(defparameter *url* "https://example.org/feed")

(defun poll (&optional (now (get-universal-time)))
  "Poll the feed at *URL*; how many items were new and updated."
  (multiple-value-list
   (poller:poll-feed (subs:make-subscription :url *url* :tags '("news")) now)))

(defun serve (&rest items)
  (setf *site* (lambda (url headers)
                 (declare (ignore url headers))
                 (list (apply #'rss items) 200 '()))))

(deftest an-item-is-delivered-once (:suite feeds)
  (with-feeds (maildir)
    (serve '(:id "2") '(:id "1"))
    (expect-equal '(2 0) (poll))
    (expect-equal '(0 0) (poll))
    (serve '(:id "3") '(:id "2") '(:id "1"))
    (expect-equal '(1 0) (poll))
    (expect (= 3 (length (names maildir "new/"))))
    ;; also after its message is gone
    (mapc (lambda (file) (uiop:delete-file-if-exists file))
          (uiop:directory-files (uiop:subpathname maildir "new/")))
    (expect-equal '(0 0) (poll))
    ;; and when the feed moves to https
    (let ((*url* "http://example.org/feed"))
      (expect-equal '(0 0) (poll)))))

(deftest an-update-replaces-the-message (:suite feeds)
  (with-feeds (maildir)
    (serve '(:id "1" :text "old") '(:id "2" :text "deleted"))
    (poll)
    ;; read 1 as Dovecot would mark it, and delete 2
    (dolist (file (uiop:directory-files (uiop:subpathname maildir "new/")))
      (let ((native (uiop:native-namestring file)))
        (if (search "old" (message-html (uiop:read-file-string file)))
            (sb-posix:rename native (format nil "~A:2,FS"
                                            (cl-ppcre:regex-replace "/new/" native "/cur/")))
            (sb-posix:unlink native))))
    (serve '(:id "1" :text "corrected") '(:id "2" :text "deleted, corrected"))
    (expect-equal '(0 1) (poll))
    (expect-equal '() (names maildir "new/"))
    (destructuring-bind (name) (names maildir "cur/")
      (expect (cl-ppcre:scan ":2,FS$" name))
      (expect (search "corrected"
                      (message-html (uiop:read-file-string
                                     (first (uiop:directory-files
                                             (uiop:subpathname maildir "cur/"))))))))
    ;; new markup around the same words is no update
    (serve '(:id "1" :text "&lt;img src='x?token=99'&gt;corrected") '(:id "2" :text "deleted, corrected"))
    (expect-equal '(0 0) (poll))))

(deftest two-items-under-one-id (:suite feeds)
  (with-feeds (maildir)
    (serve '(:id "1" :text "first") '(:id "1" :text "second"))
    (expect-equal '(1 0) (poll))
    (expect-equal '(0 0) (poll))
    (expect (= 1 (length (names maildir "new/"))))))

(deftest a-first-polls-old-items-arrive-read (:suite feeds)
  (let ((now (encode-universal-time 0 0 0 19 12 2026 0)))
    (with-feeds (maildir)
      (serve '(:id "3") '(:id "2" :date "18 Dec 2026 00:00:00 GMT")
             '(:id "1" :date "18 Dec 2025 00:00:00 GMT"))
      (expect-equal '(3 0) (poll now))
      (expect (= 2 (length (names maildir "new/"))))
      (expect (= 1 (length (names maildir "cur/"))))
      ;; later, an item is new whatever its date
      (serve '(:id "0" :date "18 Dec 2024 00:00:00 GMT"))
      (expect-equal '(1 0) (poll now))
      (expect (= 3 (length (names maildir "new/")))))))

(deftest an-unchanged-feed-is-not-read (:suite feeds)
  (with-feeds (maildir)
    (let ((asked '()))
      (setf *site* (lambda (url headers)
                     (declare (ignore url))
                     (push headers asked)
                     (if (equal "\"v1\"" (cdr (assoc "If-None-Match" headers :test #'string=)))
                         (list nil 304 '())
                         (list (rss '(:id "1")) 200
                               '((:etag . "\"v1\"") (:last-modified . "Fri, 18 Dec 2026 00:00:00 GMT"))))))
      (expect-equal '(1 0) (poll))
      (expect-equal '(0 0) (poll))
      ;; what a 304 does not repeat is kept
      (expect-equal '(0 0) (poll))
      (expect-equal '(nil
                      (("If-None-Match" . "\"v1\"")
                       ("If-Modified-Since" . "Fri, 18 Dec 2026 00:00:00 GMT"))
                      (("If-None-Match" . "\"v1\"")
                       ("If-Modified-Since" . "Fri, 18 Dec 2026 00:00:00 GMT")))
                    (reverse asked)))))

(deftest an-item-that-cannot-be-delivered (:suite feeds)
  (with-feeds (maildir)
    (setf *site* (lambda (url headers)
                   (declare (ignore url headers))
                   (list (rss '(:id "2" :title "bad") '(:id "1")) 200 '((:etag . "\"v1\"")))))
    (let ((item-message #'mail:item-message))
      (with-mocked-functions ((mail:item-message
                               (lambda (item &rest rest)
                                 (if (equal "bad" (feed:item-title item))
                                     (error "no")
                                     (apply item-message item rest)))))
        ;; the other is delivered, once, and the poll failed
        (expect-equal '(nil) (poll))
        (expect-equal '(nil) (poll))
        (expect (= 1 (length (names maildir "new/"))))
        (expect (null (db:etag-of (db:find-source *url*))) "the next poll reads the feed whole")))
    (expect-equal '(1 0) (poll))))

(deftest an-item-that-cannot-be-recorded (:suite feeds)
  (with-feeds (maildir)
    (serve '(:id "1"))
    (with-mocked-functions ((db:save-entry (lambda (key digest)
                                             (declare (ignore key digest))
                                             (error "the disk is full"))))
      (expect-equal '(nil) (poll))
      ;; or it would arrive again at every poll
      (expect-equal '() (names maildir "new/")))
    (expect-equal '(1 0) (poll))))

(deftest a-failing-feed-is-reported-once (:suite feeds)
  (with-feeds (maildir)
    (setf *site* (lambda (url headers)
                   (declare (ignore headers))
                   (error "GET ~A answered 503" url)))
    (dotimes (i (1- poller::*failures-before-notice*))
      (expect-equal '(nil) (poll)))
    (expect (null (ignore-errors (names maildir "new/"))))
    (dotimes (i 5) (poll))
    (let ((files (uiop:directory-files (uiop:subpathname maildir "new/"))))
      (expect (= 1 (length files)))
      (let ((message (uiop:read-file-string (first files))))
        (expect-equal "\"Feed failing: https://example.org/feed\"" (format nil "~S" (header message "Subject")))
        (expect (search "answered 503" (message-html message)))))
    ;; a stack or heap exhausted is a failure too
    (setf *site* (lambda (url headers)
                   (declare (ignore url headers))
                   (error 'storage-condition)))
    (expect-equal '(nil) (poll))
    ;; it answers again: the first poll that succeeds is still the first
    (serve '(:id "1" :date "18 Dec 2001 00:00:00 GMT"))
    (expect-equal '(1 0) (poll))
    (expect (= 1 (length (names maildir "cur/"))))
    (expect-equal 0 (db:failures-of (db:find-source *url*)))))

(deftest the-sweep (:suite feeds)
  (with-feeds (maildir)
    (let ((poller::*pause* 0)
          (poller::*subscriptions* '())
          (poller::*list-problem* nil)
          (asked '()))
      (setf *site* (lambda (url headers)
                     (declare (ignore headers))
                     (push url asked)
                     (list (rss '(:id "1")) 200 '())))
      ;; no list, no polls
      (poller:poll-feeds)
      (expect-equal '() asked)
      (with-open-file (out (poller:list-file) :direction :output)
        (format out "(group \"F\" () \"https://example.org/a\" \"https://example.org/b\")~%"))
      (poller:poll-feeds)
      (expect-equal '("https://example.org/b" "https://example.org/a") asked)
      ;; polled just now, they are not due
      (poller:poll-feeds)
      (expect (= 2 (length asked)))
      (let ((poller::*interval* 0))
        (poller:poll-feeds))
      (expect (= 4 (length asked)))
      (expect (= 2 (length (names maildir "new/"))))
      ;; a list that does not read: the one before is polled
      (with-open-file (out (poller:list-file) :direction :output :if-exists :supersede)
        (format out "(group \"F\" () \"https://example.org/c\"~%"))
      (let ((poller::*interval* 0))
        (poller:poll-feeds))
      (expect (= 6 (length asked)))
      (expect (not (member "https://example.org/c" asked :test #'string=)))
      (expect (stringp poller::*list-problem*)))))

(deftest a-missing-list-is-reported-once (:suite feeds)
  (with-feeds (maildir)
    (let* ((poller::*pause* 0)
           (poller::*interval* 0)
           (poller::*subscriptions* '())
           (poller::*list-problem* nil)
           (log (make-string-output-stream))
           (*error-output* log))
      (flet ((messages ()
               (remove "Feeds not polled: no list"
                       (mapcar #'uiop:read-file-string
                               (uiop:directory-files (uiop:subpathname maildir "new/")))
                       :key (lambda (message) (header message "Subject"))
                       :test-not #'equal))
             (logged ()
               (length (cl-ppcre:all-matches-as-strings
                        "nothing is polled" (get-output-stream-string log))))
             (write-list ()
               (with-open-file (out (poller:list-file) :direction :output)
                 (format out "~S~%" *url*))))
        (serve '(:id "1"))
        ;; no feed was ever polled: the log alone says it
        (dotimes (i 2) (poller:poll-feeds))
        (expect-equal 1 (logged))
        (expect-equal '() (messages))
        (write-list)
        (poller:poll-feeds)
        (expect (null poller::*list-problem*))
        ;; the list goes
        (delete-file (poller:list-file))
        (dotimes (i 3) (poller:poll-feeds))
        (expect-equal 1 (logged))
        (expect-equal 1 (length (messages)))
        ;; a message of a listed feed, or the laptop does not show it
        (expect-equal *url* (header (first (messages)) "X-Feed-URL"))
        (expect (search "feeds.scm" (message-html (first (messages)))))
        ;; the server starts again: the log says it again, no message does
        (setf poller::*list-problem* nil)
        (poller:poll-feeds)
        (expect-equal 1 (logged))
        (expect-equal 1 (length (messages)))
        ;; the list comes back, and goes again later
        (write-list)
        (poll (+ (get-universal-time) 60))
        (delete-file (poller:list-file))
        (poller:poll-feeds)
        (expect-equal 2 (length (messages)))))))

(deftest the-poller-starts-and-stops (:suite feeds)
  (with-feeds (maildir)
    (poller:start-poller)
    (let ((thread poller::*poller*))
      (poller:start-poller)
      (expect (eq thread poller::*poller*))
      (poller:stop-poller)
      (poller:stop-poller)
      (expect (not (bordeaux-threads:thread-alive-p thread))))))
