;;;; SPDX-FileCopyrightText: 2026  Ben H. W.<foss@bhw.name>
;;;; SPDX-License-Identifier: AGPL-3.0-or-later

(uiop:define-package #:bhw/feeds/feed
  (:use #:common-lisp)
  (:import-from #:cl-ppcre)
  (:import-from #:plump)
  (:import-from #:puri)
  (:import-from #:bhw/site/layout #:escape-html)
  (:export #:parse-feed
           #:feed
           #:feed-title
           #:feed-items
           #:item
           #:make-item
           #:item-id
           #:item-title
           #:item-link
           #:item-author
           #:item-date
           #:item-content
           #:item-enclosures
           #:parse-date
           #:one-line
           #:html-text)
  (:documentation
   "Reading a feed: RSS 2.0 (and its 0.9x), RSS 1.0 and Atom, from the octets a
server sent to a FEED of ITEMs.

Feeds are read as they are, not as they should be, with Plump, which takes
XML that is not well formed: one of those this was written for begins with a
blank line, which an XML parser must refuse.  Elements are known by the
prefixes in common use (content:encoded, dc:date), not by namespace."))

(in-package #:bhw/feeds/feed)

(defstruct feed
  "A feed: its TITLE, as plain text, or NIL, and its ITEMS, in its order."
  title items)

(defstruct item
  "An entry of a feed.  ID is what the feed knows it by, or NIL; TITLE and
AUTHOR are plain text; LINK is a URL; DATE a universal time; CONTENT is HTML;
ENCLOSURES lists (url type octets).  Each may be NIL."
  id title link author date content enclosures)

;;; Characters

(defun charset-format (name)
  "SBCL's external format for the charset NAME, or NIL when it has none.
ISO-8859-1 is read as windows-1252, as browsers do: text that says it is the
first is often the second, which differs only where the first has controls."
  (let ((format (and name (find-symbol (string-upcase name) :keyword))))
    (case format
      ((:iso-8859-1 :latin-1 :latin1 :us-ascii :ascii) :windows-1252)
      (t (and format
              (ignore-errors (sb-ext:octets-to-string
                              (make-array 0 :element-type '(unsigned-byte 8))
                              :external-format format)
                             format))))))

(defun decode-xml (octets charset)
  "OCTETS, an XML document, as a string.  Its encoding is, in this order, what
a byte order mark says, CHARSET, the HTTP header's, what the XML declaration
says, and UTF-8; octets it does not allow become U+FFFD."
  (flet ((marked-p (&rest mark)
           (and (>= (length octets) (length mark))
                (every #'= mark octets))))
    (let* ((head (map 'string #'code-char (subseq octets 0 (min 200 (length octets)))))
           (declared (cl-ppcre:register-groups-bind (name)
                         ("<\\?xml[^>]*\\sencoding\\s*=\\s*[\"']([^\"']+)[\"']" head)
                       name))
           (text (sb-ext:octets-to-string
                  octets
                  :external-format (list (cond ((marked-p #xEF #xBB #xBF) :utf-8)
                                               ((marked-p #xFF #xFE) :utf-16le)
                                               ((marked-p #xFE #xFF) :utf-16be)
                                               ((charset-format charset))
                                               ((charset-format declared))
                                               (t :utf-8))
                                         :replacement (code-char #xFFFD)))))
      (string-left-trim (list (code-char #xFEFF)) text))))

;;; Elements

(defun named-p (node name)
  (and (plump:element-p node) (string-equal name (plump:tag-name node))))

(defun child (node name)
  "The first child element NAME of NODE, or NIL."
  (and node (find-if (lambda (child) (named-p child name)) (plump:children node))))

(defun children (node name)
  "The child elements NAME of NODE."
  (and node (remove-if-not (lambda (child) (named-p child name))
                           (coerce (plump:children node) 'list))))

(defun trim (string)
  "STRING without the white space around it, or NIL when nothing is left."
  (let ((trimmed (string-trim '(#\Space #\Tab #\Newline #\Return #\Page
                                #.(code-char #xA0))
                              (or string ""))))
    (and (plusp (length trimmed)) trimmed)))

(defun child-text (node &rest names)
  "The text of the first of NODE's child elements NAMES that has any, in the
order of NAMES, or NIL."
  (loop for name in names
        thereis (loop for child in (children node name)
                      thereis (trim (plump:text child)))))

(defun attribute (node name)
  (and node (trim (plump:attribute node name))))

;;; HTML

(defun one-line (text)
  "TEXT on one line: each run of white space and controls in it a space, and
none at its ends."
  (flet ((blank-p (char)
           (let ((code (char-code char)))
             (or (<= code 32) (<= 127 code 160) (<= #x2028 code #x2029)))))
    (with-output-to-string (out)
      (loop with between = nil
            with begun = nil
            for char across text
            do (cond ((blank-p char) (setf between begun))
                     (t (when between
                          (write-char #\Space out))
                        (write-char char out)
                        (setf between nil begun t)))))))

(defun html-text (html)
  "The text of HTML, a fragment, on one line: without its tags, its entities
decoded."
  (one-line (plump:decode-entities
             (cl-ppcre:regex-replace-all "(?s)<!--.*?-->|</?[a-zA-Z][^<>]*>" html " "))))

(defun title-text (title)
  "TITLE, an RSS item's, as plain text, or NIL for NIL.  RSS does not say whether a title is
text or HTML, and feeds do both: one that has an entity or a tag of the kind
found in titles is HTML, and any other is left as it is, \"List<T>\" too."
  (and title
       (if (cl-ppcre:scan "(?i)&(?:#\\d+|#x[0-9a-f]+|[a-z]+\\d*);|</?(?:a|abbr|b|br|cite|code|em|i|p|q|s|small|span|strong|sub|sup|tt|u)(?:\\s[^<>]*)?/?>"
                          title)
           (inline-text title)
           (one-line title))))

(defun inline-text (html)
  "As HTML-TEXT, for a line of HTML, whose tags are within words as often as
between them: \"H<sub>2</sub>O\" is H2O."
  (one-line (plump:decode-entities
             (cl-ppcre:regex-replace-all "</?[a-zA-Z][^<>]*>" html ""))))

(defun text-html (text)
  "TEXT, several lines, as HTML that shows them as lines, its URLs as links.
The URLs are found in TEXT as it is, and each piece is escaped as it is
written: in escaped text a quote after a URL reads as more of it."
  (with-output-to-string (out)
    (flet ((write-lines (text)
             (write-string (cl-ppcre:regex-replace-all "\\r?\\n" (escape-html text)
                                                       (format nil "<br>~%"))
                           out)))
      (let ((end 0))
        (cl-ppcre:do-matches (from to "https?://[^\\s<>\"]+[^\\s<>.,;:!?)'\"]" text)
          (write-lines (subseq text end from))
          (format out "<a href=\"~A\">~:*~A</a>" (escape-html (subseq text from to)))
          (setf end to))
        (write-lines (subseq text end))))))

;;; URLs

(defun encode-url (url)
  "URL with each character that a URL may not hold, a space or an é, as the
%XX of its UTF-8 octets.  The %XX it has already are left; a % that begins
none is encoded."
  (cl-ppcre:regex-replace-all
   "%(?![0-9A-Fa-f]{2})|[^%A-Za-z0-9._~:/?#@!$&'()*+,;=-]" url
   (lambda (match)
     (format nil "~{%~2,'0X~}"
             (coerce (sb-ext:string-to-octets match :external-format :utf-8) 'list)))
   :simple-calls t))

(defun resolve (url base)
  "URL, which may be relative to the URL BASE, as an absolute one, or NIL when
it cannot be made one.  One that is absolute is left as it is; a relative one
is encoded first (ENCODE-URL), as PURI refuses a space."
  (cond ((null url) nil)
        ((cl-ppcre:scan "^[a-zA-Z][a-zA-Z0-9+.-]*:" url) url)
        ((null base) nil)
        (t
         ;; PURI decodes each %XX to a character of its own, which makes two
         ;; letters of an é and a separator of a %26: it is shown a
         ;; private-use character in place of %, which no encoded URL has.
         (let ((stand-in (code-char #xE000)))
           (flet ((hidden (url) (substitute stand-in #\% (encode-url url))))
             (ignore-errors
              (substitute #\% stand-in
                          (puri:render-uri
                           (puri:merge-uris (hidden url) (puri:parse-uri (hidden base)))
                           nil))))))))

;;; Dates

(defparameter *zones*
  '(("EST" . -5) ("EDT" . -4) ("CST" . -6) ("CDT" . -5)
    ("MST" . -7) ("MDT" . -6) ("PST" . -8) ("PDT" . -7))
  "The zones RFC 822 names, by their hours from UTC, but for UTC's names.")

(defun zone-seconds (zone)
  "The seconds that ZONE, \"+0100\", \"-05:00\" or a name, is ahead of UTC; 0
when ZONE is NIL or no name RFC 822 has."
  (or (cl-ppcre:register-groups-bind (sign (#'parse-integer hours minutes))
          ("^([+-])(\\d\\d):?(\\d\\d)$" (or zone ""))
        (* (if (string= sign "-") -1 1)
           (+ (* 3600 hours) (* 60 minutes))))
      (* 3600 (or (cdr (assoc zone *zones* :test #'equalp)) 0))))

(defun universal-time (year month day hour minute second zone)
  "The universal time of these, read from a date (HOUR, MINUTE, SECOND and
ZONE may be NIL), or NIL when they are no time, or one before there were
feeds: some date an item they have no date of 1970."
  (let ((hour (or hour 0)) (minute (or minute 0))
        ;; A leap second counts as the one before it.
        (second (min 59 (or second 0))))
    (and (< 1990 year 10000) (<= 1 month 12) (< hour 24) (< minute 60)
         (<= 1 day (if (= month 2)
                       (if (and (zerop (mod year 4))
                                (or (plusp (mod year 100)) (zerop (mod year 400))))
                           29
                           28)
                       (if (member month '(4 6 9 11)) 30 31)))
         (- (encode-universal-time second minute hour day month year 0)
            (zone-seconds zone)))))

(defun parse-date (string)
  "STRING, a date as RFC 822 (RSS's) or RFC 3339 (Atom's) writes it, as a
universal time, or NIL when it is neither.  Forgiving of what feeds leave out
or write differently: the weekday, the seconds, the zone, a two-digit year, a
month's full name."
  (flet ((number (digits) (and digits (parse-integer digits))))
    (and string
         (or (cl-ppcre:register-groups-bind ((#'number year month day hour minute second) zone)
                 ("^\\s*(\\d{4})-(\\d\\d)-(\\d\\d)(?:[Tt ]+(\\d\\d):(\\d\\d)(?::(\\d\\d)(?:[.,]\\d+)?)?\\s*([+-]\\d\\d:?\\d\\d|[A-Za-z]+)?)?\\s*$"
                  string)
               (universal-time year month day hour minute second zone))
             (cl-ppcre:register-groups-bind ((#'number day) month (#'number year hour minute second) zone)
                 ("^\\s*(?:[A-Za-z]+\\.?,?\\s+)?(\\d{1,2})[\\s-]+([A-Za-z]{3})[a-z]*\\.?,?[\\s-]+(\\d{4}|\\d\\d)(?:,?\\s+(\\d{1,2}):(\\d\\d)(?::(\\d\\d))?(?:\\s*([+-]\\d\\d:?\\d\\d|[A-Za-z]+))?)?"
                  string)
               (let ((month (position month '("Jan" "Feb" "Mar" "Apr" "May" "Jun" "Jul"
                                              "Aug" "Sep" "Oct" "Nov" "Dec")
                                      :test #'string-equal)))
                 (and month
                      (universal-time (cond ((>= year 100) year)
                                            ((< year 70) (+ 2000 year))
                                            (t (+ 1900 year)))
                                      (1+ month) day hour minute second zone))))))))

;;; RSS

(defun person-name (author)
  "The name in AUTHOR, an RSS <author>, as plain text: \"ann@example.org (Ann)\"
is Ann."
  (title-text (or (and author
                       (cl-ppcre:register-groups-bind (name)
                           ("^\\S+@\\S+\\s+\\((.+)\\)$" author)
                         name))
                  author)))

(defun rss-item (node base)
  "The ITEM of NODE, an RSS <item> of either family."
  (let* ((guid (child-text node "guid"))
         (id (or guid (attribute node "rdf:about")))
         (link (or (child-text node "link")
                   ;; A guid is a link unless it says otherwise.
                   (and guid
                        (not (equalp "false" (attribute (child node "guid") "isPermaLink")))
                        (cl-ppcre:scan-to-strings "^https?://\\S+$" guid)))))
    (make-item :id id
               :title (title-text (child-text node "title" "dc:title" "itunes:title"))
               :link (resolve link base)
               :author (person-name (child-text node "dc:creator" "author" "itunes:author"))
               :date (parse-date (child-text node "pubDate" "dc:date" "published" "updated"))
               :content (child-text node "content:encoded" "description" "itunes:summary")
               :enclosures (loop for enclosure in (children node "enclosure")
                                 for url = (resolve (attribute enclosure "url") base)
                                 when url
                                   collect (list url
                                                 (attribute enclosure "type")
                                                 (octet-count (attribute enclosure "length")))))))

(defun octet-count (string)
  "STRING, an enclosure's length, as a positive integer, or NIL."
  (let ((count (and string (parse-integer string :junk-allowed t))))
    (and count (plusp count) count)))

(defun rss-feed (root base)
  "The FEED of ROOT, an <rss> or <rdf:RDF>.  RSS 1.0 has the items beside the
channel, RSS 2.0 in it."
  (let* ((channel (child root "channel"))
         (base (or (resolve (child-text channel "link") base) base)))
    (make-feed :title (title-text (child-text channel "title"))
               :items (loop for node in (append (children channel "item")
                                                (children root "item"))
                            collect (rss-item node base)))))

;;; Atom

(defun atom-text (node)
  "NODE, an Atom text construct (a title or a content), as HTML, or NIL."
  (let ((type (or (attribute node "type") "text")))
    (cond ((null node) nil)
          ((member type '("html" "text/html") :test #'string-equal)
           (trim (plump:text node)))
          ((member type '("xhtml" "application/xhtml+xml") :test #'string-equal)
           (trim (with-output-to-string (out)
                   (loop for child across (plump:children node)
                         do (plump:serialize child out)))))
          ;; Other types are in base 64, or XML that is no document.
          ((or (string-equal type "text") (string-equal type "text/plain"))
           (let ((text (trim (plump:text node))))
             (and text (text-html text)))))))

(defun atom-link (node rel)
  "The <link> of NODE with the relation REL, \"alternate\" being what a link
without one has; of several, an HTML page."
  (let ((links (remove-if-not (lambda (link)
                                (string-equal rel (or (attribute link "rel") "alternate")))
                              (children node "link"))))
    (or (find "text/html" links :key (lambda (link) (attribute link "type"))
                                :test #'equalp)
        (first links))))

(defun media-content (entry)
  "The thumbnail and description of ENTRY's <media:group>, as HTML, or NIL:
what YouTube's entries have for content."
  (let* ((group (child entry "media:group"))
         (thumbnail (attribute (child group "media:thumbnail") "url"))
         (description (child-text group "media:description")))
    (and (or thumbnail description)
         (format nil "~@[<p><img src=\"~A\"></p>~%~]~@[<p>~A</p>~]"
                 (and thumbnail (escape-html thumbnail))
                 (and description (text-html description))))))

(defun atom-entry (node base author)
  "The ITEM of NODE, an <entry> of a feed by AUTHOR, or NIL."
  (let ((base (or (resolve (attribute node "xml:base") base) base))
        (title (atom-text (child node "title"))))
    (make-item :id (child-text node "id")
               :title (and title (inline-text title))
               :link (resolve (attribute (atom-link node "alternate") "href") base)
               :author (or (child-text (child node "author") "name") author)
               :date (parse-date (child-text node "published" "updated" "issued" "modified"))
               :content (or (atom-text (child node "content"))
                            (atom-text (child node "summary"))
                            (media-content node))
               :enclosures (loop for link in (children node "link")
                                 for url = (and (equalp "enclosure" (attribute link "rel"))
                                                (resolve (attribute link "href") base))
                                 when url
                                   collect (list url
                                                 (attribute link "type")
                                                 (octet-count (attribute link "length")))))))

(defun atom-feed (root base)
  "The FEED of ROOT, a <feed>."
  (let ((base (or (resolve (attribute root "xml:base") base) base))
        (title (atom-text (child root "title")))
        (author (child-text (child root "author") "name")))
    (make-feed :title (and title (inline-text title))
               :items (loop for node in (children root "entry")
                            collect (atom-entry node base author)))))

;;; Either

(defun parse-feed (octets &key charset url)
  "The FEED in OCTETS, a document fetched from URL, against which its relative
links are resolved, with the CHARSET of its Content-Type, or NIL.  Signals an
error when it is no feed."
  (let* ((plump:*tag-dispatchers* plump:*xml-tags*)
         (document (handler-bind ((warning #'muffle-warning)) ; <?xml-stylesheet?>
                     (plump:parse (decode-xml octets charset))))
         (root (find-if #'plump:element-p (plump:children document))))
    (cond ((or (named-p root "rss") (named-p root "rdf:RDF")) (rss-feed root url))
          ((named-p root "feed") (atom-feed root url))
          (root (error "Not a feed, but <~A>" (plump:tag-name root)))
          (t (error "Not a feed, and no XML")))))
