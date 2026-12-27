;;;; SPDX-FileCopyrightText: 2026  Ben H. W.<foss@bhw.name>
;;;; SPDX-License-Identifier: AGPL-3.0-or-later

(uiop:define-package #:bhw/tests/fuzz
  (:use #:common-lisp)
  (:import-from #:cl-falsify #:defsuite #:deftest #:defexperiment #:expect #:expect-no-signal
                #:with-factors #:observe #:integers #:booleans #:one-of #:list-of #:make-prng)
  (:import-from #:bhw/tests/test-utils #:with-temp-data-root #:with-mocked-functions
                #:enter-temp-data-root #:leave-temp-data-root
                #:generator #:*prng* #:below #:chance #:pick)
  (:import-from #:cl-ppcre)
  (:import-from #:flexi-streams)
  (:import-from #:ironclad)
  (:import-from #:com.inuoe.jzon)
  (:local-nicknames (#:main #:bhw/main)
                    (#:layout #:bhw/site/layout)
                    (#:conn #:clog-connection)
                    (#:bot #:bhw/slack-bot/bot)
                    (#:bn #:bhw/slack-bot/booking-nlp)
                    (#:vb #:bhw/slack-bot/van-booking)
                    (#:vb-tests #:bhw/tests/slack-bot/van-booking)
                    (#:song #:bhw/plp/song)
                    (#:store #:bhw/store)
                    (#:db #:bhw/plp/database)
                    (#:live #:bhw/plp/live)
                    (#:console #:bhw/plp/console)
                    (#:grocery-db #:bhw/grocery/database)
                    (#:grocery-live #:bhw/grocery/live)
                    (#:grocery-local #:bhw/grocery/local)
                    (#:grocery-pages #:bhw/grocery/pages)
                    (#:run #:bhw/grocery/run)
                    (#:subs #:bhw/feeds/subscriptions)
                    (#:feed #:bhw/feeds/feed)
                    (#:mail #:bhw/feeds/mail)
                    (#:poller #:bhw/feeds/poller)
                    (#:feeds-tests #:bhw/tests/feeds))
  (:documentation
   "Properties of what reads outside input, checked on inputs made at random:
request paths and headers, Slack's requests, a page's websocket frames and
messages, booking requests and the sheet's cells, song texts, a room driven
by its keys and buttons, the presenter's store, the grocery list and the phones
that come back to it, and feeds.

Each input is a trial of a cl-falsify test, drawn by WITH-FACTORS from the
trial's own seed, which comes from the run's seed and the test's name: the
build runs with a fixed seed (bhw.asd), so it is the same every time, and
CL-FALSIFY:RUN with another one fuzzes further.  A failing input is in the
report as the trial's factors, and replays alone from its seed
(CL-FALSIFY:REPLAY-TRIAL); CL-FALSIFY:REDUCE-TRIAL cuts a failing string or
list down to what makes it fail.  The inputs mix random characters (controls,
non-ASCII, lone surrogates) with the tokens each reader looks for and
mutations of inputs it reads.  A call that signals, exhausts the stack or
runs past *SECONDS* fails its trial, as does one whose result breaks the
property.  Each test asks, with :EVIDENCE, for enough trials that passing
them all bounds how often its property fails on such inputs, at 95%.  The
regressions found by fuzzing are tested where they were fixed; this keeps
looking."))

(in-package #:bhw/tests/fuzz)

(defsuite fuzz)
(defsuite requests :parent fuzz :documentation "The request guard, CLOG's files, the theme toggle.")
(defsuite slack :parent fuzz :documentation "The Slack endpoints and the bot's texts.")
(defsuite bookings :parent fuzz :documentation "Booking requests, the sheet, /view.")
(defsuite websocket :parent fuzz :documentation "A page's websocket: frames, messages, posts.")
(defsuite songs :parent fuzz :documentation "Song texts, their slides, tags and chords.")
(defsuite presenter :parent fuzz :documentation "The presenter's store and rooms.")
(defsuite groceries :parent fuzz :documentation "The grocery list, and what phones send of it.")
(defsuite feeds :parent fuzz :documentation "Feeds, their list, and their items as mail.")

(defparameter *seconds* 5
  "How long one input may take.")

(defmacro in-time (&body body)
  "BODY, cut short after *SECONDS* by SB-EXT:TIMEOUT, a serious condition:
the trial is then recorded as failed or errored with it."
  `(sb-ext:with-timeout *seconds* ,@body))

(defmacro quietly (&body body)
  "BODY, its output (graph-db's log, the bot's) dropped."
  `(let ((*standard-output* (make-broadcast-stream))
         (*error-output* (make-broadcast-stream)))
     ,@body))

;;; Inputs: functions that draw with BELOW, CHANCE and PICK, called inside a
;;; GENERATOR, so from a trial's seed.

(defparameter *odd-characters*
  (mapcar #'code-char
          '(#x00A0 #x00AD #x00DF #x00E9 #x0130 #x0131 #x0301 #x0663 #x200B #x202E
            #x2013 #x2014 #x2019 #x2028 #x3000 #xFB00 #xFEFF #xFF11 #xFFFD #xFFFE
            #x1D7CE #x1F600 #x10FFFF #xD800 #xDFFF))
  "Characters that readers trip on: spaces and digits of other scripts,
ligatures, joiners, a lone surrogate.")

(defun random-character (&key latin-1)
  (let ((character
          (case (below 20)
            ((0 1 2 3 4 5 6 7 8) (code-char (+ 32 (below 95))))
            ((9 10) (pick '(#\Space #\Tab #\Newline #\Return #\Nul #\Rubout)))
            ((11 12 13) (pick "[]{}()<>:/\\%&=;\"'#?*+!.,-_~|0123456789"))
            (14 (code-char (+ 128 (below 128))))
            ((15 16) (pick *odd-characters*))
            (17 (code-char (below 32)))
            (t (code-char (below #x110000))))))
    (if (and latin-1 (> (char-code character) 255))
        (code-char (below 256))
        character)))

(defun random-string (&key (length (case (below 10)
                                     ((0 1 2 3 4 5) (below 12))
                                     ((6 7 8) (below 120))
                                     (t (below 1000))))
                           latin-1)
  (let ((string (make-string length)))
    (dotimes (i length string)
      (setf (char string i) (random-character :latin-1 latin-1)))))

(defun token-string (tokens)
  "Up to a dozen of TOKENS, mostly between spaces, with some noise."
  (with-output-to-string (out)
    (dotimes (i (1+ (below 12)))
      (when (plusp i)
        (write-string (if (chance 0.85) " " (pick (list "" "  " ", " "-" "/" ":" "." (string #\Newline))))
                      out))
      (if (chance 0.15)
          (write-string (random-string :length (below 5)) out)
          (write-string (pick tokens) out)))))

(defun mutation (string tokens)
  "STRING with a few random cuts, insertions, repeats and case changes."
  (let ((string (coerce string '(simple-array character (*)))))
    (dotimes (i (1+ (below 5)) string)
      (let* ((n (length string))
             (a (below (1+ n)))
             (b (min n (+ a (below 8)))))
        (setf string
              (case (below 6)
                (0 (concatenate 'string (subseq string 0 a) (subseq string b)))
                (1 (concatenate 'string (subseq string 0 a) (random-string :length (1+ (below 4)))
                                (subseq string a)))
                (2 (concatenate 'string (subseq string 0 a) (pick tokens) (subseq string a)))
                (3 (concatenate 'string (subseq string 0 b)
                                (format nil "~v@{~A~:*~}" (below 20) (subseq string a b))
                                (subseq string b)))
                (4 (concatenate 'string (subseq string 0 a) (string-upcase (subseq string a b))
                                (subseq string b)))
                (t (subseq string 0 a))))))))

(defun some-string (&key tokens seeds latin-1)
  "A random string, a string of TOKENS, or a mutation of one of SEEDS."
  (let ((string (case (below (if seeds 4 3))
                  (0 (random-string :latin-1 latin-1))
                  (1 (if tokens (token-string tokens) (random-string :latin-1 latin-1)))
                  (2 (if tokens (mutation (token-string tokens) tokens) (random-string :latin-1 latin-1)))
                  (t (mutation (pick seeds) (or tokens '("")))))))
    (if latin-1
        (map 'string (lambda (c) (if (> (char-code c) 255) (code-char (below 256)) c)) string)
        string)))

(defun strings (&rest options &key tokens seeds latin-1)
  "A generator of SOME-STRING's strings."
  (declare (ignore tokens seeds latin-1))
  (generator "a random string, one of tokens, or a mutation of a seed"
    (apply #'some-string options)))

(defun random-integer ()
  (case (below 6)
    ((0 1) (- (below 40) 20))
    (2 (pick '(0 1 -1 11 12 24 59 60 125 126 127 65535 65536 1440 86400)))
    (3 (pick (list most-positive-fixnum most-negative-fixnum (expt 2 64) (- (expt 10 20)))))
    (t (- (below 2000000) 1000000))))

(defun random-octets (&optional (length (below 300)))
  (let ((octets (make-array length :element-type '(unsigned-byte 8))))
    (dotimes (i length octets)
      (setf (aref octets i) (below 256)))))

(defun without-surrogates (string)
  (remove-if (lambda (c) (<= #xD800 (char-code c) #xDFFF)) string))

(defun utf-8 (string)
  (flexi-streams:string-to-octets (without-surrogates string) :external-format :utf-8))

;;; Requests

(defparameter *path-tokens*
  '("/" "//" "." ".." "~" "%2F" "assets" "favicon.ico" "clog" "theme" "plp-images" "a.png"
    "slack" "events" "bible" "etc" "passwd" "SYS:SRC;" "\\" ".git" "-" "_" "a.b"))

(defun random-path ()
  (let ((path (some-string :tokens *path-tokens* :latin-1 t
                           :seeds '("/assets/x.css" "/plp-images/a.png" "/slack/events" "/bible/1-1-1" "/a/b/c"))))
    (if (chance 0.8) (concatenate 'string "/" (remove #\Space path)) path)))

(defun paths ()
  (generator "a request path, Latin-1, mostly rooted" (random-path)))

(defun headers (&rest names-and-values)
  (let ((table (make-hash-table :test #'equal)))
    (loop for (name value) on names-and-values by #'cddr
          when value do (setf (gethash name table) value))
    table))

(defun plain-path-p (path)
  "True when PATH has no empty or dot segment and nothing but ASCII."
  (not (or (search "//" path) (search "/." path)
           (find-if (lambda (c) (> (char-code c) 126)) path))))

(deftest the-guard-lets-through-plain-paths
    (:suite requests :trials 20000 :evidence (:max-failure-rate 1/5000)
     :claim "a path the request guard lets through has no empty, dot or non-ASCII segment")
  (with-factors ((path (paths)))
    (in-time
      (expect (or (not (main::safe-path-p path)) (plain-path-p path))))))

(deftest clog-serves-files-from-its-root
    (:suite requests :trials 5000 :evidence (:max-failure-rate 1/1500)
     :claim "CLOG sends no file outside its root, whatever the path")
  (with-factors ((path (paths)))
    (let* ((root (asdf:system-relative-pathname :bhw ""))
           (file (in-time (conn::static-file root path))))
      (expect (or (null file) (uiop:subpathp file (truename root)))))))

(defun regex-path-p (path)
  "True when PATH is a path of segments, as CLOG's regex read it before."
  (and (plusp (length path))
       (cl-ppcre:scan "^(?:/[A-Za-z0-9_-][A-Za-z0-9_.~-]*)*/?\\z" path)
       t))

(deftest path-segments-as-the-regex
    (:suite requests :trials 20000 :evidence (:max-failure-rate 1/5000)
     :claim "a path read a segment at a time is read as the regex read it whole")
  (with-factors ((path (paths)))
    (in-time
      (expect (eq (regex-path-p path) (conn:path-segments-p path :trailing-slash t))))))

(deftest the-guard-refuses-as-it-says
    (:suite requests :trials 20000 :evidence (:max-failure-rate 1/5000)
     :claim "the request guard lets a request through or answers 400, 411, 413 or 414, and lets no body or path through that is too long")
  (with-factors ((request-method (one-of '(:get :post :head)))
                 (path (generator "a request path, now and then one of up to 60000 characters"
                         (if (chance 0.05)
                             (format nil "~v@{~A~:*~}" (below 30000) "/a")
                             (random-path))))
                 (content-length (generator "a declared length, or none"
                                   (and (chance 0.6) (random-integer))))
                 (transfer-encoding (generator "a Transfer-Encoding, or none"
                                      (and (chance 0.1) (random-string :latin-1 t)))))
    (let ((response (in-time (main::guard-response
                              (list :request-method request-method
                                    :path-info path
                                    :content-length content-length
                                    :headers (headers "transfer-encoding" transfer-encoding))))))
      (observe 'answer (if response (first response) :let-through))
      (expect (member (first response) '(nil 400 411 413 414)))
      (unless response
        (expect (not (and content-length (> content-length main::*max-request-octets*)))
                "no body too long let through")
        (expect (<= (length path) main::*max-path-length*) "no path too long let through")))))

(defun local-path-p (location)
  "True when LOCATION is a path on this site, not an address elsewhere."
  (and (stringp location)
       (uiop:string-prefix-p "/" location)
       (not (uiop:string-prefix-p "//" location))
       (notany (lambda (c) (or (< (char-code c) 33) (= (char-code c) 127))) location)))

(deftest the-theme-toggle-stays-on-the-site
    (:suite requests :trials 20000 :evidence (:max-failure-rate 1/5000)
     :claim "the theme toggle sets a theme and sends the reader back to a path on this site, whatever the cookie and referer")
  (with-factors ((cookie (strings :latin-1 t :tokens '("theme=" "dark" "light" "auto" ";" " ")))
                 (referer (strings :latin-1 t
                                   :tokens '("http:" "https:" "//" "/" "evil.com" "?" "#" "%2F" "@" ":")
                                   :seeds '("https://www.bhw.name/bible/1-1-1?x=1" "/a"))))
    (let ((headers (second (in-time (layout:theme-toggle-response
                                     (list :request-method :post :path-info "/theme"
                                           :headers (headers "cookie" cookie "referer" referer)))))))
      (expect (local-path-p (getf headers :location)))
      (expect (cl-ppcre:scan "^theme=(light|dark|auto);" (getf headers :set-cookie))))))

(deftest escaped-html-holds-no-markup
    (:suite requests :trials 10000 :evidence (:max-failure-rate 1/3000)
     :claim "HTML escaping leaves no <, >, \" or ' in any text")
  (with-factors ((text (strings :tokens '("<" ">" "&" "\"" "'" "&amp;"))))
    (expect (notany (lambda (c) (find c "<>\"'")) (in-time (layout:escape-html text))))))

;;; Slack

(deftest unsigned-requests-are-refused
    (:suite slack :trials 10000 :evidence (:max-failure-rate 1/3000)
     :claim "a request to the Slack endpoints without a good signature is refused with 400 or 403, whatever its body")
  (with-factors ((endpoint (one-of '("/slack/events" "/slack/commands")))
                 (body (generator "octets, or a form or JSON in UTF-8, now and then cut in a character"
                         (let ((body (if (chance 0.5)
                                         (random-octets)
                                         (utf-8 (some-string :tokens '("token=x" "&" "=" "%" "%E2%82" "{" "}" "\"type\""))))))
                           (if (and (plusp (length body)) (chance 0.3))
                               (concatenate '(vector (unsigned-byte 8)) body (vector (+ #xC0 (below 64))))
                               body))))
                 (declared-length (generator "a Content-Length other than the body's, or NIL for the body's"
                                    (and (chance 0.1) (random-integer))))
                 (signature (generator "an X-Slack-Signature, or none"
                              (and (chance 0.8) (random-string :latin-1 t)))))
    (let* ((bot::*slack-signing-secret* "fuzz")
           (response (in-time
                       (bot:slack-response
                        (list :request-method :post
                              :path-info endpoint
                              :content-length (or declared-length (length body))
                              :raw-body (flexi-streams:make-in-memory-input-stream body)
                              :headers (headers "x-slack-request-timestamp"
                                                (princ-to-string (- (get-universal-time) 2208988800))
                                                "x-slack-signature" signature))))))
      (expect (member (first response) '(400 403))))))

(defun letters (string)
  (count-if-not (lambda (c) (member c '(#\Newline #\Space))) string))

(deftest reply-chunks-keep-to-the-limit
    (:suite slack :trials 5000 :evidence (:max-failure-rate 1/1500)
     :claim "a reply's chunks keep to the limit, unless one line is longer, and lose or double no text")
  (with-factors ((text (strings :tokens (list (string #\Newline) (format nil "~%~%")
                                              "a line" "a longer line of a day")))
                 (limit (integers 1 60)))
    (let ((chunks (in-time (bot::message-chunks text :limit limit)))
          (lines (cl-ppcre:split "\\n" text)))
      (expect (notany (lambda (chunk)
                        (and (> (length chunk) limit)
                             (notany (lambda (line) (search chunk line)) lines)))
                      chunks)
              "no chunk over the limit but a line's own")
      (expect (= (letters text) (reduce #'+ chunks :key #'letters)) "no text lost or doubled"))))

(deftest quoted-text-holds-no-control-sequence
    (:suite slack :trials 5000 :evidence (:max-failure-rate 1/1500)
     :claim "what the bot quotes holds no < or >, so no control sequence such as <!channel>")
  (with-factors ((text (strings :tokens '("<!channel>" "<@U1>" "<" ">"))))
    (expect (notany (lambda (c) (find c "<>")) (in-time (bot::escape-control-sequences text))))))

(defun initials-p (initials)
  "True when INITIALS are none, or two or three capitals."
  (or (null initials) (and (cl-ppcre:scan "^[A-Z]{2,3}$" initials) t)))

(deftest initials-are-two-or-three-capitals
    (:suite slack :trials 10000 :evidence (:max-failure-rate 1/3000)
     :claim "initials taken from a profile's name or a command's argument are two or three capitals, or none")
  (with-factors ((text (strings :tokens '("Dcn." "Matt" "Marín" "(he/him)" "BW" "dmm" "ß" "İ"
                                          "my" "initials" "are"))))
    (in-time
      (expect (initials-p (bot::derive-initials text)))
      (expect (initials-p (bot::parse-initial-argument text))))))

(deftest answers-and-command-lines-are-read
    (:suite slack :trials 10000 :evidence (:max-failure-rate 1/3000)
     :claim "any text is read as an answer and as a command line without error")
  (with-factors ((text (strings :tokens '("y" "yes" "n" "no" "edit" "/book" "/view" ":" "!"))))
    (in-time
      (expect-no-signal (bot::answer-word text))
      (expect-no-signal (bot::parse-slash-text text)))))

;;; Bookings

(defparameter *booking-tokens*
  '("book" "a" "van" "the" "to" "for" "and" "at" "from" "on" "by" "back" "leaving" "until" "-" "–"
    "in" "days" "weeks" "next" "this" "tomorrow" "today" "Monday" "thurs" "Friday" "weekend" "month"
    "May" "Sept" "1st" "22nd" "32nd" "4/22" "12/31" "13/45" "2027" "0" "7" "12" "25" "99999999999999999999"
    "8:30" "24:00" "99:99" "8am" "pm" "a.m." "noon" "midnight" "o'clock" "BW" "MM" "bw" "me" "my" "I"
    "DGH" "LGH" "Chevy" "personal" "dentist" "SHMS" "add" "instead" "<@U1>"))

(defparameter *bookings*
  '("a van for swimming next Tuesday for CG and BW at 7 pm to 9 pm"
    "Can BW and MM take the DGH to the dentist tomorrow, leaving at 8:30 and back around 11?"
    "add GG to the SHMS trip on Thursday" "8 to 10 pm" "Sept 19-22" "this week and next week"))

(defun booking-text () (some-string :tokens *booking-tokens* :seeds *bookings*))

(defun booking-texts ()
  (generator "a booking request: random, of a booking's words, or one mutated" (booking-text)))

(defun random-cell ()
  (if (chance 0.6)
      ""
      (some-string :tokens '("8:35 am" "*12:30 pm" "4:55" "9am" "TBD" "13:00 pm" "1730" "0130" "BW" "MM" "SHMS" "Dep." "Chevy")
                   :seeds '("BW" "SHMS" "10:30 am"))))

(defun cells ()
  (generator "a cell of the sheet, often blank" (random-cell)))

(defun random-sheet ()
  "A sheet of a few blocks, of the week of April 6 this year, with random
cells and rows put in or taken out by hand."
  (let ((year (nth-value 5 (decode-universal-time (get-universal-time)))))
    (apply #'vb-tests::make-test-sheet
           (loop repeat (1+ (below 3))
                 collect (let* ((day (if (chance 0.8)
                                         (let ((label (bn:format-booking-day
                                                       (bn:parse-day (format nil "April ~D ~D" (+ 6 (below 7)) year)))))
                                           (format nil "~A           ~A" label label))
                                         (random-cell)))
                                (vehicles '(:dgh :lgh :chevy :personal))
                                (block (vb-tests::make-block
                                        day
                                        (loop for v in vehicles when (chance 0.5) append (list v (random-cell)))
                                        (loop for v in vehicles when (chance 0.5)
                                              append (list v (list (random-cell) (random-cell))))
                                        (loop for v in vehicles when (chance 0.5)
                                              append (list v (list (loop repeat (below 4) collect (random-cell))
                                                                   (loop repeat (below 4) collect (random-cell))))))))
                           (loop repeat (below 3)
                                 do (let ((i (below (length block))))
                                      (setf block (if (chance 0.5)
                                                      (append (subseq block 0 i)
                                                              (list (loop repeat 13 collect (random-cell)))
                                                              (nthcdr i block))
                                                      (append (subseq block 0 i) (nthcdr (1+ i) block))))))
                           block)))))

(defun sheets ()
  ;; The sheet's dates are this year's, as the code under test reads them
  ;; against today: a trial replays exactly within the year it ran in.
  (generator "a sheet of a few blocks of the week of April 6, cells and rows changed by hand"
    (random-sheet)))

(deftest booking-requests-are-read
    (:suite bookings :trials 5000 :evidence (:max-failure-rate 1/1500)
     :claim "a booking request, or a revision of one, is read without error, whatever the text and the initials known")
  (with-factors ((text (booking-texts))
                 (initials (list-of (one-of '("BW" "MM" "DMM" "" "ÉÉ")) :max-length 2))
                 (revised (one-of *bookings*)))
    (in-time
      (expect-no-signal (bn:parse-booking text :known-initials initials))
      (expect-no-signal (bn:revise-booking (bn:parse-booking revised) text :known-initials initials)))))

(deftest view-ranges-are-read
    (:suite bookings :trials 5000 :evidence (:max-failure-rate 1/1500)
     :claim "a date range for /view is read, or not, without error")
  (with-factors ((text (booking-texts)))
    (in-time (expect-no-signal (vb::date-range-phrase-p text)))))

(defun minutes-of-a-day-p (minutes)
  "True when MINUTES are none, or minutes of a day."
  (or (null minutes) (and (integerp minutes) (<= 0 minutes 1439))))

(deftest time-cells-are-minutes-of-a-day
    (:suite bookings :trials 5000 :evidence (:max-failure-rate 1/1500)
     :claim "a time cell is minutes of a day, or none, read alone or as a return after a departure")
  (with-factors ((cell (cells))
                 (departure (cells)))
    (in-time
      (expect (minutes-of-a-day-p (vb::sheet-clock cell)))
      (expect (minutes-of-a-day-p (vb::sheet-clock cell departure))))))

(deftest sheets-are-read
    (:suite bookings :trials 1000 :evidence (:max-failure-rate 1/300)
     :claim "a sheet, its cells and rows changed by hand, is read without error")
  (with-factors ((sheet (sheets)))
    (in-time (expect-no-signal (vb::parse-schedule sheet :sheet-name "Apr 6-12")))))

(deftest bookings-are-proposed-or-incomplete
    (:suite bookings :trials 1500 :evidence (:max-failure-rate 1/500)
     :claim "a booking against a sheet is proposed, and shown, or said to be incomplete, and writes nothing")
  (with-factors ((text (generator "a booking request, often of a day of the sheet's week"
                         (if (chance 0.5)
                             (format nil "~A ~A ~A" (pick *bookings*)
                                     (pick '("April 9" "on Apr 10" "4/11" "")) (booking-text))
                             (booking-text))))
                 (sheet (sheets)))
    (let ((vb::*weeks* '("Apr 6-12")))
      (with-mocked-functions ((vb::read-sheet (lambda (name) (declare (ignore name)) sheet))
                              (vb::write-range (lambda (&rest arguments)
                                                 (declare (ignore arguments))
                                                 (error "A proposal wrote to the sheet."))))
        (expect-no-signal
         (quietly
           (in-time
             (handler-case
                 (let ((proposal (vb::propose-natural text :registered-initials '("BW" "MM"))))
                   (observe 'outcome (if proposal :proposed :none))
                   (when proposal
                     (vb::proposal-day-view proposal)
                     (vb::proposal-trip-view proposal)))
               (bn:booking-incomplete ()
                 (observe 'outcome :incomplete))))))))))

(deftest view-answers-any-range
    (:suite bookings :trials 1000 :evidence (:max-failure-rate 1/300)
     :claim "/view answers any range of days without failing")
  (with-factors ((text (strings :tokens *booking-tokens*
                                :seeds '("Apr 6 to Apr 26" "April" "the rest of April")))
                 (sheet (sheets)))
    (let ((vb::*weeks* '("Apr 6-12" "Apr 13-19")))
      (with-mocked-functions ((vb::read-sheet (lambda (name) (declare (ignore name)) sheet)))
        (let ((reply (quietly (in-time (bot::cmd-view (headers "text" text))))))
          (expect (not (search "View failed ["
                               (format nil "~{~A~}" (if (listp reply) reply (list reply)))))))))))

(defun passenger-column ()
  "A column of a block's passenger rows as people leave it: initials, cells
cleared when someone was taken off, notes, and now and then anything."
  (loop repeat (below 11)
        collect (case (below 10)
                  ((0 1 2 3) (pick '("BW" "MM" "DM" "CG" "JC" "DMM" "GG" "C&S" "?")))
                  ((4 5 6) "")
                  (7 (pick '("unavailable" "Unavailable " "no driver")))
                  (t (random-cell)))))

(defun passenger-columns ()
  (generator "a column of passenger rows: initials, blanks, notes, anything" (passenger-column)))

(defun apply-writes (rows)
  "A mock of VB::WRITE-RANGE writing its values into ROWS, a fixture sheet's
rows, as the web app would write them into the tab."
  (lambda (range values &key sheet-name)
    (declare (ignore sheet-name))
    (cl-ppcre:register-groups-bind (column (#'parse-integer first))
        ("^([A-Z])(\\d+)(?::[A-Z]\\d+)?$" range)
      (loop for (value) in values
            for row from (1- first)
            do (setf (nth (- (char-code (char column 0)) (char-code #\A)) (nth row rows))
                     value)))))

(defun kept-p (old new newcomers written)
  "True when NEW, a direction's passengers after a write, has all of OLD, the
driver (OLD's first) first still, and NEWCOMERS too if anything was WRITTEN."
  (and (every (lambda (p) (member p new :test #'string-equal)) old)
       (or (null old) (string-equal (first old) (first new)))
       (or (not written)
           (every (lambda (p) (member p new :test #'string-equal)) newcomers))))

(defun overwritten-p (before after)
  "True when a cell that was not blank in the rows BEFORE differs in AFTER."
  (loop for old-row in before
        for new-row in after
        thereis (loop for old in old-row
                      for new in new-row
                      thereis (and (vb::non-blank-p old) (string/= old new)))))

(deftest passengers-added-keep-everyone
    (:suite bookings :trials 2000 :evidence (:max-failure-rate 1/600)
     :claim "passengers added to a trip, or booked into an empty van, are read back with everyone on it before, its driver first still, and no cell but a blank one written")
  (with-factors ((dep (passenger-columns))
                 (ret (passenger-columns))
                 (newcomers (list-of (one-of '("BW" "MM" "DM" "CG" "JC" "XX" "YY" "ZZ"))
                                     :min-length 1 :max-length 3))
                 (create (booleans)))
    (let* ((rows (vb-tests::make-test-sheet
                  (if create
                      (vb-tests::make-block "Monday April 6" '() '()
                                            (list :dgh (list dep ret)))
                      (vb-tests::make-block "Monday April 6" '(:dgh "SHMS")
                                            '(:dgh ("8:35 am" "10:30 am"))
                                            (list :dgh (list dep ret))))))
           (before (mapcar #'copy-list rows))
           (trip (find :dgh (vb::parse-schedule rows :sheet-name "Apr 6-12")
                       :key #'vb:trip-vehicle))
           (written (quietly
                      (in-time
                        (with-mocked-functions ((vb::write-range (apply-writes rows)))
                          (if create
                              (vb::write-booking trip "Monday April 6" "Pool" "7 pm" "9 pm"
                                                 newcomers :verify nil)
                              (vb::write-passengers trip newcomers))))))
           (after (find :dgh (vb::parse-schedule rows :sheet-name "Apr 6-12")
                        :key #'vb:trip-vehicle)))
      (expect (kept-p (vb:trip-dep-passengers trip) (vb:trip-dep-passengers after) newcomers written)
              "going out")
      (expect (kept-p (vb:trip-ret-passengers trip) (vb:trip-ret-passengers after) newcomers written)
              "coming back")
      (expect (not (overwritten-p before rows)) "no cell that was not blank written over")
      (expect (or written (equal before rows)) "nothing written when nobody was added"))))

;;; A page's websocket

(defun frames ()
  "Octets of a few client frames, mostly well formed, some broken or cut."
  (let ((out (flexi-streams:make-in-memory-output-stream)))
    (loop repeat (1+ (below 5))
          do (if (chance 0.15)
                 (write-sequence (random-octets (below 20)) out)
                 (let* ((opcode (pick '(0 1 1 1 2 8 9 10 3 11)))
                        (payload (if (chance 0.7)
                                     (utf-8 (some-string :seeds '("E:12:click" "M:x hello" "P:3" "5:answer")))
                                     (random-octets)))
                        (length (length payload))
                        (mask (random-octets 4)))
                   (write-byte (logior (if (chance 0.8) #x80 0) (if (chance 0.05) #x40 0) opcode) out)
                   (let ((masked (if (chance 0.97) #x80 0)))
                     (cond ((and (< length 126) (chance 0.9)) (write-byte (logior masked length) out))
                           ((and (< length 65536) (chance 0.8))
                            (write-byte (logior masked 126) out)
                            (write-byte (ldb (byte 8 8) length) out)
                            (write-byte (ldb (byte 8 0) length) out))
                           (t (write-byte (logior masked 127) out)
                              (let ((declared (if (chance 0.9) length (below (expt 2 64)))))
                                (loop for shift from 56 downto 0 by 8
                                      do (write-byte (ldb (byte 8 shift) declared) out))))))
                   (write-sequence mask out)
                   (dotimes (i length)
                     (write-byte (logxor (aref payload i) (aref mask (logand i 3))) out)))))
    (let ((octets (flexi-streams:get-output-stream-sequence out)))
      (if (chance 0.1) (subseq octets 0 (below (1+ (length octets)))) octets))))

(defun in-memory-websocket (octets)
  (make-instance 'conn::websocket
                 :stream (make-two-way-stream (flexi-streams:make-in-memory-input-stream octets)
                                              (flexi-streams:make-in-memory-output-stream))))

(deftest frames-are-read-or-end-cleanly
    (:suite websocket :trials 10000 :evidence (:max-failure-rate 1/3000)
     :claim "a page's frames are read as messages, or end with what SERVE-WEBSOCKET handles")
  (with-factors ((octets (generator "octets of a few client frames, mostly well formed, some broken or cut"
                           (frames))))
    (expect-no-signal
     (in-time
       (let ((websocket (in-memory-websocket octets)))
         (handler-case (loop repeat 50
                             until (eq :close (conn::read-message websocket)))
           ((or conn::websocket-error end-of-file stream-error) () nil)))))))

(defvar *connection* nil
  "The connection MESSAGES-FROM-THE-PAGE-ARE-TAKEN-OR-IGNORED's trials send to.")

(defun open-page-connection ()
  (let ((connection (conn::make-connection nil (list :path "/fuzz"))))
    (setf (conn::connection-websocket connection) (in-memory-websocket #()))
    (conn:mirror (conn::connection-id connection) "CLOG1" "")
    (setf *connection* connection)))

(defun close-page-connection ()
  (conn::close-connection *connection*)
  (setf *connection* nil))

(defexperiment messages-from-the-page-are-taken-or-ignored
    (:suite websocket :trials 10000 :evidence (:max-failure-rate 1/3000)
     ;; One connection for all the trials, as a page has: a trial that fails
     ;; only after others would be called flaky.
     :before-experiment #'open-page-connection :after-experiment #'close-page-connection
     :claim "a message from the page is taken or ignored, never an error")
  (with-factors ((message (strings :tokens '("E:" "M:" "P:" "0" "1" "!" " " "CLOG1" ":click" "-1"
                                             "12345678901234567890")
                                   :seeds '("E:CLOG1:click 3 4" "M:CLOG1 value" "P:17" "3:answer" "4!error"))))
    (expect-no-signal
     (in-time (conn::receive *connection* (conn::connection-websocket *connection*) message)))))

(deftest messages-to-the-page-are-json-arrays
    (:suite websocket :trials 5000 :evidence (:max-failure-rate 1/1500)
     :claim "a message to the page is a JSON array of the scripts sent")
  (with-factors ((scripts (list-of (generator "a script, any text" (without-surrogates (some-string)))
                                   :max-length 3)))
    (expect (equal scripts (coerce (com.inuoe.jzon:parse (in-time (conn::message-text scripts)))
                                   'list)))))

(deftest posted-forms-are-kept-within-their-limit
    (:suite websocket :trials 300 :evidence (:max-failure-rate 1/100)
     :claim "what forms posted is kept within its limit, however many are posted and taken")
  (with-factors ((posts (list-of (generator "a post: its size, and whether its page takes it"
                                   (list (below 3000) (chance 0.3)))
                                 :min-length 1 :max-length 50)))
    (let ((conn::*boot-data* (make-hash-table :test #'equal))
          (conn::*boot-data-size* 0)
          (conn::*boot-data-limit* 10000))
      (expect (loop for (size take-p) in posts
                    for token = (conn::keep-boot-data (list :post-data "x") size)
                    do (when (and token take-p)
                         (conn::take-boot-data token))
                    always (<= conn::*boot-data-size* conn::*boot-data-limit*))))))

;;; Songs

(defparameter *lyric-words*
  '("abide" "with" "me" "fast" "falls" "the" "eventide" "darkness" "deepens" "Lord" "help" "of"
    "helpless" "O" "swift" "to" "its" "close" "ebbs" "out" "life's" "little" "day" "earth's" "joys"
    "grow" "dim" "glories" "pass" "away" "change" "and" "decay" "in" "all" "around" "I" "see")
  "Words of a lyric line: none a chord, a label or a header.")

(defun lyric-line ()
  (with-output-to-string (out)
    (dotimes (i (1+ (below 7)))
      (when (plusp i) (write-char #\Space out))
      (when (chance 0.2)
        (format out "[~A]" (pick '("G" "D/F#" "Em" "C" "Bm7" "Asus4" "A7" "N.C." "Bb" "F#m"))))
      (write-string (pick *lyric-words*) out)
      (when (chance 0.1) (write-string (pick '("," ";" "." "!" "?")) out)))
    (when (chance 0.1)
      (write-string (pick '(" (x2)" " (Ref.)" " (repeat)" " (V1, V2, Ref.)")) out))))

(defun well-formed-song ()
  "A song text as a person writes one: headers, then sections under labels
or none, lines of words with chords in brackets or over them, and marks."
  (with-output-to-string (out)
    (format out "Title: ~A~%" (lyric-line))
    (when (chance 0.5) (format out "Writers: ~A~%" (pick '("Henry Francis Lyte" "W. H. Monk"))))
    (when (chance 0.3) (format out "Order: ~{~A~^ ~}~%" (loop repeat (1+ (below 6)) collect (pick '("1" "2" "R" "B" "T")))))
    (when (chance 0.3) (format out "Tags: ~{~A~^; ~}~%" (loop repeat (1+ (below 3)) collect (pick '("mass=Communion" "tempo=Slow" "liturgy=Christmas {Dec 25}" "key=G")))))
    (terpri out)
    (dotimes (i (1+ (below 6)))
      (terpri out)
      (when (chance 0.7)
        (format out "~A~%" (pick '("1." "2." "3." "Refrain:" "Chorus" "[Bridge]" "Tag:" "Pre-Chorus:"
                                    "Verse 4" "Ending:" "Refrain 2:" "Chorus (x2)" "Bridge:"))))
      (dotimes (j (1+ (below 8)))
        (when (chance 0.1)
          (format out "  ~{~A~^   ~}~%" (loop repeat (1+ (below 4)) collect (pick '("G" "D" "Em" "C" "A7")))))
        (format out "~A~%" (lyric-line))))))

(defun well-formed-songs ()
  (generator "a song text as a person writes one" (well-formed-song)))

(defparameter *song-tokens*
  (list "Title:" "Order:" "Tags:" "1." "2." "Refrain:" "Chorus" "[Chorus]" "Bridge:" "Tag:" "Intro:" "(x2)"
        "(V1, V2, Ref.)" "(Repeat last two lines)" "[G]" "[D/F#]" "[" "]" "G" "D/F#" "Em" "G-D"
        "Amazing" "grace" (string #\Newline) (format nil "~%~%") "  " "mass=Communion" "{" "}" "=" ";"
        "(" ")"))

(defun song-text ()
  "Any text: random, of a song's tokens, or a song mutated."
  (some-string :tokens *song-tokens* :seeds (list (well-formed-song) (well-formed-song))))

(defun song-texts ()
  (generator "any text: random, of a song's tokens, or a song mutated" (song-text)))

(defun song-shape (song)
  "What SONG reads as, for comparing: its title, order, tags and sections,
each section's plist with its keys in order."
  (list (song:song-title song) (song:song-order song) (song:song-tags song)
        (mapcar (lambda (section)
                  (sort (loop for (key value) on section by #'cddr collect (cons key value))
                        #'string< :key (lambda (pair) (symbol-name (car pair)))))
                (song:song-sections song))))

(deftest songs-read-back-as-written
    (:suite songs :trials 3000 :evidence (:max-failure-rate 1/1000)
     :claim "a song written out reads back as it was, and is written the same again")
  (with-factors ((text (well-formed-songs)))
    (in-time
      (let* ((song (song:parse-song text))
             (printed (song:print-song song))
             (again (song:parse-song printed)))
        (expect (equalp (song-shape song) (song-shape again)) "reads back as it was")
        (expect (string= printed (song:print-song again)) "is written the same twice")))))

(deftest any-text-is-a-song-with-slides
    (:suite songs :trials 5000 :evidence (:max-failure-rate 1/1500)
     :claim "any text is read as a song, outlined, and laid out in slides that a key finds")
  (with-factors ((text (song-texts))
                 (from (integers 0 999)))
    (in-time
      (let* ((song (song:parse-song text))
             (deck (song:song-deck song))
             ;; The slide a key is pressed on: FROM, within the deck.
             (index (mod from (max 1 (length deck)))))
        (song:song-problems song)
        (multiple-value-bind (parts places) (song:outline text)
          (song:outline-song parts places :title "T")
          (expect (every (lambda (place) (< -1 place (length parts))) places)
                  "every place within the parts"))
        (expect (notany (lambda (group)
                          (let ((jump (song:deck-jump deck (and deck index) group)))
                            (and jump (not (< -1 jump (length deck))))))
                        '("1" "2" "R" "C" "B" "P" "T" "O"))
                "every jump within the deck")
        (expect (every (lambda (slide)
                         (let ((next (song:deck-next deck index slide)))
                           (and next (song:same-slide-p slide (nth next deck)))))
                       (song:deck-chart deck))
                "every slide found where it stands")))))

(defun reference-tag (text)
  "TEXT read as a tag, as the regex read it before."
  (cl-ppcre:register-groups-bind (category name note)
      ("^\\s*([A-Za-z-]+)\\s*=\\s*(.*?)\\s*(?:\\{(.*)\\})?\\s*$" text)
    (when (plusp (length name))
      (list (intern (string-upcase category) :keyword) name note))))

(deftest tags-read-as-the-regex
    (:suite songs :trials 10000 :evidence (:max-failure-rate 1/3000)
     :claim "a tag reads as the regex read it")
  (with-factors ((text (strings :tokens '("mass" "=" " " "{" "}" "Dec 25" "Communion" "-")
                                :seeds '("liturgy=Christmas {Dec 25}" "mass=Communion"))))
    (expect (equal (reference-tag text) (in-time (song:parse-tag text))))))

(defun note-count (chord)
  (length (cl-ppcre:all-matches-as-strings "[A-G][#b]?" chord)))

(deftest chords-moved-keep-their-notes
    (:suite songs :trials 10000 :evidence (:max-failure-rate 1/3000)
     :claim "a chord moved keeps as many notes, and moved by an octave is itself")
  (with-factors ((chord (strings :tokens '("A" "B" "C" "D" "E" "F" "G" "#" "b" "m" "maj" "7" "sus" "/"
                                           "-" "N.C." "(")
                                 :seeds '("G" "D/F#" "C#m7b5" "Bb/D")))
                 (semitones (integers -25 24))
                 (flats (booleans)))
    (in-time
      (unless (cl-ppcre:scan "^\\(?N\\.?C" chord)
        (expect (= (note-count chord) (note-count (song:transpose-chord chord semitones :flats flats)))
                "no note gained or lost"))
      (expect (string= chord (song:transpose-chord chord 12 :flats flats)) "an octave changes nothing"))))

;; The console reads a field's text up to *MAX-SONG-TEXT* characters, and
;; then everything it does with it has to be quick: before, words of a few
;; thousand parts took minutes, and a line of marks a hundred characters long
;; hours.

(defun text-at-the-limit (shape)
  "A text of SHAPE, as long as the console takes."
  (let ((limit console::*max-song-text*))
    (flet ((filled (piece)
             ;; PIECE's strings, one after another, LIMIT characters of them.
             (console::bounded (with-output-to-string (out)
                                 (loop for i from 0
                                       for written = 0 then (+ written (length string))
                                       for string = (funcall piece i)
                                       while (< written limit)
                                       do (write-string string out)))
                               limit)))
      (ecase shape
        (:pairs-of-lines (filled (lambda (i) (format nil "line ~D a~%line ~D b~%~%" i i))))
        (:labelled-parts (filled (lambda (i) (format nil "~A~%x~D~%~%"
                                                     (nth (mod i 6) '("Verse" "Chorus" "Bridge" "Tag" "1." "Refrain:"))
                                                     i))))
        (:open-marks (filled (lambda (i) (declare (ignore i)) "(V2 ")))
        (:one-letter-lines (filled (lambda (i) (declare (ignore i)) (format nil "a~%"))))
        (:an-open-tag-note (concatenate 'string "Tags: a=" (filled (lambda (i) (declare (ignore i)) "{"))))
        (:a-long-order (concatenate 'string "Order: " (filled (lambda (i) (format nil "~D " (mod i 99))))))
        (:chord-lines (filled (lambda (i) (declare (ignore i)) (format nil "G D Em~%words here~%"))))
        (:numbered-parts (filled (lambda (i) (format nil "~D.~%a~%~%" (mod i 99)))))))))

(defexperiment song-texts-at-the-consoles-limit
    (:suite songs
     :factors ((shape '(:pairs-of-lines :labelled-parts :open-marks :one-letter-lines
                        :an-open-tag-note :a-long-order :chord-lines :numbered-parts)))
     :claim "a song text as long as the console takes is read, outlined, laid out and written within seconds, whatever its shape")
  (let ((text (text-at-the-limit shape)))
    (expect-no-signal
     (in-time
       (let ((song (song:parse-song text)))
         (song:song-problems song)
         (song:song-deck song)
         (song:print-song song)
         (multiple-value-bind (parts places) (song:outline text)
           (song:outline-song parts places)))))))

;;; The presenter's store, and a room driven as its pages drive it

(defvar *scratch* nil
  "The data root of the experiment running, and BHW_WWW_DATA before it: a
list (root saved).")

(defun open-scratch-store ()
  "Open the presenter's store in a data root of its own (an experiment's
:BEFORE-EXPERIMENT)."
  (setf *scratch* (multiple-value-list (enter-temp-data-root)))
  (quietly (db:open-database)))

(defun close-scratch-store ()
  (quietly (db:close-database))
  (apply #'leave-temp-data-root *scratch*)
  (setf *scratch* nil))

(defexperiment songs-are-stored-as-written
    (:suite presenter :trials 150 :evidence (:max-failure-rate 1/50)
     :before-experiment #'open-scratch-store :after-experiment #'close-scratch-store
     :claim "a song of any text is stored and read back as STORE:STORABLE has it")
  (with-factors ((text (generator "a song text of a title and any text"
                         (format nil "Title: ~A~%~%~A" (below 100000) (song-text)))))
    (let* ((song (song:parse-song text))
           (id (quietly (in-time (db:save-song song)))))
      (expect (equalp (store:storable (song:song-sections song))
                      (song:song-sections (db:find-song id)))))))

(deftest the-store-opens-again-with-every-song
    (:suite presenter :trials 5
     :claim "a store closed after songs of any text were saved opens again with every one of them")
  (with-factors ((texts (list-of (song-texts) :min-length 1 :max-length 30)))
    (with-temp-data-root ()
      (quietly
        (db:open-database)
        (let ((ids (unwind-protect
                        (loop for text in texts
                              for i from 0
                              collect (db:save-song (song:parse-song
                                                     (format nil "Title: ~D~%~%~A" i text))))
                     (db:close-database))))
          (db:open-database)
          (unwind-protect
               (expect (null (remove-if #'db:find-song ids)) "no song missing")
            (db:close-database)))))))

(defvar *room-songs* '()
  "The ids of the songs in the store that ROOMS-KEEP-TO-THEIR-DECK's rooms show.")

(defun open-room-store ()
  "Open a scratch store with songs of any text in it, the same each time."
  (open-scratch-store)
  (setf *room-songs*
        (let ((*prng* (make-prng 7)))
          (quietly
            (loop repeat 20
                  collect (db:save-song (song:parse-song (format nil "Title: ~D~%~%~A"
                                                                 (below 100000) (song-text)))))))))

(defun close-room-store ()
  (setf *room-songs* '())
  (close-scratch-store))

(defun room-action ()
  "One thing a room's console or screen does, as data (PERFORM does it).
A song is named by a number, which PERFORM takes to one of *ROOM-SONGS*, or
by NIL for a song the store does not have."
  (case (below 15)
    (0 (list :press-key (if (chance 0.8)
                            (pick '(" " "ArrowRight" "ArrowLeft" "PageUp" "PageDown" "1" "2" "9"
                                    "r" "R" "c" "b" "p" "t" "o" "." "w" "W" "n" "N" "x" "" "Enter"))
                            (random-string :length (below 3)))
             (chance 0.3)))
    (1 (list :transpose (pick '(-1 1 nil))))
    (2 (list :go-to (- (below 40) 5)))
    (3 (list :step-slide (pick '(-1 1))))
    (4 (list :jump (pick '("1" "2" "R" "C" "B" "T" "x"))))
    (5 (list :set-items
             (loop repeat (below 6) collect (and (chance 0.9) (below 100)))
             (loop repeat (below 3) collect (cons (below 100) (pick (list (random-integer) 3 nil))))))
    (6 (list :add-item (below 100) (chance 0.5)))
    (7 (list :move-item (- (below 8) 1) (pick '(-1 1))))
    (8 (list :remove-item (- (below 8) 1)))
    (9 (list :show-item (- (below 8) 1)))
    (10 (list :step-song (pick '(-1 1))))
    (11 (list :set-mode (pick '(:black :waiting))))
    (12 (list :show-song (below 100)))
    (13 (list :set-end-time (pick '("20:00" "8:05" "x"))))
    (t (list :set-waiting-text (random-string)))))

(defun room-song (n)
  (if n (nth (mod n (length *room-songs*)) *room-songs*) "custom/none"))

(defun perform (room action)
  "Do ACTION, from ROOM-ACTION, to ROOM."
  (destructuring-bind (verb &optional a b) action
    (ecase verb
      (:press-key (live:press-key room a :shift b))
      (:transpose (live:transpose room a))
      (:go-to (live:go-to room a))
      (:step-slide (live:step-slide room a))
      (:jump (live:jump room a))
      (:set-items (live:set-items room (mapcar (lambda (n) (cons (room-song n) "")) a)
                                  :transpositions (mapcar (lambda (pair)
                                                            (cons (room-song (car pair)) (cdr pair)))
                                                          b)))
      (:add-item (live:add-item room (room-song a) :after-current b))
      (:move-item (live:move-item room a b))
      (:remove-item (live:remove-item room a))
      (:show-item (live:show-item room a))
      (:step-song (live:step-song room a))
      (:set-mode (live:set-mode room a))
      (:show-song (live:show-song room (room-song a)))
      ;; 2026-12-10 12:00 UTC, so that the end is the same in a replay
      (:set-end-time (live:set-end-time room (live:parse-clock a 4005892800 0)))
      (:set-waiting-text (live:set-waiting-text room a)))))

(defun room-problem (room)
  "What is wrong with ROOM's state, or NIL."
  (let* ((state (live:snapshot room))
         (deck (getf state :deck)) (index (getf state :index))
         (items (getf state :items)) (position (getf state :position)))
    (cond ((not (and (integerp index) (or (null deck) (< -1 index (length deck)))))
           (format nil "index ~S of a deck of ~D" index (length deck)))
          ((and position (not (< -1 position (length items))))
           (format nil "position ~S of ~D items" position (length items)))
          ((not (<= 0 (getf state :transposition) 11)) "transposition")
          ((not (member (getf state :mode) '(:lyrics :black :waiting))) "mode"))))

(defvar *rooms* 0
  "How many rooms ROOMS-KEEP-TO-THEIR-DECK has made, for their codes.")

(defexperiment rooms-keep-to-their-deck
    (:suite presenter :trials 300 :evidence (:max-failure-rate 1/100)
     :before-experiment #'open-room-store :after-experiment #'close-room-store
     :claim "a room keeps to its deck and its setlist, whatever its console and screen do")
  (with-factors ((actions (list-of (generator "a thing a console or screen does" (room-action))
                                   :min-length 1 :max-length 40)))
    (let ((room (live:ensure-room (format nil "FUZZ~D" (incf *rooms*)))))
      (expect (null (in-time (loop for action in actions
                                   do (perform room action)
                                   thereis (room-problem room))))
              "no problem after any action"))))

(deftest clock-times-are-the-next-the-clock-shows
    (:suite presenter :trials 5000 :evidence (:max-failure-rate 1/1500)
     :claim "a clock time is read as the next time the clocks show it, within a day, or not at all")
  (with-factors ((text (strings :tokens '("20:00" "8:05" "8.05" "8h05" "24:00" "23:60" " " "٢٠:٠٠")))
                 (now (integers 3976214400 4133980800)) ; 2026 to 2030
                 (offset (integers -900 899)))
    (let ((at (in-time (live:parse-clock text now offset))))
      (expect (or (null at) (< now at (+ now 86401)))))))

;;; The grocery list

(defvar *grocery-root* nil "What ENTER-TEMP-DATA-ROOT returned, for the hooks.")

(defun open-grocery-store ()
  "Open a scratch store of the grocery lists, with a list being shopped."
  (setf *grocery-root* (multiple-value-list (enter-temp-data-root)))
  (grocery-db:open-database)
  (grocery-live:open-lists)
  (dolist (item '("milk-2" "honey" "bleach" "salsa"))
    (grocery-live:change-run #'run:ask "BW" item 4))
  (grocery-live:change-run #'run:sign "BW" (get-universal-time))
  (grocery-live:start-shopping))

(defun close-grocery-store ()
  (grocery-live:close-lists)
  (grocery-db:close-database)
  (apply #'leave-temp-data-root *grocery-root*))

(defun phone-value (depth)
  "Any value a page may send, with the words a shopping has."
  (case (below (if (plusp depth) 9 7))
    (0 nil)
    (1 t)
    (2 (- (below 100) 5))
    (3 (random-string :length (below 30)))
    (4 (pick '("" " " "none" "sams" "meijer" "BW" "milk-2" "honey" "12" "<b>")))
    (5 (get-universal-time))
    (6 (expt 10 (below 15)))
    (t (loop repeat (below 6) collect (phone-value (1- depth))))))

(defun phone-shopping ()
  "What a phone may send as the shopping: the list's own, some of it changed."
  (if (chance 0.1)
      (phone-value 4)
      (list :run (if (chance 0.9) 1 (phone-value 1))
            :shoppers (phone-value 2)
            :rows (loop for item in '("milk-2" "honey" "bleach" "nothing")
                        collect (loop for (key value) in `((:item ,item) (:shop "sams") (:got 4)
                                                           (:by "BW") (:at 5) (:for "DM") (:dealt 5)
                                                           (:aisle "12") (:aisle-shop "sams")
                                                           (:noted 5))
                                      append (list key (if (chance 0.85) value (phone-value 1))))))))

(defexperiment whatever-a-phone-sends-the-list-goes-on
    (:suite groceries :trials 300 :evidence (:max-failure-rate 1/100)
     :before-experiment #'open-grocery-store :after-experiment #'close-grocery-store
     :claim "what a phone that comes back sends is taken in or left out, and every page is drawn after it")
  (with-factors ((value (generator "a phone's shopping" (phone-shopping))))
    (let ((before (getf (grocery-live:current-run) :rows)))
      (expect-no-signal
        (in-time
          ;; What is no value at all, CLOG:SET-ON-LOCAL reads as NIL.
          (grocery-live:adopt (ignore-errors
                               (clog-local:read-value (clog-local:value-text value))))
          (let* ((run (grocery-live:current-run)) (data (grocery-local:shop-data)))
            (clog-local:value-text
             (grocery-local:shop-view (run:shopping run) (grocery-local:shopping-page) data
                                      (list :path "/grocery/shop/BW" :now 0 :offset 0)))
            (grocery-pages:list-html run (getf run :lines))
            (grocery-pages:items-parts '()))))
      (let ((rows (getf (grocery-live:current-run) :rows)))
        (expect (equal (mapcar #'second before) (mapcar #'second rows)) "the same items")
        (expect (every (lambda (row)
                         (and (member (getf row :shop) '("sams" "meijer" "none") :test #'equal)
                              (typep (getf row :got) '(or null (integer 0 3996)))
                              (<= (getf row :at) (get-universal-time))))
                       rows))))))

(defexperiment any-name-is-an-item-or-none
    (:suite groceries :trials 300 :evidence (:max-failure-rate 1/100)
     :before-experiment #'open-grocery-store :after-experiment #'close-grocery-store
     :claim "any text typed as an item, a place, an amount or initials is taken as one or refused")
  (with-factors ((text (strings :tokens '("aisle" "12" "1/2" "½" "," " " "<b>" "'" "Milk" "~A"))))
    (expect-no-signal
      (in-time
        (let ((item (grocery-live:new-item text "other"))
              (amount (run:parse-amount text)))
          (expect (typep amount '(or null (integer 0 3996))))
          (expect (or (null (run:read-initials text)) (<= 2 (length (run:read-initials text)) 5)))
          (when item
            (expect (<= (length (getf item :name)) 60))
            (expect (cl-ppcre:scan "^[a-z0-9-]+$" (getf item :id)))
            (grocery-live:set-place (getf item :id) "sams" text)
            (grocery-pages:items-parts (list :open (getf item :id)))))))))

;;; Feeds

(defparameter *feed-tokens*
  '("<rss>" "<channel>" "<item>" "</item>" "<feed>" "<entry>" "</entry>" "<title>" "</title>"
    "<title type=\"html\">" "<link>" "</link>" "<link href=\"" "\"/>" "<guid>" "</guid>" "<content type='xhtml'>"
    "</content>" "<![CDATA[" "]]>" "&amp;" "&#55357;" "&#0;" "&#x202E;" "&lt;" "<!--" "-->" "<?x" "?>" "<!DOCTYPE"
    "<pubDate>" "</pubDate>" "<enclosure url='" "length='" "'" "http://" "../" "//" "?" "<br>" "</" ">" "<"))

(defparameter *feed-seeds*
  (list feeds-tests::*rss*
        "<feed xml:base='http://a.example/'><title>F</title><entry><id>1</id><title type='html'>a &amp;lt;b&amp;gt;</title><link href='x y'/><link rel='enclosure' href='e' length='9'/><updated>2026-12-19T00:00:00Z</updated><content type='xhtml'><div>c<br/></div></content></entry></feed>"
        "<rdf:RDF><channel><title>R</title></channel><item rdf:about='u'><title>t</title><link>http://a.example/&#10;Bcc: x</link><dc:date>2026-12-19</dc:date></item></rdf:RDF>"))

(defun message-problem (octets)
  "What keeps OCTETS from being a message with the headers of the feeds' and no
other, or NIL."
  (let* ((message (map 'string #'code-char octets))
         (end (search (format nil "~%~%") message)))
    (cond ((notevery (lambda (octet) (or (= octet 10) (<= 32 octet 126))) octets) "not ASCII")
          ((null end) "no end of the headers")
          (t
           (loop for line in (cl-ppcre:split "\\n" message)
                 for start = 0 then (+ start (length previous) 1)
                 for previous = line
                 when (> (length line) 998)
                   return "a line too long"
                 when (and (< start end)
                           (not (cl-ppcre:scan "^(?:(?:From|Subject|Date|Message-ID|Archived-At|X-Feed-URL|Keywords|MIME-Version|Content-Type|Content-Transfer-Encoding): ?| \\S)" line)))
                   return (format nil "the header line ~S" line))))))

(deftest feeds-become-messages
    (:suite feeds :trials 5000 :evidence (:max-failure-rate 1/1500)
     :claim "a document is read as a feed or refused with an error, and each item of it is a well-formed message with its title and content")
  (with-factors ((text (strings :tokens *feed-tokens* :seeds *feed-seeds*))
                 (name (strings :tokens '("\"" "\\" "<" ">" "=?" "?=" "@" "," "(" "é"))))
    (let ((feed (in-time (handler-case (feed:parse-feed (utf-8 text) :url "http://a.example/f")
                           (error () nil)))))
      (observe 'items (if feed (length (feed:feed-items feed)) :refused))
      (expect (or (null feed) (every #'feed::item-p (feed:feed-items feed))))
      (dolist (item (and feed (feed:feed-items feed)))
        (let* ((octets (in-time (mail:item-message item :key "k" :from name :date 0 :tags (list name "x")
                                                        :feed-url name)))
               (message (map 'string #'code-char octets)))
          (expect (null (message-problem octets)))
          (expect (cl-ppcre:scan "^[0-9a-f]{32}\\z" (in-time (poller::item-key item text))))
          (expect (cl-ppcre:scan "^[0-9a-f]{32}\\z" (in-time (poller::item-digest item))))
          (when (feed:item-title item)
            (expect (string= (string-trim " " (mail::whole (feed:one-line (feed:item-title item))))
                             (feeds-tests:decoded-header message "Subject"))))
          (when (feed:item-content item)
            (expect (search (mail::whole (feed:item-content item))
                            (feeds-tests:message-html message)))))))))

(deftest header-texts-read-back
    (:suite feeds :trials 10000 :evidence (:max-failure-rate 1/3000)
     :claim "a subject, however long and in whatever script, reads back from its header as it was")
  (with-factors ((text (strings :tokens '("=?" "?=" "=?utf-8?B?YQ==?=" " " "é" "日本語" "word"))))
    (let ((octets (in-time (mail:html-message :key "k" :from "f" :subject text :date 0 :html ""))))
      (expect (null (message-problem octets)))
      (expect (string= (feed:one-line (mail::whole text))
                       (feeds-tests:decoded-header (map 'string #'code-char octets) "Subject"))))))

(deftest dates-read-back
    (:suite feeds :trials 5000 :evidence (:max-failure-rate 1/1500)
     :claim "a date is read as a time feeds can have or not at all, and a message's is the time it was given")
  (with-factors ((text (strings :tokens '("Sat," "19" "Dec" "2026" "26" "01:02:03" "GMT" "+0500" "-99:99" "T" "Z"
                                          "2026-12-19" "2026-12-19T01:02:03Z" "00:60" "999999999999")
                                :seeds '("Sat, 19 Dec 2026 01:02:03 +0000" "2026-12-19T01:02:03.5+01:00")))
                 (time (integers 2871763200 6000000000))) ; 1991 to 2090
    (let ((read (in-time (feed:parse-date text))))
      (expect (or (null read) (integerp read))))
    (expect (eql time (feed:parse-date (mail::date-header time))))))

(deftest lists-of-feeds-read-or-are-refused
    (:suite feeds :trials 5000 :evidence (:max-failure-rate 1/1500)
     :claim "a list reads as its feeds, each a URL once, or is refused with an error")
  (with-factors ((text (strings :tokens (list "(" ")" "group" "feed" " " "()" "(a b)" "\"G\"" "#." ";"
                                              "\"https://a.example/x\"" "\"http://b.example/?a=1&b=2\""
                                              (string #\Newline))
                                :seeds (list (format nil "(group \"G\" (a) \"https://a.example/x\"~%  (group \"H\" (b) (feed \"http://b.example/\" \"B\")))~%\"https://c.example/\"~%")))))
    (let ((urls (in-time (handler-case (mapcar #'subs:subscription-url
                                               (subs:parse-subscriptions text))
                           (error () :refused)))))
      (expect (or (eq urls :refused)
                  (and (every #'stringp urls)
                       (= (length urls) (length (remove-duplicates urls :test #'string=)))))))))
