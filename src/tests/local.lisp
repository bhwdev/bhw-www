;;;; SPDX-FileCopyrightText: 2026  Ben H. W.<foss@bhw.name>
;;;; SPDX-License-Identifier: AGPL-3.0-or-later

(uiop:define-package #:bhw/tests/local
  (:use #:common-lisp)
  (:import-from #:cl-falsify #:defsuite #:deftest #:defexperiment #:expect #:expect-equal
                #:expect-signals #:with-factors #:skip-trial #:list-of)
  (:import-from #:bhw/tests/test-utils #:with-temp-data-root #:enter-temp-data-root
                #:leave-temp-data-root #:generator #:below #:chance #:pick)
  (:import-from #:clog-local #:read-value #:value-text #:field #:local-form-script)
  (:local-nicknames (#:conn #:clog-connection)
                    (#:console #:bhw/plp/console)
                    (#:db #:bhw/plp/database)
                    (#:live #:bhw/plp/live)
                    (#:local #:bhw/plp/local)
                    (#:screen #:bhw/plp/screen)
                    (#:session #:bhw/plp/session)
                    (#:song #:bhw/plp/song))
  (:documentation
   "Tests for the pages that go on without the server: CLOG's part of Common
Lisp for the browser, and the presenter's local pages.

What the browser runs is JavaScript compiled from Lisp, so the tests run it
too, in QuickJS (the qjs in $PATH, one of guix.scm's native inputs), and
compare it with the Lisp it was compiled from; without qjs they are skipped.
What the browser itself does -- the service worker, the drawing, the
reconnecting (local.js, worker.js) -- is not tested here."))

(in-package #:bhw/tests/local)

(defsuite local)

;;; Running the browser's side

(defun qjs ()
  (or (some (lambda (directory)
              (let ((file (and (string/= directory "")
                               (uiop:subpathname (uiop:ensure-directory-pathname directory) "qjs"))))
                (and file (probe-file file))))
            (uiop:split-string (or (uiop:getenv "PATH") "") :separator ":"))
      (skip-trial "no qjs in $PATH")))

(defun run-script (names script)
  "The lines that SCRIPT, with the local functions NAMES defined and L their
library, prints in QuickJS."
  (uiop:with-temporary-file (:stream out :pathname file :type "js" :external-format :utf-8)
    (format out "var location={pathname:'/'},clog_local=null;~%~A~%(function(){'use strict';~
const L=clog_local.L;~%~A~%~A~%})();~%"
            conn::*local-js* (clog-local:local-functions-script names) script)
    :close-stream
    (uiop:run-program (list (namestring (qjs)) (namestring file))
                      :output :lines :external-format :utf-8 :error-output :output)))

(defun as-sent (value)
  "VALUE as it is once sent and read: a keyword is a string."
  (read-value (value-text value)))

;;; The language

(defparameter *forms*
  '((let ((a 3) (b -2)) (list (+ a b 1) (- a b) (- a) (* a b) (- a -1)))
    (list (mod -7 12) (mod 7 12) (floor -7 2) (floor 86399 60) (max 1 2 3) (min 2 1))
    (list (if nil 1 2) (if '() 1 2) (if 0 1 2) (if "" 1 2) (when nil 1) (unless nil 1))
    (list (and) (and 1 2) (and nil 2) (and 1 nil) (or) (or nil 2) (or 0 2) (or nil nil))
    (list (cond (nil 1) (2) (t 3)) (cond (nil 1)) (cond ((zerop 0) 1 ) (t 2)))
    (list (case 3 (1 "a") ((2 3) "b") (t "c")) (case :x (:x 1)) (case nil (:x 1) (t 2)))
    (let* ((a 1) (b (+ a 1)) (a (* b 10))) (list a b))
    (list (list) (car nil) (cdr nil) (first '(1)) (rest '(1)) (nth 5 '(1 2)) (nthcdr 5 '(1 2)))
    (list (second '(1 2 3)) (third '(1 2 3)) (cons 1 nil) (cons nil '(2)) (reverse '(1 2 3)))
    (list (append '(1) nil '(2 3)) (append nil nil) (append) (subseq '(1 2 3) 1) (subseq '(1 2) 1 1))
    (list (length nil) (length '(1 2)) (length "") (length "a𝄞b") (subseq "a𝄞b" 1 2) (subseq "abc" 1))
    (list (getf '(:a 1 :b nil) :a) (getf '(:a 1) :b) (getf '(:a 1) :b 7) (getf nil :a))
    (list (equal '(1 ("a" :b)) '(1 ("a" :b))) (equal nil '()) (equal "a" "b") (eq :a :a) (eql 1 2))
    (list (null nil) (null 0) (not t) (consp '(1)) (consp nil) (atom "a") (stringp "a") (integerp "a"))
    (mapcar (lambda (x) (* x x)) '(1 2 3))
    (mapcar #'+ '(1 2 3) '(10 20))
    (mapcar #'zerop '(0 1))
    (mapcan (lambda (x) (if (zerop x) nil (list x x))) '(0 1 2))
    (list (remove-if #'zerop '(0 1 0)) (remove-if #'zerop '(0)) (remove-if-not #'zerop '(0 1)))
    (list (find-if #'plusp '(0 1 2)) (find-if #'plusp '(0)) (position-if #'plusp '(0 3))
     (every #'plusp nil) (every #'plusp '(1 0)) (some #'plusp '(0 1)) (some #'plusp nil))
    (list (search "b" "abc") (search "x" "abc") (search "" "abc") (search "b" "𝄞b"))
    (list (string-upcase "aé") (string-downcase "AÉ") (string= "a" "a"))
    (list (clog-local:put '(:a 1 :b 2) :a nil) (clog-local:put nil :a 1) (clog-local:put '(:a 1) :b 2))
    (list (clog-local:cat "a" 1 nil -2 "") (clog-local:cat) (clog-local:cat-all '("x" 2)))
    (list (clog-local:pad 5) (clog-local:pad 65) (clog-local:trim "  a b  ") (clog-local:trim ""))
    (list (clog-local:fields "a:b.c" ":.") (clog-local:fields "" ":") (clog-local:fields ":" ":"))
    (list (clog-local:whole-number "012") (clog-local:whole-number "1a") (clog-local:whole-number "")
     (clog-local:whole-number "1234567890"))
    (list (clog-local:place-of '(1) '(0 (1))) (clog-local:place-of 1 nil) (clog-local:holds-p "a" '("a")))
    (list (clog-local:assoc-equal "b" '(("a" 1) ("b" 2))) (clog-local:assoc-equal "c" nil)
     (clog-local:enumerate '("a" "b")) (clog-local:enumerate nil))
    (list (clog-local:escape-text "<a href='x'>&\"") (clog-local:escape-text nil)))
  "Forms of the part of Common Lisp that local functions are written in.")

(deftest the-language (:suite local)
  (loop for form in *forms*
        for line in (run-script '() (format nil "~{print(JSON.stringify(~A));~%~}"
                                            (mapcar #'local-form-script *forms*)))
        do (expect-equal (as-sent (funcall (compile nil `(lambda () ,(copy-tree form)))))
                         (ignore-errors (read-value line))
                         :description (prin1-to-string form))))

(deftest what-is-not-in-the-language (:suite local)
  (dolist (form '((setf x 1) (loop) y (format nil "a") (let ((x 1)) (setf x 2) x) 1.5 #\a
                  (position 1 '(1)) (< 1 2 3) '(1 . 2)
                  (function (lambda (&key a) a))))
    (expect-signals error (local-form-script form)))
  (expect-signals error (clog-local:local-functions-script '(cl:car)))
  (expect-signals error (clog-local::register-function 'step-slide "" '())))

(deftest values-sent (:suite local)
  (dolist (value (list nil t 0 -12 "" "a \"b\" \\ é 𝄞" (format nil "a~%b") '(1 (2 nil) "x")))
    (expect-equal value (read-value (value-text value))))
  (expect-equal '(":a" 1) (read-value (value-text '(:a 1))))
  (expect-equal 1 (field (read-value (value-text '(:b 2 :a 1))) :a))
  (expect-equal nil (field "a" :a))
  (expect-equal '(nil nil t "𝄞") (read-value " [ [] , false, true,\"\\ud834\\udd1e\" ] "))
  (dolist (text '("" "{}" "[1" "[1,]" "1.5" "1e9" "nul" "\"a" "\"\\x\"" "1 2" "--" "\"\\u12\""
                  "\"\\ud834\\u0041\"" "-" "99999999999999999999"))
    (expect-signals error (read-value text)))
  (expect-signals error (read-value (make-string 100000 :initial-element #\[))))

(deftest what-a-page-sends-is-read-or-refused
    (:suite local :trials 300 :evidence (:max-failure-rate 1/100))
  (with-factors ((text (generator "nearly a value"
                         (let ((out (value-text (list "a" 1 '(nil t) "é"))))
                           (dotimes (i (below 4) out)
                             (let ((at (below (length out))))
                               (setf out (format nil "~A~A~A" (subseq out 0 at)
                                                 (pick '("[" "]" "\"" "\\" "," "u" "9" "" "-"))
                                                 (subseq out (min (length out)
                                                                  (+ at (below 3))))))))))))
    (expect (handler-case (progn (value-text (read-value text)) t)
              (type-error () nil)
              (error () t)))))

;;; The presenter's

(defparameter *songs*
  (list "Id: s/1
Title: Abide With Me
Writers: Henry Francis Lyte
Copyright: Public domain
Number: 2
Order: 1 R 2 R B
Tags: tempo=Slow; key=F

1.
[F]Abide with [C7]me, fast [Dm]falls the eventide;
The darkness deepens; [Bb]Lord, with me [F/A]abide[C].

Refrain:
When other helpers fail and comforts flee,
Help of the helpless, O abide with me.
Line three
Line four
Line five
Line six
Line seven

2.
Swift to its close ebbs out life's little day;

[Bridge]
I need Thy presence every passing hour.

Refrain 2:
Abide with <me> & \"mine\".
"
        "Id: s/2
Title: Joys Grow Dim
Number: 3

1.
Earth's joys grow dim, its glories pass away
"
        "Id: s/3
Title: Change And Decay
Order: R 1 R
Tags: key=D; mass=Communion

1.
[D]Change and decay in all [A]around I see

Refrain:
O Thou who [G]changest not, abide with me"
        "Id: s/4
Title: Nothing Yet
"))

(defvar *store* nil "What to undo once OPEN-SONGS's store is done with.")

(defun open-songs ()
  (setf *store* (multiple-value-list (enter-temp-data-root)))
  (let ((*standard-output* (make-broadcast-stream)))
    (db:open-database)
    (dolist (song *songs*) (db:save-song (song:parse-song song)))
    (db:save-setlist "Sunday" '(("s/1" . "slowly") ("s/3" . "") ("s/9" . ""))
                     :transpositions '(("s/3" . 2) ("s/1" . 14)))
    (let ((image (uiop:subpathname (live:images-directory) "a.jpg")))
      (ensure-directories-exist image)
      (dolist (name '("a.jpg" "b.jpg"))
        (with-open-file (out (uiop:subpathname (live:images-directory) name) :direction :output)
          (write-string "jpeg" out))))))

(defun close-songs ()
  (let ((*standard-output* (make-broadcast-stream)))
    (db:close-database)
    (apply #'leave-temp-data-root *store*)))

(defmacro with-songs (&body body)
  `(progn (open-songs)
          (unwind-protect (progn ,@body) (close-songs))))

(defparameter *now* 4006900000)

(defun environment (path)
  (list :path path :now *now* :offset 300 :random 123456789 :recent "ABC123"))

(defun page-event ()
  "Something a page may be asked, an event as local.js makes it."
  (case (below 12)
    ((0 1 2 3) (list :key (pick '(" " "ArrowRight" "ArrowLeft" "ArrowUp" "ArrowDown" "1" "2" "r"
                                  "C" "b" "." "w" "n" "N" "x" "Enter" "Escape" "/"))
                     (chance 0.3) (and (chance 0.2) (pick '("search" "end" "")))))
    ((4 5) (list :click (pick '("back" "on" "song" "black" "waiting" "footer" "lower" "higher"
                                "written" "musician" "load" "end" "nothing"))
                 nil))
    ((6 7) (list :click (pick '("item" "up" "down" "off" "card" "chart"))
                 (format nil "~D" (below 7))))
    ((8 9) (list :click (pick '("show" "add")) (pick '("s/1" "s/2" "s/3" "s/4" "s/9"))))
    (10 (list :input (pick '("search" "waiting" "end")) (pick '("abide" "me" "2" "" "20:00" "x<y"))))
    (t (pick '((:input "setlist" "sunday") (:input "tag" "mass=Communion") (:input "tag" ""))))))

(defun view-problem (view)
  "What is wrong with the parts VIEW, or NIL."
  (loop for part in view
        unless (and (= 3 (length part)) (stringp (first part))
                    (member (second part) '(:html :class :style :href))
                    (typep (third part) '(or null string)))
          return part))

(defexperiment the-browser-does-as-lisp-does
    (:suite local :trials 40 :evidence (:max-failure-rate 1/10)
     :before-experiment #'open-songs :after-experiment #'close-songs
     :claim "what the local pages do in JavaScript is what they do in Lisp")
  (with-factors ((events (list-of (generator "an event" (page-event)) :min-length 30 :max-length 60))
                 (path (generator "a page" (pick '("/plp/console/ABC123" "/plp/screen/ABC123")))))
    (let* ((data (local:songs-data)) (environment (environment path)) (expected '())
           (state (first (local:start environment))) (page (second (local:start environment))))
      (dolist (event events)
        (let ((result (local:update event state page data environment)))
          (setf state (first result) page (second result))
          (let ((view (local:view state page data environment)))
            (expect (null (view-problem view)))
            (push (list result view) expected))))
      (let ((lines (run-script
                    '(local:start local:update local:view)
                    (format nil "const data=~A,env=~A,events=~A;let [s,p]=f_start(env);
for(const e of events){const r=f_update(e,s,p,data,env);s=r[0];p=r[1];
print(JSON.stringify([r,f_view(s,p,data,env)]));}"
                            (value-text data) (value-text environment) (value-text events)))))
        (expect-equal (length events) (length lines))
        (loop for line in lines for value in (reverse expected) for event in events
              for index from 0
              unless (equal (as-sent value) (ignore-errors (read-value line)))
                do (expect-equal (as-sent value) line
                                  :description (format nil "~D: ~S" index event))
                   (return))))))

(defun drive (room event)
  "Do in ROOM, by BHW/PLP/LIVE's functions, what EVENT asks of a console."
  (destructuring-bind (kind what &optional argument field) event
    (let ((n (and (stringp argument) (parse-integer argument :junk-allowed t))))
      (ecase kind
        (:key (unless field (live:press-key room what :shift argument)))
        (:click
         (cond ((string= what "back") (live:step-slide room -1))
               ((string= what "on") (live:step-slide room 1))
               ((string= what "song") (live:step-song room 1))
               ((string= what "black") (live:set-mode room :black))
               ((string= what "waiting") (live:set-mode room :waiting))
               ((string= what "footer")
                (live:set-footer room (not (live:room-footer-p room))))
               ((string= what "lower") (live:transpose room -1))
               ((string= what "higher") (live:transpose room 1))
               ((string= what "written") (live:transpose room nil))
               ((string= what "item") (live:show-item room n))
               ((string= what "up") (live:move-item room n -1))
               ((string= what "down") (live:move-item room n 1))
               ((string= what "off") (live:remove-item room n))
               ((string= what "card") (live:go-to room n))
               ((string= what "add") (live:add-item room argument))
               ((string= what "show")
                (live:show-item room (live:add-item room argument :after-current t)))
               ((string= what "load")
                (let ((setlist (db:find-setlist "sunday")))
                  (live:set-items room (getf setlist :items)
                                  :transpositions (getf setlist :transpositions))))
               ((string= what "chart")
                (let* ((deck (live:room-deck room)) (slide (nth n (song:deck-chart deck))))
                  (when slide
                    (live:go-to room (song:deck-next deck (live:room-index room) slide)))))))
        (:input (when (string= what "waiting") (live:set-waiting-text room argument)))))))

(defexperiment a-page-does-as-its-room-does
    (:suite local :trials 300 :evidence (:max-failure-rate 1/100)
     :before-experiment #'open-songs :after-experiment #'close-songs
     :claim "a page without the server makes of its session what the server's room would")
  (with-factors ((events (list-of (generator "an event" (page-event)) :min-length 1 :max-length 40)))
    (let* ((room (live::make-room :code "ROOM" :state (session:new-session "room")))
           (data (local:songs-data)) (environment (environment "/plp/screen/ABC123"))
           (state (live:room-state room))
           (page (local:console-page :setlist "sunday")))
      (dolist (event events (expect-equal (live:room-state room) state))
        ;; The setlist chosen, the end's time and the fields' keys are the page's.
        (unless (or (equal (rest event) '("end" nil)) (fourth event)
                    (and (eq (first event) :input) (not (equal (second event) "waiting"))))
          (setf state (first (local:update event state page data environment)))
          (drive room event)
          (unless (equal state (live:room-state room))
            (expect-equal (live:room-state room) state :description (prin1-to-string event))
            (return)))))))

(deftest the-songs-kept (:suite local)
  (with-songs
    (let ((data (local:songs-data)) (version (local:songs-version)))
      (expect-equal 4 (length (getf data :songs)))
      (expect-equal '(("sunday" "Sunday" (("s/1" "slowly") ("s/3" "") ("s/9" ""))
                       (("s/3" 2) ("s/1" 2))))
                    (getf data :setlists))
      (expect-equal version (field (read-value (local:songs-text)) :version))
      ;; The chords, transposed, as the server draws them.
      (dolist (id '("s/1" "s/3"))
        (let* ((song (local::find-song data id)) (written (db:find-song id)))
          (dotimes (semitones 12)
            (let ((flats (song:flat-key-p (song:transpose-chord (song:song-key written)
                                                                semitones))))
              (expect-equal (mapcar (lambda (slide)
                                      (console:chart-card-html
                                       slide :semitones semitones :flats flats))
                                    (song:deck-chart (song:song-deck written)))
                            (mapcar (lambda (slide)
                                      (local::chart-html slide semitones
                                                         (member semitones (getf song :flats)) data))
                                    (getf song :chart)))))))
      ;; The search finds what the server's does, in its order.
      (dolist (query '("abide" "2" "me" "ABIDE me" "change" "lyte" "zzz" "3" "dim glories" "o"))
        (expect-equal (mapcar (lambda (entry) (getf entry :id)) (db:search-songs query))
                      (mapcar (lambda (song) (getf song :id)) (local:search-songs data query ""))
                      :description query))
      (expect-equal '("s/3") (mapcar (lambda (song) (getf song :id))
                                     (local:search-songs data "" "mass=Communion")))
      ;; A change gives the data another version.
      (expect-equal version (local:songs-version))
      (db:delete-setlist "sunday")
      (expect (string/= version (local:songs-version))))))

(deftest a-room-in-an-address (:suite local)
  (loop for (path code) in '(("/plp/console/abc123" "ABC123") ("/plp/screen/ABC123/" "ABC123")
                             ("/plp/screen/" nil) ("/plp" nil) ("/plp/screen/a/b" nil)
                             ("/plp/console/abc" nil) ("/plp/console/abc-123" nil))
        do (expect-equal code (local:room-key path) :description path)
           (expect-equal (screen:path-code
                          path (if (search "screen" path) "/plp/screen/" "/plp/console/"))
                         (local:room-key path)))
  ;; the front page makes one
  (let ((go (fifth (local:front-update '(:click "open" nil) nil nil nil (environment "/plp")))))
    (expect (live:valid-code-p (local:room-key go)) go)))

;;; Coming back

(defun state (&rest changes)
  (let ((state (session:new-session "e")))
    (loop for (key value) on changes by #'cddr do (setf state (session:put state key value)))
    state))

(deftest a-session-comes-back (:suite local)
  (let* ((base (state :song "a" :items '(("a" "") ("b" "")) :position 0))
         (mine (session:put (session:show-song base "b") :index 3)))
    ;; what the page did is taken, however old, when the room stood still
    (expect-equal mine (session:merge-sessions base mine base))
    (expect-equal base (session:merge-sessions base base base :newer t))
    ;; each side's change of another part is kept
    (let ((merged (session:merge-sessions base mine (session:put base :footer-p nil))))
      (expect-equal '("b" 3 nil) (list (getf merged :song) (getf merged :index)
                                       (getf merged :footer-p))))
    ;; of the same part, the later
    (let ((theirs (session:put base :index 1)))
      (expect-equal theirs (session:merge-sessions base mine theirs))
      (expect-equal mine (session:merge-sessions base mine theirs :newer t)))
    ;; the place follows the song in a list changed there
    (let* ((theirs (session:set-items base '(("c" "") ("a" "") ("b" "")) nil))
           (merged (session:merge-sessions base mine theirs)))
      (expect-equal 2 (getf merged :position)))
    ;; a server started again has another room
    (let ((new (session:new-session "f")))
      (expect-equal (session:put mine :epoch "f") (session:merge-sessions base mine new))
      (let ((used (session:put new :footer-p nil)))
        (expect-equal used (session:merge-sessions base mine used))
        (expect-equal "b" (getf (session:merge-sessions base mine used :newer t) :song))))
    (expect-equal base (session:merge-sessions nil nil base :newer t))))

(deftest a-session-is-read-with-care (:suite local)
  (flet ((read-it (value)
           (session:read-session (as-sent value)
                                 :deck-length (lambda (id) (and (member id '("a" "b") :test #'equal) 4))
                                 :images '("x.jpg"))))
    (let ((whole (state :song "a" :index 2 :mode :black :items '(("a" "") ("b" "n")) :position 0
                        :end-time 4006900000 :waiting-image "x.jpg" :waiting-text "Welcome"
                        :transpositions '(("b" 3)))))
      (expect-equal whole (read-it whole)))
    (expect-equal (state)
                  (read-it (state :song "gone" :index "2" :mode "on" :items '(("z" "") 7 ("a"))
                                  :position 4 :end-time "x" :waiting-image "../y" :waiting-text 3
                                  :transpositions '(("a" 12) ("a" "2")))))
    (expect-equal 3 (getf (read-it (state :song "a" :index 90)) :index))
    (expect-equal 1000 (length (getf (read-it (state :waiting-text
                                                     (make-string 5000 :initial-element #\a)))
                                     :waiting-text)))
    (dolist (value '(nil 7 "a" (1 2) (:epoch 7)))
      (expect-equal nil (read-it value)))))

(deftest a-room-takes-it-in (:suite local)
  (with-songs
    (let* ((room (live:ensure-room (live:new-code))) (heard '()))
      (live:show-song room "s/1")
      (live:subscribe room (lambda (what) (push what heard)))
      (let* ((base (live:room-state room))
             (mine (session:go-to (session:show-song base "s/3") 1 3)))
        (expect (not (live:adopt room (as-sent base) (as-sent base) nil)))
        (expect-equal '() heard)
        (expect (live:adopt room (as-sent base) (as-sent mine) 10))
        (expect-equal "Change And Decay" (song:song-title (live:room-song room)))
        (expect-equal 3 (length (live:room-deck room)))
        (expect-equal 1 (live:room-index room))
        (expect-equal '(:list :session :song) (sort (copy-list heard) #'string<))
        ;; sent twice, as two pages of one browser do, it is taken once
        (expect (not (live:adopt room (as-sent base) (as-sent mine) 10)))
        ;; nonsense changes nothing
        (dolist (value '(nil 7 "x" (1 2 3)))
          (expect (not (live:adopt room value value 0))))))))
