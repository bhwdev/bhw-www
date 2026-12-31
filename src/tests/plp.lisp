;;;; SPDX-FileCopyrightText: 2026  Ben H. W.<foss@bhw.name>
;;;; SPDX-License-Identifier: AGPL-3.0-or-later

(uiop:define-package #:bhw/tests/plp
  (:use #:common-lisp)
  (:import-from #:cl-falsify #:defsuite #:deftest #:expect #:expect-equal #:expect-signals
                #:with-factors #:integers #:booleans #:one-of #:string-of)
  (:import-from #:bhw/tests/test-utils #:with-temp-data-root #:generator #:below #:chance)
  (:import-from #:graph-db)
  (:local-nicknames (#:song #:bhw/plp/song)
                    (#:chords #:bhw/plp/chords)
                    (#:store #:bhw/store)
                    (#:db #:bhw/plp/database)
                    (#:import #:bhw/plp/import)
                    (#:live #:bhw/plp/live)
                    (#:screen #:bhw/plp/screen)
                    (#:console #:bhw/plp/console))
  (:documentation
   "Tests for the praise lyrics presenter: the song format and its slides,
the store, the chord book's import, the live room and what the pages work
out.  The fixtures are laid out as the chord book is, with the words of a
hymn in the public domain (Abide With Me, Henry Francis Lyte, 1847) and an
invented refrain: none of the book's text is in this repository."))

(in-package #:bhw/tests/plp)

(defsuite plp)

(defun promptly (function &optional (seconds 5))
  "True when FUNCTION returns within SECONDS without exhausting the stack.
What it is given takes milliseconds; before, as long as hours."
  (handler-case (progn (sb-ext:with-timeout seconds (funcall function)) t)
    ((or sb-ext:timeout storage-condition) () nil)))

(defparameter *abide*
  "Title: Abide With Me
Alt: Eventide; Fast Falls The Eventide
Writers: Henry Francis Lyte
Copyright: Public domain
CCLI: 43192
Number: 2
Order: 1 R 2 R B
Tags: tempo=Slow; liturgy=Christmas {Dec 25}

1.
Abide with me, fast falls the eventide;
The darkness deepens; Lord, with me abide.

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

Intro:

[Bridge]
I need Thy presence every passing hour.

Refrain 2:
Abide with me.
"
  "A song in the text format, with a refrain too long for one slide.")

(defun keys (deck)
  (mapcar (lambda (slide) (list (song:slide-key slide) (song:slide-part slide)))
          deck))

(deftest song-text-format (:suite plp)
  (let ((abide (song:parse-song *abide*)))
    ;; headers
    (expect (equal "Abide With Me" (song:song-title abide)))
    (expect (equal '("Eventide" "Fast Falls The Eventide") (song:song-alt-titles abide)))
    (expect (equal "Henry Francis Lyte" (song:song-writers abide)))
    (expect (eql 2 (song:song-number abide)))
    (expect (equal '("1" "R" "2" "R" "B") (song:song-order abide)))
    (expect (equal '((:tempo "Slow" nil) (:liturgy "Christmas" "Dec 25"))
                   (song:song-tags abide)))
    ;; sections: a wordless one is dropped, the kinds are numbered
    (expect (equal '("1" "R" "2" "B" "R2")
                   (mapcar #'song:section-key (song:song-sections abide))))
    (expect (equal '("Verse 1" "Refrain" "Verse 2" "Bridge" "Refrain 2")
                   (mapcar #'song:section-name (song:song-sections abide))))
    ;; it prints as it reads
    (expect (equalp abide (song:parse-song (song:print-song abide))))
    (expect (null (song:song-problems abide)))
    (expect (equal "Abide with me, fast falls the eventide;" (song:song-first-line abide))))
  ;; text under no label is verses, one to a block
  (let ((pasted (song:parse-song (format nil "Title: Pasted~%~%one~%two~%~%three~%~%Chorus~%four~%"))))
    (expect (equal '("1" "2" "R") (mapcar #'song:section-key (song:song-sections pasted)))))
  ;; a blank line under a label breaks the slide
  (let ((broken (song:parse-song (format nil "Title: T~%~%Refrain:~%a~%~%b~%"))))
    (expect (equal '(("a") ("b"))
                   (song:section-slides (first (song:song-sections broken))))))
  ;; problems
  (expect (song:song-problems (song:parse-song "1.
words")) "no title")
  (expect (song:song-problems (song:parse-song "Title: T")) "no words")
  (expect (song:song-problems (song:parse-song (format nil "Title: T~%Order: 1 B~%~%1.~%words~%")))
          "the order names a section the song lacks")
  (expect (song:song-problems (song:parse-song (format nil "Title: T~%~%1.~%a~%~%1.~%b~%")))
          "two sections with one key")
  (expect (equal "o-come-all-ye-faithful" (song:slug "O Come, All Ye Faithful!"))))

(deftest slides-and-jumps (:suite plp)
  (let ((deck (song:song-deck (song:parse-song *abide*))))
    ;; the deck follows the order, a long section is split evenly, and
    ;; a section the order leaves out comes last
    (expect (equal '(("1" 1) ("R" 1) ("R" 2) ("2" 1) ("R" 1) ("R" 2) ("B" 1) ("R2" 1))
                   (keys deck)))
    (expect (equal '(4 3) (mapcar #'length (song:split-lines '(1 2 3 4 5 6 7)))))
    (expect (equal '((1 2 3 4 5 6)) (song:split-lines '(1 2 3 4 5 6))))
    ;; a key leads to its section's next place in the song
    (expect (eql 1 (song:deck-jump deck 0 "R")) "the refrain after verse 1")
    (expect (eql 2 (song:deck-jump deck 1 "R")) "again: its second slide")
    (expect (eql 7 (song:deck-jump deck 2 "R")) "again: Refrain 2")
    (expect (eql 1 (song:deck-jump deck 7 "R")) "and round")
    (expect (eql 4 (song:deck-jump deck 3 "c")) "C is R; from verse 2, the refrain after it")
    (expect (eql 3 (song:deck-jump deck 0 "2")))
    (expect (eql 6 (song:deck-jump deck 0 "B")))
    (expect (eql 0 (song:deck-jump deck nil "1")))
    (expect (null (song:deck-jump deck 0 "P")) "no pre-chorus")))

(defparameter *page*
  "                                  2. Abide With Me
                                     Henry Francis Lyte - Luke 24:29
Capo 0 - 2                                                              (Recording: Capo 3)

Intro: G - D

        G        D       Em
1.   Abide with me, fast falls the eventide;
        C          G           D          Asus4 - A
     The darkness deepens; Lord, with me a - bide.                    (Ref.)

                    G            D
Refrain:      When other helpers fail and comforts flee,
                    C            G/B   D
              Help of the helpless, O abide with me.

        G        D       Em                                    E/G#    4x2400
2.   Swift to its close ebbs out life's little day;
        C          G           D
     Earth's joys grow dim, its glories pass a ----- way.            (Ref. x2)

© Public domain. (on Hymns Ancient and Modern).
CCLI Song #43192. CCLI License #0000."
  "A page as pdftotext -layout gives the chord book's.")

(defparameter *two-columns*
  "                                  3. Abide With Me
                                     Henry Francis Lyte

        G        D                                                 G        D
1.   Abide with me,                                           3.   I need Thy presence
        C          G                                               C          G
     fast falls the eventide.                                      every passing hour.

        G        D                                                 G        D
2.   Swift to its close                                       4.   I fear no foe,
        C          G                                               C          G
     ebbs out life's little day.                                   with Thee at hand to bless."
  "A page set in two columns.")

(deftest marks-for-the-musicians (:suite plp)
  ;; a mark is left out, sung words in parentheses are not
  (expect (equal "Abide with me" (song:sung-line "Abide with me (x2)")))
  (expect (equal "O abide with me" (song:sung-line "O abide with me (V1, V2, Ref.)")))
  (expect (equal "Abide on" (song:sung-line "Abide (Ref. x2) on")))
  (expect (equal "" (song:sung-line "(Pre-Chorus, Refrain 1)")))
  (expect (equal "" (song:sung-line "(Repeat last two lines)")))
  (expect (equal "Abide" (song:sung-line "Abide (Ref. x2, Bridge 2,")) "one left open")
  (expect (equal "Abide (with me)" (song:sung-line "Abide (with me)")))
  (expect (equal "Abide (to the end)" (song:sung-line "Abide (to the end)")))
  (expect (equal "(echo)" (song:sung-line "(echo)")))
  ;; a song is read without them
  (let ((song (song:parse-song
               (format nil "Title: T~%Order: 1 T~%~%1.~%Abide with me (x2)~%(Ref.)~%~%Tag:~%(x4)~%"))))
    (expect (null (song:song-problems song)) "nor is it in the order")
    (expect (equal '(("Abide with me"))
                   (song:section-slides (first (song:song-sections song)))))
    (expect (equal '("1") (mapcar #'song:slide-key (song:song-deck song)))
            "a section of marks only is none"))
  ;; a label with its marks is a label, as OUTLINE reads it
  (let ((song (song:parse-song
               (format nil "Title: T~%~%1.~%Abide with me~%~%Chorus (x2)~%Help of the helpless~%"))))
    (expect (equal '("1" "R") (mapcar #'song:section-key (song:song-sections song))))
    (expect (equal '(("Help of the helpless"))
                   (song:section-slides (second (song:song-sections song)))))
    (expect (equalp (song:song-sections song)
                    (song:song-sections (song:parse-song (song:print-song song))))
            "and is written back as one"))
  ;; a line takes time and stack in proportion to its length
  ;; Twenty-two of these words took 4 s, and each two more four times
  ;; that; ten thousand, or a long run of parentheses or spaces, exhausted
  ;; the stack or took seconds.
  (flet ((marks (n) (format nil "(V1, ~{~A~}x" (make-list n :initial-element "V2 "))))
    (expect (promptly (lambda () (song:sung-line (marks 40)))))
    (expect (promptly (lambda () (song:sung-line (marks 10000)))))
    (expect (promptly (lambda () (song:sung-line (make-string 30000 :initial-element #\()))))
    (expect (promptly (lambda () (song:sung-line (format nil "a~Ab" (make-string 30000 :initial-element #\Space))))))
    (expect (promptly (lambda () (song:outline (marks 40))))))
  ;; a deck does not show the marks of a song stored with them
  (let ((song (song:make-song
               :title "T"
               :sections '((:kind :verse :number 1 :label "Verse"
                            :slides (("Abide with me (x2)" "(V1, Ref.)")))))))
    (expect (equal '("Abide with me") (song:slide-lines (first (song:song-deck song)))))))

(deftest a-structure-suggested (:suite plp)
  ;; words under no label: what is sung twice is the refrain
  (multiple-value-bind (parts places)
      (song:outline (format nil "Abide with me~%fast falls the eventide (x2)~%~%Help of the helpless~%~%Swift to its close~%~%Help of the helpless!~%"))
    (expect (equal '(:verse :refrain :verse) (mapcar #'song:section-kind parts)))
    (expect (equal '(0 1 2 1) places))
    (expect (equal '(("Abide with me" "fast falls the eventide"))
                   (song:section-slides (first parts))))
    (let ((song (song:outline-song parts places :title " Abide " :writers "")))
      (expect (equal "Abide" (song:song-title song)))
      (expect (null (song:song-writers song)))
      (expect (equal '("1" "R" "2" "R") (song:song-order song)))
      (expect (null (song:song-problems song)))
      (expect (equal '("1" "R" "2" "R") (mapcar #'song:slide-key (song:song-deck song)))))
    ;; a part is given another kind
    (let ((song (song:outline-song (list (first parts)
                                         (song:relabel (second parts) :bridge)
                                         (third parts))
                                   places)))
      (expect (equal '("1" "B" "2" "B") (song:song-order song)))))
  ;; labels are kept, and a label alone sings its part again
  (multiple-value-bind (parts places)
      (song:outline (format nil "[Verse 1]~%Abide with me~%~%Chorus:~%Help of the helpless~%~%Intro~%G D Em~%~%Verse 2~%Swift to its close~%~%Chorus~%~%Bridge~%I need thy presence~%"))
    (expect (equal '(:verse :refrain :verse :bridge) (mapcar #'song:section-kind parts)))
    (expect (equal '(1 nil 2 nil) (mapcar #'song:section-number parts)))
    (expect (equal '(0 1 2 1 3) places))
    (expect (equal '("1" "R" "2" "R" "B")
                   (song:song-order (song:outline-song parts places)))))
  ;; words of many parts take time in proportion to them
  ;; 3,000 parts: some 8 s to outline, and over a minute to parse, before.
  (let ((text (format nil "~{~A~^~%~%~}"
                      (loop for i below 3000 collect (format nil "line ~D a~%line ~D b" i i)))))
    (expect (promptly (lambda () (song:outline text))))
    (expect (promptly (lambda () (song:parse-words text)))))
  ;; a song sung straight through needs no order
  (multiple-value-bind (parts places) (song:outline (format nil "a~%~%b~%"))
    (expect (null (song:song-order (song:outline-song parts places)))))
  (expect (null (song:outline "")))
  ;; the card above and below, in rows of three
  (expect (eql 4 (console:row-step 1 8 3 1)))
  (expect (eql 1 (console:row-step 4 8 3 -1)))
  (expect (eql 1 (console:row-step 1 8 3 -1)) "none above")
  (expect (eql 7 (console:row-step 5 8 3 1)) "the last row is short")
  (expect (eql 7 (console:row-step 7 8 3 1)) "none below")
  (expect (eql 0 (console:row-step 0 0 3 1))))

(deftest chord-lines (:suite plp)
  (expect (import:chord-line-p "   G        D       Em"))
  (expect (import:chord-line-p "C   G/B  Asus4 - A7   (Bm7)  D2"))
  (expect (import:chord-line-p "G-D  /F#  Em-A  C*  N.C."))
  (expect (not (import:chord-line-p "A mighty fortress is our God")))
  (expect (not (import:chord-line-p "Am I a soldier of the cross")))
  (expect (not (import:chord-line-p " - ")))
  (expect (not (import:chord-line-p "")))
  ;; A word longer than a run of chords is not one: CL-PPCRE recursed once
  ;; for each chord of a run, and a long one exhausted the stack.
  (expect (song:chord-line-p "G-D/F#-Em7-Cmaj7"))
  (expect (promptly (lambda () (expect (not (song:chord-line-p (make-string 30000 :initial-element #\A)))))))
  (expect (promptly (lambda () (song:split-chords (format nil "[~A]" (make-string 30000 :initial-element #\A)))))))

(deftest a-page-of-the-book (:suite plp)
  (let ((page (import:parse-song-page *page*)))
    (expect (eql 2 (getf page :number)))
    (expect (equal "Abide With Me" (getf page :title)))
    (expect (equal "Henry Francis Lyte - Luke 24:29" (getf page :writers)))
    (expect (equal "43192" (getf page :ccli)))
    (expect (uiop:string-prefix-p "© Public domain." (getf page :copyright)))
    (expect (not (getf page :columns-p)))
    (expect (not (getf page :residue)) "no chords among the words")
    (multiple-value-bind (song notes) (import::build-song (list page) :aliases '("Eventide"))
      (expect (equal "cc2021/2" (song:song-id song)))
      (expect (equal '("Eventide") (song:song-alt-titles song)))
      (expect (equal '("1" "R" "2") (mapcar #'song:section-key (song:song-sections song)))
              "the chord-only intro has no words and is dropped")
      (expect (equal '("1" "R" "2" "R") (song:song-order song))
              "the marks put the refrain after each verse, once")
      (expect (equal '("Abide with me, fast falls the eventide;"
                       "The darkness deepens; Lord, with me abide.")
                     (first (song:section-slides (first (song:song-sections song)))))
              "chords, the mark and the syllable break are gone")
      (expect (equal "Earth's joys grow dim, its glories pass away."
                     (second (first (song:section-slides (third (song:song-sections song)))))))
      (expect (null (song:song-problems song)))
      (expect (null notes)))))

(deftest two-columns-and-two-songs (:suite plp)
  ;; the right column is read after the left
  (let ((page (import:parse-song-page *two-columns*)))
    (expect (eq t (getf page :columns-p)))
    (let ((song (import::build-song (list page))))
      (expect (equal '("1" "2" "3" "4") (mapcar #'song:section-key (song:song-sections song))))
      (expect (equal '("I need Thy presence" "every passing hour.")
                     (first (song:section-slides (third (song:song-sections song))))))))
  ;; words that run across where the cut would be leave the page whole
  (multiple-value-bind (lines cut)
      (import:split-columns
       (list "1.  A line of the verse that is long enough to run across the cut, on and on"
             "    short                                           3.  another"
             "    short                                               more words"
             "    short                                               more words"
             "    short                                               more words"))
    (expect (eq :uncut cut))
    (expect (= 5 (length lines))))
  ;; a page with two songs is two pages
  (let ((parts (import::split-page
                (format nil "~30T58. First~%   1.  words~%~%© one~%~30T59. Second~%   2. more~%"))))
    (expect (= 2 (length parts)))
    (expect (eql 59 (getf (import:parse-song-page (second parts)) :number)))))

(defun word (text left top height)
  (list :page 1 :left left :top top :width (* 4.0 (length text)) :height height :text text))

(deftest the-indices (:suite plp)
  ;; words are read from pdftotext's table
  (let ((words (import:parse-index-words
                (format nil "level	page_num	par_num	block_num	line_num	word_num	left	top	width	height	conf	text~%~
                               1	4	0	0	0	0	0.0	0.0	612.0	792.0	-1	###PAGE###~%~
                               5	4	0	0	0	1	57.6	141.5	18.1	8.4	100	Abide~%"))))
    (expect (= 1 (length words)))
    (expect (equal "Abide" (getf (first words) :text)))
    (expect (eql 4 (getf (first words) :page))))
  ;; entries take the heading above them in their column
  (multiple-value-bind (entries unresolved)
      (import:index-tags
       (list (word "5." 135 58 25) (word "L" 177 58 25) (word "ITURGICAL" 199 63 20)
             ;; First column: a heading in small capitals with its date.
             (word "C" 57 117 10) (word "HRISTMAS" 61 118 8) (word "(Dec" 122 119 7)
             (word "25)" 141 119 7)
             (word "Abide" 57 141 8) (word "With" 80 141 8) (word "Me......." 100 141 8)
             (word "2" 193 141 8)
             ;; A title on two lines, the leader run into the number.
             (word "Holy" 57 151 8) (word "Light" 75 151 8)
             (word "(Alma" 75 161 8) (word "Lux)......127" 97 161 8)
             (word "Taizé" 57 171 8) (word "Chant" 80 171 8)
             ;; Second column.
             (word "L" 235 117 10) (word "ENT" 239 118 8)
             (word "Abide" 235 141 8) (word "With" 258 141 8) (word "Me" 278 141 8)
             (word "..........." 290 141 8) (word "2" 370 141 8)))
    (expect (equal '((2 :liturgy "Christmas" "Dec 25")
                     (127 :liturgy "Christmas" "Dec 25")
                     (2 :liturgy "Lent" nil))
                   entries))
    (expect (equal '("Taizé Chant") unresolved))))

(defmacro with-store (&body body)
  "Run BODY with the presenter's store open under a data root of its own."
  `(with-temp-data-root ()
     (let ((*standard-output* (make-broadcast-stream)))
       (unwind-protect
            (progn (db:open-database) ,@body)
         (db:close-database)))))

(deftest the-store (:suite plp)
  (with-store
    (let* ((abide (song:parse-song *abide*))
           (id (db:save-song abide))
           (grace (db:save-song (song:parse-song (format nil "Title: Amazing Grace~%Writers: John Newton~%Tags: tempo=Slow~%~%1.~%Amazing grace, how sweet the sound~%")))))
      ;; a song without an id is given one
      (expect (equal "custom/abide-with-me" id))
      (expect (equal "custom/amazing-grace" grace))
      (expect (equal "custom/amazing-grace-1"
                     (db:save-song (song:parse-song (format nil "Title: Amazing Grace~%~%1.~%other~%")))))
      ;; it comes back as it went in
      (let ((found (db:find-song id)))
        (setf (song:song-id abide) id)
        (expect (equalp (song:song-sections abide) (song:song-sections found)))
        (expect (equal (song:song-order abide) (song:song-order found)))
        (expect (equal '((:liturgy "Christmas" "Dec 25") (:tempo "Slow" nil))
                       (song:song-tags found))))
      (expect (null (db:find-song "custom/none")))
      ;; saving again replaces the song and its tags
      (setf (song:song-tags abide) '((:tempo "Fast" nil))
            (song:song-writers abide) "H. F. Lyte")
      (db:save-song abide)
      (expect (equal '((:tempo "Fast" nil)) (song:song-tags (db:find-song id))))
      (expect (equal "H. F. Lyte" (song:song-writers (db:find-song id))))
      (expect (= 3 (length (db:catalog))))
      ;; search
      (flet ((ids (&rest arguments)
               (mapcar (lambda (entry) (getf entry :id)) (apply #'db:search-songs arguments))))
        (expect (equal (list id) (ids "abide")))
        (expect (equal (list id) (ids "eventide")) "another title")
        (expect (equal (list grace) (ids "newton sweet")) "writer and first line")
        (expect (equal (list id) (ids "2")) "the number")
        (expect (equal (list id) (ids "helpless lyte")) "a later line and the writer")
        (expect (equal "Help of the helpless, O abide with me."
                       (getf (first (db:search-songs "helpless lyte")) :line))
                "the line that was found")
        (expect (equal "Abide with me, fast falls the eventide;"
                       (getf (first (db:search-songs "abide")) :line))
                "the first line when the title was found")
        (db:save-song (song:parse-song (format nil "Title: Zion~%~%1.~%First~%~%2.~%Amazing~%")))
        (db:save-song (song:parse-song (format nil "Title: Aaron~%~%1.~%First~%~%2.~%Amazing~%")))
        (expect (equal '("custom/aaron" "custom/zion") (nthcdr 2 (ids "amazing")))
                "songs found only in their later words come last")
        (expect (equal "Amazing" (getf (third (db:search-songs "amazing")) :line)))
        (db:delete-song "custom/aaron")
        (db:delete-song "custom/zion")
        (expect (equal (list grace) (ids "" :tag "tempo=Slow")))
        (expect (null (ids "nothing like it"))))
      ;; a new song like one in the store
      (flet ((ids (text)
               (sort (mapcar (lambda (entry) (getf entry :id))
                             (db:similar-songs (song:parse-song text)))
                     #'string<)))
        (expect (equal (list grace "custom/amazing-grace-1")
                       (ids (format nil "Title: amazing grace!~%~%1.~%New words~%")))
                "the title")
        (expect (equal (list grace "custom/amazing-grace-1")
                       (ids (format nil "Title: Amazing Grace (My Chains Are Gone)~%~%1.~%New words~%")))
                "the title without its parenthesis")
        (expect (equal (list id) (ids (format nil "Title: Evening~%Alt: Eventide~%~%1.~%New words~%")))
                "another title")
        (expect (equal (list grace)
                       (ids (format nil "Title: Grace~%~%1.~%Amazing grace how sweet the sound~%")))
                "the first line")
        (expect (equal (list id)
                       (ids (format nil "Title: Evening~%~%1.~%New words~%~%2.~%help of the helpless o abide with me~%When other helpers fail and comforts flee,~%")))
                "later lines, half of the shorter song's")
        (expect (null (ids (format nil "Title: Evening~%~%1.~%New words~%~%2.~%Help of the helpless, O abide with me.~%")))
                "one line alone is not the song")
        (expect (null (ids (format nil "Title: Evening~%~%1.~%Help of the helpless, O abide with me.~%When other helpers fail and comforts flee,~%One~%Two~%Three~%Four~%Five~%")))
                "nor are two lines of many")
        (expect (null (ids (format nil "Title: Grace~%~%1.~%New words~%"))))
        (expect (null (ids (format nil "Id: ~A~%Title: Amazing Grace~%~%1.~%New words~%" grace)))
                "a stored song saved again is not new")
        (expect (equal (list grace "custom/amazing-grace-1")
                       (ids (format nil "Id: custom/new~%Title: Amazing Grace~%~%1.~%New words~%")))
                "an id the store lacks is new"))
      (expect (member '(:tempo "Slow" nil) (db:all-tags) :test #'equal))
      (expect (not (member '(:liturgy "Christmas" "Dec 25") (db:all-tags) :test #'equal))
                   "a tag no song has any more is not offered")
      ;; chords are stored with the words
      (let ((chorded (db:save-song (song:parse-song *chorded*))))
        (expect (equal (song:section-chords
                        (first (song:song-sections (song:parse-song *chorded*))))
                       (song:section-chords
                        (first (song:song-sections (db:find-song chorded))))))
        (expect (db:search-songs "even tide"))
        (expect (null (db:search-songs "bb/d")) "and are no part of what is searched")
        (db:delete-song chorded))
      ;; setlists
      (expect (equal "friday-adoration"
                     (db:save-setlist "Friday Adoration" (list (cons id "") (cons grace "in G")))))
      (db:save-setlist "Friday Adoration" (list (cons grace "in G")))
      (expect (equal (list (cons grace "in G"))
                     (getf (db:find-setlist "friday-adoration") :items)))
      (expect (= 1 (length (db:all-setlists))))
      (expect (not (getf (db:find-setlist "friday-adoration") :transpositions)))
      (db:save-setlist "Friday Adoration" (list (cons grace "in G"))
                       :transpositions (list (cons grace 2)))
      (expect (equal (list (cons grace "in G"))
                     (getf (db:find-setlist "friday-adoration") :items))
              "the keys are not items")
      (expect (equal (list (cons grace 2))
                     (getf (db:find-setlist "friday-adoration") :transpositions)))
      (expect (equal (list (cons grace "in G")) (getf (first (db:all-setlists)) :items)))
      (expect (db:delete-setlist "friday-adoration"))
      (expect (not (db:delete-setlist "friday-adoration")))
      (expect (null (db:all-setlists)))
      ;; the store keeps it
      (db:close-database)
      (db:open-database)
      (expect (equal "H. F. Lyte" (song:song-writers (db:find-song id))))
      ;; deleting
      (expect (db:delete-song grace))
      (expect (not (db:delete-song grace)))
      (expect (null (db:find-song grace))))))

(defmacro in-transaction (&body body)
  `(let ((graph-db:*graph* db:*database*))
     (graph-db:with-transaction () ,@body)))

;; A key is held by one vertex at most: the store refuses a transaction that
;; would make a second, and keeps the first as it was.
;; graph-db writes a lone surrogate but cannot read it back, nor anything
;; after it: the store does not take one.
(deftest what-the-store-cannot-hold (:suite plp)
  (with-store
    (let* ((replaced (format nil "a~Cb" (code-char #xFFFD)))
           (id (db:save-song (song:parse-song (format nil "Title: T~C~%~%1.~%a~Cb~%"
                                                      (code-char #xDFFF) (code-char #xD800)))))
           (setlist (db:save-setlist (format nil "S~C" (code-char #xD800)) (list (cons id "x")))))
      (expect (equal replaced (first (first (song:section-slides
                                             (first (song:song-sections (db:find-song id))))))))
      (expect (equal (format nil "S~C" (code-char #xFFFD)) (getf (db:find-setlist setlist) :name)))
      (expect (db:save-song (song:parse-song (format nil "Title: U~%~%1.~%c~%"))) "the store takes more")
      (db:close-database)
      (db:open-database)
      (expect (db:find-song id) "and opens again"))))

(deftest keys-are-unique (:suite plp)
  (with-store
    (let* ((abide (song:parse-song *abide*))
           (id (db:save-song abide)))
      (db:save-setlist "Friday Adoration" (list (cons id "")))
      (expect-signals graph-db:unique-constraint-violation
                      (in-transaction (db::make-song :song-id id :title "Another")))
      (expect-signals graph-db:unique-constraint-violation
                      (in-transaction (db::make-setlist :setlist-id "friday-adoration")))
      (expect-signals graph-db:unique-constraint-violation
                      (in-transaction (db::make-tag :category :liturgy :name "Christmas")))
      (expect (in-transaction (db::make-tag :category :mass :name "Christmas"))
              "a name is unique within its category")
      (expect (equal (song:song-title abide) (song:song-title (db:find-song id))))
      (expect (= 1 (length (graph-db:map-vertices #'identity db:*database*
                                                  :vertex-type 'db::song :collect-p t))))
      (expect (= 1 (length (db:all-setlists)))))))

(defparameter *chorded*
  "Title: Abide With Me
Tags: key=Eb

1.
[Eb]Abide with [Bb/D]me, fast [Cm]falls the even[Ab]tide; (x2)
The darkness deepens;
     Ab        Eb
Lord, with me abide.

Intro:
Eb Bb Eb
"
  "A song with chords, written in its words and over them.")

(deftest chords-in-the-text (:suite plp)
  (let* ((song (song:parse-song *chorded*))
         (verse (first (song:song-sections song))))
    ;; chords come out of the words, each with its place
    (expect (equal '(("Abide with me, fast falls the eventide;"
                      "The darkness deepens;"
                      "Lord, with me abide."))
                   (song:section-slides verse))
            "the mark goes, the chords are not words")
    (expect (equal '((((0 . "Eb") (11 . "Bb/D") (20 . "Cm") (34 . "Ab"))
                      nil
                      ((6 . "Ab") (14 . "Eb"))))
                   (song:section-chords verse))
            "a chord line is the chords of the line under it, snapped to its words")
    (expect (= 1 (length (song:song-sections song))) "chords over no words are dropped")
    ;; the text format writes them back
    (expect (search "[Eb]Abide with [Bb/D]me, fast [Cm]falls the even[Ab]tide;"
                    (song:print-song song)))
    (expect (search "Lord, [Ab]with me [Eb]abide." (song:print-song song)))
    (expect (equalp (song:song-sections song)
                    (song:song-sections (song:parse-song (song:print-song song)))))
    ;; brackets around anything else are words
    (expect (equal "Sing [softly] now" (song:split-chords "Sing [softly] now")))
    (expect (null (song::label-line "[G]")))
    ;; a song without chords has no :CHORDS
    (expect (not (song:section-chords (first (song:song-sections (song:parse-song *abide*))))))
    ;; the slides carry them
    (let ((slide (first (song:song-deck song))))
      (expect (equal (first (song:section-chords verse)) (song:slide-chords slide)))
      (expect (not (song:slide-chords (first (song:song-deck (song:parse-song *abide*)))))))
    ;; a pasted sheet's chords go into the outline's song
    (multiple-value-bind (parts places)
        (song:outline (format nil "G        D~%Abide with me~%~%Chorus~%C~%Help of the helpless~%"))
      (let ((song (song:outline-song parts places :tags '((:tempo "Slow" nil)))))
        (expect (equal '(((((0 . "G") (11 . "D")))) ((((0 . "C")))))
                       (mapcar #'song:section-chords (song:song-sections song))))
        (expect (equal '((:tempo "Slow" nil)) (song:song-tags song)))))))

(deftest transposition (:suite plp)
  (expect (equal "A" (song:transpose-chord "G" 2)))
  (expect (equal "C#m7" (song:transpose-chord "Bm7" 2)))
  (expect (equal "Dbm7" (song:transpose-chord "Bm7" 2 :flats t)))
  (expect (equal "E/G#" (song:transpose-chord "D/F#" 2)))
  (expect (equal "Bbsus4" (song:transpose-chord "Asus4" 1 :flats t)))
  (expect (equal "F-C" (song:transpose-chord "G-D" -2)))
  (expect (equal "Bb" (song:transpose-chord "Bb" 12)) "no change keeps the spelling")
  (expect (equal "N.C." (song:transpose-chord "N.C." 3)))
  (expect (equal "x2" (song:transpose-chord "x2" 3)))
  ;; the key
  (let ((song (song:parse-song *chorded*)))
    (expect (equal "Eb" (song:song-key song)) "the key tag")
    (setf (song:song-tags song) '())
    (expect (equal "Eb" (song:song-key song)) "or the first chord")
    (expect (not (song:song-key (song:parse-song *abide*)))))
  (expect (song:flat-key-p "F"))
  (expect (song:flat-key-p "Gm"))
  (expect (song:flat-key-p "A#") "B flat by another name")
  (expect (not (song:flat-key-p "G")))
  (expect (not (song:flat-key-p "Em")))
  (expect (not (song:flat-key-p nil))))

(deftest a-musicians-chart (:suite plp)
  (let* ((deck (song:song-deck (song:parse-song *abide*)))
         (chart (song:deck-chart deck)))
    (expect (equal '(("1" 1) ("R" 1) ("R" 2) ("2" 1) ("B" 1) ("R2" 1)) (keys chart))
            "each slide once, as they first come")
    ;; a slide is shown where it next comes
    (let ((refrain (second chart)))
      (expect (eql 1 (song:deck-next deck 0 refrain)))
      (expect (eql 4 (song:deck-next deck 1 refrain)) "the refrain after verse 2")
      (expect (eql 1 (song:deck-next deck 5 refrain)) "round again")
      (expect (eql 0 (song:deck-next deck 0 (first chart))) "the only place it stands"))
    ;; the chords stand over the words
    (expect (equal "<div class='plp-line'>a &amp; b</div>" (console:chord-line-html "a & b" nil)))
    (expect (equal (concatenate 'string
                                "<div class='plp-line plp-chorded'>"
                                "<span class='plp-seg'>Lord, </span>"
                                "<span class='plp-seg'><span class='plp-chord'>Bb</span>with me </span>"
                                "<span class='plp-seg'><span class='plp-chord'>F C</span>&nbsp;</span>"
                                "</div>")
                   (console:chord-line-html "Lord, with me " '((6 . "Ab") (14 . "Eb") (99 . "Bb"))
                                            :semitones 2 :flats t)))
    (expect (search "<span class='plp-chord'>E</span>"
                    (console:chart-card-html (first (song:song-deck (song:parse-song *chorded*)))
                                             :semitones 1)))
    ;; the type is the largest that shows the whole song
    (multiple-value-bind (size width) (console:chart-font-size chart)
      (expect (uiop:string-prefix-p "clamp(0.7rem, max(min(" size))
      (expect (= 5 (count #\h size)) "one term for each number of columns, up to five")
      (expect (= 25 width) "a column fits the longest line, of 46 letters"))
    (expect (uiop:string-prefix-p "clamp(" (console:chart-font-size '())))))

(deftest tags-written (:suite plp)
  (expect (equal '(:mass "Communion" nil) (song:parse-tag "mass=Communion")))
  (expect (equal '(:liturgy "Christmas" "Dec 25") (song:parse-tag " liturgy = Christmas {Dec 25} ")))
  (expect (equal '(:a "b" "c {d}") (song:parse-tag "a=b {c {d}}")) "from the first { to the last }")
  (expect (equal '(:a "b {c" nil) (song:parse-tag "a=b {c")) "a note not closed is the name's")
  (expect (not (song:parse-tag "a={x}")) "no name")
  (expect (not (song:parse-tag "no tag")))
  ;; A run of { took time in the square of its length.
  (expect (promptly (lambda () (song:parse-tag (format nil "a=~A" (make-string 30000 :initial-element #\{)))))))

(deftest tags-a-text-can-hold (:suite plp)
  ;; The song form is saved through the song's text, which would make another
  ;; tag of one of these.
  (dolist (tag '((:tag "Rock; Roll" nil) (:tag "A {b}" nil) (:tag "a}" nil) (:mass "Joy" "a; b")))
    (expect (stringp (song:tag-problem tag)) (format nil "~S is refused" tag)))
  (dolist (tag '((:tag "Rock & Roll" nil) (:liturgy "Christmas" "Dec 25") (:a "b" "c {d}")))
    (expect (null (song:tag-problem tag)) (format nil "~S is taken" tag))
    (expect-equal tag (song:parse-tag (song:print-tag tag)))))

(deftest tags-by-name (:suite plp)
  (let ((known '((:mass "Communion" nil) (:liturgy "Advent" "Dec") (:tempo "Slow" nil)
                 (:theme "Slow" nil))))
    (expect (equal '(:mass "Communion" nil) (console::read-tag "mass=communion" known)))
    (expect (equal '(:liturgy "Advent" "Dec") (console::read-tag " advent " known)) "by its name")
    (expect (equal '(:theme "Joy" nil) (console::read-tag "theme=Joy" known)) "a new one")
    (expect (equal '(:tag "Joy" nil) (console::read-tag "Joy" known)) "a new one of no category")
    (expect (null (console::read-tag "  " known)))
    (multiple-value-bind (tag several) (console::read-tag "slow" known)
      (expect (not tag))
      (expect (= 2 (length several)) "a name two tags have"))))

(deftest chords-from-the-page (:suite plp)
  ;; A chord row over two lines of words, the second broken in two by the
  ;; page; and a chord over no words.
  (let ((lines (import:page-chords
                (list (word "Eb" 100 86 11) (word "Bb" 172 86 11)
                      (word "1." 60 100 11) (word "Abide" 100 100 11) (word "with" 124 100 11)
                      (word "me," 144 100 11) (word "fast" 160 100 11) (word "falls" 180 100 11)
                      (word "Ab" 100 126 11) (word "Cm" 400 126 11)
                      (word "The" 100 140 11) (word "darkness" 116 140 11)
                      (word "deepens;" 360 154 11) (word "(Ref.)" 396 154 11)
                      (word "G" 100 300 11)))))
    (expect (equal '("Abide with me, fast falls" (0 . "Eb") (20 . "Bb")) (first lines))
            "a chord over the end of a word is on the next, and the label is gone")
    (expect (equal '("The darkness" (0 . "Ab")) (second lines)))
    (expect (equal '("deepens;" (8 . "Cm")) (third lines))
            "a chord past the end of its line is the next line's, whose mark is gone")
    (expect (= 3 (length lines)) "a chord over no words is left out")
    ;; a song gets the chords of the lines it shares
    (let* ((song (song:parse-song (format nil "Title: T~%~%1.~%abide with me fast falls~%Other words~%The darkness~%~%2.~%Abide with me,~%fast falls~%")))
           (grafted (import:graft-chords lines song)))
      (expect (equal '((((0 . "Eb") (19 . "Bb")) nil ((0 . "Ab"))))
                     (song:section-chords (first (song:song-sections grafted))))
              "whatever the capitals and commas")
      (expect (equal '((((0 . "Eb")) ((5 . "Bb"))))
                     (song:section-chords (second (song:song-sections grafted))))
              "two lines the page has as one share its chords")
      (expect (not (song:section-chords (first (song:song-sections song)))) "the song itself is as it was")
      (expect (equalp (song:song-sections grafted)
                      (song:song-sections (import:graft-chords lines grafted)))
              "once is enough"))))

(deftest the-passphrase (:suite plp)
  (let ((db::*passphrase* "open sesame"))
    (expect (db:authorized-p "open sesame"))
    (expect (not (db:authorized-p "open sesamE")))
    (expect (not (db:authorized-p "open")))
    (expect (not (db:authorized-p nil))))
  (let ((db::*passphrase* nil))
    (expect (not (db:authorized-p "")) "with none set, nothing is allowed")
    (expect (not (db:authorized-p nil)))))

(deftest the-room (:suite plp)
  (expect (live:valid-code-p "AB12CD"))
  (expect (not (live:valid-code-p "ab12cd")))
  (expect (not (live:valid-code-p "../etc")))
  (expect (live:valid-code-p (live:new-code)))
  (expect (not (live:ensure-room "no")))
  (with-store
    (let* ((id (db:save-song (song:parse-song *abide*)))
           (other (db:save-song (song:parse-song (format nil "Title: Other~%~%1.~%words~%"))))
           (room (live:ensure-room (live:new-code)))
           (heard '()))
      (flet ((showing ()
               (let ((slide (getf (live:snapshot room) :slide)))
                 (and slide (list (song:slide-key slide) (song:slide-part slide))))))
        (expect (eq room (live:ensure-room (live:room-code room))))
        (live:subscribe room (lambda (what) (push what heard)))
        (live:subscribe room (lambda (what) (declare (ignore what)) (error "gone")))
        ;; a song goes up at its first slide, and the room's pages hear of it
        (expect (not (live:show-song room "custom/none")))
        (expect (live:show-song room id))
        (expect (equal '("1" 1) (showing)))
        (expect (equal '(:song) heard))
        (expect (= 1 (length (live::room-subscribers room)))
                "a subscriber that fails is dropped")
        ;; the keys
        (expect (live:press-key room " "))
        (expect (equal '("R" 1) (showing)))
        (live:press-key room "r")
        (expect (equal '("R" 2) (showing)))
        (live:press-key room "2")
        (expect (equal '("2" 1) (showing)))
        (live:press-key room "ArrowLeft")
        (expect (equal '("R" 2) (showing)))
        (live:press-key room "B")
        (expect (equal '("B" 1) (showing)))
        (live:press-key room "p")
        (expect (equal '("B" 1) (showing)) "no pre-chorus: nothing moves")
        (dotimes (i 5) (live:press-key room "PageDown"))
        (expect (equal '("R2" 1) (showing)) "the last slide holds")
        (expect (live:press-key room "ArrowUp"))
        (expect (equal '("B" 1) (showing)) "up is back")
        (expect (live:press-key room "ArrowDown"))
        (expect (equal '("R2" 1) (showing)) "down is on")
        (expect (not (live:press-key room "x")) "not a key of the map")
        (expect (not (live:press-key room "Shift")))
        ;; black and waiting
        (live:press-key room ".")
        (expect (eq :black (getf (live:snapshot room) :mode)))
        (live:press-key room " ")
        (expect (eq :lyrics (getf (live:snapshot room) :mode)))
        (expect (equal '("R2" 1) (showing)) "the first step forward only brings it back")
        (live:press-key room "w")
        (expect (eq :waiting (getf (live:snapshot room) :mode)))
        (live:press-key room "w")
        (expect (eq :lyrics (getf (live:snapshot room) :mode)))
        ;; the setlist
        (live:set-items room (list (cons id "") (cons other "")))
        (expect (eql 0 (getf (live:snapshot room) :position)))
        (expect (live:press-key room "n"))
        (expect (equal "Other" (song:song-title (getf (live:snapshot room) :song))))
        (expect (eql 1 (getf (live:snapshot room) :position)))
        (expect (not (live:step-song room 1)) "the end of the list")
        (live:press-key room "N" :shift t)
        (expect (eql 0 (getf (live:snapshot room) :position)))
        (expect (eql 1 (live:add-item room other :after-current t)))
        (expect (= 3 (length (getf (live:snapshot room) :items))))
        (expect (live:move-item room 0 1))
        (expect (eql 1 (getf (live:snapshot room) :position)) "the place follows the song")
        (expect (live:remove-item room 0))
        (expect (eql 0 (getf (live:snapshot room) :position)))
        (expect (not (live:move-item room 0 -1)))
        ;; the key a song is played in
        (live:show-song room id)
        (expect (eql 0 (getf (live:snapshot room) :transposition)))
        (setf heard '())
        (expect (live:transpose room 2))
        (expect (equal '(:song) heard) "the pages draw the song again")
        (live:transpose room -3)
        (expect (eql 11 (getf (live:snapshot room) :transposition)))
        (expect (equal (list (cons id 11)) (live:transpositions room)))
        (live:show-song room other)
        (expect (eql 0 (getf (live:snapshot room) :transposition)) "each song has its own")
        (live:show-song room id)
        (expect (eql 11 (getf (live:snapshot room) :transposition)))
        (live:transpose room nil)
        (expect (null (live:transpositions room)) "back in the written key")
        (live:set-items room (list (cons id "") (cons other ""))
                        :transpositions (list (cons other 5)))
        (expect (equal (list (cons other 5)) (live:transpositions room))
                "a setlist brings its keys")))))

(deftest the-clock (:suite plp)
  ;; 2026-11-20 00:42 UTC is 19:42 on the 19th in Ottawa, five hours behind.
  (let ((now (encode-universal-time 0 42 0 20 11 2026 0)))
    (expect (equal "19:42" (live:clock-text now 300)))
    (expect (equal "00:42" (live:clock-text now 0)))
    (expect (equal "18 min" (live:countdown-text now (+ now (* 18 60)))))
    (expect (equal "1 h 05 min" (live:countdown-text now (+ now (* 65 60)))))
    (expect (null (live:countdown-text now now)))
    (expect (null (live:countdown-text now nil)))
    (expect (eql (+ now (* 18 60)) (live:parse-clock "20:00" now 300)))
    (expect (eql (+ now (* 23 3600)) (live:parse-clock "18:42" now 300)) "tomorrow's")
    (expect (null (live:parse-clock "25:00" now 300)))
    (expect (null (live:parse-clock "soon" now 300)))
    (expect (equal "19:42 · 18 min" (screen:footer-clock now (+ now (* 18 60)) 300)))
    (expect (equal "19:42" (screen:footer-clock now nil 300)))))

(deftest the-pages (:suite plp)
  ;; the room's code in an address
  (expect (equal "AB12CD" (screen:path-code "/plp/screen/ab12cd" "/plp/screen/")))
  (expect (equal "AB12CD" (screen:path-code "/plp/console/AB12CD/" "/plp/console/")))
  (expect (not (screen:path-code "/plp/screen/" "/plp/screen/")))
  (expect (not (screen:path-code "/plp/screen/a/b" "/plp/screen/")))
  (expect (not (screen:path-code "/bible/1-1-1" "/plp/screen/")))
  ;; the type shrinks with the longest line and with the number of lines
  (expect (equal "min(10.71vw, 28.00vh)" (screen:font-size '("Abide with me"))))
  (expect (equal "min(3.75vw, 14.00vh)"
                 (screen:font-size (list (make-string 40 :initial-element #\a) "b" "c" "d"))))
  ;; words are escaped
  (let ((slide (first (song:song-deck
                       (song:parse-song (format nil "Title: T~%~%1.~%a <b> & 'c'~%"))))))
    (expect (equal "<div class='plp-line'>a &lt;b&gt; &amp; &#39;c&#39;</div>"
                   (screen:slide-html slide)))
    (expect (search "<kbd>1</kbd>Verse 1</div><div class='plp-line'>" (console:card-html slide))))
  (expect (equal "Abide With Me · Henry Francis Lyte"
                 (screen:footer-credit (song:parse-song *abide*))))
  (expect (equal "" (screen:footer-credit nil)))
  ;; a waiting image is a picture in the images directory and nothing else
  (with-temp-data-root ()
    (let ((file (uiop:subpathname (live:images-directory) "chapel.jpg")))
      (ensure-directories-exist file)
      (with-open-file (out file :direction :output) (write-string "jpeg" out))
      (with-open-file (out (uiop:subpathname (live:images-directory) "credits.txt")
                           :direction :output)
        (format out "chapel.jpg~CA. Photographer, CC BY-SA 4.0~%" #\Tab))
      (expect (equal '(("chapel.jpg" . "A. Photographer, CC BY-SA 4.0")) (live:waiting-images)))
      (expect (live:image-file "/plp-images/chapel.jpg"))
      (expect (not (live:image-file "/plp-images/credits.txt")))
      (expect (not (live:image-file "/plp-images/missing.jpg")))
      (expect (not (live:image-file "/plp-images/../store/heap.dat")))
      (expect (not (live:image-file "/assets/chapel.jpg"))))))

;;; Properties

(defparameter *note-names*
  (loop for letter across "CDEFGAB"
        append (loop for accidental in '("" "#" "b")
                     collect (format nil "~C~A" letter accidental)))
  "Every name of a note a chord is written with.")

(defun pitch-class (name)
  "The pitch class, 0 to 11 from C, of the note NAME."
  (mod (+ (position (char name 0) "C D EF G A B")
          (cond ((= (length name) 1) 0)
                ((char= (char name 1) #\#) 1)
                (t -1)))
       12))

(deftest transpositions-compose
    (:suite plp :trials 3000 :evidence (:max-failure-rate 1/1000)
     :claim "a note moved by A semitones and then by B is the note moved by A + B, in either spelling")
  (with-factors ((name (one-of *note-names*))
                 (a (integers -24 24))
                 (b (integers -24 24))
                 (flats (booleans)))
    (expect-equal (pitch-class (chords:transpose-name name (+ a b) flats))
                  (pitch-class (chords:transpose-name (chords:transpose-name name a flats) b flats)))))

(defparameter *storable-alphabet*
  (coerce (list #\a #\Space (code-char #xE9) (code-char #xD800) (code-char #xDBFF)
                (code-char #xDC00) (code-char #xDFFF) (code-char #xFFFD) (code-char #x1F600))
          'string)
  "Characters of the strings drawn for STORABLE: some surrogates, and what
sits beside them.")

(defun random-atom ()
  (case (below 3)
    (0 (cl-falsify:draw (string-of :alphabet *storable-alphabet* :max-length 6)
                        bhw/tests/test-utils:*prng*))
    (1 (below 100))
    (t (pick-symbol))))

(defun random-tree (depth)
  "A tree of conses, strings, numbers and symbols, up to DEPTH lists deep, of
a few items each and sometimes dotted; at the top, now and then a list of up
to 2000 atoms, whose spine STORABLE walks in a loop."
  (cond ((or (zerop depth) (chance 0.4)) (random-atom))
        ((and (= depth 4) (chance 0.05))
         (loop repeat (below 2000) collect (random-atom)))
        (t (let ((items (loop repeat (below 5) collect (random-tree (1- depth)))))
             (if (and items (chance 0.2))
                 (append items (random-atom))
                 items)))))

(defun pick-symbol ()
  (if (chance 0.5) :key nil))

(defun reference-storable (value)
  "VALUE with every surrogate in its strings replaced by U+FFFD."
  (typecase value
    (string (substitute-if (code-char #xFFFD) (lambda (c) (<= #xD800 (char-code c) #xDFFF)) value))
    (cons (cons (reference-storable (car value)) (reference-storable (cdr value))))
    (t value)))

(defun surrogate-free-p (value)
  (typecase value
    (string (notany (lambda (c) (<= #xD800 (char-code c) #xDFFF)) value))
    (cons (loop for tail = value then (cdr tail)
                while (consp tail)
                always (surrogate-free-p (car tail))
                finally (return (surrogate-free-p tail))))
    (t t)))

(deftest storable-leaves-no-surrogate
    (:suite plp :trials 3000 :evidence (:max-failure-rate 1/1000)
     :claim "STORE:STORABLE replaces every surrogate of a tree's strings with U+FFFD, changes nothing else, and gives a tree without one back as it is")
  (with-factors ((tree (generator "a tree of strings with surrogates, numbers and symbols"
                         (random-tree 4))))
    (let ((stored (store:storable tree)))
      (expect (equal (reference-storable tree) stored) "each surrogate replaced, nothing else changed")
      (expect (eq (surrogate-free-p tree) (eq stored tree)) "the tree itself back when it holds none"))))
