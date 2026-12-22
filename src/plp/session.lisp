;;;; SPDX-FileCopyrightText: 2026  Ben H. W.<foss@bhw.name>
;;;; SPDX-License-Identifier: AGPL-3.0-or-later

(uiop:define-package #:bhw/plp/session
  (:use #:common-lisp)
  (:import-from #:clog-local
                #:define-local-function #:define-local-copies #:put #:cat #:pad #:fields
                #:trim #:whole-number #:place-of #:assoc-equal #:enumerate #:field)
  (:import-from #:bhw/acl2)
  (:export #:new-session #:put
           #:show-song #:go-to #:step-slide #:next-waiting-image #:set-mode
           #:semitones-of #:set-semitones #:transpose
           #:set-items #:add-place #:add-item #:move-item #:remove-item #:step-place
           #:show-place
           #:key-action #:row-step
           #:clock-text #:countdown-text #:parse-clock #:footer-clock #:credit-text
           #:merge-sessions #:read-session)
  (:documentation
   "What a session of presenting is, and what each thing done to it makes of
it: functions from a state to a state, which the server's rooms
(BHW/PLP/LIVE) and, when they have lost the server, the pages themselves
(BHW/PLP/LOCAL) both run.  All but the last two are local functions
(CLOG-LOCAL:DEFINE-LOCAL-FUNCTION): the browser has them in JavaScript.

A state is a plist:
  :EPOCH          a string of the room's own: another room of the same code,
                  after a restart of the server, has another
  :SONG           the id of the song showing, or NIL
  :INDEX          the slide showing, a place in the song's deck
  :MODE           :LYRICS, :BLACK or :WAITING
  :ITEMS          the setlist, a list of (song-id note)
  :POSITION       the place in it of the song showing, or NIL
  :END-TIME       a universal time, or NIL
  :FOOTER-P
  :WAITING-IMAGE  a file's name, or NIL
  :WAITING-TEXT
  :TRANSPOSITIONS a list of (song-id semitones), 1 to 11 above the written
                  key; a song not in it is played as written

What a function cannot know -- how many slides the song has, which waiting
images there are -- it is given.

MERGE-SESSIONS and READ-SESSION are the server's: what a page that comes back
says has become of its session, taken in."))

(in-package #:bhw/plp/session)

(define-local-function new-session (epoch)
  (list :epoch epoch :song nil :index 0 :mode :lyrics :items nil :position nil
        :end-time nil :footer-p t :waiting-image nil :waiting-text "" :transpositions nil))

;;; Slides

(define-local-function show-song (state id)
  "STATE with the song ID showing, at its first slide."
  (put (put (put (put state :song id) :index 0) :mode :lyrics)
       :position (or (place-of id (mapcar #'first (getf state :items)))
                     (getf state :position))))

(define-local-function go-to (state index count)
  "STATE at the slide INDEX of a deck of COUNT; STATE itself when there is no
such slide."
  (if (and (integerp index) (<= 0 index) (< index count))
      (put (put state :index index) :mode :lyrics)
      state))

(define-local-function step-slide (state delta count)
  "STATE DELTA slides on, within a deck of COUNT.  From black or waiting, the
first step forward only brings the slide back."
  (if (and (not (eq (getf state :mode) :lyrics)) (plusp delta))
      (put state :mode :lyrics)
      (put (put state :index (max 0 (min (+ (getf state :index) delta) (1- count))))
           :mode :lyrics)))

(define-local-function next-waiting-image (image images)
  "The name after IMAGE in IMAGES, round again from the last; NIL when there
are none."
  (let ((here (place-of image images)))
    (if images
        (nth (if here (mod (1+ here) (length images)) 0) images)
        nil)))

(define-local-function set-mode (state mode images)
  "STATE in MODE, or back to :LYRICS when it is in MODE already.  Each time
the waiting slide comes up it shows the next of IMAGES."
  (cond ((eq (getf state :mode) mode) (put state :mode :lyrics))
        ((eq mode :waiting)
         (put (put state :waiting-image
                   (next-waiting-image (getf state :waiting-image) images))
              :mode mode))
        (t (put state :mode mode))))

;;; Keys

(define-local-function semitones-of (state id)
  "How many semitones above its written key the song ID is played, 0 to 11."
  (or (second (assoc-equal id (getf state :transpositions))) 0))

(define-local-function set-semitones (state id semitones)
  (let ((others (remove-if (lambda (entry) (equal (first entry) id))
                           (getf state :transpositions)))
        (semitones (mod semitones 12)))
    (put state :transpositions
         (if (zerop semitones)
             others
             (append others (list (list id semitones)))))))

(define-local-function transpose (state delta)
  "STATE with the song showing played DELTA semitones higher than it is; in
its written key for a DELTA of NIL.  STATE itself when no song is showing."
  (let ((id (getf state :song)))
    (if id
        (set-semitones state id (if delta (+ (semitones-of state id) delta) 0))
        state)))

;;; The setlist

(define-local-function set-items (state items transpositions)
  "STATE with the setlist ITEMS, whose songs are played in the keys
TRANSPOSITIONS gives, and as written where it gives none.  The songs that are
not in ITEMS keep theirs."
  (let ((ids (mapcar #'first items)))
    (put (put (put state :items items)
              :position (and (getf state :song) (place-of (getf state :song) ids)))
         :transpositions
         (append (remove-if (lambda (entry) (place-of (first entry) ids))
                            (getf state :transpositions))
                 (remove-if (lambda (entry) (not (place-of (first entry) ids)))
                            transpositions)))))

(define-local-function add-place (state after-current)
  "Where ADD-ITEM puts a song."
  (if (and after-current (getf state :position))
      (1+ (getf state :position))
      (length (getf state :items))))

(define-local-function add-item (state id after-current)
  "STATE with the song ID in the setlist: at its end, or with AFTER-CURRENT
after the song showing."
  (let ((items (getf state :items)) (place (add-place state after-current)))
    (put state :items (append (subseq items 0 place)
                              (list (list id ""))
                              (nthcdr place items)))))

(define-local-function move-item (state place delta)
  "STATE with the PLACEth item of the setlist DELTA places on; STATE itself
where that is out of the list."
  (let* ((items (getf state :items)) (to (+ place delta)) (count (length items)))
    (if (and (<= 0 place) (< place count) (<= 0 to) (< to count))
        (put (put state :items
                  (mapcar (lambda (entry)
                            (cond ((eql (first entry) place) (nth to items))
                                  ((eql (first entry) to) (nth place items))
                                  (t (second entry))))
                          (enumerate items)))
             :position
             (cond ((eql (getf state :position) place) to)
                   ((eql (getf state :position) to) place)
                   (t (getf state :position))))
        state)))

(define-local-function remove-item (state place)
  "STATE without the PLACEth item of the setlist."
  (let ((items (getf state :items)) (position (getf state :position)))
    (if (and (<= 0 place) (< place (length items)))
        (put (put state :items (append (subseq items 0 place) (nthcdr (1+ place) items)))
             :position (cond ((null position) nil)
                             ((= position place) nil)
                             ((> position place) (1- position))
                             (t position)))
        state)))

(define-local-function step-place (state delta)
  "The place in the setlist DELTA on from the song showing, or its first when
none of it is; NIL when there is no such place."
  (let ((place (if (getf state :position) (+ (getf state :position) delta) 0)))
    (and (<= 0 place) (< place (length (getf state :items))) place)))

(define-local-function show-place (state place)
  "STATE with the song at PLACE of its setlist showing, which there is."
  (put (show-song state (first (nth place (getf state :items)))) :position place))

;;; What a key means

(define-local-function key-action (key shift)
  "What the key KEY (a DOM key value) asks, SHIFT held or not: (:STEP delta),
\(:JUMP group), (:MODE mode) or (:SONG delta); NIL for a key that is not of
the map (BHW/PLP/LIVE:PRESS-KEY)."
  (let ((key (if (= (length key) 1) (string-upcase key) key)))
    (cond ((place-of key '(" " "ArrowRight" "ArrowDown" "PageDown")) (list :step 1))
          ((place-of key '("ArrowLeft" "ArrowUp" "PageUp")) (list :step -1))
          ((equal key "C") (list :jump "R"))
          ((place-of key '("1" "2" "3" "4" "5" "6" "7" "8" "9" "R" "B" "P" "T" "O"))
           (list :jump key))
          ((equal key ".") (list :mode :black))
          ((equal key "W") (list :mode :waiting))
          ((equal key "N") (list :song (if shift -1 1)))
          (t nil))))

(define-local-function row-step (index count columns direction)
  "The index of the card above (DIRECTION -1) or below (1) the INDEXth of
COUNT cards in rows of COLUMNS: under a card that has none below it but a
row is left, the last card; INDEX itself where there is no row to go to."
  (let ((target (+ index (* direction columns))))
    (cond ((< target 0) index)
          ((< target count) target)
          ((< (floor index columns) (floor (1- count) columns)) (1- count))
          (t index))))

;; Where a slide next stands in the deck: the browser's copy of the function
;; formal/deck.lisp proves things of.
(define-local-copies (asdf:system-relative-pathname "bhw/acl2" "src/acl2/deck.lisp")
  bhw/acl2::index-from bhw/acl2:deck-next)

;;; The clock

(define-local-function clock-text (universal-time offset-minutes)
  "The time of day of UNIVERSAL-TIME, as \"19:42\", where the clocks are
OFFSET-MINUTES behind UTC (what JavaScript's getTimezoneOffset gives: 300 in
Ottawa in winter)."
  (let ((minutes (floor (mod (- universal-time (* 60 offset-minutes)) 86400) 60)))
    (cat (pad (floor minutes 60)) ":" (pad (mod minutes 60)))))

(define-local-function countdown-text (now end-time)
  "What is left of the session at NOW, as \"18 min\" or \"1 h 05 min\"; NIL
when there is no END-TIME or it has passed."
  (if (and end-time (> end-time now))
      (let ((minutes (floor (+ (- end-time now) 59) 60)))
        (if (< minutes 60)
            (cat minutes " min")
            (cat (floor minutes 60) " h " (pad (mod minutes 60)) " min")))
      nil))

(define-local-function parse-clock (text now offset-minutes)
  "The next universal time after NOW at which the clocks OFFSET-MINUTES
behind UTC show TEXT, \"20:00\" or \"8:05\"; NIL when TEXT is not a time."
  (let* ((parts (fields (trim text) ":.h"))
         (hour (whole-number (first parts)))
         (minute (if (rest parts) (whole-number (second parts)) nil)))
    (if (and (= (length parts) 2)
             hour minute
             (<= (length (first parts)) 2)
             (= (length (second parts)) 2)
             (< hour 24) (< minute 60))
        (let* ((local (- now (* 60 offset-minutes)))
               (at (+ (* 86400 (floor local 86400)) (* 3600 hour) (* 60 minute))))
          (+ (if (> at local) at (+ at 86400)) (* 60 offset-minutes)))
        nil)))

(define-local-function footer-clock (now end-time offset)
  "What the screen's lower left corner says at NOW: the time, and what is left
until END-TIME if that is to come."
  (let ((left (countdown-text now end-time)))
    (cat (clock-text now offset) (if left " · " nil) left)))

(define-local-function credit-text (title writers)
  "What the screen's lower right corner says of a song."
  (cat title (if writers " · " nil) writers))

;;; A page's session, come back

(defparameter *merged-together*
  '((:song :index :mode :waiting-image) (:items) (:transpositions)
    (:end-time) (:footer-p) (:waiting-text))
  "What of a session is taken from one side or the other as a whole.  The
:POSITION goes with the :SONG, but does not count as a change of its own: it
moves with the setlist too.")

(defun untouched-p (state)
  "True when nothing has been done yet in STATE's room."
  (equal (list* :epoch (getf state :epoch) (cddr (new-session nil))) state))

(defun placed (state)
  "STATE with its :POSITION on its song, wherever its setlist now has that."
  (let ((ids (mapcar #'first (getf state :items)))
        (position (getf state :position))
        (song (getf state :song)))
    (if (and position (equal song (nth position ids)))
        state
        (put state :position (and song (place-of song ids))))))

(defun merge-sessions (base mine theirs &key newer)
  "What the room's state is to be, whose state is THEIRS, when a page comes
back that last knew it as BASE and now has it as MINE (either may be NIL),
NEWER when it was changed there after the room last was.

Of each part (*MERGED-TOGETHER*) that one side alone has changed, the change
is taken; of one that both have, the later: a musician's page that comes back
does not take the screen from the operator, who has gone on, nor does the
operator's own lose what was shown without the server.  A room that is not
the one the page knew (the server has started again) takes the page's session
whole if it has not been used itself, or the page's is newer."
  (cond ((null mine) theirs)
        ((and base (equal (getf base :epoch) (getf theirs :epoch)))
         (let ((state theirs))
           (dolist (keys *merged-together*)
             (flet ((part (from) (mapcar (lambda (key) (getf from key)) keys)))
               (when (and (not (equal (part mine) (part base)))
                          (or newer (equal (part theirs) (part base))))
                 (loop for key in (if (member :song keys) (cons :position keys) keys)
                       do (setf state (put state key (getf mine key)))))))
           (placed state)))
        ((or newer (untouched-p theirs))
         (placed (put mine :epoch (getf theirs :epoch))))
        (t theirs)))

(defparameter *max-items* 500 "The most songs in a setlist a page may bring.")

(defun read-session (value &key deck-length images)
  "The state that VALUE writes, which a page sent (CLOG-LOCAL:READ-VALUE), or
NIL when it writes none.  Anyone can send anything: what is not as it should
be is left out.  DECK-LENGTH is a function of a song's id that gives how many
slides it has, or NIL for a song there is not; IMAGES are the names of the
waiting images."
  (labels ((text (value limit)
             (if (stringp value) (subseq value 0 (min limit (length value))) ""))
           (song-p (id)
             (and (stringp id) (<= (length id) 200) (funcall deck-length id) t))
           (entries (key valid-p)
             ;; The (id x) of a list, as many as are allowed.
             (let ((value (field value key)))
               (and (listp value)
                    (loop for entry in value
                          repeat *max-items*
                          when (and (consp entry) (= 2 (length entry))
                                    (song-p (first entry))
                                    (funcall valid-p (second entry)))
                            collect entry)))))
    (when (stringp (field value :epoch))
      (let* ((song (and (song-p (field value :song)) (field value :song)))
             (items (loop for (id note) in (entries :items #'stringp)
                          collect (list id (text note 200))))
             (index (field value :index))
             (position (field value :position))
             (end-time (field value :end-time)))
        (list :epoch (text (field value :epoch) 40)
              :song song
              :index (if (and song (integerp index))
                         (max 0 (min index (1- (funcall deck-length song))))
                         0)
              :mode (or (find (field value :mode) '(:black :waiting)
                              :test #'equal
                              :key (lambda (mode) (format nil ":~(~A~)" mode)))
                        :lyrics)
              :items items
              :position (and (integerp position) (< -1 position (length items)) position)
              :end-time (and (integerp end-time) (< 0 end-time (expt 2 40)) end-time)
              :footer-p (and (field value :footer-p) t)
              :waiting-image (find (field value :waiting-image) images :test #'equal)
              :waiting-text (text (field value :waiting-text) 1000)
              :transpositions (loop for (id semitones)
                                      in (entries :transpositions
                                                  (lambda (n) (and (integerp n) (< 0 n 12))))
                                    collect (list id semitones)))))))
