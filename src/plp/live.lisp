;;;; SPDX-FileCopyrightText: 2026  Ben H. W.<foss@bhw.name>
;;;; SPDX-License-Identifier: AGPL-3.0-or-later

(uiop:define-package #:bhw/plp/live
  (:use #:common-lisp)
  ;; CL:ROOM reports on memory; here a room is a session of presenting.
  (:shadow #:room)
  (:import-from #:bordeaux-threads)
  (:import-from #:cl-ppcre)
  (:import-from #:bhw/plp/session #:clock-text #:countdown-text #:parse-clock)
  (:local-nicknames (#:song #:bhw/plp/song)
                    (#:db #:bhw/plp/database)
                    (#:session #:bhw/plp/session))
  (:export #:room #:room-code #:room-song #:room-deck #:room-index #:room-mode
           #:room-items #:room-position #:room-end-time #:room-footer-p
           #:room-waiting-image #:room-waiting-text #:room-transposition
           #:valid-code-p #:new-code #:ensure-room #:find-room #:sweep-rooms
           #:subscribe #:unsubscribe
           #:snapshot #:room-state #:adopt
           #:show-song #:go-to #:step-slide #:jump #:set-mode #:press-key
           #:transpose #:transpositions
           #:set-items #:add-item #:move-item #:remove-item #:show-item #:step-song
           #:set-end-time #:set-footer #:set-waiting-text
           #:images-directory #:waiting-images #:image-file
           #:clock-text #:countdown-text #:parse-clock)
  (:documentation
   "What is on the screen, and who is watching.

A ROOM is one session of presenting: the song and its deck of slides, the
slide showing, the mode (:LYRICS, :BLACK or :WAITING), the working setlist,
the session's end time, and how far from its written key each song is played
for the musicians' pages.  Its code is in the address of its console and
of its screens, which is all that ties them together: whoever opens
/plp/screen/CODE sees what /plp/console/CODE drives.  Rooms live in memory
only; one nobody has touched for a day is dropped.

A page subscribes a function to its room and is called, with what changed
(:SLIDE, :SONG, :LIST or :SESSION), after every change, in the thread that
made it, which is often another page's: the console and the screen have it
post the drawing to their own page's thread (CLOG:POST), and unsubscribe when
their page closes.  A subscriber that signals an error is dropped.

PRESS-KEY is the key map, the same for the console and for a screen that is
driven directly.

What a room holds and what is done to it are BHW/PLP/SESSION's, which the
pages run themselves while they have no server; ADOPT takes in what became of
the session there."))

(in-package #:bhw/plp/live)

(defstruct room
  code
  (lock (bordeaux-threads:make-recursive-lock "plp-room"))
  ;; What BHW/PLP/SESSION says a session is, and the song showing, read from
  ;; the store when it was put up, with its slides.
  state song (deck '())
  (subscribers '()) (next-subscriber 0)
  (touched (get-universal-time)))

(defun room-index (room) (getf (room-state room) :index))
(defun room-mode (room) (getf (room-state room) :mode))
(defun room-position (room) (getf (room-state room) :position))
(defun room-end-time (room) (getf (room-state room) :end-time))
(defun room-footer-p (room) (getf (room-state room) :footer-p))
(defun room-waiting-image (room) (getf (room-state room) :waiting-image))
(defun room-waiting-text (room) (getf (room-state room) :waiting-text))

(defun room-items (room)
  "ROOM's setlist, a list of (song-id . note)."
  (loop for (id note) in (getf (room-state room) :items) collect (cons id note)))

(defvar *rooms* (make-hash-table :test #'equal)
  "The rooms by code.")

(defvar *rooms-lock* (bordeaux-threads:make-lock "plp-rooms"))

(defparameter *room-lifetime* (* 24 60 60)
  "Seconds after its last change that a room nobody watches is dropped.")

(defun valid-code-p (code)
  "True when CODE can be a room's: four to twelve capitals and digits."
  (and (stringp code) (cl-ppcre:scan "^[A-Z0-9]{4,12}$" code) t))

(defun random-code ()
  "Six characters, without the ones read for each other."
  (let ((alphabet "ABCDEFGHJKLMNPQRSTUVWXYZ23456789")
        (state (make-random-state t)))
    (map 'string (lambda (i)
                   (declare (ignore i))
                   (char alphabet (random (length alphabet) state)))
         "123456")))

(defun new-code ()
  "A code no room has."
  (loop for code = (random-code)
        unless (gethash code *rooms*) return code))

(defun sweep-rooms (&optional (now (get-universal-time)))
  "Drop the rooms that nobody watches and nobody has changed for a day."
  (bordeaux-threads:with-lock-held (*rooms-lock*)
    (maphash (lambda (code room)
               (when (and (null (room-subscribers room))
                          (> (- now (room-touched room)) *room-lifetime*))
                 (remhash code *rooms*)))
             *rooms*)))

(defun find-room (code)
  (bordeaux-threads:with-lock-held (*rooms-lock*)
    (gethash code *rooms*)))

(defun ensure-room (code)
  "The room whose code is CODE, made when there is none: a console's address
outlives a restart of the server.  NIL when CODE is not a VALID-CODE-P."
  (when (valid-code-p code)
    (sweep-rooms)
    (bordeaux-threads:with-lock-held (*rooms-lock*)
      (or (gethash code *rooms*)
          (setf (gethash code *rooms*)
                (make-room :code code :state (session:new-session (random-code))))))))

;;; Subscribers

(defun subscribe (room function)
  "Have FUNCTION called with what changed after every change to ROOM.
Returns what UNSUBSCRIBE takes."
  (bordeaux-threads:with-recursive-lock-held ((room-lock room))
    (let ((id (incf (room-next-subscriber room))))
      (push (cons id function) (room-subscribers room))
      id)))

(defun unsubscribe (room id)
  (bordeaux-threads:with-recursive-lock-held ((room-lock room))
    (setf (room-subscribers room)
          (remove id (room-subscribers room) :key #'car))))

(defun notify (room what)
  (dolist (subscriber (bordeaux-threads:with-recursive-lock-held ((room-lock room))
                        (copy-list (room-subscribers room))))
    (handler-case (funcall (cdr subscriber) what)
      (error () (unsubscribe room (car subscriber))))))

(defmacro changing ((room what) &body body)
  "Run BODY holding ROOM's lock, then tell its subscribers that WHAT changed.
Returns BODY's value."
  (let ((r (gensym "ROOM")))
    `(let ((,r ,room))
       (prog1 (bordeaux-threads:with-recursive-lock-held ((room-lock ,r))
                (setf (room-touched ,r) (get-universal-time))
                ,@body)
         (notify ,r ,what)))))

(defun snapshot (room)
  "ROOM's state as a plist, read under its lock: :SONG, :DECK, :INDEX, :MODE,
:SLIDE (the one showing, or NIL), :NEXT (the one after it), :ITEMS,
:POSITION, :END-TIME, :FOOTER-P, :WAITING-IMAGE, :WAITING-TEXT and
:TRANSPOSITION (see ROOM-TRANSPOSITION)."
  (bordeaux-threads:with-recursive-lock-held ((room-lock room))
    (let ((deck (room-deck room)) (index (room-index room)))
      (list :song (room-song room) :deck deck :index index :mode (room-mode room)
            :slide (nth index deck) :next (nth (1+ index) deck)
            :items (room-items room) :position (room-position room)
            :end-time (room-end-time room) :footer-p (room-footer-p room)
            :waiting-image (room-waiting-image room)
            :waiting-text (room-waiting-text room)
            :transposition (room-transposition room)))))

;;; Slides

(defun change (room function &rest arguments)
  "Make what FUNCTION, one of BHW/PLP/SESSION's, makes of ROOM's state with
ARGUMENTS the room's state.  Returns true when that is another."
  (let ((state (apply function (room-state room) arguments)))
    (prog1 (not (equal state (room-state room)))
      (setf (room-state room) state))))

(defun put-up (room song)
  "Have ROOM's song be SONG, with its slides; the state is not changed."
  (setf (room-song room) song
        (room-deck room) (and song (song:song-deck song))))

(defun show-song (room id)
  "Put the song whose id is ID on ROOM's screen, at its first slide.  Returns
NIL when there is no such song."
  (let ((song (db:find-song id)))
    (when song
      (changing (room :song)
        (put-up room song)
        (change room #'session:show-song id))
      t)))

(defun room-transposition (room)
  "How many semitones above its written key ROOM plays the song showing: 0
to 11."
  (bordeaux-threads:with-recursive-lock-held ((room-lock room))
    (session:semitones-of (room-state room) (getf (room-state room) :song))))

(defun transpose (room delta)
  "Play the song showing in ROOM DELTA semitones higher than it is played
now, for as long as the room lives; a DELTA of NIL puts it back in its
written key.  Returns NIL when no song is showing."
  (changing (room :song)
    (change room #'session:transpose delta)
    (and (room-song room) t)))

(defun transpositions (room)
  "The songs ROOM plays in another key than they are written in, as a list
of (song-id . semitones), by id: what a setlist is saved with."
  (bordeaux-threads:with-recursive-lock-held ((room-lock room))
    (sort (loop for (id semitones) in (getf (room-state room) :transpositions)
                collect (cons id semitones))
          #'string< :key #'car)))

(defun go-to (room index)
  "Show the slide at INDEX of ROOM's deck, if it has one."
  (changing (room :slide)
    (change room #'session:go-to index (length (room-deck room)))))

(defun step-slide (room delta)
  "Show the slide DELTA after the one showing, staying within the deck.  From
black or waiting, the first step forward only brings the slide back."
  (changing (room :slide)
    (change room #'session:step-slide delta (length (room-deck room)))))

(defun jump (room group)
  "Show the slide that the key GROUP (\"2\", \"R\", \"B\") leads to; see
BHW/PLP/SONG:DECK-JUMP.  Returns NIL when the song has no such section."
  (changing (room :slide)
    (let ((index (song:deck-jump (room-deck room)
                                 (and (eq (room-mode room) :lyrics) (room-index room))
                                 group)))
      (when index
        (change room #'session:go-to index (length (room-deck room)))
        t))))

(defun set-mode (room mode)
  "Put ROOM in MODE, or back to :LYRICS when it is in MODE already.  Each
time the waiting slide comes up it shows the next image."
  (changing (room :slide)
    (change room #'session:set-mode mode (mapcar #'car (waiting-images)))))

;;; The setlist

(defun set-items (room items &key transpositions)
  "Make ITEMS, a list of (song-id . note), ROOM's setlist, and play its songs
in the keys TRANSPOSITIONS gives, a list of (song-id . semitones): a song of
ITEMS it does not name, in the key it is written in."
  (changing (room :list)
    (change room #'session:set-items
            (loop for (id . note) in items collect (list id (or note "")))
            (loop for (id . semitones) in (remove-duplicates transpositions
                                                             :key #'car :test #'equal
                                                             :from-end t)
                  when (and (integerp semitones) (plusp (mod semitones 12)))
                    collect (list id (mod semitones 12)))))
  ;; The song showing may be in another key now.
  (notify room :song))

(defun add-item (room id &key after-current)
  "Add the song ID to ROOM's setlist: at the end, or with AFTER-CURRENT after
the song showing.  Returns its place."
  (changing (room :list)
    (prog1 (session:add-place (room-state room) after-current)
      (change room #'session:add-item id after-current))))

(defun move-item (room place delta)
  "Move the PLACEth item of ROOM's setlist DELTA places, within the list."
  (changing (room :list)
    (change room #'session:move-item place delta)))

(defun remove-item (room place)
  "Take the PLACEth item out of ROOM's setlist."
  (changing (room :list)
    (change room #'session:remove-item place)))

(defun show-item (room place)
  "Show the song at PLACE of ROOM's setlist.  Returns NIL when the list has
no such place or the store no such song."
  (let* ((item (and (integerp place) (>= place 0)
                    (nth place (getf (snapshot room) :items))))
         (song (and item (db:find-song (car item)))))
    (when song
      (changing (room :song)
        (put-up room song)
        (change room #'session:show-song (car item))
        (when (< place (length (room-items room)))
          (change room #'session:show-place place)))
      (notify room :list)
      t)))

(defun step-song (room delta)
  "Show the song DELTA places on in ROOM's setlist from the one showing, or
its first when none of it is.  Returns NIL at either end."
  (show-item room (session:step-place (room-state room) delta)))

;;; The session

(defun set-end-time (room universal-time)
  "Count ROOM's footer down to UNIVERSAL-TIME; NIL for no countdown."
  (changing (room :session)
    (change room #'session:put :end-time universal-time)))

(defun set-footer (room show-p)
  (changing (room :session)
    (change room #'session:put :footer-p (and show-p t))))

(defun set-waiting-text (room text)
  (changing (room :session)
    (change room #'session:put :waiting-text (or text ""))))

(defun adopt (room base mine age)
  "Take into ROOM what became of its session in a page that comes back: BASE
as the page last had it from here, MINE as it is there now, both as
CLOG-LOCAL:READ-VALUE read them, and AGE, how many seconds ago it changed
there, or NIL.  BHW/PLP/SESSION's READ-SESSION and MERGE-SESSIONS say what is
taken.  Returns true when it changed the room."
  (let* ((songs (make-hash-table :test #'equal))
         (images (mapcar #'car (waiting-images))))
    (labels ((song-of (id)
               (multiple-value-bind (song known) (gethash id songs)
                 (if known song (setf (gethash id songs) (db:find-song id)))))
             (deck-length (id)
               (and (song-of id) (length (song:song-deck (song-of id)))))
             (read-it (value)
               (session:read-session value :deck-length #'deck-length :images images)))
      (let ((base (read-it base)) (mine (read-it mine)) (changed nil))
        (bordeaux-threads:with-recursive-lock-held ((room-lock room))
          (let* ((theirs (room-state room))
                 (now (get-universal-time))
                 (state (session:merge-sessions
                         base mine theirs
                         :newer (and (integerp age)
                                     (>= (- now age) (room-touched room))))))
            (unless (equal state theirs)
              (setf changed t
                    (room-state room) state
                    (room-touched room) now)
              (unless (equal (getf state :song) (getf theirs :song))
                (put-up room (and (getf state :song) (song-of (getf state :song))))))))
        (when changed
          (mapc (lambda (what) (notify room what)) '(:song :list :session)))
        changed))))

;;; Keys

(defun press-key (room key &key shift)
  "Do in ROOM what the key KEY (a DOM key value: \"r\", \"ArrowRight\", \" \")
does, SHIFT held or not.  Returns true when the key is one of the map's
\(BHW/PLP/SESSION:KEY-ACTION):

  Space, ArrowRight, ArrowDown,
  PageDown                      the next slide of the song's order
  ArrowLeft, ArrowUp, PageUp    the one before (the console, whose cards
                                stand in rows, takes ArrowUp and ArrowDown
                                itself, for the card above and below)
  1-9                           verse N
  R or C, B, P, T, O            refrain, bridge, pre-chorus, tag or build,
                                outro or coda; again for the section's next
                                slide or its second (Refrain 2)
  .                             black, and back
  W                             the waiting slide, and back
  N, Shift+N                    the next, the previous song of the setlist"
  (destructuring-bind (&optional verb argument) (session:key-action key shift)
    (when verb
      (ecase verb
        (:step (step-slide room argument))
        (:jump (jump room argument))
        (:mode (set-mode room argument))
        (:song (step-song room argument)))
      t)))

;;; Waiting images

(defun images-directory ()
  "<data-root>/plp/images/, the pictures of the waiting slide; credits.txt
there gives a line of credit for each: its file name, a tab, the credit."
  (uiop:subpathname (db:plp-directory) "images/"))

(defun waiting-images ()
  "The waiting slide's pictures as a list of (file-name . credit), by name;
the credit is NIL for a file that credits.txt does not list."
  (let* ((directory (images-directory))
         (credits (let ((file (uiop:subpathname directory "credits.txt")))
                    (and (probe-file file)
                         (loop for line in (uiop:read-file-lines file :external-format :utf-8)
                               for tab = (position #\Tab line)
                               when tab
                                 collect (cons (subseq line 0 tab)
                                               (string-trim " " (subseq line (1+ tab)))))))))
    (sort (loop for file in (uiop:directory-files directory)
                for name = (file-namestring file)
                when (member (pathname-type file) '("jpg" "jpeg" "png" "webp")
                             :test #'string-equal)
                  collect (cons name (cdr (assoc name credits :test #'string=))))
          #'string< :key #'car)))

(defun image-file (path)
  "The file of the waiting image that the request path PATH,
/plp-images/NAME, asks for; NIL when PATH is not such a path or the images
directory has no picture of that name."
  (cl-ppcre:register-groups-bind (name)
      ("^/plp-images/([A-Za-z0-9_][A-Za-z0-9_.-]*\\.(?i:jpe?g|png|webp))$" path)
    (probe-file (uiop:subpathname (images-directory) name))))
