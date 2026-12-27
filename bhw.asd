;;;; SPDX-FileCopyrightText: 2021  Ben H. W. <foss@bhw.name>
;;;; SPDX-License-Identifier: AGPL-3.0-or-later

(asdf:defsystem "bhw"
  :name "bhw-www"
  :author " Ben H. W.<foss@bhw.name>"
  :maintainer " Ben H. W.<foss@bhw.name>"
  :description "Personal Web Application"
  :long-description
  "bhw-www is a personal web application: a website, a Douay-Rheims
Bible reader, a Slack bot that books vans, a praise lyrics presenter, a
household's grocery list and a feed reader's back end, served by one process."
  :license  "GNU Affero General Public License 3.0 or later"
  :homepage "https://www.bhw.name/blog/bhw-www-doc.html"
  :bug-tracker "https://github.com/bhwdev/bhw-www/issues"
  :source-control (:git "https://github.com/bhwdev/bhw-www.git")
  :class :package-inferred-system
  :pathname "src"
  :depends-on ("bhw/main")
  :in-order-to ((asdf:test-op (asdf:test-op "bhw/tests"))))

;; The functions formal/ proves things of: ACL2 books that SBCL compiles as
;; they stand (see src/acl2/package.lisp).  Not package-inferred, as a book
;; cannot define its package: package.lisp does, for all of them.
(asdf:defsystem "bhw/acl2"
  :pathname "src/acl2"
  :serial t
  :components ((:file "package")
               (:file "slides")
               (:file "deck")
               (:file "pitch")
               (:file "windows")
               (:file "reminder")))

(register-system-packages "clog" '(:clog-connection :clog-local))
(register-system-packages "clog/gui" '(:clog-gui))
;; The engine and its replication transport, without the HTTP API that the
;; full "graph-db" system adds (guix.scm builds only these two).
(register-system-packages "graph-db/replication" '(:graph-db))

;; Coalton's prelude and library, which its system "coalton" loads.
(register-system-packages "coalton" '(:coalton-prelude :coalton/string))

(asdf:defsystem "bhw/tests"
  :class :package-inferred-system
  :pathname "src/tests"
  :depends-on ("cl-falsify"
               ;; CLOG's parts the application does not load, so that the
               ;; build compiles them.
               "clog/media"
               "clog/extensions"
               "clog/gui"
               "bhw/tests/clog"
               "bhw/tests/http"
               "bhw/tests/acl2"
               "bhw/tests/main"
               "bhw/tests/bible"
               "bhw/tests/plp"
               "bhw/tests/local"
               "bhw/tests/grocery"
               "bhw/tests/feeds"
               "bhw/tests/slack-bot/nlp"
               "bhw/tests/slack-bot/booking-nlp"
               "bhw/tests/slack-bot/van-booking"
               "bhw/tests/slack-bot/bot"
               "bhw/tests/fuzz")
  ;; Run, as one run, the suite of each test package above, which is named
  ;; after the package's last component (BHW/TESTS/SLACK-BOT/NLP::NLP).
  ;; TEST-SYSTEM signals THRESHOLDS-EXCEEDED, failing the operation and so the
  ;; build, when a test ends falsified, flaky or inconclusive (or leaves the
  ;; run); skipped tests are allowed.  The seed is fixed, so that every build
  ;; draws the same trials: CL-FALSIFY:RUN without one draws others.
  :perform (asdf:test-op (op c)
                         (uiop:symbol-call
                          :cl-falsify :test-system
                          (loop :for name :in (asdf:system-depends-on c)
                                :when (uiop:string-prefix-p "bhw/tests/" name)
                                  :collect (format nil "~:@(~A::~A~)" name
                                                   (subseq name (1+ (position #\/ name
                                                                              :from-end t)))))
                          :seed 20261210)))
