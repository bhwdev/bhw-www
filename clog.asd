;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;; CLOG - The Common Lisp Omnificent GUI                                 ;;;;
;;;; (c) 2020-2024 David Botton                                            ;;;;
;;;; License BSD 3 Clause                                                  ;;;;
;;;;                                                                       ;;;;
;;;; clog.asd                                                              ;;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;;; bhw-www's fork of CLOG, in clog/ (see clog/README.org).  This
;;; file is here, beside bhw.asd, so that ASDF finds it wherever
;;; it is told to look for that one.

;;; The core is the system CLOG; the rest of upstream's parts this fork keeps
;;; are systems of their own, loaded by those who use them.

(asdf:defsystem #:clog
  :description "CLOG - The Common Lisp Omnificent GUI: bhw-www's fork,
its core on Hunchentoot"
  :author "David Botton <david@botton.com>"
  :license  "BSD"
  :version "2.4"
  :pathname "clog/"
  :serial t
  :depends-on (#:alexandria #:bordeaux-threads #:cl-base64 #:cl-ppcre #:closer-mop
               #:flexi-streams #:hunchentoot #:ironclad #:trivial-gray-streams
               #:usocket)
  :components ((:module "static-files"
                :components ((:static-file "js/boot.js")
                             (:static-file "js/local.js")
                             (:static-file "js/worker.js")))
               (:module "source"
                :components (;; Connectivity
                             (:file "clog-connection")
                             (:file "clog-websocket")
                             (:file "clog-local")
                             (:file "clog-connection-websockets")
                             ;; CLOG Framework
                             (:file "clog")
                             (:file "clog-system")
                             (:file "clog-utilities")
                             ;; Base System
                             (:file "clog-base")
                             (:file "clog-element")
                             ;; DOM Elements
                             (:file "clog-body")
                             (:file "clog-document")
                             (:file "clog-window")
                             (:file "clog-location")
                             (:file "clog-navigator")
                             (:file "clog-style")
                             ;; HTML Elements
                             (:file "clog-element-common")
                             (:file "clog-form")))))

(asdf:defsystem #:clog/media
  :description "CLOG's multimedia elements and canvas"
  :license "BSD"
  :pathname "clog/source/"
  :serial t
  :depends-on (#:clog)
  :components ((:file "clog-multimedia")
               (:file "clog-canvas")))

(asdf:defsystem #:clog/extensions
  :description "CLOG's panels, trees, presentations and data binding"
  :license "BSD"
  :pathname "clog/source/"
  :serial t
  :depends-on (#:clog)
  :components ((:file "clog-panel")
               (:file "clog-tree")
               (:file "clog-presentations")
               (:file "clog-data")))

(asdf:defsystem #:clog/gui
  :description "CLOG-GUI, the desktop GUI abstraction (windows, menus,
dialogs), with w3.css from CLOG's static files"
  :license "BSD"
  :pathname "clog/source/"
  :depends-on (#:clog)
  :components ((:file "clog-gui")))
