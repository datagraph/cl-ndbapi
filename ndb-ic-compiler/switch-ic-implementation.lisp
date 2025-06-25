;;; Copyright (c) 2024 Max-Gerd Retzlaff <mgr@matroid.org>, Datagraph GmbH.
;;; Distributed under the terms of the GNU General Public License, Version 2.0,
;;; see file LICENSE in the top level directory of this repository.

(in-package :ndb-interpreted-code.internal)

;; controlling the mode: ndbapi or lisp

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *default-base-implementation* 'ic.ndbapi #+(or)'ic.lisp)

  (defvar *compiler-file-path*) ;; deferred, will be defined in ndb-ic-compiler.lisp

  (defun ic:switch-ic-implementation (package &key do-not-warn (reload-ic t))
    "switch between IC.LISP and IC.NDBAPI"
    (cl:do-external-symbols (symbol (cl:find-package package))
      (shadowing-import symbol 'ic)
      (export symbol 'ic))
    (when reload-ic
      (load (compile-file *compiler-file-path*)))
    (unless do-not-warn
      (warn "You have to recompile all code using NDB interpreted code now!")))

  (defun ic:ic-lisp-mode-p ()
    (macro-function (find-symbol "DEF-LABEL" "IC")))


  ;; initial loading of default base implementation
  (unless (find-symbol "DEF-LABEL" "IC")
    (ic:switch-ic-implementation *default-base-implementation*
                                 :do-not-warn t
                                 :reload-ic nil)))
