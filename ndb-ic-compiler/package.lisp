;;; Copyright (c) 2024 Max-Gerd Retzlaff <mgr@matroid.org>, Datagraph GmbH.
;;; Distributed under the terms of the GNU General Public License, Version 2.0,
;;; see file LICENSE in the top level directory of this repository.

(in-package :cl-user)

(defpackage :ic
  (:nicknames :ndb-interpreted-code)
  ;; do not use USE here but do the default loading with ic:switch-ic-implementation
  ;;   (:use :ndb-interpreted-code.lisp)
  ;; (this also safes from repeating all exports of ndbapi.ic here in exports)
  (:export ;; from this package
           :with-compiled-ic
           :when
           :if
           :cond
           :while
           :block
           :setf
           :switch-ic-implementation
           :ic-lisp-mode-p
           ;; meta commands
           :branch-ne-const
           :branch-ne-zero
           :branch-ne-one
           :branch-ne-two
           :evenp-reg
           ;; virtual commands just for :branch-ne-zero/one/two
           :null
           :zerop
           :onep
           :twop))

(defpackage :ic.i
  (:nicknames :ndb-interpreted-code.internal)
  (:use :common-lisp))

(defpackage :ic.lisp
  (:nicknames :ndb-interpreted-code.lisp)
  (:use :common-lisp)
  (:export ;; offset to begin of memory used, see docstring of:
           :*memory-begin*
           ;; ic commands usually offered by ndbapi.ic
           :branch-eq
           :branch-ne
           :branch-gt
           :branch-lt
           :branch-ge
           :branch-le
           :branch-eq-null
           :branch-ne-null
           :interpret-exit-ok
           :interpret-exit-nok
           :def-label
           :branch-label
           :load-const-u32
           :load-const-null
           :add-reg
           :sub-reg
           :rshift-reg
           :lshift-reg
           :rshift-const-reg
           :lshift-const-reg
           :add-const-reg
           :mul-const-reg
           :div-const-reg
           :mod-const-reg
           ;; memory/column access
           :read-full
           :read-u8-to-reg/const
           :read-u16-to-reg/const
           :read-u32-to-reg/const
           :read-u8-to-reg/reg
           :read-u16-to-reg/reg
           :read-u32-to-reg/reg
           ;; other new commands
           :branch-eq-const
           :branch-ne-const
           :branch-gt-const
           :branch-lt-const
           :branch-ge-const
           :branch-le-const
           :move-reg))
