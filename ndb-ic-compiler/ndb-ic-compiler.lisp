;;; Copyright (c) 2024 Max-Gerd Retzlaff <mgr@matroid.org>, Datagraph GmbH.
;;; Distributed under the terms of the GNU General Public License, Version 2.0,
;;; see file LICENSE in the top level directory of this repository.

(in-package :ndb-interpreted-code.internal)

(defparameter *compiler-file-path*
  #.(or *compile-file-truename* *load-truename*)
  "path of this file for ic:switch-ic-implementation")


;; label/tag generation

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *next-label* 0)

  (defun get-next-label ()
    ;; very simple for now...
    (prog1
        *next-label*
      (incf *next-label*))))


;; main macro ic:with-compiled-ic to define used registers
;; and wrapping return block (when running the interpreted code as lisp)

(defvar *code*)

(defmacro ic:with-compiled-ic ((&key registers code (type '(unsigned-byte 32))) &body body)
  (setf *next-label* 0) ;; This is nasty but *next-label* needs to be set for TAGBODY tags...
  ;; and this is probably easiest after having tried more complex variants.
  ;; That means, only one ic::with-compiled-ic should be evaluated at the same time.

  (if (ic:ic-lisp-mode-p)
      `(block ic.lisp::ic-code-block
         (let (,@registers
               (*code* ,code))
           (declare (type ,type
                          ,@(mapcar #'car registers)))
           ,@body))
      `(let (,@registers
             (*code* ,code))
         ,@body
         (ic.ndbapi:finalise *code*))))


;; def-label hackery

;; just return a static form
(defun def-label (code label)
  `(ic:def-label ,code ,label))

;; This is more or less a hack,
;; as for lisp and tagbody the tags must be direct tags
;; that is there is no macro expansion before identifying the tags.
;; Thus, def-label% will be evaluated in the calling macros!
(defmacro def-label% (code label)
  (if (ic:ic-lisp-mode-p)
      ;; note that this is not quoted:
      (ic:def-label code label)
      ;; just return a quoted form
      `(def-label ,code ,label)))


;; control flow macros: when, if, cond
;; (and helper functions to implement them)

(defmacro transform-first-arg (code branch rest label)
  (destructuring-bind (car . cdr) rest
    (if (consp car)
        ;; if car is a form, move it before the branch for and extract its reg-dest
        `(progn
           ,car
           (,branch ,code ,(caddr car) ,label ,@cdr))
        `(,branch ,code ,car ,label ,@cdr))))

(defmacro transform-second-arg (code branch rest label)
  (destructuring-bind (first second . rest) rest
    (if (consp second)
        ;; if second is a form, move it before the branch for and extract its reg-dest
        `(progn
           ,second
           (,branch ,code ,first ,(caddr second) ,label  ,@rest))
        `(,branch ,code ,first ,second ,label ,@rest))))

(defmacro test-to-branch (test rest label)
  (ccase test
     (< `(transform-second-arg *code* ic:branch-ge ,rest ,label))
     (> `(transform-second-arg *code* ic:branch-le ,rest ,label))
     (>= `(transform-second-arg *code* ic:branch-lt ,rest ,label))
     (<= `(transform-second-arg *code* ic:branch-gt ,rest ,label))
     (= ;; (= test-position start)
        ;; (= length (ic:setf *code* value 1))
      `(transform-second-arg *code* ic:branch-ne ,rest ,label))
     (/= `(ic:branch-eq *code* ,@rest ,label))
     (ic:zerop ;; (zerop length :reg-help extra)
            ;; (zerop (ic:evenp-reg code value test-position) :reg-help extra)
      `(transform-first-arg *code* ic:branch-ne-zero ,rest ,label))
     (ic:onep
      `(transform-first-arg *code* ic:branch-ne-one ,rest ,label))
     (ic:twop
      `(transform-first-arg *code* ic:branch-ne-two ,rest ,label))
     (ic:null `(transform-first-arg *code* ic:branch-ne-null ,rest ,label))))


(defmacro ic:when ((test &rest rest) &body forms)
  (let ((end-label (get-next-label)))
    `(,(if (ic:ic-lisp-mode-p)
           'tagbody
           'progn)
      (test-to-branch ,test ,rest ,end-label)
      ,@forms
      ,(def-label% '*code* end-label))))

(defmacro ic:if ((test &rest rest) then-form else-form)
  (let ((else-label (get-next-label))
        (end-label (get-next-label)))
    `(,(if (ic:ic-lisp-mode-p)
           'tagbody
           'progn)
      (test-to-branch ,test ,rest ,else-label)
      ,then-form
      (ic:branch-label *code* ,end-label)
      ,(def-label% '*code* else-label)
      ,else-form
      ,(def-label% '*code* end-label))))

(defmacro ic:cond (&rest clauses)
  ;; by Rainer Joswig on Jul 16, 2016 at 20:13
  ;; https://stackoverflow.com/a/38415102
  ;; just renamde mycond to ic:cond and if to ic:if
  (if (consp clauses)
      (destructuring-bind ((pred . forms) . rest-clauses) clauses
        `(ic:if ,pred
                (progn ,@forms)
                ,(if (and (consp rest-clauses)
                          (eq (caar rest-clauses) 't))
                     `(progn ,@(cdar rest-clauses))
                     `(ic:cond ,@rest-clauses))))
      nil))

(defmacro ic:while ((test &rest rest) &body forms)
  (let ((begin-label (get-next-label))
        (end-label (get-next-label)))
    `(,(if (ic:ic-lisp-mode-p)
           'tagbody
           'progn)
      ,(def-label% '*code* begin-label)
      (test-to-branch ,test ,rest ,end-label)
      ,@forms
      (ic:branch-label *code* ,begin-label)
      ,(def-label% '*code* end-label))))

;; block of code which allows to jump back to the beginning
;; as to simulate recursive function, but faster by using direct jumps

(defmacro ic:block (recur &body forms)
  (let ((block-label (get-next-label)))
    `(,(if (ic:ic-lisp-mode-p)
           'tagbody
           'progn)
      ,(def-label% '*code* block-label)
      (labels ((,recur ()
                 (ic:branch-label *code* ,block-label)))
        ,@forms))))


;; new commands based on existing ones

(defmacro ic:branch-ne-zero (code reg label)
  `(ic:branch-ne-const ,code ,reg 0 ,label))

(defmacro ic:branch-ne-one (code reg label)
  `(ic:branch-ne-const ,code ,reg 1 ,label))

(defmacro ic:branch-ne-two (code reg label)
  `(ic:branch-ne-const ,code ,reg 2 ,label))

(defmacro ic:evenp-reg (code reg-dest reg-source)
     ;; alternative implementations of EVENP:
     ;;   (evenp test-position)
     ;;   (zerop (logand test-position 1))
     ;;   (zerop (mod test-position 2))
     ;;   (zerop (ldb (byte 1 0) test-position))
     ;;   (let ((half (div test-position 2))) (zerop (- test-position half half)))
     ;; last in ic:
     ;;   (rshift-1 ,reg-dest ,reg-source) ;; reg-dest holds reg-source/2
     ;;   (add-reg ,reg-dest ,reg-dest ,reg-dest) ;; 2*reg-dest
     ;;   (sub-reg ,reg-dest ,reg-source ,reg-dest) ;; reg-dst is now 0 if reg-source is even or 1 if odd
  `(ic:mod-const-reg ,code ,reg-dest ,reg-source 2))


;; abstractions to make the language more lispy

(defmacro ic:setf (code reg-dest const)
  "this probably too dangerous, as it can only translate to loading a constant.
But if you want to copy the value of a register, ic:move-reg needs to be used."
  (let ((const-var (gensym "CONST-")))
    `(let ((,const-var ,const))
       (ctypecase ,const-var
         (null (ic:load-const-null ,code ,reg-dest))
         ((integer 0 #xffffffff) (ic:load-const-u32 ,code ,reg-dest ,const-var))))))
