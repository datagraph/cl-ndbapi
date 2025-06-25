;;; Copyright (c) 2024 Max-Gerd Retzlaff <mgr@matroid.org>, Datagraph GmbH.
;;; Distributed under the terms of the GNU General Public License, Version 2.0,
;;; see file LICENSE in the top level directory of this repository.

(in-package :ndb-interpreted-code.lisp)

;; allow to compile ndb-interpreted-code to Common Lisp
;; to run it as ordinary code for testing and debugging

;; language macros

(defmacro branch-eq (code a b label)
  (declare (ignore code))
  `(when (= ,a ,b) (go ,label)))

(defmacro branch-ne (code a b label)
  (declare (ignore code))
  `(when (/= ,a ,b) (go ,label)))

(defmacro branch-lt (code a b label)
  (declare (ignore code))
  `(when (< ,a ,b) (go ,label)))

(defmacro branch-gt (code a b label)
  (declare (ignore code))
  `(when (> ,a ,b) (go ,label)))

(defmacro branch-ge (code a b label)
  (declare (ignore code))
  `(when (>= ,a ,b) (go ,label)))

(defmacro branch-le (code a b label)
  (declare (ignore code))
  `(when (<= ,a ,b) (go ,label)))

(defmacro branch-eq-null (code register label)
  `(branch-eq ,code ,register #.(1- (ash 1 32)) ,label))

(defmacro branch-ne-null (code register label)
  `(branch-ne ,code ,register #.(1- (ash 1 32)) ,label))

(defmacro interpret-exit-ok (code)
  (declare (ignore code))
  `(return-from ic-code-block t))

(defmacro interpret-exit-nok (code)
  (declare (ignore code))
  `(return-from ic-code-block nil))

(defmacro def-label (code label)
  (declare (ignore code))
  label)

(defmacro branch-label (code label)
  (declare (ignore code))
  `(go ,label))

(defmacro load-const-u32 (code reg constant)
  (declare (ignore code))
  `(setf ,reg ,constant))

(defmacro load-const-null (code reg)
  (declare (ignore code))
  `(setf ,reg #.(1- (ash 1 32))))

(defmacro add-reg (code reg-dest reg-source-1 reg-source-2)
  (declare (ignore code))
  `(setf ,reg-dest (+ ,reg-source-1 ,reg-source-2)))

(defmacro sub-reg (code reg-dest reg-source-1 reg-source-2)
  (declare (ignore code))
  `(setf ,reg-dest (- ,reg-source-1 ,reg-source-2)))

(defmacro rshift-reg (code reg-dest reg-source shift)
  (declare (ignore code))
  `(setf ,reg-dest (ash (the (unsigned-byte 32) ,reg-source)
                        (- (the (unsigned-byte 32) ,shift)))))

(defmacro lshift-reg (code reg-dest reg-source shift)
  (declare (ignore code))
  `(setf ,reg-dest (ash (the (unsigned-byte 32) ,reg-source)
                        (the (unsigned-byte 32) ,shift))))

(defmacro add-const-reg (code reg-dest reg-source const)
  (declare (ignore code))
  `(setf ,reg-dest (+ (the (unsigned-byte 32) ,reg-source)
                      (the (unsigned-byte 32) ,const))))

(defmacro mul-const-reg (code reg-dest reg-source const)
  (declare (ignore code))
  `(setf ,reg-dest (* (the (unsigned-byte 32) ,reg-source)
                      (the (unsigned-byte 32) ,const))))

(defmacro div-const-reg (code reg-dest reg-source const)
  (declare (ignore code))
  `(setf ,reg-dest (floor (the (unsigned-byte 32) ,reg-source)
                          (the (unsigned-byte 32) ,const))))

(defmacro mod-const-reg (code reg-dest reg-source const)
  (declare (ignore code))
  `(setf ,reg-dest (mod (the (unsigned-byte 32) ,reg-source)
                        (the (unsigned-byte 32) ,const))))

(declaim (type (unsigned-byte 64) *memory-begin*))
(defvar *memory-begin* 0
  "offset to begin of memory used.

With sbcl64 the memory offsets are in the region of 135,309,360,403,088,
while with ndb interpreted programs the heap is limited by 64kB, and the
offsets are in the range of 35000 to 64k.

To put the pointers in register variables with a type declaration
of (unsigned-byte 32) we substract *memory-begin* from them and
add it again for memory access in MAKE-MEMORY-POINTER.")

(defmacro make-memory-pointer (memory-offset)
  `(cffi:make-pointer (+ *memory-begin* ,memory-offset)))

(defmacro read-full (code column reg-memory-offset reg-dest)
  (declare (ignore code column))
  `(setf ,reg-dest (+ (cffi:mem-ref (make-memory-pointer ,reg-memory-offset) :uint16)
                      ;; additional two bytes of length
                      2)))

(defmacro read-u8-to-reg/const (code reg-dest memory-offset)
  (declare (ignore code))
  `(setf ,reg-dest (cffi:mem-ref (make-memory-pointer ,memory-offset) :uint8)))

(defmacro read-u16-to-reg/const (code reg-dest memory-offset)
  (declare (ignore code))
  `(setf ,reg-dest (cffi:mem-ref (make-memory-pointer ,memory-offset) :uint16)))

(defmacro read-u32-to-reg/const (code reg-dest memory-offset)
  (declare (ignore code))
  `(setf ,reg-dest (cffi:mem-ref (make-memory-pointer ,memory-offset) :uint32)))

;; we can just use the same
(setf (macro-function 'read-u8-to-reg/reg) (macro-function 'read-u8-to-reg/const)
      (macro-function 'read-u16-to-reg/reg) (macro-function 'read-u16-to-reg/const)
      (macro-function 'read-u32-to-reg/reg) (macro-function 'read-u32-to-reg/const))

(setf (macro-function 'rshift-const-reg) (macro-function 'rshift-reg)
      (macro-function 'lshift-const-reg) (macro-function 'lshift-reg))

(setf (macro-function 'branch-eq-const) (macro-function 'branch-eq)
      (macro-function 'branch-ne-const) (macro-function 'branch-ne)
      (macro-function 'branch-gt-const) (macro-function 'branch-gt)
      (macro-function 'branch-lt-const) (macro-function 'branch-lt)
      (macro-function 'branch-ge-const) (macro-function 'branch-ge)
      (macro-function 'branch-le-const) (macro-function 'branch-le))

(defmacro move-reg (code reg-dest reg-source)
  ;; this is basically just add-const-reg with const=0
  `(add-const-reg ,code ,reg-dest ,reg-source 0))
