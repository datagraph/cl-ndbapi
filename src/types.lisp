;;; Copyright (c) 2022 Max-Gerd Retzlaff <mgr@matroid.org>, Datagraph GmbH.
;;; Distributed under the terms of the GNU General Public License, Version 2.0,
;;; see file LICENSE in the top level directory of this repository.

(in-package :ndbapi.types)

#+(or)
(eval-when (:compile-toplevel :load-toplevel :execute)
  (pushnew :ndbapi-verbose *features*))

(defvar *ndbapi-verbose* nil
  "show debug output for:
    - CFFI type translations
    - calling of C++ destructors and freeing of memory and thin wrapping classes
    - calling of functions of the NDB API by dispatching on the arity")

(defun debug-print (object foreign-pointer do-free &optional (verbose *ndbapi-verbose*))
  (when verbose
    (format *trace-output* "~&Destructor called for ~a object: #x~8,'0x (~:[do NOT free~;do free~])"
               object
               foreign-pointer
               do-free)
    (force-output *trace-output*)))

(cffi:define-foreign-type garbage-collected-type ()
  ((garbage-collect :reader garbage-collect :initform nil :initarg :garbage-collect)
   (lisp-class :allocation :class :reader lisp-class))
  (:actual-type :pointer))


(defclass garbage-collected-class ()
  ((foreign-pointer :reader foreign-pointer :initarg :foreign-pointer)
   (valid-cons :reader valid-cons :initarg :valid-cons)))

(defmethod print-object ((instance garbage-collected-class) stream)
  (print-unreadable-object (instance stream :type t :identity t)
    (format stream "SAP: #x~8,'0x, ~:[invalid~;valid~]"
            (cffi:pointer-address (foreign-pointer instance))
            (let ((valid-cons (valid-cons instance)))
              (and valid-cons
                   (car valid-cons))))))

(defgeneric delete-foreign-object (class pointer))

(defmethod delete-foreign-object (class pointer)
  (error "Do not how to delete ~a object on pointer: #x~8,'0x" class pointer))

(defmethod delete-foreign-object :before (class pointer)
  #+ndbapi-verbose
  (when *ndbapi-verbose*
    (format *trace-output* "~&Calling DELETE for ~a object on pointer: #x~8,'0x"
               class
               pointer)
    (force-output *trace-output*)))

(defmethod cffi:translate-to-foreign ((lisp-object garbage-collected-class)
                                      (foreign-type garbage-collected-type))
  #+ndbapi-verbose
  (when *ndbapi-verbose*
    (format *trace-output* "~&Translate ~a to ~a"
               (class-name (class-of lisp-object))
               (class-name (class-of foreign-type))))
  (foreign-pointer lisp-object))

(defgeneric delete-foreign-object% (class pointer valid-cons))

(defmethod free-foreign-object% ((class t) foreign-pointer valid-cons)
  (let ((do-free (and (not (cffi:null-pointer-p foreign-pointer))
                      (car valid-cons))))
    #+ndbapi-verbose
    (debug-print class foreign-pointer do-free)
    (values (when do-free
                 (setf (car valid-cons) nil) ;; prevent double-free
                 (delete-foreign-object class foreign-pointer))
            do-free)))

(defgeneric free-foreign-object (object))

(defmethod free-foreign-object ((object null))
  #+ndbapi-verbose
  (when *ndbapi-verbose*
      (format *trace-output* "~&Nothing to free for class ~a"
              (class-name (class-of object)))))

(defmethod free-foreign-object ((object garbage-collected-class))
  (multiple-value-bind (first-value do-free)
      (free-foreign-object% (class-name (class-of object))
                            (foreign-pointer object)
                            (valid-cons object))
    (when do-free
      (setf (slot-value object 'foreign-pointer) (cffi:null-pointer)))
    first-value))

(defmethod cffi:translate-from-foreign (foreign-pointer (foreign-type garbage-collected-type))
  (let* ((class (lisp-class foreign-type))
         (valid-cons (list t)) ;; hack: store validity of pointer in a cons cell
                               ;; that can be accessed from the finalizer
         (lisp-object (make-instance class :foreign-pointer foreign-pointer
                                           :valid-cons valid-cons)))
    #+ndbapi-verbose
    (when *ndbapi-verbose*
      (format *trace-output* "~&Translate ~a to ~a: #x~8,'0x"
                 (class-name (class-of foreign-type))
                 class
                 foreign-pointer))
    (when (garbage-collect foreign-type)
      (sb-ext:finalize lisp-object (lambda ()
                                     ;; (format *trace-output* "~&Finalize for ~a object: #x~8,'0x (~:[invalid~;valid~])~%"
                                     ;;         class
                                     ;;         foreign-pointer
                                     ;;         (car valid-cons))
                                     ;; (force-output *trace-output*)
                                     (free-foreign-object% class foreign-pointer valid-cons))))
    lisp-object))

;; macro

(defmacro make-concrete-foreign-type% (type class delete-fn)
  `(progn
     (cffi:define-foreign-type ,type (garbage-collected-type)
       ((lisp-class :allocation :class :initform ',class))
       (:simple-parser ,type))

     (defclass ,class (garbage-collected-class)
       ())

     (defmethod delete-foreign-object ((class (eql ',class)) pointer)
       #+ndbapi-verbose
       (when *ndbapi-verbose*
         (format *trace-output* "~&Calling ~a" ',delete-fn)
         (force-output *trace-output*))
       (,delete-fn pointer))))

;; (make-concrete-foreign-type% ndb-type ndb delete-ndb)

(defmacro make-concrete-foreign-type (name)
  (let ((type (intern (concatenate 'string  (symbol-name name) "-" "TYPE") :ndbapi.ffi))
        (class name)
        (delete (intern (concatenate 'string "DELETE" "-" (symbol-name name)) :ndbapi.ffi)))
    `(make-concrete-foreign-type% ,type ,class ,delete)))

;; (make-concrete-foreign-type ndb)
;; ndb

#|
(cffi:define-foreign-type ndb-type (garbage-collected-type)
  ((lisp-class :initform 'ndb :allocation :class))
  (:simple-parser ndb-type))

(defclass ndb (garbage-collected-class)
  ())

(defmethod delete-foreign-object ((class (eql 'ndb)) pointer)
  (delete-ndb pointer))
|#

;; example

#|
(ndbapi.ffi::new-ndb/swig-1 *conn* *database-name*)
translate NDB-TYPE to NDB
#<NDBAPI.FFI::NDB {1006CE1393}>

(ndbapi.ffi::foreign-pointer *)
#.(SB-SYS:INT-SAP #X7FD1CC0011E0)

(cffi:convert-to-foreign ** 'ndbapi.ffi::NDB-TYPE)
translate NDB to NDB-TYPE
#.(SB-SYS:INT-SAP #X7FD1CC0011E0)

Destructor called for NDB object: #.(SB-SYS:INT-SAP #X7FD1CC0011E0) (do free)
calling DELETE for NDB object on pointer: #.(SB-SYS:INT-SAP #X7FD1CC0011E0)
|#

;; grep new_ ndbapi.lisp |awk '{print $4}'|sed 's/\/.*//g'|sed 's/"new_//g'| sed 's/"//g' |sed 's/_/-/g' | sort|uniq

(make-concrete-foreign-type #.(ndbapi.ffi::swig-lispify "Column" 'class :ndbapi.ffi))
(make-concrete-foreign-type #.(ndbapi.ffi::swig-lispify "Datafile" 'class :ndbapi.ffi))
(make-concrete-foreign-type #.(ndbapi.ffi::swig-lispify "Event" 'class :ndbapi.ffi))
(make-concrete-foreign-type #.(ndbapi.ffi::swig-lispify "ForeignKey" 'class :ndbapi.ffi))
(make-concrete-foreign-type #.(ndbapi.ffi::swig-lispify "HashMap" 'class :ndbapi.ffi))
(make-concrete-foreign-type #.(ndbapi.ffi::swig-lispify "Index" 'class :ndbapi.ffi))
(make-concrete-foreign-type #.(ndbapi.ffi::swig-lispify "LogfileGroup" 'class :ndbapi.ffi))
(make-concrete-foreign-type #.(ndbapi.ffi::swig-lispify "Ndb" 'class :ndbapi.ffi))
(make-concrete-foreign-type #.(ndbapi.ffi::swig-lispify "Ndb_cluster_connection" 'class :ndbapi.ffi))
(make-concrete-foreign-type #.(ndbapi.ffi::swig-lispify "Ndb_cluster_connection_node_iter" 'class :ndbapi.ffi))
(make-concrete-foreign-type #.(ndbapi.ffi::swig-lispify "NdbAggregator" 'class :ndbapi.ffi))
(make-concrete-foreign-type #.(ndbapi.ffi::swig-lispify "NdbAggregator_Column" 'class :ndbapi.ffi))
(make-concrete-foreign-type #.(ndbapi.ffi::swig-lispify "NdbDataPrintFormat" 'class :ndbapi.ffi))
(make-concrete-foreign-type #.(ndbapi.ffi::swig-lispify "NdbDictionary" 'class :ndbapi.ffi))
(make-concrete-foreign-type #.(ndbapi.ffi::swig-lispify "NdbIndexStat" 'class :ndbapi.ffi))
(make-concrete-foreign-type #.(ndbapi.ffi::swig-lispify "NdbInterpretedCode" 'class :ndbapi.ffi))
(make-concrete-foreign-type #.(ndbapi.ffi::swig-lispify "NdbReceiver" 'class :ndbapi.ffi))
(make-concrete-foreign-type #.(ndbapi.ffi::swig-lispify "NdbRecordPrintFormat" 'class :ndbapi.ffi))
(make-concrete-foreign-type #.(ndbapi.ffi::swig-lispify "NdbScanFilter" 'class :ndbapi.ffi))
(make-concrete-foreign-type #.(ndbapi.ffi::swig-lispify "ObjectId" 'class :ndbapi.ffi))
(make-concrete-foreign-type #.(ndbapi.ffi::swig-lispify "OptimizeIndexHandle" 'class :ndbapi.ffi))
(make-concrete-foreign-type #.(ndbapi.ffi::swig-lispify "OptimizeTableHandle" 'class :ndbapi.ffi))
(make-concrete-foreign-type #.(ndbapi.ffi::swig-lispify "Result" 'class :ndbapi.ffi))
(make-concrete-foreign-type #.(ndbapi.ffi::swig-lispify "ResultRecord" 'class :ndbapi.ffi))
(make-concrete-foreign-type #.(ndbapi.ffi::swig-lispify "Table" 'class :ndbapi.ffi))
(make-concrete-foreign-type #.(ndbapi.ffi::swig-lispify "Tablespace" 'class :ndbapi.ffi))
(make-concrete-foreign-type #.(ndbapi.ffi::swig-lispify "Undofile" 'class :ndbapi.ffi))

;; special translation for ndb-end, which is similar but does not return an object
;; as a pointer but ndb_init and ndb_end are just c functions. ndb_init returns nothing
;; and ndb_init either 0 (= success) or 1 (= failed).

;; There should always be only one ndb_init! Calling ndb_init() will initialize
;; the NDB API and calling ndb_end(0) will clean it up again. Additional ndb_init()
;; calls after the first do nothing, as additional ndb_end(0) do nothing.
;; That means, the first ndb_end(0) call will clean everything up!
;; Any old instance will have to be freed before a new one is created.
;; So better make sure, there is always only one! And it is only freed when the
;; NDB API is not used at all.

(cffi:define-foreign-type ndbapi.ffi::ndb-api-initialisation-type (garbage-collected-type)
  ((lisp-class :allocation :class :initform 'ndbapi.ffi::ndb-api-initialisation))
  (:actual-type :int)
  (:simple-parser ndbapi.ffi::ndb-api-initialisation-type))

(defclass ndbapi.ffi::ndb-api-initialisation ()
  ((initialized :reader initialized :initarg :initialized)
   (valid-cons :reader valid-cons :initarg :valid-cons)))

(defmethod print-object ((instance ndbapi.ffi::ndb-api-initialisation) stream)
  (print-unreadable-object (instance stream :type t :identity t)
    (format stream "initialized: ~a, ~:[invalid~;valid~]"
            (ndbapi.types::initialized instance)
            (let ((valid-cons (valid-cons instance)))
              (and valid-cons
                   (car valid-cons))))))

(defmethod delete-foreign-object ((class (eql 'ndbapi.ffi::ndb-api-initialisation)) initialized)
  (declare (ignore initialized))
  #+ndbapi-verbose
  (when *ndbapi-verbose*
    (format *trace-output* "~&Calling ~a" 'ndbapi.ffi::ndb-end%)
    (force-output *trace-output*))
  (ndbapi.ffi::ndb-api-end% 0))

(defmethod free-foreign-object% ((class (eql 'ndbapi.ffi::ndb-api-initialisation)) initialized valid-cons)
  (let ((do-free (and initialized
                      (car valid-cons))))
    #+ndbapi-verbose
    (debug-print class initialized do-free)
    (values (when do-free
                 (setf (car valid-cons) nil) ;; prevent double-free
                 (delete-foreign-object class initialized))
            do-free)))

(defmethod free-foreign-object ((object ndbapi.ffi::ndb-api-initialisation))
  (multiple-value-bind (first-value do-free)
      (free-foreign-object% (class-name (class-of object))
                            (initialized object)
                            (valid-cons object))
    (when do-free
      (setf (slot-value object 'initialized) nil))
    first-value))

(defmethod cffi:translate-to-foreign ((lisp-object ndbapi.ffi::ndb-api-initialisation)
                                      (foreign-type ndbapi.ffi::ndb-api-initialisation-type))
  #+ndbapi-verbose
  (when *ndbapi-verbose*
    (format *trace-output* "~&Translate ~a to ~a"
               (class-name (class-of lisp-object))
               (class-name (class-of foreign-type))))
  ;; translate boolean to exit code
  (if (initialized lisp-object)
      0
      1))

(defmethod cffi:translate-from-foreign (exit-code (foreign-type ndbapi.ffi::ndb-api-initialisation-type))
  (let* ((class (lisp-class foreign-type))
         (initialized (zerop exit-code)) ;; translate exit code to boolean
         (valid-cons (list t)) ;; hack: store validity of pointer in a cons cell
                               ;; that can be accessed from the finalizer
         (lisp-object (make-instance class :initialized initialized
                                           :valid-cons valid-cons)))
    (assert initialized
            ()
            "ndb-api-initialisation failed")
    #+ndbapi-verbose
    (when *ndbapi-verbose*
      (format *trace-output* "~&Translate ~a to ~a: ~a"
                 (class-name (class-of foreign-type))
                 class
                 initialized))
    (when (garbage-collect foreign-type)
      (sb-ext:finalize lisp-object (lambda () (free-foreign-object% class initialized valid-cons))))
    lisp-object))

;; foreign structs

(defmacro with-foreign-struct ((var initform type &optional alloc-params) &body body)
  `(let ((,var (cffi:convert-to-foreign ,initform ,type)))
     (unwind-protect
          (progn ,@body)
       (cffi:free-converted-object ,var ,type ,alloc-params))))

#+(or)
(ndbapi.types::with-foreign-struct (low (list :s 32 :p 42) '(:struct ndb.quads::tuple))
  (list
   (cffi::mem-aref low :uint32 0)
   (cffi::mem-aref low :uint32 1)))
