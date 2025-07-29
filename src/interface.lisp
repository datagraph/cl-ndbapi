;;; Copyright (c) 2022 Max-Gerd Retzlaff <mgr@matroid.org>, Datagraph GmbH.
;;; Distributed under the terms of the GNU General Public License, Version 2.0,
;;; see file LICENSE in the top level directory of this repository.

(in-package :cl-user)

(eval-when (:load-toplevel :compile-toplevel :execute)
  (pushnew :ndbapi *features*))

(defpackage :ndbapi
  (:use :cl)
  (:import-from :ndbapi.implementation
                :load-ndbapi
                :get-ndb-error
                :valid-object-p
                :new-ndb-cluster-connection
                :ndb-cluster-connection-set-name
                :ndb-cluster-connection-connect
                :ndb-cluster-connection-wait-until-ready
                :new-ndb
                :ndb-init ;; this is ndb::init(), the other ndb_init was
                          ;; renamed to :ndb-api-begin to avoid conflict
                :ndb-get-ndb-error
                :ndb-get-database-name
                :ndb-set-database-name
                :ndb-get-database-schema-name
                :ndb-set-database-schema-name
                :explicitly-check-for-error
                :explicitly-check-for-transaction-error
                :check-for-tuple-not-found-error
                :ndb-start-transaction
                :dictionary-get-table
                :dictionary-invalidate-table
                :dictionary-remove-cached-table
                :dictionary-list-indexes
                :dictionary-get-index
                :dictionary-invalidate-index
                :dictionary-remove-cached-index
                :ndb-transaction-scan-index
                :ndb-index-scan-operation-set-bound
                :ndb-index-scan-operation-set-bound/recattr
                :ndb-index-scan-operation-set-bound/partition-pruned
                :ndb-transaction-get-ndb-index-scan-operation
                :ndb-transaction-scan-table
                :ndb-index-scan-operation-read-tuples
                :ndb-transaction-execute
                :ndb-transaction-execute/no-explicit-check
                :ndb-scan-operation-next-result
                :ndb-scan-operation-close
                :ndb-scan-operation-delete-current-tuple
                :ndb-scan-operation-update-current-tuple
                :ndb-scan-operation-set-interpreted-code
                :ndb-operation-get-value
                :ndb-api-begin ;; ndb_init initializes the ndb api, and is not to be confused with ndb::init(),
                               ;; which is called ndb-init in lisp. ndb_init initializes the whole ndb api,
                               ;; while ndb-init only initializes and individual ndb object.
                               ;; rename ndb_init to ndb-api-begin to fix this confusion,
                :ndb-api-initialisation-is-initialized-p
                :ensure-ndb-api-initialisation
                :*ndb-api-initialisation*
                :ndb-api-end
                :ndb-get-dictionary
                :index-get-default-record
                :table-get-default-record
                :table-get-column
                :table-get-column-by-index
                :ndb-free-object
                :with-ndb-api-initialisation
                :with-ndb-cluster-connection
                :with-ndb
                :*ndb*
                :with-ndb-transaction
                :*transaction*
                :with-ndb-transaction-scan-index
                :with-ndb-transaction-get-ndb-index-scan-operation
                :with-ndb-transaction-scan-table
                :ndb-transaction-update-tuple
                :ndb-transaction-insert-tuple
                :ndb-transaction-write-tuple
                :ndb-transaction-delete-tuple
                :ndb-transaction-read-tuple
                ;; static methods of NDbDictionary
                :ndb-dictionary-set-null
                ;; pseudo columns
                :column-fragment :column-fragment-fixed-memory :column-fragment-varsized-memory
                :column-row-count :column-commit-count :column-row-size
                :column-range-no :column-disk-ref :column-records-in-range
                :column-rowid :column-row-gci :column-row-gci-64
                :column-row-author :column-any-value :column-copy-rowid
                :column-lock-ref :column-op-id :column-optimize
                :column-fragment-extent-space :column-fragment-free-extent-space
                :column-read-interpreter-output-0 :column-read-interpreter-output-1
                :column-read-interpreter-output-2 :column-read-interpreter-output-3
                :column-read-interpreter-output-4 :column-read-interpreter-output-5
                :column-read-interpreter-output-6 :column-read-interpreter-output-7
                :column-read-interpreter-output-8 :column-read-interpreter-output-9
                :column-read-interpreter-output-10 :column-read-interpreter-output-11
                :column-read-interpreter-output-12 :column-read-interpreter-output-13
                :column-read-interpreter-output-14 :column-read-interpreter-output-15
                :column-interpreter-input-0 :column-interpreter-input-1
                :column-interpreter-input-2 :column-interpreter-input-3
                :column-interpreter-input-4 :column-interpreter-input-5
                :column-interpreter-input-6 :column-interpreter-input-7
                :column-interpreter-input-8 :column-interpreter-input-9
                :column-interpreter-input-10 :column-interpreter-input-11
                :column-interpreter-input-12 :column-interpreter-input-13
                :column-interpreter-input-14 :column-interpreter-input-15
                ;; simple connection interace
                :*connection*
                :connect
                :disconnect
                :valid-connection-p
                :ensure-connection
                :with-connection
                ;; more advanced commands
                :get-index-names)
  (:import-from :ndbapi.ffi
                :dictionary-get-ndb-error
                :table-get-name
                :table-get-no-of-columns
                :column-get-attr-id
                :column-get-name
                :column-get-name
                :column-get-array-type
                :column-get-size
                :column-get-size-in-bytes
                :column-get-length
                :column-get-type
                :column-get-nullable
                :ndb-transaction-get-ndb-error
                :index-bound
                :index-get-name
                :ndb-scan-operation-get-ndb-transaction
                :ndb-operation-get-ndb-transaction
                :ndb-close-transaction
                :scan-options
                :get-value-spec
                :set-value-spec
                :table-equal
                :ndb-interpreted-code
                :ndb-get-event-buffer-memory-usage
                ;; static methods of NDbDictionary
                :ndb-dictionary-get-record-type
                :ndb-dictionary-get-record-table-name
                :ndb-dictionary-get-record-index-name
                :ndb-dictionary-get-first-attr-id
                :ndb-dictionary-get-next-attr-id
                :ndb-dictionary-get-offset
                :ndb-dictionary-get-null-bit-offset
                :ndb-dictionary-get-value-ptr/swig-0
                :ndb-dictionary-get-value-ptr/swig-1
                :ndb-dictionary-is-null
                :ndb-dictionary-get-record-row-length
                :ndb-dictionary-get-empty-bitmask
                :ndb-dictionary-print-formatted-value
                :ndb-dictionary-print-column-type-description)
  (:import-from :ndbapi.types
                :*ndbapi-verbose*
                :initialized
                :with-foreign-struct
                :free-foreign-object
                :foreign-pointer)
  (:export ;; from :ndbapi.implementation
           :load-ndbapi
           :get-ndb-error
           :valid-object-p
           :new-ndb-cluster-connection
           :ndb-cluster-connection-set-name
           :ndb-cluster-connection-connect
           :ndb-cluster-connection-wait-until-ready
           :new-ndb
           :ndb-init ;; this is ndb::init(), the other ndb_init was
                     ;; renamed to :ndb-api-begin to avoid conflict
           :ndb-api-begin
           :ndb-api-initialisation-is-initialized-p
           :ensure-ndb-api-initialisation
           :*ndb-api-initialisation*
           :ndb-api-end
           :ndb-get-ndb-error
           :ndb-get-database-name
           :ndb-set-database-name
           :ndb-get-database-schema-name
           :ndb-set-database-schema-name
           :explicitly-check-for-error
           :explicitly-check-for-transaction-error
           :check-for-tuple-not-found-error
           :ndb-start-transaction
           :dictionary-get-table
           :dictionary-invalidate-table
           :dictionary-remove-cached-table
           :dictionary-list-indexes
           :dictionary-get-index
           :dictionary-invalidate-index
           :dictionary-remove-cached-index
           :index-get-default-record
           :table-get-default-record
           :table-get-column
           :table-get-column-by-index
           :table-get-no-of-columns
           :ndb-transaction-scan-index
           :ndb-index-scan-operation-set-bound
           :ndb-index-scan-operation-set-bound/recattr
           :ndb-index-scan-operation-set-bound/partition-pruned
           :ndb-transaction-get-ndb-index-scan-operation
           :ndb-transaction-scan-table
           :ndb-index-scan-operation-read-tuples
           :ndb-transaction-execute
           :ndb-transaction-execute/no-explicit-check
           :ndb-scan-operation-next-result
           :ndb-scan-operation-close
           :ndb-scan-operation-delete-current-tuple
           :ndb-scan-operation-update-current-tuple
           :ndb-scan-operation-set-interpreted-code
           :ndb-operation-get-value
           :ndb-free-object
           :with-ndb-api-initialisation
           :with-ndb-cluster-connection
           :with-ndb
           :*ndb*
           :with-ndb-transaction
           :*transaction*
           :with-ndb-transaction-scan-index
           :with-ndb-transaction-get-ndb-index-scan-operation
           :with-ndb-transaction-scan-table
           :ndb-transaction-update-tuple
           :ndb-transaction-insert-tuple
           :ndb-transaction-write-tuple
           :ndb-transaction-delete-tuple
           :ndb-transaction-read-tuple
           ;; static methods of NDbDictionary
           :ndb-dictionary-set-null
           ;; pseudo columns
           :column-fragment :column-fragment-fixed-memory :column-fragment-varsized-memory
           :column-row-count :column-commit-count :column-row-size
           :column-range-no :column-disk-ref :column-records-in-range
           :column-rowid :column-row-gci :column-row-gci-64
           :column-row-author :column-any-value :column-copy-rowid
           :column-lock-ref :column-op-id :column-optimize
           :column-fragment-extent-space :column-fragment-free-extent-space
           :column-read-interpreter-output-0 :column-read-interpreter-output-1
           :column-read-interpreter-output-2 :column-read-interpreter-output-3
           :column-read-interpreter-output-4 :column-read-interpreter-output-5
           :column-read-interpreter-output-6 :column-read-interpreter-output-7
           :column-read-interpreter-output-8 :column-read-interpreter-output-9
           :column-read-interpreter-output-10 :column-read-interpreter-output-11
           :column-read-interpreter-output-12 :column-read-interpreter-output-13
           :column-read-interpreter-output-14 :column-read-interpreter-output-15
           :column-interpreter-input-0 :column-interpreter-input-1
           :column-interpreter-input-2 :column-interpreter-input-3
           :column-interpreter-input-4 :column-interpreter-input-5
           :column-interpreter-input-6 :column-interpreter-input-7
           :column-interpreter-input-8 :column-interpreter-input-9
           :column-interpreter-input-10 :column-interpreter-input-11
           :column-interpreter-input-12 :column-interpreter-input-13
           :column-interpreter-input-14 :column-interpreter-input-15
           ;; simple connection interace
           :*connection*
           :connect
           :disconnect
           :valid-connection-p
           :ensure-connection
           :with-connection
           ;; more advanced commands
           :get-index-names
           ;; from :ndbapi.ffi
           :ndb-get-dictionary
           :dictionary-get-ndb-error
           :table-get-name
           :column-get-attr-id
           :column-get-name
           :column-get-array-type
           :column-get-size
           :column-get-size-in-bytes
           :column-get-length
           :column-get-type
           :column-get-nullable
           :ndb-transaction-get-ndb-error
           :index-bound
           :index-get-name
           :ndb-scan-operation-get-ndb-transaction
           :ndb-close-transaction
           :scan-options
           :get-value-spec
           :set-value-spec
           :table-equal
           :ndb-interpreted-code
           :ndb-get-event-buffer-memory-usage
           ;; static methods of NDbDictionary
           :ndb-dictionary-get-record-type
           :ndb-dictionary-get-record-table-name
           :ndb-dictionary-get-record-index-name
           :ndb-dictionary-get-first-attr-id
           :ndb-dictionary-get-next-attr-id
           :ndb-dictionary-get-offset
           :ndb-dictionary-get-null-bit-offset
           :ndb-dictionary-get-value-ptr/swig-0
           :ndb-dictionary-get-value-ptr/swig-1
           :ndb-dictionary-is-null
           :ndb-dictionary-get-record-row-length
           :ndb-dictionary-get-empty-bitmask
           :ndb-dictionary-print-formatted-value
           :ndb-dictionary-print-column-type-description
           ;; from :ndbapi.types
           :*ndbapi-verbose*
           :initialized
           :with-foreign-struct
           :free-foreign-object
           :foreign-pointer)
  (:documentation "A higher level NDB API interface (for RonDB)."))

;; :ndbapi.ic / :ndbapi.interpreted-code is in package.lisp already
