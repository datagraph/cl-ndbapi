;;; Copyright (c) 2024 Max-Gerd Retzlaff <mgr@matroid.org>, Datagraph GmbH.
;;; Distributed under the terms of the GNU General Public License, Version 2.0,
;;; see file LICENSE in the top level directory of this repository.

(asdf:defsystem :ndbapi-ic-compiler
  :description "Compiler for NDB Interpreted Code of the NDB API interface (for RonDB)."
  :author "Max-Gerd Retzlaff <mgr@matroid.org>"
  :depends-on (:cffi :ndbapi)
  :components ((:module "ndb-ic-compiler"
                :components ((:file "package")
                             (:file "switch-ic-implementation" :depends-on ("package"))
                             (:file "ndb-ic-to-common-lisp" :depends-on ("switch-ic-implementation"))
                             (:file "ndb-ic-compiler" :depends-on ("ndb-ic-to-common-lisp"))))))
