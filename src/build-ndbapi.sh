swig3.0  -v -cpperraswarn -cffi -noswig-lisp -includeall \
	 -Irondb/storage/ndb/include/ \
	 -Irondb/prod_build/storage/ndb/include/ \
	 -Irondb/storage/ndb/include/ndbapi/ \
         -Ilibs_c++/ \
	 -c++ \
	 -module ndbapi \
	 ndbapi.i

# fix clos file
temp="$(tempfile)"
clos="ndbapi-clos.lisp"
cat $clos > $temp
echo "(cl:in-package :libndbapi)" > $clos
cat $temp >> $clos
