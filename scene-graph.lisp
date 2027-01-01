(in-package :adhoc-scene-graph)

(defvar *object-id->object-table*
  (make-hash-table :test #'eq :weakness :value :synchronized t))

(defun (setf krma::object-from-id) (object id)
  (sb-ext:with-locked-hash-table (*object-id->object-table*)
    (setf (gethash id *object-id->object-table*) object)))

(defun krma::object-from-id (id)
  (sb-ext:with-locked-hash-table (*object-id->object-table*)
    (gethash id *object-id->object-table*)))

(defvar *object-id-counter* 0)

(defun new-object-id ()
  (incf *object-id-counter*))

(defvar *group-counter* 0)

(defun new-group ()
  (incf *group-counter*))

(defun safe-euclid (vec4)
  (if (<= (abs (vw vec4)) single-float-epsilon)
      (vec3 (vx vec4) (vy vec4) (vz vec4))
      (vec3 (/ (vx vec4) (vw vec4))
	    (/ (vy vec4) (vw vec4))
	    (/ (vz vec4) (vw vec4)))))

#+NOMORE
(defmethod rm-redraw-node (node)
  (rm-erase-node node)
  (rm-draw-node node)
  (values))

(defobject group-mixin ()
  :inputs
  ((group :defaulting)))

(defobject selectable-mixin ()
  :slots
  ((object-id :initform (new-object-id)))

  :inputs
  ((hovered? :visual nil)))

(defmethod initialize-instance :after ((self selectable-mixin) &rest initargs)
  (declare (ignorable initargs))
  (setf (krma::object-from-id (the object-id)) self)
  (values))

(defmethod forget-object ((self selectable-mixin))
  (sb-ext:with-locked-hash-table (*object-id->object-table*)
    (remhash (the object-id) *object-id->object-table*))
  (values))

(defun node-set-model-matrix (self)
  (let ((scene (the scene))
	(matrix (the global-matrix)))
    (mapcar #'(lambda (handle)
		(primitive-set-transform scene handle matrix))
	    (the primitive-handles))))

(defmethod clim:handle-event :around ((self selectable-mixin) (event clim:pointer-enter-event))
  (unless (the hovered?)
    (setf (the hovered?) t))
  (when (next-method-p)
    (call-next-method)))

(defmethod clim:handle-event :around ((self selectable-mixin) (event clim:pointer-exit-event))
  (when (the hovered?)
    (setf (the hovered?) nil))
  (when (next-method-p)
    (call-next-method)))

(defobject node-mixin ()
  :slots
  ((primitive-handles :initform ())
   (scene))
  
  :inputs
  ((visible? :visual t)
   (origin :visual (vec3 0 0 0))
   (rotation :visual (quat 0 0 0 1)))
  
  :attributes
  ((rotation-matrix
    (let ((r (the rotation)))
      (etypecase r
	((or 3dm.d::mat4 3dm.f::mat4 3dm.rat::mat4) r)
	(3dm.d::quat (3dm::matrix-from-quaternion (cl:the 3dm.d::quat r)))
	(3dm.f::quat (3dm::matrix-from-quaternion (cl:the 3dm.f::quat r)))
	(3dm.rat::quat (3dm::matrix-from-quaternion (cl:the 3dm.rat::quat r))))))

   (translation-matrix
    (let* ((origin (the origin))
	   (x (vx origin))
	   (y (vy origin))
	   (z (vz origin)))
      (mat4 1 0 0 x
	    0 1 0 y
	    0 0 1 z
	    0 0 0 1)))


   (matrix (m* (the translation-matrix) (the rotation-matrix)))
   
   (global-matrix (if (null (the superior))
		      (the matrix)
		      (m* (the superior global-matrix) (the matrix))))

   (inverse-matrix (minv (the matrix)))

   (inverse-global-matrix (minv (the global-matrix)))
		    
   (node-children (fset:convert
		   'fset:set
		   (remove-if-not #'(lambda (child)
				      (typep child 'node-mixin))
				  (the children))))))

(defmethod initialize-instance :before ((instance node-mixin) &rest initargs
					&key (scene nil kwd-scene-present-p)
					  (superior nil)
					&allow-other-keys)
  (if (null superior)

      (progn
	(unless kwd-scene-present-p
	  (let ((s (getf initargs 'scene :%%unbound)))
	    (if (eq s :%%unbound)
		(setq scene (krma::default-scene))
		(setq scene s))))
	
	(setf (slot-value instance 'scene) scene))

      (progn (unless (typep superior 'node-mixin)
	       (error "A node's superior must be another node or nil, got ~S" superior))
	     (setf (slot-value instance 'scene) (slot-value superior 'scene))))
  
  (values))

(defmethod initialize-instance :around ((instance node-mixin) &rest initargs
					&key &allow-other-keys)
  (declare (ignore initargs))
  (prog1 (call-next-method)
    (unless (superior instance)
      (bt:make-thread
       #'(lambda ()
           (bt:with-recursive-lock-held
               ((slot-value instance 'adhoc::root-lock))
             (gfx::scene-update
              (send instance krma::scene) instance)))
       :name "initial draw thread")
      (let ((scene (send instance scene)))
        (when scene
          (setf (krma::node-children scene)
                (fset:with (krma::node-children scene) instance)))))))
#+NIL
(defmethod initialize-instance :around ((instance node-mixin) &rest initargs
					&key &allow-other-keys)
  (declare (ignore initargs))
  (prog1 (call-next-method)
    (unless (superior instance)
      (bt:make-thread #'(lambda ()
			  (gfx::scene-update (send instance krma::scene) instance))
		      :name "initial draw thread")
      (let ((scene (send instance scene)))
	(when scene
	  (setf (krma::node-children scene)
		(fset:with (krma::node-children scene) instance)))))))

#+NOMORE
(defun rm-draw-node-recursively (node)
  (rm-draw-node node)
  (let ((children (send node children)))
    (mapcar #'rm-draw-node-recursively children)
    (values)))

#+NOMORE
(defun rm-redraw-node-recursively (node)
  (rm-redraw-node node)
  (let ((children (send node children)))
    (mapcar #'rm-redraw-node-recursively children)
    (values)))

#+NOMORE
(defun refresh-rm-graphics-recursively (node)
  (when (typep node 'node-mixin)
    (unless (slot-value node 'primitive-handles)
      (rm-draw-node node)))
  (handler-case
    (let ((children (send node children)))
      (mapcar #'refresh-rm-graphics-recursively children)
      (values))
    (error (e) (declare (ignore e)) nil)))

(defmethod maybe-refresh-rm-graphics-from-root-in-new-thread ((node adhoc-mixin))
  (let ((root (send node root)))
    (let ((scene (send root krma::scene)))
      (when scene
        (when (fset:contains? (krma::node-children scene) root)
          (bt:make-thread
           #'(lambda ()
               (bt:with-recursive-lock-held
                   ((slot-value root 'adhoc::root-lock))
                 (gfx::scene-update scene root)))
           :name "refresh graphics thread")))))
  (values))


(defmethod maybe-refresh-rm-graphics-from-root-in-new-thread ((node adhoc-mixin))

  (values))

(defmethod maybe-refresh-rm-graphics-from-root-in-new-thread (object)
  #+NIL
  (let ((scene (and (slot-exists-p object 'krma::scene) (send object krma::scene))))
    (when scene
      (when (fset:contains? (krma::node-children scene) object)
	(bt:make-thread #'(lambda ()
			    (gfx::scene-update scene object))
			:name "refresh graphics thread"))))
  (values))
  
  
(defmethod add-to-scene (node &optional (scene (krma:default-scene)))
  (setf (krma::node-children scene)
	(fset::with (krma::node-children scene) node))
  (values))  

(defun remove-from-scene (node &optional (scene (krma:default-scene)))
  (setf (krma::node-children scene)
	(fset:less (krma::node-children scene) node))
  (values))


(defmethod forget-object-recursively ((self node-mixin))
  (forget-object self)
  (fset:do-set (node (the node-children))
    (forget-object-recursively node))
  (values))

(defobject group-owner-mixin (group-mixin)
  :slots
  ((group :initform (new-group) :accessor object-group)))

(defmethod initialize-instance ((self group-owner-mixin) &rest initargs)
  (declare (ignore initargs))
  (prog1 (call-next-method)
    (krma::scene-ensure-group (the scene) (the group))))

(defmethod node-parent ((self node-mixin))
  (the superior))

(defmethod rm-retransform-node ((self group-owner-mixin))
  (when (the scene)
    (krma::scene-ensure-group (the scene) (the group))
    (group-set-transform (the scene) (the group) (the global-matrix))))

(defmethod rm-retransform-node ((self node-mixin))
  (node-set-model-matrix self))

#+NOMORE
(defmethod rm-erase-node ((self node-mixin))
  (when (the scene)
    (when (the primitive-handles)
      (delete-primitives (the scene) (the primitive-handles))
      (setf (the primitive-handles) nil)))
  (values))

#+NOMORE
(defmethod rm-erase-node-recursively (node)
  (declare (ignore node))
  (values))

#+NOMORE
(defmethod rm-erase-node-recursively ((self node-mixin))
  (rm-erase-node self)
  (mapcar #'rm-erase-node-recursively (the children))
  (values))

#+NOMORE
(defmethod rm-draw-node :around ((self node-mixin))
  (catch 'suppressed
    (handler-bind ((error #'(lambda (e)
			      (bt:release-recursive-lock (slot-value self 'adhoc::root-lock))
			      (setf (adhoc::suppressed? self) t)
			      (make-instance 'error-report
					     :node self
					     :error e
					     :backtrace (with-output-to-string (stream)
							  (let ((*debug-io* stream))
							    (sb-debug:print-backtrace))))
			      (throw 'suppressed (values)))))
      (call-next-method))))

(defmethod gfx::scene-update :around (scene (self node-mixin) &key &allow-other-keys)
  (catch 'suppressed
    (handler-bind ((error #'(lambda (e)
			      (if (typep e 'sb-thread:thread-deadlock)
				  (error e)
				  (progn
				(bt:release-recursive-lock (slot-value self 'adhoc::root-lock))
				(setf (adhoc::suppressed? self) t)
				(make-instance 'error-report
					       :node self
					       :error e
					       :backtrace (with-output-to-string (stream)
							    (let ((*debug-io* stream))
							      (sb-debug:print-backtrace))))
				(throw 'suppressed (values)))))))
      (call-next-method))))

(defmethod gfx::scene-add-trivial :before (scene (self node-mixin) display-record &key &allow-other-keys)
  (rm-retransform-node self)
  (values))

#+NOMORE
(defmethod rm-draw-node :before ((self node-mixin))
  (rm-retransform-node self)
  (values))

(3dm.def::defkindmethod translate-node ((self node-mixin) (vec :vec3))
  (setf (the origin) (v+ (the origin) vec))
  (values))

(defgeneric transform-coordinate (coordinate node)
  (:documentation "Given a vector and a node, return a new vector which is the transformation of the original vector into the parent coordinate system of the node."))

(3dm.def::defkindmethod transform-coordinate ((vec :vec3) (self node-mixin))
  (let ((vec4 (m* (vec4 (vx vec) (vy vec) (vz vec) 1) (the matrix))))
    (safe-euclid vec4)))


(defgeneric global-transform-coordinate (coordinate node)
  (:documentation "Given a vector and a node, return a new vector which is the transformation of the original vector into the global coordinate system."))

(3dm.def::defkindmethod global-transform-coordinate ((vec :vec3) (self node-mixin))
  (let ((vec4 (m* (vec4 (vx vec) (vy vec) (vz vec) 1) (the global-matrix))))
    (safe-euclid vec4)))


(defgeneric untransform-coordinate (coordinate node)
  (:documentation "Given a vector and a node, where the vector is represented in the parent coordinate system of the node, return a new vector which is represented in the coordinate system of the node itself."))

(3dm.def::defkindmethod untransform-coordinate ((vec :vec3) (self node-mixin))
  (let ((vec4 (m* (vec4 (vx vec) (vy vec) (vz vec) 1) (the inverse-matrix))))
    (safe-euclid vec4)))



(3dm.def::defkindmethod transform-coordinate-to ((vec :vec3) (self node-mixin))
  (let ((vec4 (m* (vec4 (vx vec) (vy vec) (vz vec) 1) (the inverse-matrix))))
    (safe-euclid vec4)))


(defgeneric untransform-global-coordinate (global-coordinate node)
  (:documentation "Given a global coordinate, return a new vector which is the the coordinate as represented in the node's coordinate system."))

(3dm.def::defkindmethod untransform-global-coordinate ((vec :vec3) (self node-mixin))
  (let ((vec4 (m* (vec4 (vx vec) (vy vec) (vz vec) 1) (the inverse-global-matrix))))
    (safe-euclid vec4)))

;; newer api below:

(defun transform-coordinate-from-to-1 (coordinate from to)
  (declare (type 3dm.d::vec4 coordinate))
  (if (and (not from) (not to))
      coordinate
      (if (not from)
	  (m* coordinate (cl:the 3dm.d::mat4 (send to global-matrix)))
	  (if (not to)
	      (m* coordinate (cl:the 3dm.d::mat4 (send from inverse-global-matrix)))
	      (if (not (eq (send from root) (send to root)))
		  (error "Objects have no relationship.")
		  (let* ((from-root-path (send from root-path))
			 (to-root-path (send to root-path))
			 (relative-path (adhoc::compute-relative-path-1 from-root-path to-root-path))
			 (matrices (loop with matrices = ()
					 for message in relative-path
					 do (if (eq message 'superior)
						(progn
						  (push (send from matrix) matrices)
						  (setq from (send from (eval message))))
						(progn
						  (setq from (send from (eval message)))
						  (push (send from inverse-matrix) matrices)))
					 finally (return matrices))))
		    (loop for matrix in matrices
			  do (setq coordinate (m* (cl:the 3dm.d::vec4 coordinate)
						  (cl:the 3dm.d::mat4 matrix))))
		    coordinate))))))

(defgeneric transform-coordinate-from-to (coordinate from to)
  (:documentation "function `transform-coordinate-from-to' coordinate from to --> (from or to can be nil, meaning global), returns coordinate argument which is considered in coordinate system `from' transformed into coordinate system of `to'. `from' and `to' can be any node in a tree of nodes, as long as they are in the same tree.  nil means global coordinate system, which is not necessarily the same as root."))

(3dm.def::defkindmethod transform-coordinate-from-to ((coordinate :vec3) from to)
  (safe-euclid (transform-coordinate-from-to-1
		(vec4 (vx coordinate) (vy coordinate) (vz coordinate) 1.0d0)
		from to)))

(3dm.def::defkindmethod transform-coordinate-from-to ((coordinate :vec2) from to)
  (safe-euclid (transform-coordinate-from-to-1
		(vec4 (vx coordinate) (vy coordinate) 0.0d0 1.0d0)
		from to)))



(defgeneric transform-from-global-coordinate (coordinate to)
  (:documentation "function `transform-from-global-coordinate' coordinate to is equivalent to --> transform-coordinate-from-to coordinate nil to, returns coordinate, which is considered in the global coordinate system into coordinate system of `to'"))

(3dm.def::defkindmethod transform-from-global-coordinate ((coordinate :vec3) to)
  (safe-euclid
   (m* (vec4 (vx coordinate) (vy coordinate) (vz coordinate) 1.0d0)
       (send to inverse-global-matrix))))

(3dm.def::defkindmethod transform-from-global-coordinate ((coordinate :vec2) to)
  (safe-euclid
   (m* (vec4 (vx coordinate) (vy coordinate) 0.0d0 1.0d0)
       (send to inverse-global-matrix))))


(defgeneric transform-to-global-coordinate (coordinate from)
  (:documentation "function `transform-to-global-coordinate' coordinate from is equivalent to --> transform-coordinate-from-to coord from nil, returns coordinate, which is consider in the coordinate system of `from' as a global coordinate"))

(3dm.def::defkindmethod transform-to-global-coordinate ((coordinate :vec3) from)
  (safe-euclid
   (m* (vec4 (vx coordinate) (vy coordinate) (vz coordinate) 1.0d0)
       (send from global-matrix))))

(3dm.def::defkindmethod transform-to-global-coordinate ((coordinate :vec2) from)
  (safe-euclid
   (m* (vec4 (vx coordinate) (vy coordinate) 0.0d0 1.0d0)
       (send from global-matrix))))

(defmacro as (coordinate node)
  "macro `as' coordinate node is equivalent to --> transform-coordinate-from-to coordinate self node, returns coordinate, considered in the coordinate system of `self', into coordinates of coordinate system of `node'.  example (as (vec3 1 1 1) part) --> in a provided input transforms (vec3 1 1 1), wrt self, into coordinate of part (or child)"
  `(transform-coordinate-from-to ,coordinate self ,node))

(defmacro locally (&rest reference-chain)
  "macro `locally' &rest reference-chain, where node is (the ,@(butlast reference-chain)) and coordinate is (send node ,@(last reference-chain)) is equivalent to --> transform-coordinate-from-to coordinate node self, returns coordinate, considered in the coordinate system of `node' into coordinates of `self'. example: (locally last-box top-left-corner)"
  (let ((node-sym (gensym))
	(coordinate-sym (gensym)))
  `(let* ((,node-sym (the ,@(butlast reference-chain)))
	  (,coordinate-sym (send ,node-sym ,@(last reference-chain))))
     (transform-coordinate-from-to ,coordinate-sym ,node-sym self))))

(defmacro globally (coordinate)
  "macro `globally' coordinate is equivalent to --> (as coordinate nil) or (transform-to-global-coordinate coordinate self), returns coordinate, which is considered in the coordinate system of `self' into global coordinates"
  `(transform-to-global-coordinate ,coordinate self))

(defobject essential-error-report-mixin ()
  :slots
  ((node :initarg :node)
   (error :initarg :error)
   (backtrace :initarg :backtrace)))

(defobject error-report (essential-error-report-mixin)) ;; a stub
