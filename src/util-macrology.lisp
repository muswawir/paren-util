(in-package :paren-util)

;;; paren-util ps-macro set -- calling conventions:
;;; - Macros take plain Parenscript forms; symbol args are NOT evaluated.
;;; - Macros never evaluate an argument more than once unless documented.
;;; - Temporary bindings use PS gensyms (ps:with-ps-gensyms), never INTERN.
;;; - Keep expansions small: prefer WHEN/UNLESS over IF with dead branches,
;;;   and bind repeated subforms to temporaries.

(defpsmacro in-package (package-designator)
  ;; Set the Parenscript read/compile package at compile-toplevel.
  `(eval-when (:compile-toplevel)
     (setf cl:*package* (cl:find-package ,package-designator))))

(defpsmacro use-package (package-designator &optional into-package)
  ;; USE-PACKAGE at compile-toplevel. INTO-PACKAGE defaults to *PACKAGE*.
  `(eval-when (:compile-toplevel)
     (use-package ,package-designator ,@(when into-package (list into-package)))))

;(defpsmacro funcall (fun &rest args)
;    `(,fun ,@args))

(defpsmacro methcall (method this-obj &rest args)
  ;; Call method METHOD on THIS-OBJ: (methcall :push arr x) => arr.push(x).
  ;; METHOD is a literal key; every argument is evaluated exactly once.
  `((getprop ,this-obj ,method) ,@args))

(defpsmacro methcall* (methods this-obj &rest args)
  ;; Like METHCALL with a list of keys: (methcall* (:a :b) obj x) => obj.a.b(x).
  `((getprop ,this-obj ,@methods) ,@args))

(defpsmacro with-arguments-array ((args-var) &body body)
  ;; Bind ARGS-VAR to the JS arguments object copied into a fresh array.
  `(let ((,args-var (to-array js-global::arguments)))
     ,@body))

(defpsmacro defaultf (place default-val)
  ;; Set PLACE to DEFAULT-VAL when PLACE is undefined, else leave it alone.
  ;; PLACE is read once; DEFAULT-VAL is evaluated only when PLACE is
  ;; undefined; no store happens when PLACE is already defined. For
  ;; GETPROP/AREF places the container is bound once, so a
  ;; side-effecting container form runs exactly once and the store
  ;; lands on the same object that was read; other place shapes fall
  ;; back to naming PLACE twice.
  (ps:with-ps-gensyms (current container)
    (if (and (consp place) (member (first place) '(getprop aref slot-value)))
        (destructuring-bind (op obj &rest keys) place
          ;; Key/index subforms are bound once too: they used to be
          ;; evaluated twice (read + store), so a side-effecting key
          ;; ran twice and could read one slot and write another.
          (let ((key-vars (loop for k in keys collect (gensym "KEY"))))
            `(let* ((,container ,obj)
                    ,@(mapcar (lambda (v k) (list v k)) key-vars keys)
                    (,current (,op ,container ,@key-vars)))
               (when (ps:eql ,current ps:undefined)
                 (setf (,op ,container ,@key-vars) ,default-val)))))
        `(let ((,current ,place))
           (when (ps:eql ,current ps:undefined)
             (setf ,place ,default-val))))))
