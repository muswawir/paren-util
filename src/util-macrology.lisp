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
  ;; undefined; no store happens when PLACE is already defined.
  (ps:with-ps-gensyms (current)
    `(let ((,current ,place))
       (when (ps:eql ,current ps:undefined)
         (setf ,place ,default-val)))))
