(in-package #:zebra)

(defun featurep (expr)
  (etypecase expr
    (symbol (find expr *features* :test #'string=))
    (cons (ecase (first expr)
            (and (loop for subexpr in (rest expr)
                       always (featurep subexpr)))
            (or (loop for subexpr in (rest expr)
                      thereis (featurep subexpr)))
            (not (not (featurep (second expr))))))))

(defun number-suffix (n)
  (case n
    (1 "st")
    (2 "nd")
    (3 "rd")
    (t "th")))

(defun shuffle (seq)
  (let ((seq (copy-seq seq))
        (len (length seq)))
    (dotimes (i len seq)
      (let ((r (+ i (random (- len i)))))
        (rotatef (elt seq i) (elt seq r))))))

(defmacro with-shuffling (&body body)
  (let ((thunk (gensym "THUNK")))
    `(dolist (,thunk (shuffle
                      (list ,@(loop for form in body
                                    collect `(lambda () ,form)))))
       (funcall ,thunk))))

(defun read-symbol (string &optional (package *package*))
  (intern (ecase (readtable-case *readtable*)
            (:upcase (string-upcase string))
            (:downcase (string-downcase string))
            (:preserve string)
            (:invert (map 'string (lambda (c) (if (upper-case-p c) (char-downcase c) (char-upcase c))) string)))
          package))

;; Signalled by WITH-TIMEOUT when a test runs over its own time limit, and by nothing
;; else. A timeout from the code under test, such as a stream read that times out or
;; a limit the test sets on itself, is a different condition and fails that code as
;; an error would. On SBCL this is a subtype of SB-EXT:TIMEOUT, so a handler for
;; SB-EXT:TIMEOUT in a test body also handles the test's own time limit.
#+sbcl
(define-condition timeout (sb-ext:timeout) ())

#-sbcl
(define-condition timeout (error) ())

(defmacro with-timeout ((timeout &body on-timeout) &body body)
  ;; Evaluates BODY with a limit of TIMEOUT seconds. At the limit, ON-TIMEOUT is
  ;; evaluated and then TIMEOUT is signalled, so whatever ON-TIMEOUT records holds
  ;; whichever handler later takes the condition. SB-EXT:WITH-TIMEOUT signals
  ;; SB-EXT:TIMEOUT, which the code under test can signal too, so on SBCL the timer
  ;; is set up here instead.
  (let ((seconds (gensym "SECONDS"))
        (expire (gensym "EXPIRE"))
        (timer (gensym "TIMER"))
        (thunk (gensym "THUNK")))
    (declare (ignorable timer thunk))
    `(let ((,seconds ,timeout))
       (flet ((,expire ()
                ,@on-timeout
                (error 'timeout #+sbcl :seconds #+sbcl ,seconds)))
         (declare (ignorable #',expire))
         #+(and clisp mt)
         (mt:with-timeout (,seconds (,expire))
           ,@body)
         #+(or allegro cmucl)
         (mp:with-timeout (,seconds (,expire))
           ,@body)
         #+sbcl
         (flet ((,thunk () ,@body))
           (if (plusp ,seconds)
               (let ((,timer (sb-ext:make-timer #',expire)))
                 (sb-ext:schedule-timer ,timer ,seconds)
                 (unwind-protect (,thunk)
                   (sb-ext:unschedule-timer ,timer)))
               (,thunk)))
         #-(or allegro (and clisp mt) cmucl sbcl)
         (progn
           ,@body)))))

;; The conditions a report records as a failure of the form that signalled them. On
;; SBCL a timeout is a SERIOUS-CONDITION and not an ERROR, so one from the code under
;; test is named here to fail that code instead of reaching the debugger. TIMEOUT has
;; to stay out of this type on SBCL: PLAIN handles this type in its primary methods on
;; VALUE-RESULT and FINISHING-RESULT, which run inside the result's own handler for
;; TIMEOUT, and would otherwise fail the check the time limit interrupts. On other
;; implementations TIMEOUT is an ERROR and is in this type.
(deftype evaluation-failure ()
  #+sbcl '(and (or error sb-ext:timeout) (not timeout))
  #-sbcl 'error)

(define-condition test-skipped ()
  ((restart :initarg :restart :initform NIL :reader skip-restart))
  (:report "A test or a test body was skipped."))

(defun invoke-skip (restart message)
  (let ((restart (find-restart restart)))
    (unless restart
      (error "~a" message))
    (signal 'test-skipped :restart restart)
    (invoke-restart restart)))

(defun skip-test ()
  (invoke-skip 'skip-test "SKIP was used outside of a test."))

(defun skip-body ()
  (invoke-skip 'skip-body "SKIP-BODY was used outside of a WITH-FORCED-STATUS."))

(defun removef (place &rest indicators)
  (loop for (k v) on place by #'cddr
        for found = (find k indicators)
        unless found collect k
        unless found collect v))

(defun locked-package-p (package)
  #+sbcl (sb-ext:package-locked-p package)
  #-sbcl (eql (find-package :cl) package))

(defgeneric print-object-oneline (object stream))

(defmethod print-object-oneline ((thing condition) output)
  (format output "[~a] ~a" (type-of thing) thing))

(defmethod print-object-oneline (thing output)
  (princ thing output))

(defun print-oneline (thing &optional (output T))
  (let ((*print-case* :downcase))
    (typecase output
      ((eql T)   (print-oneline thing *standard-output*))
      ((eql NIL) (with-output-to-string (o)
                   (print-oneline thing o)))
      (stream
       (typecase thing
         ((or string character keyword pathname)
          (prin1 thing output))
         (null
          (format output "()"))
         (cons
          (cond ((eql 'quote (first thing))
                 (format output "'")
                 (print-oneline (second thing) output))
                ((eql 'function (first thing))
                 (format output "#'")
                 (print-oneline (second thing) output))
                (*print-circle*
                 ;; Anything is better than dying.  Anything.
                 (let ((*print-lines* 1))
                   (princ thing output)))
                (T
                 (format output "(")
                 (loop for (car . cdr) on thing
                       do (print-oneline car output)
                          (typecase cdr
                            (null)
                            (cons (format output " "))
                            (T (format output " . ")
                             (print-oneline cdr output))))
                 (format output ")"))))
         (vector
          (format output "#(")
          (loop for i from 0 below (length thing)
                do (print-oneline (aref thing i) output)
                   (when (< i (1- (length thing)))
                     (format output " ")))
          (format output ")"))
         (T
          (print-object-oneline thing output)))))))

(defun geq (value expected)
  (if expected
      value
      (not value)))

(declaim (notinline retain))
(defun retain (argument)
  (declare (ignore argument))
  NIL)

(defmacro capture-error (form &optional (condition 'error))
  (let ((err (gensym "ERR")))
    `(handler-case
         (retain ,form)
       (,condition (,err)
         ,err))))

(defun maybe-quote (expression)
  (if (or (listp expression) (constantp expression))
      expression
      `',expression))

;;; THIS IS A BAD IDEA AND I DON'T REMEMBER WHY I ADDED IT.
(defun maybe-unquote (expression)
  (typecase expression
    (cons
     (if (eql (first expression) 'quote)
         (second expression)
         expression))
    (T expression)))

(defun call-compile (form)
  (multiple-value-bind (func warn-p fail-p fail-error) (try-compile form)
    (declare (ignore warn-p))
    (if fail-p
        (error "The test form failed to compile~@[~%~a~]" fail-error)
        (funcall func))))

(defun try-compile (form &optional (intercept 'error))
  ;; This whole rigamarole is to intercept compilation errors.
  (restart-case
      (flet ((handle (error previous)
               (declare (ignore previous))
               #+sbcl (setf error (first (simple-condition-format-arguments error)))
               (invoke-restart 'bail NIL NIL T error)))
        (trivial-custom-debugger:with-debugger (#'handle)
          (let ((*break-on-signals* intercept)
                (*error-output* (make-broadcast-stream)))
            (handler-bind (((or warning #+sbcl sb-ext:compiler-note) #'muffle-warning))
              (compile NIL `(lambda () ,form))))))
    (bail (&rest args)
      (values-list args))))

(defvar *status-indicators*
  '(:passed    #+asdf-unicode "✔" #-asdf-unicode "o"
    :failed    #+asdf-unicode "✘" #-asdf-unicode "x"
    :skipped   #+asdf-unicode "ー" #-asdf-unicode "-"
    :tentative #+asdf-unicode "？" #-asdf-unicode "?"
    :unknown   #+asdf-unicode "？" #-asdf-unicode "?"))

(defun status-character (status)
  (getf *status-indicators* status "?"))

(defun quit (code)
  (finish-output *error-output*)
  (finish-output *standard-output*)
  #+(or abcl xcl) (ext:quit :status code)
  #+allegro (excl:exit code :quiet T)
  #+(or clasp ecl) (si:quit code)
  #+clisp (ext:quit code)
  #+clozure (ccl:quit code)
  #+cormanlisp (win32:exitprocess code)
  #+(or cmucl scl) (unix:unix-exit code)
  #+gcl (system:quit code)
  #+lispworks (lispworks:quit :status code :confirm NIL :return NIL :ignore-errors-p T)
  #+mcl (progn code (ccl:quit))
  #+mkcl (mk-ext:quit :exit-code code)
  #+sbcl (sb-ext:exit :code code)
  #-(or abcl allegro clasp clisp clozure cmucl ecl gcl genera lispworks mcl mkcl sbcl scl xcl)
  (error "Quit ~d" code))
