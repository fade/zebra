;;;; Parachute's own regression suite.
;;;;
;;;; The subjects package holds tests that are deliberately odd: some fail, some
;;;; skip themselves. They are never run as part of this suite. Instead each
;;;; is run in isolation by the suite proper, which then asserts on the markers
;;;; the subject left behind. A marker is present only if the form that pushes
;;;; it actually evaluated, so the suite can assert on absence as well as
;;;; presence.

(defpackage #:zebra.test.subject
  (:use #:cl #:zebra)
  (:export
   #:*ran*
   #:plain-body
   #:unhandled-error
   #:failing-assertion
   #:bare-skip
   #:skip-with-body
   #:skip-on-matching
   #:skip-on-not-matching
   #:skip-on-with-no-body
   #:finish-around-a-bare-skip
   #:finish-left-by-a-non-local-exit
   #:finish-around-a-contained-skip-left-by-a-non-local-exit
   #:finish-around-a-contained-skip
   #:finish-around-a-skip-with-a-body
   #:finish-that-completes
   #:control-suite
   #:control-suite-child
   #:suite-with-a-bare-skip
   #:suite-child-a
   #:suite-child-b
   #:suite-with-a-bare-skip-and-a-failing-child
   #:failing-suite-child
   #:failing-dependency
   #:stood-down-by-a-failing-dependency
   #:passing-dependency
   #:run-after-a-passing-dependency
   #:io-timeout-in-the-body
   #:io-timeout-in-a-check
   #:with-timeout-in-the-body
   #:deadline-in-the-body
   #:slow-body-under-a-time-limit
   #:slow-check-under-a-time-limit))

(in-package #:zebra.test.subject)

(defvar *ran* ()
  "Markers pushed by the subject tests, newest first.")

;; Positive control. Every marker fires, so a missing marker elsewhere is a real
;; observation rather than a broken instrument.
(define-test plain-body
  (push :before *ran*)
  (push :after *ran*))

;; Control for the other direction. An unhandled error is already known to stop the
;; rest of a test body, so this proves a missing marker is detectable at all.
(define-test unhandled-error
  (push :before *ran*)
  (error "An expected error.")
  (push :after *ran*))

;; A failure carried by a check inside the test. The check and the test above it
;; both come out failed, so one failure leaves two results that could be counted for
;; it.
(define-test failing-assertion
  (true NIL))

(define-test bare-skip
  (push :before *ran*)
  (skip "Skipping the rest of the test.")
  (push :after *ran*))

(define-test skip-with-body
  (push :before *ran*)
  (skip "Skipping the body."
    (push :body *ran*)
    (true NIL))
  (push :after *ran*))

(define-test skip-on-matching
  (push :before *ran*)
  (skip-on (:common-lisp) "Skipping the body."
    (push :body *ran*)
    (true NIL))
  (push :after *ran*))

(define-test skip-on-not-matching
  (push :before *ran*)
  (skip-on (:zebra-feature-that-does-not-exist) "Not skipping anything."
    (push :body *ran*))
  (push :after *ran*))

(define-test skip-on-with-no-body
  (push :before *ran*)
  (skip-on (:common-lisp) "Nothing to skip.")
  (push :after *ran*))

(define-test finish-around-a-bare-skip
  (push :before *ran*)
  (finish (skip "Skipping the rest of the test."))
  (push :after *ran*))

;; Control for the other direction. A FINISH left by a non-local exit that is not a
;; skip is a genuine failure to finish, so the guard is shown to still fire.
(define-test finish-left-by-a-non-local-exit
  (block escape
    (finish (return-from escape :gone))))

;; The finish is left by the RETURN-FROM, not by the skip: the skip unwinds to a
;; restart the form itself establishes and never crosses the finish at all.
(define-test finish-around-a-contained-skip-left-by-a-non-local-exit
  (block escape
    (finish (progn (with-forced-status (:skipped "A skip caught inside the form.")
                     (skip-body))
                   (return-from escape :gone)))))

(define-test finish-around-a-contained-skip
  (finish (progn (with-forced-status (:skipped "A skip caught inside the form.")
                   (skip-body))
                 :done)))

(define-test finish-around-a-skip-with-a-body
  (finish (skip "Skipping the body."
            (true NIL))))

(define-test finish-that-completes
  (finish :done))

;; Control. A suite whose body does not skip, so the framework is shown to run
;; children at all before absence is read as meaningful.
(define-test control-suite
  (push :control-suite *ran*))

(define-test control-suite-child
  :parent control-suite
  (push :control-suite-child *ran*))

(define-test suite-with-a-bare-skip
  (push :suite-before *ran*)
  (skip "Skipping the rest of the suite body.")
  (push :suite-after *ran*))

(define-test suite-child-a
  :parent suite-with-a-bare-skip
  (push :child-a *ran*)
  (true T))

(define-test suite-child-b
  :parent suite-with-a-bare-skip
  (push :child-b *ran*)
  (true T))

(define-test suite-with-a-bare-skip-and-a-failing-child
  (push :failing-suite-before *ran*)
  (skip "Skipping the rest of the suite body."))

(define-test failing-suite-child
  :parent suite-with-a-bare-skip-and-a-failing-child
  (push :failing-child *ran*)
  (true NIL))

;; The dependency STOOD-DOWN-BY-A-FAILING-DEPENDENCY waits on. It exists to fail.
(define-test failing-dependency
  (true NIL))

;; A test stood down because the test it depends on failed. Its body never runs, so
;; it records no result of its own and nothing below it carries the stand-down.
(define-test stood-down-by-a-failing-dependency
  :depends-on (failing-dependency)
  (true T))

;; Control pair for STOOD-DOWN-BY-A-FAILING-DEPENDENCY: a dependency that passes, so
;; the dependent test runs its body and there is no stand-down to count.
(define-test passing-dependency
  (true T))

(define-test run-after-a-passing-dependency
  :depends-on (passing-dependency)
  (true T))

;; Timeouts that are not the test's own time limit. Each is an ordinary failure of
;; the form that signalled it, and none of them may pass the test or end the run.

;; A stream that gave up waiting, as a socket read with a timeout does.
#+sbcl
(define-test io-timeout-in-the-body
  (push :before *ran*)
  (error 'sb-sys:io-timeout :stream (make-string-input-stream "") :direction :input :seconds 1)
  (push :after *ran*)
  (true NIL))

;; The same timeout inside a check, where the check is the innermost result.
#+sbcl
(define-test io-timeout-in-a-check
  (true (error 'sb-sys:io-timeout :stream (make-string-input-stream "") :direction :input :seconds 1))
  (push :after *ran*))

;; A time limit the body sets on itself. The condition is a SERIOUS-CONDITION, not
;; an ERROR.
#+sbcl
(define-test with-timeout-in-the-body
  (push :before *ran*)
  (sb-ext:with-timeout 0.05 (sleep 1))
  (push :after *ran*))

;; A deadline the body sets on a blocking wait.
#+sbcl
(define-test deadline-in-the-body
  (push :before *ran*)
  (sb-sys:with-deadline (:seconds 0.05)
    (sb-thread:wait-on-semaphore (sb-thread:make-semaphore)))
  (push :after *ran*))

;; Control for the timeouts above: the test's own time limit. With
;; *ABORT-ON-TIMEOUT-P* the limit stops the body, and either way the test fails for
;; running over it.
(define-test slow-body-under-a-time-limit
  :time-limit 0.05
  (push :before *ran*)
  (sleep 0.3)
  (push :after *ran*))

;; The test's own time limit, running out inside a check rather than between forms.
(define-test slow-check-under-a-time-limit
  :time-limit 0.05
  (true (progn (sleep 0.3) T))
  (push :after *ran*))

(defpackage #:zebra.test
  (:use #:cl #:zebra #:zebra.test.subject))

(in-package #:zebra.test)

(defun run-subject (name)
  "Run the named subject test on its own and return its markers in evaluation
order, plus the report it produced. *PARENT* and *CONTEXT* are bound to NIL rather
than to the surrounding run's values, so the subject's results do not leak into the
suite's own."
  (let ((*ran* ())
        (*parent* NIL)
        (*context* NIL))
    (let ((report (test name :report 'quiet)))
      (values (reverse *ran*) report))))

(defun markers (name)
  (values (run-subject name)))

(defun subject-result (report)
  "The result object the named subject itself produced when it was run on its own."
  (find-if (lambda (result) (typep result 'test-result)) (results report)))

(defun finishing-status (name)
  "The status of the FINISHING-RESULT the named subject produced when run on its own."
  (multiple-value-bind (markers report) (run-subject name)
    (declare (ignore markers))
    (status (find-if (lambda (result) (typep result 'finishing-result))
                     (results (subject-result report))))))

(defun child-results (name)
  "The result objects the named subject's children produced when it was run on its own."
  (multiple-value-bind (markers report) (run-subject name)
    (declare (ignore markers))
    (remove-if-not (lambda (result) (typep result 'test-result))
                   (results (subject-result report)))))

(defun assertion-results (result)
  "Every value-result anywhere below RESULT, each listed once.

A result registers itself with more than one parent, so the tree has to be walked
with duplicates removed rather than read off any single level of it."
  (remove-duplicates
   (if (typep result 'parent-result)
       (loop for child across (results result)
             append (assertion-results child))
       (when (typep result 'value-result)
         (list result)))))

(defun plain-summary (name)
  "The text a PLAIN report prints for the named subject run on its own.

The bindings are as in RUN-SUBJECT, and the report is pointed at a string so the
subject's output does not land in the surrounding run's."
  (let ((*ran* ())
        (*parent* NIL)
        (*context* NIL)
        (stream (make-string-output-stream)))
    (test name :report 'plain :stream stream)
    (get-output-stream-string stream)))

(defun summary-count (label summary)
  "The number the summary text prints on the line LABEL introduces."
  (let ((start (search label summary)))
    (when start
      (parse-integer summary :start (+ start (length label)) :junk-allowed T))))

(defun run-subject-under (name report)
  "Run the named subject on its own under the report class REPORT. Return three
values:

  1. the subject's markers in evaluation order;
  2. the report;
  3. any condition that left the report unhandled.

The bindings are as in RUN-SUBJECT, and a PLAIN report writes to a stream that
discards its output.

A condition that leaves the report would otherwise reach the debugger and stop the
surrounding run, so it is caught here and returned, and the report is then NIL."
  (let ((*ran* ())
        (*parent* NIL)
        (*context* NIL)
        (escaped NIL)
        (result NIL))
    (handler-case
        (setf result (apply #'test name :report report
                            (when (subtypep report 'plain)
                              (list :stream (make-broadcast-stream)))))
      (serious-condition (condition)
        (setf escaped condition)))
    (values (reverse *ran*) result escaped)))

(defun subject-outcome (name report)
  "Run the named subject as RUN-SUBJECT-UNDER does. Return four values:

  1. the status of the subject's own result;
  2. the description of the subject's own result;
  3. the subject's markers in evaluation order;
  4. any condition that left the report unhandled.

The status and the description are NIL when the report produced no result."
  (multiple-value-bind (markers result escaped) (run-subject-under name report)
    (let ((subject (and result (subject-result result))))
      (values (and subject (status subject))
              (and subject (description subject))
              markers
              escaped))))

(define-test control-a-plain-body-runs-to-the-end
  (is equal '(:before :after) (markers 'plain-body)))

(define-test control-an-unhandled-error-stops-the-rest-of-the-body
  (is equal '(:before) (markers 'unhandled-error)))

(define-test a-bare-skip-aborts-the-rest-of-the-test-body
  (is equal '(:before) (markers 'bare-skip)))

(define-test a-skipped-test-is-not-a-failure
  (multiple-value-bind (markers report) (run-subject 'bare-skip)
    (declare (ignore markers))
    (false (results-with-status :failed report))))

(define-test a-skip-with-a-body-runs-the-body-and-the-rest-of-the-test
  (is equal '(:before :body :after) (markers 'skip-with-body)))

(define-test a-skip-with-a-body-stands-down-only-the-test-forms-in-it
  (multiple-value-bind (markers report) (run-subject 'skip-with-body)
    (declare (ignore markers))
    (let ((assertions (assertion-results report)))
      (false (results-with-status :failed report))
      (is = 1 (length assertions))
      (is eql :skipped (status (first assertions))))))

(define-test skip-on-stands-down-the-test-forms-when-a-feature-matches
  (multiple-value-bind (markers report) (run-subject 'skip-on-matching)
    (is equal '(:before :body :after) markers)
    (false (results-with-status :failed report))))

(define-test skip-on-runs-the-body-when-no-feature-matches
  (is equal '(:before :body :after) (markers 'skip-on-not-matching)))

(define-test skip-on-with-no-body-does-not-abort-the-test
  (is equal '(:before :after) (markers 'skip-on-with-no-body)))

(define-test control-a-suite-runs-its-children
  (is equal '(:control-suite :control-suite-child) (markers 'control-suite)))

(define-test a-bare-skip-leaves-the-children-to-run
  (is equal '(:suite-before :child-a :child-b) (markers 'suite-with-a-bare-skip)))

(define-test a-bare-skip-leaves-results-for-the-children
  (is = 2 (length (child-results 'suite-with-a-bare-skip))))

;; A single stood-down test puts two entries in the skipped set: its own result, and
;; the result of the form that stood it down. Only one test stood down.
(define-test plain-summary-counts-each-skip-once
  (is = 1 (summary-count "Skipped:" (plain-summary 'bare-skip)))
  ;; Control, so the one above is a count of the skip rather than whatever the line
  ;; always says.
  (is = 0 (summary-count "Skipped:" (plain-summary 'plain-body))))

;; A test that errors outright leaves nothing below it to carry the failure, so the
;; test itself is all there is to count. The listing and the Failures section both
;; report it, and the summary line has to agree with them.
(define-test plain-summary-counts-a-test-that-errors
  (is = 1 (summary-count "Failed:" (plain-summary 'unhandled-error))))

;; One failure, two results that carry it. Counting the test as well as the check
;; that failed inside it would report the one failure twice.
(define-test plain-summary-counts-a-failure-through-a-check-once
  (is = 1 (summary-count "Failed:" (plain-summary 'failing-assertion))))

;; Control. Nothing goes wrong in this run, so a FAILED: count of 1 for a test that
;; errors and for a test that fails through a check is a reading of those failures
;; rather than a number the line prints whatever happened.
(define-test control-plain-summary-counts-no-failures-in-a-passing-test
  (is = 0 (summary-count "Failed:" (plain-summary 'plain-body))))

;; A test stood down because its dependency failed never reaches its body, so it
;; records no result of its own and nothing below it carries the stand-down. It is
;; the only thing left to count, and the line has to say so.

(define-test plain-summary-counts-a-test-stood-down-by-its-dependency
  (is = 1 (summary-count "Skipped:" (plain-summary 'stood-down-by-a-failing-dependency)))
  ;; Control. A dependency that passes leaves the body to run, so a stand-down count
  ;; of 1 is a reading of the stand-down and not of the test having a dependency at
  ;; all.
  (is = 0 (summary-count "Skipped:" (plain-summary 'run-after-a-passing-dependency))))

;; A test that asserts nothing and passes is counted in PASSED:. One reason decides
;; every line of the summary: a result is counted when nothing below it already
;; carries its status. The same reasoning that counts a test which errors before
;; reaching a check counts a test which passes without ever making one, because in
;; both cases the test is the only record of what happened. Counting the erroring
;; test while dropping the passing one would be two rules wearing one name, and the
;; PASSED: line would go on under-reporting.
(define-test plain-summary-counts-a-passing-test-that-asserts-nothing
  (is = 1 (summary-count "Passed:" (plain-summary 'plain-body))))

(define-test a-failing-child-marks-a-skipped-test-failed
  (multiple-value-bind (markers report) (run-subject 'suite-with-a-bare-skip-and-a-failing-child)
    (declare (ignore markers))
    (is eql :failed (status (subject-result report)))))

(define-test a-bare-skip-inside-finish-is-not-a-failure
  (multiple-value-bind (markers report) (run-subject 'finish-around-a-bare-skip)
    (is equal '(:before) markers)
    (false (results-with-status :failed report))
    (is eql :skipped (status (subject-result report))))
  (is eql :skipped (finishing-status 'finish-around-a-bare-skip)))

(define-test a-bare-skip-inside-finish-is-not-recorded-as-its-value
  (multiple-value-bind (markers report) (run-subject 'finish-around-a-bare-skip)
    (declare (ignore markers))
    (let ((finish (find-if (lambda (result) (typep result 'finishing-result))
                           (results (subject-result report)))))
      (false (slot-boundp finish 'value)))))

(define-test control-a-finish-left-by-a-non-local-exit-still-fails
  (multiple-value-bind (markers report) (run-subject 'finish-left-by-a-non-local-exit)
    (declare (ignore markers))
    (is eql :failed (status (subject-result report))))
  (is eql :failed (finishing-status 'finish-left-by-a-non-local-exit)))

;; The control above cannot see this case: its subject has no skip before the exit,
;; so the attribution of the exit is never put to the question.

(define-test a-skip-caught-inside-a-finish-does-not-excuse-a-later-exit
  (is eql :failed (finishing-status 'finish-around-a-contained-skip-left-by-a-non-local-exit))
  (multiple-value-bind (markers report) (run-subject 'finish-around-a-contained-skip-left-by-a-non-local-exit)
    (declare (ignore markers))
    (is eql :failed (status (subject-result report)))))

(define-test a-skip-caught-inside-a-finish-leaves-it-finishing
  (is eql :passed (finishing-status 'finish-around-a-contained-skip)))

(define-test a-finish-around-a-skip-with-a-body-passes
  (is eql :passed (finishing-status 'finish-around-a-skip-with-a-body)))

(define-test control-a-finish-that-completes-passes
  (is eql :passed (finishing-status 'finish-that-completes)))

;; A timeout the body did not ask the framework for is a failure of the form that
;; signalled it, under every report, as any error in the body is. It must neither
;; pass the test nor leave the report for the debugger.

#+sbcl
(define-test an-io-timeout-in-the-body-fails-the-test
  (dolist (report '(quiet plain))
    (multiple-value-bind (status description markers escaped)
        (subject-outcome 'io-timeout-in-the-body report)
      (declare (ignore description))
      (false escaped)
      (is equal '(:before) markers)
      (is eql :failed status))))

#+sbcl
(define-test an-io-timeout-in-the-body-is-recorded-as-the-failure
  (true (search "I/O timeout" (nth-value 1 (subject-outcome 'io-timeout-in-the-body 'plain)))))

#+sbcl
(define-test an-io-timeout-in-a-check-fails-the-check
  (dolist (report '(quiet plain))
    (multiple-value-bind (markers result escaped) (run-subject-under 'io-timeout-in-a-check report)
      (false escaped)
      (is equal '(:after) markers)
      (let ((check (and result (first (assertion-results result)))))
        (is eql :failed (and check (status check)))
        (when (eql report 'plain)
          (of-type sb-sys:io-timeout (and check (slot-boundp check 'value) (value check))))))))

#+sbcl
(define-test a-timeout-the-body-sets-fails-the-test
  (dolist (report '(quiet plain))
    (multiple-value-bind (status description markers escaped)
        (subject-outcome 'with-timeout-in-the-body report)
      (false escaped)
      (is equal '(:before) markers)
      (is eql :failed status)
      (when (eql report 'plain)
        (true (search "Timeout occurred" description))))))

#+sbcl
(define-test a-deadline-the-body-sets-fails-the-test
  (dolist (report '(quiet plain))
    (multiple-value-bind (status description markers escaped)
        (subject-outcome 'deadline-in-the-body report)
      (false escaped)
      (is equal '(:before) markers)
      (is eql :failed status)
      (when (eql report 'plain)
        (true (search "deadline was reached" description))))))

;; Controls. The test's own time limit is told apart from the timeouts above, and it
;; still fails the test with the description that names the limit.

(define-test control-a-time-limit-that-aborts-the-body-fails-the-test
  (let ((*abort-on-timeout-p* T))
    (dolist (report '(quiet plain))
      (multiple-value-bind (status description markers escaped)
          (subject-outcome 'slow-body-under-a-time-limit report)
        (false escaped)
        (is equal '(:before) markers)
        (is eql :failed status)
        (is eql 0 (search "The limit of" description))))))

(define-test control-a-time-limit-without-aborting-fails-on-duration
  (let ((*abort-on-timeout-p* NIL))
    (dolist (report '(quiet plain))
      (multiple-value-bind (status description markers escaped)
          (subject-outcome 'slow-body-under-a-time-limit report)
        (false escaped)
        (is equal '(:before :after) markers)
        (is eql :failed status)
        (is eql 0 (search "The limit of" description))))))

;; On SBCL the check that the limit interrupts is handled by the result's own handler
;; under every report: the check completes as passed, the rest of the body runs, and
;; the test fails for exceeding the limit. On other implementations the limit is an
;; ERROR, and a PLAIN report fails the check instead.
#+sbcl
(define-test control-a-time-limit-inside-a-check-fails-the-test-and-not-the-check
  (let ((*abort-on-timeout-p* T))
    (dolist (report '(quiet plain))
      (multiple-value-bind (markers result escaped)
          (run-subject-under 'slow-check-under-a-time-limit report)
        (false escaped)
        (is equal '(:after) markers)
        (let ((subject (and result (subject-result result)))
              (check (and result (first (assertion-results result)))))
          (is eql :passed (and check (status check)))
          (is eql :failed (and subject (status subject)))
          (is eql 0 (search "The limit of" (and subject (description subject)))))))))
