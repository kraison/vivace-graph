;;;; tests/coverage.lisp -- one test system's run under SBCL's sb-cover
;;;; (GH #601).  Loaded by tests/coverage.sh, which sets COVER_SYSTEM and
;;;; COVER_OUT and gives the image a FASL cache of its own: instrumented
;;;; FASLs must never be the ones a checkout's ordinary build loads.
;;;; COVER_SUITES, if set, names the only suites of the main suite to run.

(require :asdf)
(require :sb-cover)
(unless (find-package :ql)
  (load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname))))

(defun %cover-own-system-p (system)
  "True for graph-db and its secondary systems: the code measured."
  (let ((name (asdf:component-name system)))
    (or (string= name "graph-db")
        (uiop:string-prefix-p "graph-db/" name))))

(defun %cover-run-suites (names)
  "Run only NAMES, children of the main suite.  Signals when a test failed
or a name is no child's."
  (asdf:load-system :graph-db/test)
  (let* ((children (uiop:symbol-call
                    :graph-db/test :suite-children
                    (uiop:find-symbol* :graph-db-suite :graph-db/test)))
         (wanted (loop for name in names
                       collect (or (find name children :test #'string-equal)
                                   (error "no suite ~A" name)))))
    (unless (uiop:symbol-call :graph-db/test :run-tests
                              :exclude (set-difference children wanted))
      (error "a named suite failed"))))

(let* ((name (uiop:getenv "COVER_SYSTEM"))
       (out (uiop:ensure-directory-pathname (uiop:getenv "COVER_OUT")))
       (system (asdf:find-system name))
       (plan (asdf/plan:required-components
              system :other-systems t :component-type 'asdf:system
                     :goal-operation 'asdf:load-op))
       (failed nil))
  ;; Every other system first, uninstrumented: Quicklisp fetches what
  ;; is missing.  Then the coverage policy, and the system itself.
  (dolist (dependency plan)
    (unless (%cover-own-system-p dependency)
      (ql:quickload (asdf:component-name dependency) :silent t)))
  (proclaim '(optimize sb-cover:store-coverage-data))
  ;; ours compiled in this image every time: a defining form is marked
  ;; while its file compiles, and a cached FASL's load marks none of it
  ;; (vivace-graph#606)
  (asdf:load-system system
                    :force (mapcar #'asdf:component-name
                                   (remove-if-not #'%cover-own-system-p
                                                  plan)))
  (proclaim '(optimize (sb-cover:store-coverage-data 0)))
  (format t "~&COVER: ~A loaded, instrumented, from ~A~%" name
          (asdf:system-source-directory :graph-db))
  (finish-output)
  (handler-case
      (let ((names (remove "" (uiop:split-string
                               (or (uiop:getenv "COVER_SUITES") ""))
                           :test #'string=)))
        (if names (%cover-run-suites names) (asdf:test-system system)))
    (error (e)
      (setf failed t)
      (format t "~&COVER: ~A's tests failed: ~A~%" name e)))
  (ensure-directories-exist out)
  (sb-cover:report out)
  (format t "~&COVER: report in ~A~%" (namestring out))
  (uiop:quit (if failed 1 0)))
