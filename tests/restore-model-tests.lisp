;;;; tests/restore-model-tests.lisp -- commits, checkpoints, kills and
;;;; made-up power losses in a random order against a model: after every
;;;; open the store holds what was committed, and that alone (GH #10120;
;;;; the checkpoint design, docs/superpowers/specs/
;;;; 2026-12-31-checkpoints-design.md, section 14).
;;;;
;;;; A run is a seed and a number of steps.  RESTORE_MODEL_SEED and
;;;; RESTORE_MODEL_STEPS in the environment make the suite run that one
;;;; alone: tests/restore-model-run.sh SEED STEPS.

(in-package #:graph-db/test)

(def-suite restore-model-suite
  :description "A store against a model, through kills and power losses."
  :in graph-db-suite)

(in-suite restore-model-suite)

(def-vertex rm-thing ()
  ((label :type string)
   (n :type integer))
  :rm-graph)

(def-vertex rm-mem-thing ()
  ((label :type string)
   (n :type integer))
  :rm-mem-graph)

(defvar *rm-boot* "rm-boot-0"
  "The boot identity of the machine a run is on.")

(defstruct (%rm (:conc-name %rm-))
  "A run: the store, what it should hold, and what was done to it."
  memory root graph seed
  (model (make-hash-table :test 'equal))  ; label -> n
  (ids (make-hash-table :test 'equal))    ; label -> id
  (labels 0) (boots 0) (state 1)
  checkpoint-p                            ; a whole checkpoint stands
  (done '()))

(defun %rm-random (m n)
  "A number below N, by a generator that a seed makes again."
  (setf (%rm-state m)
        (mod (+ (* (%rm-state m) 6364136223846793005)
                1442695040888963407)
             (expt 2 64)))
  (mod (ash (%rm-state m) -33) n))

(defun %rm-name (m) (if (%rm-memory m) :rm-mem-graph :rm-graph))
(defun %rm-type (m) (if (%rm-memory m) 'rm-mem-thing 'rm-thing))

(defun %rm-close (m)
  (let ((left (graph-db:lookup-graph (%rm-name m))))
    (when left
      (ignore-errors
       (graph-db::open-store-gate (graph-db::graph-gate left)))
      (ignore-errors (close-graph left :snapshot-p nil)))))

(defun %rm-held (m)
  (sort (map-vertices (lambda (v)
                        (cons (slot-value v 'label) (slot-value v 'n)))
                      (%rm-graph m) :collect-p t
                      :vertex-type (%rm-type m))
        #'string< :key #'car))

(defun %rm-expected (m)
  (sort (loop for label being the hash-keys of (%rm-model m)
                using (hash-value n)
              collect (cons label n))
        #'string< :key #'car))

(defun %rm-open (m root)
  "Close what is open and open ROOT, recovering.  The store at ROOT is
the run's from here."
  (%rm-close m)
  (setf (%rm-root m) root
        (%rm-graph m)
        (handler-bind ((warning #'muffle-warning))
          (if (%rm-memory m)
              (graph-db::open-memory-graph (%rm-name m) root
                                           :durability :relaxed)
              (open-graph (%rm-name m) root :buffer-pool-size 1000
                          :durability :relaxed
                          :if-not-closed :recover)))))

(defun %rm-copy (m)
  "A copy of the run's directory as it is now.  => its namestring."
  (let ((dir (make-temp-directory)))
    (graph-db::%copy-directory-tree (%rm-root m) dir)
    (namestring dir)))

(defun %rm-move-to (m root)
  "Go on with the store at ROOT, and drop the directory before."
  (let ((old (%rm-root m)))
    (%rm-open m root)
    (ignore-errors
     (uiop:delete-directory-tree (uiop:ensure-directory-pathname old)
                                 :validate t))))

(defun %rm-new-boot (m)
  (setf *rm-boot* (format nil "rm-boot-~D" (incf (%rm-boots m)))))

(defun %rm-some-label (m)
  (let ((labels (sort (loop for label being the hash-keys of (%rm-model m)
                            collect label)
                      #'string<)))
    (and labels (nth (%rm-random m (length labels)) labels))))

(defun %rm-damage (m root)
  "Damage the files of ROOT that a checkpoint holds, as a power loss
could: only where a checkpoint stands to restore them from."
  (when (%rm-checkpoint-p m)
    (flet ((file (name) (concatenate 'string root name)))
      (if (%rm-memory m)
          (case (%rm-random m 3)
            (0 (%rst-cut (file "schema.dat")))
            (1 (%rst-cut (file "views.dat")))
            (t nil))
          (case (%rm-random m 6)
            (0 (%rst-zero (file "heap.dat") 0 (* 256 1024)))
            (1 (%rst-cut (file "vertex/table.dat")))
            (2 (%rst-cut (file "schema.dat")))
            (3 (delete-file (file "indexes.dat")))
            (4 (%rst-zero (file "vertex-index.dat") 0 4096)
             (%rst-cut (file "vertex/config.dat")))
            (t nil))))))

(defun %rm-step (m)
  "One step of the run M, drawn.  => what it was."
  (let ((*graph* (%rm-graph m))
        (draw (%rm-random m 100)))
    (cond
      ((< draw 35)
       (let ((label (format nil "l~6,'0D" (incf (%rm-labels m))))
             (n (%rm-random m 1000)))
         (setf (gethash label (%rm-ids m))
               (id (with-transaction ()
                     (funcall (if (%rm-memory m)
                                  #'make-rm-mem-thing
                                  #'make-rm-thing)
                              :label label :n n)))
               (gethash label (%rm-model m)) n)
         :create))
      ((< draw 50)
       (let ((label (%rm-some-label m)) (n (%rm-random m 1000)))
         (when label
           (with-transaction ()
             (let ((thing (copy (lookup-vertex
                                 (gethash label (%rm-ids m))))))
               (setf (slot-value thing 'n) n)
               (save thing)))
           (setf (gethash label (%rm-model m)) n))
         :update))
      ((< draw 58)
       (let ((label (%rm-some-label m)))
         (when label
           (with-transaction ()
             (graph-db:mark-deleted
              (lookup-vertex (gethash label (%rm-ids m)))))
           (remhash label (%rm-model m)))
         :delete))
      ((< draw 68)
       (graph-db:checkpoint-graph (%rm-graph m))
       (setf (%rm-checkpoint-p m) t)
       :checkpoint)
      ((< draw 72)
       ;; It ends with a checkpoint where one stood, and with none
       ;; where none did.
       (graph-db::with-unlogged-change ((%rm-graph m)) nil)
       :counted-change)
      ((< draw 78)
       (close-graph (%rm-graph m) :snapshot-p nil)
       (%rm-open m (%rm-root m))
       :close-and-open)
      ((< draw 85)
       ;; A kill: the files as they are, opened in the same boot.
       (%rm-move-to m (%rm-copy m))
       :kill)
      ((< draw 93)
       (let ((copy (%rm-copy m)))
         (%rm-damage m copy)
         (%rm-new-boot m)
         (%rm-move-to m copy))
       :power-loss)
      ((< draw 97)
       ;; A checkpoint cut at a step, and the process killed there.
       (let ((step (if (%rm-memory m)
                       :memory-image
                       (1+ (%rm-random m 8))))
             (copy nil))
         (catch 'rm-cut
           (let ((graph-db::*checkpoint-cut*
                   (lambda (at)
                     (when (eql at step)
                       (setf copy (%rm-copy m))
                       (throw 'rm-cut nil)))))
             (graph-db:checkpoint-graph (%rm-graph m))))
         (cond (copy
                ;; In place from step 7 on; a memory graph's copy of
                ;; the files beside its image is.
                (when (or (%rm-memory m) (<= 7 step))
                  (setf (%rm-checkpoint-p m) t))
                (%rm-move-to m copy))
               ;; Nothing written since the last: it stood.
               (t (setf (%rm-checkpoint-p m) t))))
       :checkpoint-cut)
      (t
       ;; A power loss, and another during the restore it brings.
       (when (%rm-checkpoint-p m)
         (let ((copy (%rm-copy m))
               (step (1+ (%rm-random m 4)))
               (left nil))
           (%rm-damage m copy)
           (%rm-new-boot m)
           (catch 'rm-cut
             (let ((graph-db::*restore-cut*
                     (lambda (at)
                       (when (eql at step)
                         (setf left (let ((dir (make-temp-directory)))
                                      (graph-db::%copy-directory-tree
                                       copy dir)
                                      (namestring dir)))
                         (throw 'rm-cut nil)))))
               (%rm-move-to m copy)))
           (when left
             (%rm-close m)
             (%rm-new-boot m)
             (%rm-move-to m left))))
       :restore-cut))))

(defparameter *rm-opens*
  '(:close-and-open :kill :power-loss :checkpoint-cut :restore-cut)
  "The steps that end with an open of the store.")

(defun %rm-run (seed steps memory)
  "A run of STEPS steps from SEED.  => NIL when the store held the
model after every open, every fiftieth step and the last, else a list:
the step, what was done, what the store held and what it should have."
  (let* ((orig (fdefinition 'graph-db::boot-identity))
         (dir (make-temp-directory))
         (m (make-%rm :memory memory :seed seed :state (1+ seed)
                      :root (namestring dir))))
    (setf *rm-boot* "rm-boot-0")
    (unwind-protect
         (progn
           (setf (fdefinition 'graph-db::boot-identity)
                 (lambda () *rm-boot*))
           (%rm-close m)
           (setf (%rm-graph m)
                 (if memory
                     (graph-db::make-memory-graph
                      (%rm-name m) (%rm-root m) :durability :relaxed)
                     (make-graph (%rm-name m) (%rm-root m)
                                 :buffer-pool-size 1000
                                 :durability :relaxed)))
           (dotimes (i steps nil)
             (let ((did (handler-case (%rm-step m)
                          (error (c)
                            (return
                              (list i (reverse (%rm-done m))
                                    (princ-to-string c) nil))))))
               (push did (%rm-done m))
               ;; After every open, and now and then between: the
               ;; whole store is read each time.
               (when (or (member did *rm-opens*)
                         (zerop (mod (1+ i) 50))
                         (= (1+ i) steps))
                 (let ((held (%rm-held m))
                       (expected (%rm-expected m)))
                   (unless (equal held expected)
                     (return (list i (reverse (%rm-done m))
                                   held expected))))))))
      (%rm-close m)
      (setf (fdefinition 'graph-db::boot-identity) orig))))

(defun %rm-report (failure)
  "FAILURE, a %RM-RUN's, with the last steps alone."
  (destructuring-bind (step done held expected) failure
    (format nil "at step ~D, after ~{~A~^ ~}: held ~S, not ~S"
            step (last done 12) held expected)))

(defparameter *rm-seeds* '(1 2 3 5 8)
  "The seeds the suite always runs.")

(defun %rm-environment (name)
  (let ((value (uiop:getenv name)))
    (and value (plusp (length value)) (parse-integer value))))

(test a-store-holds-its-model-through-kills-and-power-losses
  (let ((seed (%rm-environment "RESTORE_MODEL_SEED"))
        (steps (or (%rm-environment "RESTORE_MODEL_STEPS") 120)))
    (dolist (memory '(nil t))
      (dolist (seed (if seed
                        (list seed)
                        (append *rm-seeds*
                                (list (+ 100 (random 1000000))))))
        (let ((failure (%rm-run seed steps memory)))
          (is (null failure)
              "seed ~D, ~:[disk~;memory~]: ~A~%  again: ~
tests/restore-model-run.sh ~D ~D"
              seed memory (and failure (%rm-report failure))
              seed steps))))))
