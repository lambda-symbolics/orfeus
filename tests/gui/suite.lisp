(defpackage #:orfeus/gui-tests
  (:use #:cl)
  (:export #:run-tests))

(in-package #:orfeus/gui-tests)

(defun check (condition control &rest arguments)
  (unless condition (error (apply #'format nil control arguments))))

(defun test-model-settings ()
  (let* ((job (orfeus:make-photo-job :input-path #P"one.orf" :overrides '(:exposure 1.0)))
         (project (orfeus:make-project :output-directory #P"exports/" :photos (list job)))
         (model (orfeus/gui:make-gui-model :project project)))
    (check (= 1.0 (orfeus/gui:gui-model-setting model :exposure)) "Effective override missing")
    (orfeus/gui:gui-model-set-setting model :grain-amount 0.4)
    (check (= 0.4 (getf (orfeus:photo-job-overrides job) :grain-amount)) "Photo edit missing")
    (setf (orfeus/gui:gui-model-edit-target model) :defaults)
    (orfeus/gui:gui-model-set-setting model :noise-reduction 0.7)
    (check (= 0.7 (orfeus:processing-settings-noise-reduction (orfeus:project-defaults project))) "Default edit missing")
    (orfeus/gui:gui-model-set-setting model :lens-correction-strength 0.6)
    (check (= 0.6 (orfeus:processing-settings-lens-correction-strength
                   (orfeus:project-defaults project)))
           "Lens correction strength edit missing")
    (orfeus/gui:gui-model-reset-selected model)
    (check (null (orfeus:photo-job-overrides job)) "Reset did not clear overrides")))

(defun test-photo-graded-p ()
  ;; The gallery's own "has this one been touched" badge: an override, a
  ;; disabled stage, or a graph of its own, each alone, each cleared.
  (let ((fresh (orfeus:make-photo-job :input-path #P"one.orf")))
    (check (not (orfeus/gui::photo-graded-p fresh)) "A fresh photograph read as graded")
    (let ((overridden (orfeus:make-photo-job :input-path #P"one.orf"
                                             :overrides '(:exposure 0.5))))
      (check (orfeus/gui::photo-graded-p overridden) "An override did not read as graded"))
    (let ((bypassed (orfeus:make-photo-job :input-path #P"one.orf"
                                           :disabled-stages '(:film))))
      (check (orfeus/gui::photo-graded-p bypassed) "A disabled stage did not read as graded"))
    (let ((graphed (orfeus:make-photo-job :input-path #P"one.orf"
                                          :graph (orfeus:default-processing-graph))))
      (check (orfeus/gui::photo-graded-p graphed) "A graph did not read as graded"))))

(defun test-lens-profile-setting-reaches-the-optics-node ()
  ;; The picker writes a profile name and a focal length as settings; on a
  ;; graph-graded photograph they have to land on the optics node, where the
  ;; renderer reads them from, and clear back to the metadata with NIL.
  (let* ((job (orfeus:make-photo-job :input-path #P"one.orf"))
         (project (orfeus:make-project :output-directory #P"exports/"
                                       :photos (list job)))
         (model (orfeus/gui:make-gui-model :project project)))
    (setf (orfeus:photo-job-graph job) (orfeus:default-processing-graph))
    (orfeus/gui:gui-model-set-setting model :lens-profile
                                      "Olympus OM Zuiko Auto-W 21mm f/3.5")
    (orfeus/gui:gui-model-set-setting model :lens-focal-length 21.0)
    (let ((optics (find :optics (orfeus:processing-graph-nodes
                                 (orfeus:photo-job-graph job))
                        :key #'orfeus:graph-node-kind)))
      (check optics "The default graph lost its optics node")
      (check (string= "Olympus OM Zuiko Auto-W 21mm f/3.5"
                      (getf (orfeus:graph-node-params optics) :lens-profile))
             "The profile did not reach the optics node")
      (check (= 21.0 (getf (orfeus:graph-node-params optics) :lens-focal-length))
             "The focal length did not reach the optics node")
      (multiple-value-bind (profile focal) (orfeus::graph-optics-overrides
                                            (orfeus:photo-job-graph job))
        (check (and (string= profile "Olympus OM Zuiko Auto-W 21mm f/3.5")
                    (= focal 21.0))
               "The renderer would not see the hand-set profile"))
      (orfeus/gui:gui-model-set-setting model :lens-profile nil)
      (check (null (orfeus/gui:gui-model-setting model :lens-profile))
             "Clearing the profile did not return to the metadata")
      ;; The graph still serialises and reads back with the profile in it.
      (orfeus/gui:gui-model-set-setting model :lens-profile "Zeiss 21mm f/2.8 Distagon")
      (let ((copy (orfeus:sexp->project (orfeus:project->sexp project))))
        (check (equal "Zeiss 21mm f/2.8 Distagon"
                      (getf (orfeus:graph-node-params
                             (find :optics (orfeus:processing-graph-nodes
                                            (orfeus:photo-job-graph
                                             (first (orfeus:project-photos copy))))
                                   :key #'orfeus:graph-node-kind))
                            :lens-profile))
               "The profile did not survive a project round trip")))))

(defun test-modified-flag ()
  ;; The window title and the close question read one bit: whether the project
  ;; differs from what is on disk. Every edit sets it, undo and redo included,
  ;; and only saving or opening another project clears it.
  (let* ((job (orfeus:make-photo-job :input-path #P"one.orf"))
         (project (orfeus:make-project :output-directory #P"exports/"
                                       :photos (list job)))
         (model (orfeus/gui:make-gui-model :project project)))
    (check (not (orfeus/gui:gui-model-modified-p model))
           "A fresh model claimed unsaved edits")
    (let ((orfeus/gui::*undo-coalesce-seconds* 0))
      (orfeus/gui:gui-model-set-setting model :exposure 0.5)
      (check (orfeus/gui:gui-model-modified-p model)
             "An edit did not mark the project modified")
      (setf (orfeus/gui:gui-model-modified-p model) nil)
      (orfeus/gui:gui-model-undo model)
      (check (orfeus/gui:gui-model-modified-p model)
             "Undoing after a save did not mark the project modified")
      (setf (orfeus/gui:gui-model-modified-p model) nil)
      (orfeus/gui:gui-model-redo model)
      (check (orfeus/gui:gui-model-modified-p model)
             "Redoing after a save did not mark the project modified"))
    (orfeus/gui:gui-model-replace-project
     model (orfeus:make-project :output-directory #P"exports/" :photos '()))
    (check (not (orfeus/gui:gui-model-modified-p model))
           "Opening a project kept the modified mark")))

(defun test-undo-after-a-removal-keeps-the-project-and-its-survivors ()
  "Undoing the removal of several photographs brings them back on the very
project object the interface holds, and the ones that stayed keep their job
objects: the filmstrip reads the project from a binding of its own, and
thumbnails, burst places and caches are keyed by the jobs. A restore that put a
fresh project on the model left the filmstrip on the old one, with fewer rows
than the preview had photographs, under the wrong thumbnails."
  (let* ((jobs (loop for name in '("a.orf" "b.orf" "c.orf" "d.orf")
                     collect (orfeus:make-photo-job :input-path (pathname name))))
         (project (orfeus:make-project :output-directory #P"exports/"
                                       :photos (copy-list jobs)))
         (model (orfeus/gui:make-gui-model :project project))
         (names (lambda ()
                  (mapcar (lambda (job)
                            (file-namestring (orfeus:photo-job-input-path job)))
                          (orfeus:project-photos project)))))
    (orfeus/gui:gui-model-set-selected-indices model '(1 2))
    (check (= 2 (length (orfeus/gui:gui-model-remove-selected model)))
           "Two photographs were not removed")
    (check (equal '("a.orf" "d.orf") (funcall names))
           "The removal left ~S" (funcall names))
    (check (orfeus/gui:gui-model-undo model) "Undo refused the removal")
    (check (eq project (orfeus/gui:gui-model-project model))
           "Undo put a different project object on the model")
    (check (equal '("a.orf" "b.orf" "c.orf" "d.orf") (funcall names))
           "Undo did not bring the photographs back in place: ~S" (funcall names))
    (let ((photos (orfeus:project-photos project)))
      (check (and (eq (first photos) (first jobs))
                  (eq (fourth photos) (fourth jobs)))
             "The photographs that stayed came back as new objects"))
    (check (orfeus/gui:gui-model-redo model) "Redo refused the removal")
    (check (equal (list (first jobs) (fourth jobs))
                  (orfeus:project-photos project))
           "Redo did not remove the same two, on the same objects")
    ;; An edit undone keeps the photograph's object too, with the edit gone.
    (let ((orfeus/gui::*undo-coalesce-seconds* 0))
      (orfeus/gui:gui-model-set-selected-indices model '(0))
      (orfeus/gui:gui-model-set-setting model :exposure 1.5)
      (check (= 1.5 (getf (orfeus:photo-job-overrides (first jobs)) :exposure))
             "The edit did not land on the photograph")
      (check (orfeus/gui:gui-model-undo model) "Undo refused the edit")
      (check (eq (first jobs) (first (orfeus:project-photos project)))
             "Undoing an edit replaced the photograph's object")
      (check (null (getf (orfeus:photo-job-overrides (first jobs)) :exposure))
             "Undo left the edit on the photograph"))))

;; Entering 1:1 on a slow photo can queue a draft ahead of the sensor-sized
;; render. The draft must neither finish the switch nor size a live render.
(defun test-one-to-one-waits-for-the-native-frame ()
  (let ((view (orfeus/gui::make-native-view))
        (geometry '(:crop 0.1 0.1 0.8 0.8))
        (region '(0.4d0 0.3d0 0.2d0 0.25d0)))
    (orfeus/gui::native-view-begin view)
    ;; The 2048 draft lands first.
    (check (not (orfeus/gui::native-view-publish view 2048 2048 1536 geometry))
           "A draft finished the switch to 1:1")
    (check (orfeus/gui::native-view-pending-p view)
           "The draft cleared the pending 1:1 switch")
    ;; An edit now must not size a sensor-sized render from the draft.
    (check (null (orfeus/gui::native-view-live-bytes view geometry region))
           "A live 1:1 render was sized before the sensor-sized frame arrived")
    ;; Then the sensor-sized frame.
    (check (orfeus/gui::native-view-publish view 0 5184 3888 geometry)
           "The sensor-sized frame did not finish the switch to 1:1")
    (check (not (orfeus/gui::native-view-pending-p view))
           "The switch to 1:1 stayed pending")
    (let ((bytes (orfeus/gui::native-view-live-bytes view geometry region)))
      (check (and bytes (>= bytes (* 3 (ceiling (* 5184 0.2d0))
                                     (ceiling (* 3888 0.25d0)))))
             "A live 1:1 render was sized below its window"))
    (check (null (orfeus/gui::native-view-live-bytes view '(:crop 0 0 1 1) region))
           "A live 1:1 render was sized from another crop")
    ;; One image pixel per screen pixel: the scale the drawing uses.
    (let* ((zoom (orfeus/gui::one-to-one-zoom 900 700 5184 3888))
           (fit (min (/ 900 5184d0) (/ 700 3888d0)))
           (scale (min (max fit 2d0) (* fit zoom))))
      (check (< (abs (- scale 1d0)) 1d-9)
             "1:1 did not show one image pixel per screen pixel"))
    (orfeus/gui::native-view-reset view)
    (check (null (orfeus/gui::native-view-live-bytes view geometry region))
           "A fitted view kept its sensor-sized frame")))

(defun test-brackets-fold-unfold-and-undo ()
  "A detected bracket folds into its first frame, which then stands for it,
starting ungraded like any fresh import -- the merge already recovers the
bracket's dynamic range, so no tone-curve node is seeded on top of it (see
GUI-MODEL-FOLD-BRACKETS); unfolding puts the frames back and keeps them back;
both are undoable, and the renderer follows every step."
  (let* ((jobs (loop for name in '("b1" "b2" "b3" "b4" "b5" "lone")
                     collect (orfeus:make-photo-job
                              :input-path (pathname (format nil "/tmp/~A.orf" name)))))
         (reference (first jobs))
         (model (orfeus/gui:make-gui-model
                 :project (orfeus:make-project :output-directory #P"exports/"
                                               :photos (copy-list jobs))))
         (project (orfeus/gui:gui-model-project model)))
    (unwind-protect
         (progn
           (setf (orfeus/gui:gui-model-selected-index model) 2)
           (check (= 1 (orfeus/gui:gui-model-fold-brackets model (list (subseq jobs 0 5))))
                  "The bracket was not folded")
           (check (equal (list reference (sixth jobs)) (orfeus:project-photos project))
                  "Folding left ~S" (orfeus:project-photos project))
           (check (eq reference (orfeus/gui:gui-model-selected-job model))
                  "The cursor did not move to the photograph standing for its frame")
           (check (= 5 (length (orfeus:bracket-frames (orfeus:photo-job-input-path reference))))
                  "The renderer was not told about the bracket")
           (check (null (orfeus:photo-job-graph reference))
                  "A folded bracket was graded instead of starting plain")
           (orfeus/gui:gui-model-unfold-bracket model reference)
           (check (= 6 (length (orfeus:project-photos project)))
                  "Unfolding did not put the frames back")
           (check (null (orfeus:bracket-frames (orfeus:photo-job-input-path reference)))
                  "The renderer still merges an unfolded bracket")
           (check (zerop (orfeus/gui:gui-model-fold-brackets
                          model (list (subseq (orfeus:project-photos project) 0 5))))
                  "An unfolded bracket was folded again")
           (orfeus/gui:gui-model-undo model)
           (check (and (= 2 (length (orfeus:project-photos project)))
                       (= 5 (length (orfeus:bracket-frames
                                     (orfeus:photo-job-input-path reference)))))
                  "Undoing the unfold did not fold the bracket again")
           (orfeus/gui:gui-model-undo model)
           (check (and (= 6 (length (orfeus:project-photos project)))
                       (null (orfeus:bracket-frames
                              (orfeus:photo-job-input-path reference))))
                  "Undoing the fold did not put the frames back"))
      (orfeus:register-bracket (orfeus:photo-job-input-path reference) nil))))

(defun test-a-node-resets-to-its-defaults ()
  "Resetting a node replaces its parameters with the ones it started with: a
fresh photograph's for a kind the default graph has, the added kind's own
otherwise; and the reset can be undone."
  (let* ((job (orfeus:make-photo-job :input-path #P"reset.orf"))
         (model (orfeus/gui:make-gui-model
                 :project (orfeus:make-project :output-directory #P"exports/"
                                               :photos (list job))))
         (clarity (orfeus/gui:gui-model-add-node model :clarity)))
    (orfeus/gui::gui-model-set-node-params model clarity '(:amount 0.9))
    (orfeus/gui:gui-model-reset-node model clarity)
    (check (equal (orfeus:clarity-default-params)
                  (orfeus:graph-node-params clarity))
           "A reset clarity node kept ~S" (orfeus:graph-node-params clarity))
    (let ((optics (find :optics
                        (orfeus:processing-graph-nodes (orfeus:photo-job-graph job))
                        :key #'orfeus:graph-node-kind)))
      (orfeus/gui::gui-model-set-node-params
       model optics '(:lens-correction-p nil :lens-distortion 0.2))
      (orfeus/gui:gui-model-reset-node model optics)
      (check (equal (orfeus:graph-node-params
                     (find :optics (orfeus:processing-graph-nodes
                                    (orfeus:default-processing-graph))
                           :key #'orfeus:graph-node-kind))
                    (orfeus:graph-node-params optics))
             "A reset optics node did not correct the lens again: ~S"
             (orfeus:graph-node-params optics))
      (check (orfeus/gui:gui-model-undo model) "Undo refused the reset")
      (let ((restored (find :optics
                            (orfeus:processing-graph-nodes
                             (orfeus:photo-job-graph job))
                            :key #'orfeus:graph-node-kind)))
        (check (eql 0.2 (getf (orfeus:graph-node-params restored)
                              :lens-distortion))
               "Undo did not bring the reset node's settings back")))))

(defun test-dust-goes-in-front-of-the-negative ()
  "A dust node asked for on a negative goes in front of the inversion looking
for dark specks — dust blocks light — while one placed after the inversion looks
for light ones, and on any other photograph it joins the end of the chain."
  (let* ((job (orfeus:make-photo-job :input-path #P"neg.orf"))
         (project (orfeus:make-project :output-directory #P"exports/"
                                       :photos (list job)))
         (model (orfeus/gui:make-gui-model :project project))
         (negative (orfeus/gui:gui-model-add-node model :negative))
         (dust (orfeus/gui:gui-model-add-node model :dust)))
    (check (eql (orfeus:graph-node-id dust)
                (first (orfeus:graph-node-inputs negative)))
           "Dust did not go in front of the negative")
    (check (eq :dark (getf (orfeus:graph-node-params dust) :specks))
           "Dust before the inversion looks for ~S specks"
           (getf (orfeus:graph-node-params dust) :specks))
    (let ((after (orfeus/gui:gui-model-add-node
                  model :dust :after (orfeus:graph-node-id negative))))
      (check (eql (orfeus:graph-node-id negative)
                  (first (orfeus:graph-node-inputs after)))
             "Dust asked for after the negative did not land there")
      (check (eq :light (getf (orfeus:graph-node-params after) :specks))
             "Dust after the inversion looks for ~S specks"
             (getf (orfeus:graph-node-params after) :specks))))
  (let* ((plain (orfeus:make-photo-job :input-path #P"plain.orf"))
         (model (orfeus/gui:make-gui-model
                 :project (orfeus:make-project :output-directory #P"exports/"
                                               :photos (list plain))))
         (dust (orfeus/gui:gui-model-add-node model :dust)))
    (check (eq :dark (getf (orfeus:graph-node-params dust) :specks))
           "Dust on a plain photograph looks for ~S specks"
           (getf (orfeus:graph-node-params dust) :specks))
    (check (eql (orfeus:graph-node-id dust)
                (orfeus:graph-tail-linear-node-id (orfeus:photo-job-graph plain)))
           "Dust on a plain photograph did not join the end of the chain")))

(defun test-a-fresh-film-node-starts-at-full-lut-strength ()
  "A film node added fresh starts ready for a LUT at once: picking a look
right after must not look like it did nothing because the strength sat at
the stage's zero identity value, there only to keep an absent LUT inert."
  (let* ((job (orfeus:make-photo-job :input-path #P"film.orf"))
         (model (orfeus/gui:make-gui-model
                 :project (orfeus:make-project :output-directory #P"exports/"
                                               :photos (list job))))
         (film (orfeus/gui:gui-model-add-node model :film)))
    (check (eql 1.0 (getf (orfeus:graph-node-params film) :lut-strength))
           "A fresh film node's strength is ~S"
           (getf (orfeus:graph-node-params film) :lut-strength))
    (check (eql 0.0 (getf (orfeus:graph-node-params film) :grain-amount))
           "A fresh film node's grain amount is ~S"
           (getf (orfeus:graph-node-params film) :grain-amount))))

(defun test-undo-history ()
  (let* ((job (orfeus:make-photo-job :input-path #P"one.orf"
                                     :overrides '(:exposure 1.0)))
         (project (orfeus:make-project :output-directory #P"exports/"
                                       :photos (list job)))
         (model (orfeus/gui:make-gui-model :project project))
         (exposure (lambda ()
                     (getf (orfeus:photo-job-overrides
                            (orfeus/gui:gui-model-selected-job model))
                           :exposure))))
    (check (not (orfeus/gui:gui-model-can-undo-p model))
           "A fresh model claimed something to undo")
    ;; One discrete edit steps back and forward again.
    (let ((orfeus/gui::*undo-coalesce-seconds* 0))
      (orfeus/gui:gui-model-set-setting model :exposure 2.0)
      (check (= 2.0 (funcall exposure)) "Edit did not take effect")
      (check (orfeus/gui:gui-model-can-undo-p model) "Edit was not recorded")
      (check (orfeus/gui:gui-model-undo model) "Undo refused a recorded edit")
      (check (= 1.0 (funcall exposure)) "Undo did not restore the value")
      (check (orfeus/gui:gui-model-can-redo-p model) "Undo offered no redo")
      (check (orfeus/gui:gui-model-redo model) "Redo refused an undone edit")
      (check (= 2.0 (funcall exposure)) "Redo did not reapply the value")
      ;; A fresh edit abandons the redo branch.
      (orfeus/gui:gui-model-undo model)
      (orfeus/gui:gui-model-set-setting model :exposure 3.0)
      (check (not (orfeus/gui:gui-model-can-redo-p model))
             "A new edit kept a stale redo step")
      ;; Distinct controls are distinct steps even back to back.
      (orfeus/gui:gui-model-set-setting model :grain-amount 0.5)
      (orfeus/gui:gui-model-undo model)
      (check (and (null (getf (orfeus:photo-job-overrides
                               (orfeus/gui:gui-model-selected-job model))
                              :grain-amount))
                  (= 3.0 (funcall exposure)))
             "Undo of one control disturbed another"))
    ;; Undo restores a copy, so the stack cannot be reached through the project.
    (let ((depth (length (orfeus/gui::gui-model-undo-stack model))))
      (setf (orfeus:photo-job-overrides
             (orfeus/gui:gui-model-selected-job model))
            '(:exposure 99.0))
      (orfeus/gui:gui-model-undo model)
      (check (/= 99.0 (funcall exposure))
             "A snapshot shared structure with the live project")
      (check (= (1- depth) (length (orfeus/gui::gui-model-undo-stack model)))
             "Undo did not consume exactly one step")))
  ;; A run of edits to one control is one undo, however many ticks it took.
  (let* ((job (orfeus:make-photo-job :input-path #P"one.orf"))
         (project (orfeus:make-project :output-directory #P"exports/"
                                       :photos (list job)))
         (model (orfeus/gui:make-gui-model :project project)))
    (dotimes (tick 20)
      (orfeus/gui:gui-model-set-setting model :exposure (/ tick 10.0)))
    (check (= 1 (length (orfeus/gui::gui-model-undo-stack model)))
           "A slider drag did not collapse into one undo step")
    (orfeus/gui:gui-model-undo model)
    (check (null (getf (orfeus:photo-job-overrides
                        (orfeus/gui:gui-model-selected-job model))
                       :exposure))
           "Undoing a drag did not return to before the drag"))
  ;; Adding a node and writing its parameters is one action, so it is one undo.
  (let* ((job (orfeus:make-photo-job :input-path #P"one.orf"
                                     :graph (orfeus:default-processing-graph)))
         (project (orfeus:make-project :output-directory #P"exports/"
                                       :photos (list job)))
         (model (orfeus/gui:make-gui-model :project project))
         (before (length (orfeus:processing-graph-nodes
                          (orfeus:photo-job-graph job)))))
    (orfeus/gui:gui-model-add-node model :exposure)
    (check (= 1 (length (orfeus/gui::gui-model-undo-stack model)))
           "Adding a node recorded more than one step")
    (let ((node (orfeus/gui:gui-model-selected-node model)))
      (check node "Adding a node did not select it")
      (orfeus/gui:gui-model-undo model)
      (check (= before (length (orfeus:processing-graph-nodes
                                (orfeus:photo-job-graph
                                 (orfeus/gui:gui-model-selected-job model)))))
             "Undo did not remove the added node")
      (orfeus/gui:gui-model-redo model)
      ;; The restored graph holds different objects, so the selection has to be
      ;; recovered by id rather than by identity.
      (let ((restored (orfeus/gui:gui-model-selected-node model)))
        (check restored "Redo lost the node selection")
        (check (= (orfeus:graph-node-id node) (orfeus:graph-node-id restored))
               "Redo selected a different node than the edit had"))))
  ;; History is bounded, and opening something else starts a new session.
  (let* ((project (orfeus:make-project
                   :output-directory #P"exports/"
                   :photos (list (orfeus:make-photo-job :input-path #P"one.orf"))))
         (model (orfeus/gui:make-gui-model :project project))
         (orfeus/gui::*undo-coalesce-seconds* 0)
         (orfeus/gui::*undo-depth* 4))
    (dotimes (step 10)
      (orfeus/gui:gui-model-set-setting model :exposure (float step)))
    (check (= 4 (length (orfeus/gui::gui-model-undo-stack model)))
           "History grew past its depth limit")
    (orfeus/gui::gui-model-replace-project model (orfeus/gui::gui-empty-project))
    (check (not (orfeus/gui:gui-model-can-undo-p model))
           "Opening a project left the previous one's history behind")))

(defun test-graph-node-placement ()
  "Editor positions must follow graph order, or reordering looks inert."
  (let* ((graph (orfeus:default-processing-graph)))
    (orfeus:graph-insert-node graph (orfeus:processing-graph-output graph) :film)
    (let* ((job (orfeus:make-photo-job :input-path #P"one.orf" :graph graph))
           (project (orfeus:make-project :output-directory #P"exports/"
                                         :photos (list job)))
           (model (orfeus/gui:make-gui-model :project project))
           (rows (lambda ()
                   (orfeus/gui::ensure-graph-node-positions
                    (orfeus:processing-graph-nodes graph))
                   (mapcar (lambda (node)
                             (list (orfeus:graph-node-kind node)
                                   (second (orfeus:graph-node-position node))))
                           (orfeus:processing-graph-nodes graph)))))
      (funcall rows)
      ;; A node inserted mid-chain must not land on top of the node below it.
      (let ((added (orfeus/gui::gui-model-add-node model :white-balance)))
        (check added "Adding a white balance node returned nothing")
        (let* ((placed (funcall rows))
               (ys (mapcar #'second placed)))
          (check (= (length ys) (length (remove-duplicates ys)))
                 "An inserted node shares a row with another node")
          (check (equal '(:optics :noise-reduction :white-balance :film)
                        (mapcar #'first placed))
                 "Insertion put the node in the wrong place in the chain"))
        ;; Reordering has to move the boxes, not only rewire them.
        (let ((before (funcall rows)))
          (check (orfeus/gui::gui-model-move-node model added :earlier)
                 "Moving a node earlier reported failure")
          (let ((after (funcall rows)))
            (check (equal '(:optics :white-balance :noise-reduction :film)
                          (mapcar #'first after))
                   "Moving earlier did not reorder the chain")
            (check (not (equal before after))
                   "Moving earlier left every box where it was")
            (check (equal (sort (mapcar #'second before) #'<)
                          (sort (mapcar #'second after) #'<))
                   "Moving earlier invented or lost a row")
            (check (= (second (second after)) (second (second before)))
                   "The row a moved node landed in is not its neighbour's")))
        (check (orfeus/gui::gui-model-move-node model added :later)
               "Moving a node later reported failure")
        (check (equal '(:optics :noise-reduction :white-balance :film)
                      (mapcar #'first (funcall rows)))
               "Moving later did not restore the original order")
        ;; Every kind the menu offers must actually insert. :OPTICS clamps
        ;; upstream of the white balance and noise reduction already in this
        ;; chain (GRAPH-INSERTION-POINT), the same way a grade correction
        ;; clamps upstream of a film tail.
        (dolist (kind (orfeus:graph-node-kinds))
          (check (orfeus/gui::gui-model-add-node model kind)
                 (format nil "Adding a ~S node returned nothing" kind)))))))

(defun test-thumbnail-context-menu ()
  "Right-clicking must target a row without changing what is being previewed."
  ;; The menu offers interning, and the action list and label list stay aligned.
  (let ((actions (mapcar #'car orfeus/gui::*thumbnail-context-actions*)))
    (check (member :intern actions) "The sidebar menu cannot intern")
    (check (= (length actions)
              (length (orfeus/gui::thumbnail-context-menu-items)))
           "Sidebar menu labels and actions are different lengths")
    (loop for action in actions
          for index from 0
          do (check (eq action (orfeus/gui::thumbnail-context-action-at index))
                    (format nil "Sidebar menu index ~D maps to the wrong action"
                            index))))
  (check (null (orfeus/gui::thumbnail-context-action-at nil))
         "A dismissed sidebar menu chose an action")
  ;; An already-selected row keeps the whole selection, so a menu action still
  ;; applies to every photograph the user had picked. An unselected row becomes
  ;; the only target.
  (check (equal '(1 2 3) (orfeus/gui::thumbnail-context-selection '(1 2 3) 2))
         "Right-clicking inside a selection discarded it")
  (check (equal '(5) (orfeus/gui::thumbnail-context-selection '(1 2 3) 5))
         "Right-clicking outside a selection did not retarget")
  ;; Retargeting must not move the preview anchor. GUI-MODEL-SET-SELECTED-INDICES
  ;; does move it, which is exactly why the context path restores it.
  (let* ((photos (loop for index below 4
                       collect (orfeus:make-photo-job
                                :input-path (make-pathname
                                             :name (format nil "p~D" index)
                                             :type "orf"))))
         (project (orfeus:make-project :output-directory #P"exports/"
                                       :photos photos))
         (model (orfeus/gui:make-gui-model :project project)))
    (orfeus/gui::gui-model-set-selected-indices model '(0))
    (check (= 0 (orfeus/gui::gui-model-selected-index model))
           "Selecting the first row did not anchor there")
    (let ((anchor (orfeus/gui::gui-model-selected-index model)))
      (orfeus/gui::gui-model-set-selected-indices model '(3))
      (check (= 3 (orfeus/gui::gui-model-selected-index model))
             "Setting indices no longer moves the anchor, so the context path
              no longer needs to restore it")
      (setf (orfeus/gui::gui-model-selected-index model) anchor)
      (check (eq (first photos) (orfeus/gui:gui-model-selected-job model))
             "Restoring the anchor did not keep the previewed photograph"))))

(defun test-cursor-walks-past-a-marked-selection ()
  "Arrow keys move the preview; Space builds a selection the arrows respect.

Culling is arrows and Space: walk the filmstrip, press Space on each keeper.
A plain selection follows the cursor as a list's would, but once a photograph
has been marked the selection stays put while the cursor walks on, and taking
the last mark out hands the selection back to the cursor."
  (let* ((photos (loop for index below 4
                       collect (orfeus:make-photo-job
                                :input-path (make-pathname
                                             :name (format nil "c~D" index)
                                             :type "orf"))))
         (project (orfeus:make-project :output-directory #P"exports/"
                                       :photos photos))
         (model (orfeus/gui:make-gui-model :project project)))
    (orfeus/gui::gui-model-move-cursor model 1)
    (check (equal '(1) (orfeus/gui::gui-model-selected-indices model))
           "A plain selection did not follow the cursor")
    (check (eq :marked (orfeus/gui::gui-model-toggle-mark model))
           "Space did not mark the photograph on view")
    (orfeus/gui::gui-model-move-cursor model 3)
    (check (equal '(1) (orfeus/gui::gui-model-selected-indices model))
           "Moving the cursor disturbed the marked selection")
    (check (= 3 (orfeus/gui::gui-model-selected-index model))
           "The cursor did not move past the marked photograph")
    (check (eq :marked (orfeus/gui::gui-model-toggle-mark model))
           "Space did not add a second photograph")
    (check (equal '(1 3) (orfeus/gui::gui-model-selected-indices model))
           "The second mark was not added to the first")
    (check (eq :unmarked (orfeus/gui::gui-model-toggle-mark model))
           "Space did not take the photograph out again")
    (check (equal '(1) (orfeus/gui::gui-model-selected-indices model))
           "Unmarking removed the wrong photograph")
    (check (= 3 (orfeus/gui::gui-model-selected-index model))
           "Unmarking moved the cursor")
    (orfeus/gui::gui-model-move-cursor model 1)
    (check (eq :unmarked (orfeus/gui::gui-model-toggle-mark model))
           "The last mark did not come out")
    (check (and (equal '(1) (orfeus/gui::gui-model-selected-indices model))
                (not (orfeus/gui::gui-model-marked-p model)))
           "An empty selection did not fall back to the cursor")
    (orfeus/gui::gui-model-move-cursor model 2)
    (check (equal '(2) (orfeus/gui::gui-model-selected-indices model))
           "The selection did not follow the cursor again")
    ;; A folded burst is one row for several photographs: the cursor's row
    ;; marks and unmarks all of them together.
    (check (eq :marked (orfeus/gui::gui-model-toggle-mark model '(2 3)))
           "Marking a folded row did not mark it")
    (check (equal '(2 3) (orfeus/gui::gui-model-selected-indices model))
           "Marking a folded row did not select every frame of it")))

(defun crop-corners-covered-p (left top width height angle aspect)
  "Whether every corner of the rectangle lies inside the frame turned by ANGLE."
  (let ((radians (* (/ pi 180) angle)))
    (every (lambda (corner)
             (let* ((x (* aspect (- (car corner) 0.5)))
                    (y (- (cdr corner) 0.5))
                    (along (+ (* x (cos radians)) (* y (sin radians))))
                    (across (+ (* x (- (sin radians))) (* y (cos radians)))))
               (and (<= (abs along) (+ (/ aspect 2) 1e-4))
                    (<= (abs across) (+ 0.5 1e-4)))))
           (list (cons left top) (cons (+ left width) top)
                 (cons left (+ top height))
                 (cons (+ left width) (+ top height))))))

(defun test-crop-sizing-keeps-the-crop-level-correct ()
  "Sizing to an area, maximizing and placing a centre keep the crop's
proportions and never leave a corner the turned frame does not cover."
  ;; Half the area of a level frame: each side by the square root of a half,
  ;; about the same centre.
  (multiple-value-bind (left top width height)
      (orfeus/gui:crop-rect-with-area 0.1d0 0.1d0 0.8d0 0.6d0 0.24d0 0.0)
    (check (and (< (abs (- (* width height) 0.24)) 1e-5)
                (< (abs (- (/ width height) 4/3)) 1e-4))
           "Sizing to an area changed the proportions or missed the area")
    (check (and (< (abs (- (+ left (/ width 2)) 0.5)) 1e-5)
                (< (abs (- (+ top (/ height 2)) 0.4)) 1e-5))
           "Sizing to an area moved the centre"))
  ;; More than a turned frame can hold comes back as large as it can.
  (multiple-value-bind (left top width height)
      (orfeus/gui:crop-rect-with-area 0.1d0 0.1d0 0.8d0 0.8d0 1d0 6.0
                                      :aspect 4/3)
    (check (crop-corners-covered-p left top width height 6.0 4/3)
           "An area past the turned frame printed black corners")
    (check (< (abs (- width height)) 1e-5)
           "A capped area changed the proportions"))
  ;; Maximized at ten degrees: centred, covered, and touching the turned
  ;; frame, so a hair larger would not be covered.
  (multiple-value-bind (left top width height)
      (orfeus/gui:crop-rect-maximized 0.6d0 0.5d0 10.0 :aspect 4/3)
    (check (and (< (abs (- (+ left (/ width 2)) 0.5)) 1e-5)
                (< (abs (- (+ top (/ height 2)) 0.5)) 1e-5)
                (< (abs (- (/ width height) 1.2)) 1e-4))
           "A maximized crop was off centre or lost its proportions")
    (check (crop-corners-covered-p left top width height 10.0 4/3)
           "A maximized crop printed black corners")
    (let ((grown-width (* width 1.01)) (grown-height (* height 1.01)))
      (check (not (crop-corners-covered-p (- 0.5 (/ grown-width 2))
                                          (- 0.5 (/ grown-height 2))
                                          grown-width grown-height 10.0 4/3))
             "A maximized crop could have been larger")))
  ;; Level, it fills the frame along one side.
  (multiple-value-bind (left top width height)
      (orfeus/gui:crop-rect-maximized 0.5d0 0.5d0 0.0 :aspect 4/3)
    (declare (ignore left top))
    (check (and (< (abs (- width 1)) 1e-5) (< (abs (- height 1)) 1e-5))
           "A level maximized crop did not reach the frame's edges"))
  ;; A centre the size fits around is taken exactly; one too near the edge
  ;; of a turned frame is pulled in, the size kept.
  (multiple-value-bind (left top width height)
      (orfeus/gui:crop-rect-placed 0.4d0 0.6d0 0.3d0 0.3d0 0.0)
    (check (and (< (abs (- left 0.25)) 1e-5) (< (abs (- top 0.45)) 1e-5)
                (< (abs (- width 0.3)) 1e-5) (< (abs (- height 0.3)) 1e-5))
           "A centre with room around it was not taken as given"))
  (multiple-value-bind (left top width height)
      (orfeus/gui:crop-rect-placed 0.95d0 0.95d0 0.4d0 0.4d0 8.0 :aspect 4/3)
    (check (and (< (abs (- width 0.4)) 1e-5) (< (abs (- height 0.4)) 1e-5))
           "Placing a centre changed the size")
    (check (crop-corners-covered-p left top width height 8.0 4/3)
           "A centre near the corner printed black corners")
    (check (and (> (+ left (/ width 2)) 0.6) (> (+ top (/ height 2)) 0.6))
           "A centre near the corner was pulled further than it had to be")))

(defun test-a-turned-crop-stays-inside-the-frame ()
  "A crop that is turned shrinks about its centre until the turned frame covers
every corner; a level one is left exactly as it was."
  (multiple-value-bind (left top width height)
      (orfeus/gui:crop-rect-within-turned-frame 0.04 0.04 0.92 0.92 0.0)
    (check (and (= left 0.04) (= top 0.04) (= width 0.92) (= height 0.92))
           "A level frame moved the rectangle"))
  ;; A slight roll — the kind a hand leaves — fits inside the default inset.
  (multiple-value-bind (left top width height)
      (orfeus/gui:crop-rect-within-turned-frame 0.04 0.04 0.92 0.92 -1.7)
    (check (and (= left 0.04) (= top 0.04) (= width 0.92) (= height 0.92))
           "A 1.7 degree turn shrank a rectangle the frame already covers"))
  ;; Ten degrees on a 4:3 frame: the upright rectangle the turned frame
  ;; covers is about 82 % of it, so the 92 % start has to give.
  (let ((angle 10.0)
        (aspect 4/3))
    (multiple-value-bind (left top width height)
        (orfeus/gui:crop-rect-within-turned-frame 0.04 0.04 0.92 0.92 angle
                                                  :aspect aspect)
      (check (and (< 0.80 width 0.84) (< 0.80 height 0.84))
             "Ten degrees left a rectangle the frame does not cover: ~,3F x ~,3F"
             width height)
      (check (and (< (abs (- (+ left (/ width 2)) 0.5)) 1e-5)
                  (< (abs (- (+ top (/ height 2)) 0.5)) 1e-5))
             "The rectangle did not shrink about its centre")
      (let ((radians (* (/ pi 180) angle)))
        (dolist (corner (list (cons left top)
                              (cons (+ left width) top)
                              (cons left (+ top height))
                              (cons (+ left width) (+ top height))))
          (let* ((x (* aspect (- (car corner) 0.5)))
                 (y (- (cdr corner) 0.5))
                 (along (+ (* x (cos radians)) (* y (sin radians))))
                 (across (+ (* x (- (sin radians))) (* y (cos radians)))))
            (check (and (<= (abs along) (+ (/ aspect 2) 1e-4))
                        (<= (abs across) (+ 0.5 1e-4)))
                   "A corner of the shrunken rectangle lies outside the turned frame"))))))
  ;; A rectangle pushed into a corner shrinks towards its own centre, not the
  ;; frame's, so what the photographer framed stays framed.
  (multiple-value-bind (left top width height)
      (orfeus/gui:crop-rect-within-turned-frame 0.5 0.5 0.5 0.5 8.0)
    (check (and (< width 0.5) (< height 0.5) (> left 0.5) (> top 0.5)
                (< (abs (- (+ left (/ width 2)) 0.75)) 1e-5)
                (< (abs (- (+ top (/ height 2)) 0.75)) 1e-5))
           "An off-centre rectangle did not shrink about its own centre"))
  ;; The parameters a fresh crop starts with carry the angle and the fit.
  (let ((params (orfeus/gui:default-crop-params :angle -1.7)))
    (check (= -1.7 (getf params :angle)) "The starting angle was not kept")
    (check (= 0.04 (getf params :left))
           "A slight turn shrank the default inset, which already covers it"))
  (let ((params (orfeus/gui:default-crop-params :angle 10.0)))
    (check (< (getf params :width) 0.85)
           "A ten-degree start kept a rectangle the frame does not cover"))
  ;; Without a photograph there is nothing to level from.
  (let ((model (orfeus/gui:make-gui-model
                :project (orfeus:make-project :output-directory #P"exports/"))))
    (check (= 0.0 (orfeus/gui:crop-start-angle model))
           "An empty project offered a starting angle")))

(defun test-display-copies-are-let-go-when-nothing-shows-them ()
  "A display copy of a preview is kept while a canvas or a filmstrip thumbnail
shows it, doomed when the last of them lets go, and deleted only after a grace
period so a scope worker still reading it is not cut off."
  (let ((ledger (orfeus/gui::make-display-ledger))
        (path #P"/tmp/orfeus-display-1-2/display-1-3.jpg"))
    (orfeus/gui::display-ledger-retain ledger path)
    (orfeus/gui::display-ledger-retain ledger path)
    (check (not (orfeus/gui::display-ledger-release ledger path 100))
           "The first holder letting go doomed a copy another still shows")
    (check (orfeus/gui::display-ledger-held-p ledger path)
           "A copy with a holder left is not held")
    (check (orfeus/gui::display-ledger-release ledger path 100)
           "The last holder letting go did not doom the copy")
    (check (not (orfeus/gui::display-ledger-held-p ledger path))
           "A doomed copy is still held")
    (check (null (orfeus/gui::display-ledger-due ledger 101))
           "A doomed copy did not wait out its grace period")
    (check (equal (list (namestring path))
                  (orfeus/gui::display-ledger-due ledger 103))
           "A doomed copy was not due once its grace period ran out")
    (check (null (orfeus/gui::display-ledger-due ledger 200))
           "A copy came due twice")
    ;; Wanted again before it went: it stays.
    (orfeus/gui::display-ledger-retain ledger path)
    (orfeus/gui::display-ledger-release ledger path 100)
    (orfeus/gui::display-ledger-retain ledger path)
    (check (null (orfeus/gui::display-ledger-due ledger 200))
           "Retaining a doomed copy did not rescue it")
    (check (orfeus/gui::display-ledger-held-p ledger path)
           "A rescued copy is not held")
    (check (null (orfeus/gui::display-ledger-release ledger nil 0))
           "Releasing nothing did something")))

(defun test-stale-session-directories-are-swept ()
  "A session directory whose Orfeus process is gone is deleted at startup; a
living run's directory and anything that is not ours are left alone."
  (flet ((alive (pid) (= pid 42)))
    (check (orfeus/gui::stale-session-directory-p
            #P"/tmp/orfeus-display-41-99/" #'alive)
           "A dead process's display directory is not stale")
    (check (not (orfeus/gui::stale-session-directory-p
                 #P"/tmp/orfeus-display-42-99/" #'alive))
           "A living process's display directory is stale")
    (check (orfeus/gui::stale-session-directory-p
            #P"/tmp/orfeus-preview-session-7-1/" #'alive)
           "A dead process's preview session directory is not stale")
    (check (not (orfeus/gui::stale-session-directory-p
                 #P"/tmp/nix-shell.abc/" #'alive))
           "Somebody else's directory is stale")
    (check (not (orfeus/gui::stale-session-directory-p
                 #P"/tmp/orfeus-display-x-1/" #'alive))
           "A malformed name is stale")
    (let* ((root (merge-pathnames
                  (format nil "orfeus-sweep-test-~D/" (get-universal-time))
                  (uiop:temporary-directory)))
           (dead (merge-pathnames "orfeus-display-41-5/" root))
           (living (merge-pathnames "orfeus-display-42-5/" root))
           (foreign (merge-pathnames "somebody-else/" root)))
      (dolist (directory (list dead living foreign))
        (ensure-directories-exist directory)
        (with-open-file (stream (merge-pathnames "display-1.jpg" directory)
                                :direction :output :if-exists :supersede)
          (write-line "x" stream)))
      (unwind-protect
           (progn
             (check (= 1 (orfeus/gui::sweep-stale-session-directories
                          root :alive-p #'alive))
                    "The sweep did not remove exactly the dead run's directory")
             (check (not (probe-file dead))
                    "The dead run's directory survived the sweep")
             (check (and (probe-file living) (probe-file foreign))
                    "The sweep took a directory that was not its to take"))
        (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore)))))

(defun test-hdr-frames-are-seeded-once ()
  "A photograph the camera shot in an HDR mode gets the matching HDR node while
it is untouched, and only then: a graded one, or one with no mode, is left
alone, and nothing is seeded twice."
  (let* ((fresh (orfeus:make-photo-job :input-path #P"hdr.orf"))
         (graded (orfeus:make-photo-job :input-path #P"graded.orf"
                                        :overrides '(:exposure 1.0)))
         (project (orfeus:make-project :output-directory #P"exports/"
                                       :photos (list fresh graded)))
         (model (orfeus/gui:make-gui-model :project project))
         (node (orfeus/gui::gui-model-seed-hdr-node model fresh :hdr2)))
    (check node "An untouched HDR2 frame was not seeded")
    (check (eq :hdr (orfeus:graph-node-kind node))
           "The seeded node is a ~S, not an HDR node" (orfeus:graph-node-kind node))
    (check (equal (orfeus:hdr-preset-params :hdr2) (orfeus:graph-node-params node))
           "The seeded node does not carry the HDR2 preset: ~S"
           (orfeus:graph-node-params node))
    (check (member node (orfeus:processing-graph-nodes (orfeus:photo-job-graph fresh)))
           "The node is not in the photograph's graph")
    ;; Placed by the canvas, like any node inserted into a chain.
    (check (null (orfeus:graph-node-position node))
           "The seeded node was pinned to a place instead of left to the canvas")
    (check (null (orfeus/gui::gui-model-seed-hdr-node model fresh :hdr2))
           "A frame was seeded twice")
    (check (null (orfeus/gui::gui-model-seed-hdr-node model graded :hdr1))
           "A graded frame was seeded")
    (check (null (orfeus:photo-job-graph graded))
           "Seeding touched a graded frame's grade")
    (check (null (orfeus/gui::gui-model-seed-hdr-node
                  model (orfeus:make-photo-job :input-path #P"plain.orf") nil))
           "A frame with no HDR mode was seeded")))

(defun test-the-picker-decides-without-a-window ()
  "The file picker's listing, selection, stash and geometry are functions
over plain data: a folder lists as a card reads, clicks and keys change the
selection the way every desktop does, and the stash keeps each frame once."
  ;; Names with numbers read by value, not by character.
  (check (orfeus/gui::natural-string< "P8294003.ORF" "P8294010.ORF")
         "Frame 3 did not come before frame 10")
  (check (orfeus/gui::natural-string< "P9.ORF" "P10.ORF")
         "Nine did not come before ten")
  (check (not (orfeus/gui::natural-string< "b" "A"))
         "Case decided the order")
  ;; A directory lists folders and the files the filter admits, hidden names
  ;; left out, in the order asked for.
  (let ((directory (uiop:ensure-directory-pathname
                    (format nil "/tmp/orfeus-picker-test-~D/" (get-universal-time)))))
    (ensure-directories-exist (merge-pathnames "sub/" directory))
    (ensure-directories-exist (merge-pathnames ".hidden/" directory))
    (dolist (name '("P8294010.ORF" "P8294003.orf" "frame.NEF" "notes.txt" ".DS_Store" "scan.dng" "snap.JPG"))
      (with-open-file (stream (merge-pathnames name directory) :direction :output
                                                               :if-exists :supersede)
        (write-string name stream)))
    (multiple-value-bind (folders files)
        (orfeus/gui::picker-list-directory directory :filter :raw :sort :name)
      (check (equal '("sub") (mapcar #'orfeus/gui::picker-entry-name folders))
             "The hidden folder was listed or the plain one was not")
      (check (equal '("frame.NEF" "P8294003.orf" "P8294010.ORF" "scan.dng")
                    (mapcar #'orfeus/gui::picker-entry-name files))
             "RAW filter listed ~S" (mapcar #'orfeus/gui::picker-entry-name files))
      (check (every (lambda (entry) (plusp (orfeus/gui::picker-entry-size entry))) files)
             "A file was listed without its size"))
    (multiple-value-bind (folders files)
        (orfeus/gui::picker-list-directory directory :filter :pictures :sort :name)
      (declare (ignore folders))
      (check (equal '("frame.NEF" "P8294003.orf" "P8294010.ORF" "scan.dng" "snap.JPG")
                    (mapcar #'orfeus/gui::picker-entry-name files))
             "Pictures filter listed ~S" (mapcar #'orfeus/gui::picker-entry-name files)))
    (multiple-value-bind (folders files)
        (orfeus/gui::picker-list-directory directory :filter :all :sort :name)
      (declare (ignore folders))
      (check (= 6 (length files)) "Everything did not list the six plain files"))
    ;; The thumbnail cache key follows the file's identity.
    (let* ((entry (first (nth-value 1 (orfeus/gui::picker-list-directory directory))))
           (same (orfeus/gui::picker-thumbnail-pathname entry #P"/cache/"))
           (touched (orfeus/gui::make-picker-entry
                     (orfeus/gui::picker-entry-name entry)
                     (orfeus/gui::picker-entry-pathname entry)
                     :size (1+ (orfeus/gui::picker-entry-size entry))
                     :mtime (orfeus/gui::picker-entry-mtime entry))))
      (check (equal same (orfeus/gui::picker-thumbnail-pathname entry #P"/cache/"))
             "The cache key wandered")
      (check (not (equal same (orfeus/gui::picker-thumbnail-pathname touched #P"/cache/")))
             "A changed file kept its old thumbnail"))
    (uiop:delete-directory-tree directory :validate t))
  ;; Clicks: plain, Control, Shift, and the keyboard.
  (let ((selection (orfeus/gui::make-picker-selection)))
    (orfeus/gui::picker-selection-click selection 2)
    (check (equal '(2) (orfeus/gui::picker-selection-list selection)) "A click did not select")
    (orfeus/gui::picker-selection-click selection 5 :shift t)
    (check (equal '(2 3 4 5) (orfeus/gui::picker-selection-list selection))
           "Shift-click did not select the range")
    (orfeus/gui::picker-selection-click selection 3 :shift t)
    (check (equal '(2 3) (orfeus/gui::picker-selection-list selection))
           "A second shift-click did not resize the range from the anchor")
    (orfeus/gui::picker-selection-click selection 7 :control t)
    (check (equal '(2 3 7) (orfeus/gui::picker-selection-list selection))
           "Control-click did not add")
    (orfeus/gui::picker-selection-click selection 3 :control t)
    (check (equal '(2 7) (orfeus/gui::picker-selection-list selection))
           "Control-click did not take out")
    (check (= 3 (orfeus/gui::picker-selection-cursor selection))
           "The cursor did not follow the click")
    (orfeus/gui::picker-selection-move selection 4)
    (check (equal '(4) (orfeus/gui::picker-selection-list selection))
           "An arrow did not move the selection with the cursor")
    (orfeus/gui::picker-selection-move selection 6 :shift t)
    (check (equal '(4 5 6) (orfeus/gui::picker-selection-list selection))
           "Shift-arrow did not extend the range")
    (orfeus/gui::picker-selection-toggle-cursor selection)
    (check (equal '(4 5) (orfeus/gui::picker-selection-list selection))
           "Space did not take the cursor's frame out")
    (orfeus/gui::picker-selection-all selection 8)
    (check (equal '(0 1 2 3 4 5 6 7) (orfeus/gui::picker-selection-list selection))
           "Select all missed some")
    (orfeus/gui::picker-selection-band selection '(1 2) '(6 7) :control t)
    (check (equal '(1 2 6 7) (orfeus/gui::picker-selection-list selection))
           "A band with Control did not add to what was there")
    (orfeus/gui::picker-selection-band selection '(3) '(6 7))
    (check (equal '(3) (orfeus/gui::picker-selection-list selection))
           "A plain band did not replace the selection")
    ;; Removing renumbers what is left and lands the cursor sensibly.
    (orfeus/gui::picker-selection-all selection 6)
    (orfeus/gui::picker-selection-after-removal selection '(1 2) 4)
    (check (equal '(0 1 2 3) (orfeus/gui::picker-selection-list selection))
           "Removal did not renumber the rest: ~S" (orfeus/gui::picker-selection-list selection))
    (check (= 1 (orfeus/gui::picker-selection-cursor selection))
           "The cursor did not land where the first removed frame was"))
  ;; The stash keeps each frame once and drops by index.
  (let* ((a (orfeus/gui::make-picker-entry "a.orf" #P"/card/a.orf"))
         (b (orfeus/gui::make-picker-entry "b.orf" #P"/card/b.orf"))
         (c (orfeus/gui::make-picker-entry "c.orf" #P"/card/c.orf")))
    (multiple-value-bind (stash added) (orfeus/gui::picker-stash-add #() (list a b))
      (check (= 2 added) "Two new frames were not counted as two")
      (multiple-value-bind (stash added) (orfeus/gui::picker-stash-add stash (list b c))
        (check (= 1 added) "A frame already stashed was counted again")
        (check (equal '("a.orf" "b.orf" "c.orf")
                      (map 'list #'orfeus/gui::picker-entry-name stash))
               "The stash lost its order")
        (check (equal '("a.orf" "c.orf")
                      (map 'list #'orfeus/gui::picker-entry-name
                           (orfeus/gui::picker-stash-remove stash '(1))))
               "Removing by index took the wrong frame"))))
  ;; Geometry: cells, bands, scrolling to show, type-ahead.
  (let ((width orfeus/gui::*picker-cell-width*)
        (height orfeus/gui::*picker-cell-height*))
    (check (= 3 (orfeus/gui::picker-grid-columns (+ 8 (* 3 width))))
           "Three cells did not fit where three fit")
    (check (eql 4 (orfeus/gui::picker-cell-at (+ 4 width 10) (+ height 10) 0 3 9))
           "The cell under a point was misread")
    (check (null (orfeus/gui::picker-cell-at (+ 4 width 10) (+ height 10) 0 3 4))
           "A point past the last cell found one")
    (check (equal '(0 1 3 4)
                  (orfeus/gui::picker-cells-in-rectangle 10 10 (+ 4 width 20) (+ height 20) 0 3 9))
           "The band did not pick the cells it crossed")
    ;; Cell 3 is the second row; a view ten pixels short of two rows scrolls
    ;; by exactly those ten pixels, no further.
    (check (= 10 (orfeus/gui::picker-scroll-to-show 0 3 3 (- (* 2 height) 10)))
           "Scrolling to a cell below the view did not bring it in by the least")
    (check (= 0 (orfeus/gui::picker-scroll-to-show 0 1 3 (* 2 height)))
           "Scrolling moved for a cell already in view"))
  (check (eql 2 (orfeus/gui::picker-type-ahead-match #("Alpha" "beta" "Bravo" "gamma") "br" 0))
         "Type-ahead did not find the name")
  (check (eql 0 (orfeus/gui::picker-type-ahead-match #("Alpha" "beta") "a" 1))
         "Type-ahead did not wrap round")
  ;; Settings are kept and validated, recent folders capped.
  (let ((pathname (format nil "/tmp/orfeus-picker-settings-~D.sexp" (get-universal-time))))
    (check (orfeus/gui::picker-write-settings
            (list :directory "/cards/" :filter :pictures :sort :newest
                  :recent (loop for index below 12 collect (format nil "/r~D/" index))
                  :junk 42)
            pathname)
           "Settings did not write")
    (let ((read (orfeus/gui::picker-read-settings pathname)))
      (check (equal "/cards/" (getf read :directory)) "The folder did not come back")
      (check (eq :pictures (getf read :filter)) "The filter did not come back")
      (check (= orfeus/gui::*picker-recent-limit* (length (getf read :recent)))
             "Recent folders were not capped")
      (check (null (getf read :junk)) "An unknown setting came back"))
    (delete-file pathname))
  (check (equal '("/b/" "/a/" "/c/")
                (orfeus/gui::picker-remember-directory '("/a/" "/b/" "/c/") "/b/"))
         "A revisited folder did not move to the front")
  (check (equal "DCIM/100OMSYS"
                (orfeus/gui::picker-directory-label #P"/run/media/card/DCIM/100OMSYS/"))
         "A card folder was not labelled by its parent too")
  (check (string= "1.1 MB" (orfeus/gui::picker-size-text 1133082))
         "A megabyte did not read as one"))

(defun test-picker-scopes-capture-dates-and-does-not-re-ask ()
  "Real capture dates, like thumbnails, are fetched only for what is on
screen (PICKER-DRAW-GRID calls PICKER-REQUEST-CAPTURE-TIMES with the visible
range on every redraw) rather than a whole card's worth of files up front.
PICKER-REQUEST-CAPTURE-TIMES must also not ask ExifTool for a file a second
time while its first answer is still in flight -- a big folder redrawn
during a scroll, before any date has landed, would otherwise queue the same
batch again on every repaint."
  (let* ((workers (orfeus/gui::make-gui-queue :workers 1))
         (queue (orfeus/gui::make-gui-queue :workers 1)))
    ;; Stopped before anything is enqueued: ENQUEUE-GUI-TASK is then a no-op,
    ;; so what happens is exactly PICKER-REQUEST-CAPTURE-TIMES's own
    ;; synchronous bookkeeping, not a race against a real worker thread.
    (orfeus/gui::stop-gui-queue workers)
    (orfeus/gui::stop-gui-queue queue)
    (let* ((picker (orfeus/gui::%make-photo-picker :workers workers :queue queue))
           (a (orfeus/gui::make-picker-entry "a.orf" #P"/card/a.orf"))
           (b (orfeus/gui::make-picker-entry "b.orf" #P"/card/b.orf"))
           (c (orfeus/gui::make-picker-entry "c.orf" #P"/card/c.orf"))
           (requested (orfeus/gui::photo-picker-capture-times-requested picker))
           (symbol 'orfeus/gui::picker-request-capture-time-batch)
           (original (symbol-function symbol))
           (batches '()))
      (check (zerop (hash-table-count requested)) "A fresh picker had dates already requested")
      (unwind-protect
           (progn
             (setf (symbol-function symbol)
                   (lambda (picker batch)
                     (declare (ignore picker))
                     (push (mapcar #'orfeus/gui::picker-entry-name batch) batches)))
             ;; Only what is visible (A and B) is asked for.
             (orfeus/gui::picker-request-capture-times picker (list a b))
             (check (equal '(("a.orf" "b.orf")) batches)
                    "The visible files were not batched together: ~S" batches)
             (check (= 2 (hash-table-count requested))
                    "The visible files were not marked requested")
             (check (not (gethash (orfeus/gui::picker-entry-pathname c) requested))
                    "A file never shown was marked requested")
             ;; A redraw during a scroll, before either date has come back,
             ;; must not re-batch A or B -- only the newly visible C.
             (orfeus/gui::picker-request-capture-times picker (list a b c))
             (check (equal '(("c.orf") ("a.orf" "b.orf")) batches)
                    "An in-flight request was asked for again: ~S" batches)
             (check (= 3 (hash-table-count requested))
                    "The newly visible file was not marked requested"))
        (setf (symbol-function symbol) original))
      ;; Once ExifTool's real answer is known, it stops counting as pending
      ;; too, the same as THUMBNAILS does against its own cache.
      (setf (gethash (orfeus/gui::picker-entry-pathname a)
                      (orfeus/gui::photo-picker-capture-times picker))
            :none)
      (let ((batches '()))
        (unwind-protect
             (progn
               (setf (symbol-function symbol)
                     (lambda (picker batch)
                       (declare (ignore picker))
                       (push (mapcar #'orfeus/gui::picker-entry-name batch) batches)))
               (orfeus/gui::picker-request-capture-times picker (list a b))
               (check (null batches)
                      "A file with a known date, or one still pending, was asked for again: ~S"
                      batches))
          (setf (symbol-function symbol) original))))))

(defun test-photographs-sort-and-keep-their-places ()
  "The filmstrip sorts by capture time, name or rating, defaulting to the order
the card was shot in, and a sort leaves the cursor and the marks on the
photographs they were on."
  (let* ((photos (loop for name in '("c3" "c1" "c2" "c0")
                       collect (orfeus:make-photo-job
                                :input-path (make-pathname :name name
                                                           :type "orf"))))
         (project (orfeus:make-project :output-directory #P"exports/"
                                       :photos photos))
         (model (orfeus/gui:make-gui-model :project project))
         ;; c3 was shot last, c1 first, c2 between; c0's time is unknown.
         (times (let ((table (make-hash-table :test #'eq)))
                  (setf (gethash (first photos) table) 300
                        (gethash (second photos) table) 100
                        (gethash (third photos) table) 200)
                  table))
         (seconds (lambda (job) (gethash job times)))
         ;; Stars: c3 none, c1 one, c2 two, c0 three.
         (ratings (lambda (job) (let ((stars (position job photos)))
                                  (and (plusp stars) stars)))))
    (flet ((stems (jobs)
             (mapcar (lambda (job) (pathname-name (orfeus:photo-job-input-path job)))
                     jobs)))
      (check (equal '("c0" "c1" "c2" "c3")
                    (stems (orfeus/gui::sort-photo-jobs photos :name)))
             "Sorting by name did not order the names")
      (check (equal '("c1" "c2" "c3" "c0")
                    (stems (orfeus/gui::sort-photo-jobs photos :capture-time
                                                        :seconds seconds)))
             "Sorting by capture time did not put the unknown time last")
      (check (equal '("c0" "c3" "c2" "c1")
                    (stems (orfeus/gui::sort-photo-jobs photos :capture-time
                                                        :seconds seconds
                                                        :reverse-p t)))
             "Reversing did not reverse the whole order")
      (check (equal '("c0" "c2" "c1" "c3")
                    (stems (orfeus/gui::sort-photo-jobs photos :rating
                                                        :seconds seconds
                                                        :ratings ratings)))
             "Sorting by rating did not put the most stars first")
      (check (eq :capture-time (orfeus/gui::gui-model-sort-key model))
             "The filmstrip does not default to capture order")
      ;; Cursor on c2, marked; cursor walks to c3; then the project is sorted
      ;; by name. Both stay on their photographs.
      (orfeus/gui::gui-model-move-cursor model 2)
      (orfeus/gui::gui-model-toggle-mark model)
      (orfeus/gui::gui-model-move-cursor model 0)
      (check (orfeus/gui::gui-model-reorder-photos
              model (orfeus/gui::sort-photo-jobs photos :name))
             "Reordering reported no change")
      (check (equal '("c0" "c1" "c2" "c3") (stems (orfeus:project-photos project)))
             "The project did not take the sorted order")
      (check (= 3 (orfeus/gui::gui-model-selected-index model))
             "The cursor did not follow its photograph")
      (check (equal '(2) (orfeus/gui::gui-model-selected-indices model))
             "The mark did not follow its photograph")
      (check (not (orfeus/gui::gui-model-reorder-photos
                   model (orfeus:project-photos project)))
             "Reordering into the same order reported a change")
      (check (not (orfeus/gui::gui-model-reorder-photos
                   model (rest (orfeus:project-photos project))))
             "Reordering accepted a list that was not a permutation"))))

(defun test-export-destination-anchor ()
  "Exports go beside the photographs until a project says otherwise.

Before a project exists there is nowhere else to put them. Saving the project
says where the work lives, so exports follow it — and only when the project
moves, so a destination the user picked survives every later save."
  (let* ((photo #P"/shoots/incoming/_6040106.ORF")
         (project (orfeus/gui::gui-photos-project (list photo)))
         (model (orfeus/gui:make-gui-model :project project)))
    (check (equal #P"/shoots/incoming/orfeus-exports/"
                  (orfeus:project-output-directory project))
           "Exports did not start beside the photographs")
    (orfeus/gui::gui-model-anchor-export-directory
     model #P"/home/lukas/june/project.sexp")
    (check (equal #P"/home/lukas/june/orfeus-exports/"
                  (orfeus:project-output-directory project))
           "Saving a project did not move exports beside it")
    ;; Anchoring is only invoked when the project moves, so a chosen
    ;; destination is not clobbered by an ordinary save.
    (setf (orfeus:project-output-directory project) #P"/home/lukas/deliver/")
    (check (equal #P"/home/lukas/deliver/"
                  (orfeus:project-output-directory project))
           "A chosen destination did not stick"))
  ;; Importing into a named project must leave its exports where they are: the
  ;; point of making an empty project first is to settle that before importing.
  (let* ((project (orfeus/gui::gui-empty-project))
         (model (orfeus/gui:make-gui-model :project project)))
    (orfeus/gui::gui-model-replace-project model project
                                           #P"/home/lukas/june/project.sexp")
    (orfeus/gui::gui-model-anchor-export-directory
     model #P"/home/lukas/june/project.sexp")
    (orfeus/gui::gui-model-add-photos model (list #P"/shoots/incoming/a.orf"))
    (check (= 1 (length (orfeus:project-photos project)))
           "Importing into an empty named project added nothing")
    (check (equal #P"/home/lukas/june/orfeus-exports/"
                  (orfeus:project-output-directory project))
           "Importing dragged a named project's exports to the photographs"))
  ;; With no project, the photographs are the only anchor there is.
  (let* ((project (orfeus/gui::gui-empty-project))
         (model (orfeus/gui:make-gui-model :project project)))
    (orfeus/gui::gui-model-add-photos model (list #P"/shoots/incoming/a.orf"))
    (check (equal #P"/shoots/incoming/orfeus-exports/"
                  (orfeus:project-output-directory project))
           "Importing without a project did not anchor to the photographs")))

(defun test-curve-spline-shapes ()
  "The editor's spline matches the executor's, for any number of points.

The panel draws with this function and the render evaluates its own copy, so a
disagreement means the curve on screen is not the curve applied. Both are held
flat outside the control points, which is what makes dragging a white point
inward a gain rather than an extrapolation."
  (let ((endpoints orfeus:*identity-curve-points*))
    (check (= 2 (floor (length endpoints) 2))
           "A fresh channel did not start on its two endpoints")
    (dolist (x '(0.0 0.25 0.5 0.75 1.0))
      (check (< (abs (- x (orfeus/gui::curve-spline-value endpoints x))) 1.0d-6)
             "The two-point identity did not pass its input through")))
  ;; A white point pulled in to 0.6 gains everything below it and holds every
  ;; input above it at full output.
  (let ((gained '(0.0 0.0 0.6 1.0)))
    (check (< (abs (- 1.0 (orfeus/gui::curve-spline-value gained 0.6))) 1.0d-6)
           "The moved white point did not reach full output")
    (check (< (abs (- 1.0 (orfeus/gui::curve-spline-value gained 0.85))) 1.0d-6)
           "Input above the white point was not held flat")
    (check (> (orfeus/gui::curve-spline-value gained 0.3) 0.3)
           "Pulling the white point in did not lift the midtones"))
  ;; A black point pulled up lifts the shadows and holds below itself.
  (let ((lifted '(0.2 0.15 1.0 1.0)))
    (check (< (abs (- 0.15 (orfeus/gui::curve-spline-value lifted 0.0))) 1.0d-6)
           "Input below the black point was not held flat"))
  ;; Interior points stay monotone rather than overshooting between them.
  (let ((shaped '(0.0 0.0 0.3 0.5 0.62 0.55 1.0 1.0)))
    (loop for step below 40
          for x = (/ step 39.0)
          for y = (orfeus/gui::curve-spline-value shaped x)
          do (check (<= 0.0 y 1.0) "The spline left the unit range")))
  (let ((many (loop for index below 8
                    append (list (/ index 7.0) (/ index 7.0)))))
    (check (< (abs (- 0.5 (orfeus/gui::curve-spline-value many 0.5))) 1.0d-3)
           "An eight-point diagonal was not the identity")))

(defun film-tail-model ()
  "A model whose selected photo is graded like a negative scan: the grade chain
runs into a film node at the output, which is where the domain rules bite."
  (let* ((job (orfeus:make-photo-job :input-path #P"/scans/_3040001.dng"))
         (project (orfeus:make-project :output-directory #P"/out/"
                                       :photos (list job)))
         (graph (orfeus:settings->graph (orfeus:make-processing-settings))))
    (orfeus:graph-insert-node graph (orfeus:processing-graph-output graph)
                              :noise-reduction
                              :params '(:noise-reduction 0.35
                                        :neural-noise-reduction 0.0))
    (orfeus:graph-insert-node graph (orfeus:processing-graph-output graph) :film
                              :params '(:lut-path nil :lut-strength 0.0
                                        :grain-amount 0.2 :grain-size 1.0))
    (setf (orfeus/gui::photo-job-graph job) graph)
    (values (orfeus/gui:make-gui-model :project project) job)))

(defun selected-graph (model)
  (orfeus/gui::photo-job-graph (orfeus/gui:gui-model-selected-job model)))

(defun test-node-adds-land-where-they-are-legal ()
  "Every correction can be added while a film node is selected.

Scene-linear corrections cannot read a film node's output, so asking for one
after the film tail failed validation: the node never appeared and the reason
went to the status bar, which reads as a menu entry that does nothing. Only Crop
and Film — the two kinds that may live in display space — worked. Now the
insertion point is clamped to the last position the kind is legal."
  (dolist (kind (orfeus:graph-node-kinds))
    (let* ((model (film-tail-model))
           (film (orfeus:processing-graph-output (selected-graph model))))
      (check (orfeus/gui:gui-model-add-node model kind :after film)
             (format nil "adding ~A after a film node produced nothing" kind))
      ;; Whatever the placement, the graph has to remain valid.
      (check (orfeus:graph-validate (selected-graph model))
             (format nil "the graph was left invalid after adding ~A" kind))))
  ;; A scene-linear correction goes in front of the film tail, which stays the
  ;; output; a crop legitimately keeps its place behind it.
  (let* ((model (film-tail-model))
         (film (orfeus:processing-graph-output (selected-graph model))))
    (orfeus/gui:gui-model-add-node model :curves :after film)
    (let* ((graph (selected-graph model))
           (output (orfeus:graph-find-node graph
                                           (orfeus:processing-graph-output graph)))
           (curves (find :curves (orfeus:processing-graph-nodes graph)
                         :key #'orfeus:graph-node-kind)))
      (check (eq :film (orfeus:graph-node-kind output))
             "a curves node displaced the film node from the output")
      (check (eql (orfeus:graph-node-id curves)
                  (first (orfeus:graph-node-inputs output)))
             "the curves node did not land directly before the film tail")))
  (let* ((model (film-tail-model))
         (film (orfeus:processing-graph-output (selected-graph model))))
    (orfeus/gui:gui-model-add-node model :crop :after film)
    (let* ((graph (selected-graph model))
           (output (orfeus:graph-find-node graph
                                           (orfeus:processing-graph-output graph))))
      (check (eq :crop (orfeus:graph-node-kind output))
             "a crop was moved off the tail although display space allows it")
      (check (eql film (first (orfeus:graph-node-inputs output)))
             "the crop stopped reading the film node"))))

(defun test-retyping-moves-a-node-into-its-domain ()
  "Assigning a correction to an untyped node after the film tail moves it.

An untyped node is legal anywhere, so one added while the film node was selected
sits in display space; the kind the user then picks from the Correction dropdown
usually is not legal there. Refusing looked like the dropdown doing nothing."
  (dolist (kind (orfeus:graph-node-kinds))
    (let* ((model (film-tail-model))
           (film (orfeus:processing-graph-output (selected-graph model)))
           (node (orfeus/gui:gui-model-add-node model :node :after film)))
      (multiple-value-bind (changed moved)
          (orfeus/gui::gui-model-set-node-kind model node kind)
        (check changed
               (format nil "retyping an untyped node to ~A did nothing" kind))
        (check (orfeus:graph-validate (selected-graph model))
               (format nil "retyping to ~A left the graph invalid" kind))
        ;; Crop and Film belong in display space, so they must not be moved.
        (if (member kind '(:crop :film))
            (check (null moved)
                   (format nil "~A was moved although it may follow film" kind))
            (check moved
                   (format nil "~A was left reading film output" kind)))))))

(defun test-node-body-tiers ()
  "Node colour encodes the ordering rules, so the tiers are asserted not eyeballed.

Optics is its own tier because it is the one correction with an ordering
constraint of its own: it resamples against the full frame and cannot read a
branch that has already been cropped, so it has to precede every crop."
  (flet ((node (kind &key bypassed blend)
           (orfeus:make-graph-node :id 1 :kind kind :inputs (if blend '(0 0) '(0))
                                   :bypassed-p bypassed)))
    (check (eq :optics (orfeus/gui::graph-node-body-style (node :optics) nil))
           "Optics did not get its own tier")
    (check (eq :linear (orfeus/gui::graph-node-body-style (node :curves) nil))
           "A scene-linear correction was not in the linear tier")
    (check (eq :display (orfeus/gui::graph-node-body-style (node :film) t))
           "The film transform was not in the display tier")
    ;; A crop takes the tier of where it sits, since that is what governs what
    ;; may follow it.
    (check (eq :linear (orfeus/gui::graph-node-body-style (node :crop) nil))
           "A crop above the film transform was not cool")
    (check (eq :display (orfeus/gui::graph-node-body-style (node :crop) t))
           "A crop below the film transform was not warm")
    ;; Switched off, or merging two branches, outranks the tier.
    (check (eq :bypassed
               (orfeus/gui::graph-node-body-style (node :optics :bypassed t) nil))
           "A bypassed node did not read as bypassed")
    (check (eq :blend
               (orfeus/gui::graph-node-body-style (node :blend :blend t) nil))
           "A blend did not read as a blend")))

(defun test-crop-aspect-and-default ()
  "Crop starts grabbable, and the ratio list reshapes it correctly.

A crop that began on the frame edge put its handles exactly where the picture
ended, with nothing to grab. It now starts inset, and typing 100 into the size
fields still gets the whole frame back."
  (let ((params (orfeus/gui::default-crop-params)))
    (check (< 0 (getf params :left) 0.2)
           "A fresh crop still starts on the frame edge")
    (check (= (getf params :left) (getf params :top))
           "The starting inset is not symmetric")
    ;; Centred: the inset on the right matches the one on the left.
    (check (< (abs (- 1.0 (+ (getf params :left) (getf params :width)
                             (getf params :left))))
              1.0d-6)
           "The starting crop is not centred in the frame")
    ;; It has to be a rectangle the core will accept.
    (check (orfeus:graph-insert-node (orfeus:default-processing-graph) 1 :crop
                                     :params params)
           "The starting crop is not a valid rectangle"))
  ;; Ratios are width to height, and Original follows the frame.
  (let ((frame-width 1200d0) (frame-height 900d0))
    (check (null (orfeus/gui::crop-aspect-ratio nil frame-width frame-height))
           "Free returned a ratio")
    (check (< (abs (- 4/3 (orfeus/gui::crop-aspect-ratio
                           :original frame-width frame-height)))
              1.0d-6)
           "Original did not follow the frame")
    (check (< (abs (- 1.5 (orfeus/gui::crop-aspect-ratio
                           (orfeus/gui::crop-aspect-for-label "3:2")
                           frame-width frame-height)))
              1.0d-6)
           "3:2 was not one and a half")
    (check (string= "3:2" (orfeus/gui::crop-aspect-label
                           (orfeus/gui::crop-aspect-for-label "3:2")))
           "A ratio did not round trip through its label")
    ;; The two panoramic film formats: the XPan's 24x65mm frame and the Fuji
    ;; 6x17's 56x168mm one, both named rather than offered as bare ratios.
    (check (< (abs (- 65/24 (orfeus/gui::crop-aspect-ratio
                             (orfeus/gui::crop-aspect-for-label "XPan (65:24)")
                             frame-width frame-height)))
              1.0d-6)
           "XPan (65:24) was not 65 to 24")
    (check (< (abs (- 3 (orfeus/gui::crop-aspect-ratio
                         (orfeus/gui::crop-aspect-for-label "6x17 (3:1)")
                         frame-width frame-height)))
              1.0d-6)
           "6x17 (3:1) was not 3 to 1")
    ;; Reshaping keeps the centre, hits the ratio exactly, and never grows.
    (dolist (label '("Original" "1:1" "3:2" "2:3" "16:9"
                      "XPan (65:24)" "XPan (24:65)" "6x17 (3:1)" "6x17 (1:3)"))
      (let ((ratio (orfeus/gui::crop-aspect-ratio
                    (orfeus/gui::crop-aspect-for-label label)
                    frame-width frame-height)))
        (multiple-value-bind (left top width height)
            (orfeus/gui::crop-rect-for-ratio 0.04d0 0.04d0 0.92d0 0.92d0
                                             frame-width frame-height ratio)
          (check (< (abs (- ratio (/ (* width frame-width)
                                     (* height frame-height))))
                    1.0d-6)
                 (format nil "~A did not reach its ratio" label))
          (check (and (<= width 0.92d0) (<= height 0.92d0))
                 (format nil "~A grew the crop instead of shrinking it" label))
          (check (and (<= -1.0d-9 left) (<= -1.0d-9 top)
                      (<= (+ left width) 1.0000001d0)
                      (<= (+ top height) 1.0000001d0))
                 (format nil "~A left the frame" label))
          (check (< (abs (- 0.5d0 (+ left (/ width 2)))) 1.0d-6)
                 (format nil "~A moved the crop off centre" label)))))
    ;; Original on a crop already matching the frame changes nothing.
    (multiple-value-bind (left top width height)
        (orfeus/gui::crop-rect-for-ratio 0.04d0 0.04d0 0.92d0 0.92d0
                                         frame-width frame-height
                                         (/ frame-width frame-height))
      (declare (ignore left top))
      (check (and (< (abs (- 0.92d0 width)) 1.0d-6)
                  (< (abs (- 0.92d0 height)) 1.0d-6))
             "Original resized a crop that already matched the frame"))))

(defun test-viewport-render-bound ()
  "The viewport render is sized for the canvas, and grows only with zoom.

Rendering it at sensor resolution was the most expensive thing Orfeus did: an
80 MP frame was developed, denoised and JPEG-encoded at 10368 pixels wide so a
1400-pixel canvas could show it, which cost 3.4 seconds per interactive tick
against 45 milliseconds for a canvas-sized render."
  (check (= 1400 (orfeus/gui::gui-preview-bound 1400 1d0))
         "A fitted view did not render at the canvas size")
  ;; Zooming in is the one time the user is asking to see real detail, so any
  ;; zoom past fit gets real pixels rather than the fit proxy stretched. The
  ;; rungs are powers of two, so everything in (1, 2] shares one render and
  ;; scrolling within that range costs nothing.
  (check (= 2800 (orfeus/gui::gui-preview-bound 1400 1.4d0))
         "Zooming past fit reused the proxy instead of rendering real pixels")
  (check (= (orfeus/gui::gui-preview-bound 1400 1.4d0)
            (orfeus/gui::gui-preview-bound 1400 2d0))
         "Two zooms on the same rung did not share a render")
  (check (= 5600 (orfeus/gui::gui-preview-bound 1400 2.1d0))
         "Crossing a doubling did not climb to the next rung")
  ;; Zooming out is clamped at fit, and a tiny window still leaves room to
  ;; magnify rather than pinning the bound to a handful of pixels.
  (check (= 1400 (orfeus/gui::gui-preview-bound 1400 0.25d0))
         "Zooming out below fit shrank the render")
  (check (= orfeus/gui::*gui-preview-minimum-bound*
            (orfeus/gui::gui-preview-bound 200 1d0))
         "A small canvas ignored the minimum bound")
  (check (<= (orfeus/gui::gui-preview-bound 1400 10000d0)
             orfeus/gui::*gui-preview-maximum-bound*)
         "An extreme zoom escaped the ceiling"))

(defun test-draft-preview-covers-the-view ()
  "A draft stands in for the view only while it can fill it.

The draft is bounded at the size below which the bridge bins sensor quads rather
than interpolating them, and the adapter magnifies a preview at most twice — so
past twice that bound the draft is drawn smaller than the render it replaces.
Publishing it anyway made the photograph zoom out and back in whenever an
expensive node was changed at a zoomed-in view."
  (let ((bound orfeus/gui::*gui-draft-preview-size*))
    (check (orfeus/gui::draft-preview-fits-viewport-p 1400 1d0 bound)
           "A fitted view refused a draft it could have used")
    (check (orfeus/gui::draft-preview-fits-viewport-p 1400 2d0 bound)
           "A modest zoom refused a draft it could have used")
    ;; 1400 by 2.9 is 4060, just inside twice the bound; by 3 it is 4200, just
    ;; outside, and past that the picture would move.
    (check (orfeus/gui::draft-preview-fits-viewport-p 1400 2.9d0 bound)
           "A draft was refused while it still covered the view")
    (check (not (orfeus/gui::draft-preview-fits-viewport-p 1400 3d0 bound))
           "A draft too small for the view was still allowed")
    (check (not (orfeus/gui::draft-preview-fits-viewport-p 1400 8d0 bound))
           "A draft was allowed at a zoom it cannot cover")
    ;; A wider canvas runs out of draft sooner, at the same zoom.
    (check (not (orfeus/gui::draft-preview-fits-viewport-p 2600 2d0 bound))
           "A wide canvas was allowed a draft that could not cover it")))

(defun test-crop-rect-follows-downstream-geometry ()
  "A crop rectangle is drawn where the render will take it from.

The rectangle is stored in the frame the crop node itself sees. Anything below
it that turns or mirrors the frame moves the picture out from under the overlay,
so the editor carries the rectangle through that geometry to draw it and back
again to store it. With a half turn below the crop it was taken from the
diagonally opposite corner — as wrong as a crop can be."
  (flet ((same (a b)
           ;; A turn subtracts from one twice over, so the round trip lands
           ;; within a rounding step rather than exactly on its start.
           (every (lambda (x y) (< (abs (- x y)) 1d-9)) a b)))
    ;; Off centre on both axes, so a mirror across either one has to move it.
    (let ((rect '(0.20d0 0.10d0 0.50d0 0.40d0)))
      ;; A half turn moves a rectangle to the opposite corner, same size.
      (check (same (orfeus/gui::rect-through-geometry rect '((:turn 2)))
                   '(0.30d0 0.5d0 0.50d0 0.40d0))
             "A half turn did not move the rectangle to the opposite corner")
      ;; A quarter turn swaps the axes.
      (check (same (orfeus/gui::rect-through-geometry rect '((:turn 1)))
                   '(0.5d0 0.20d0 0.40d0 0.50d0))
             "A quarter turn did not swap the rectangle's axes")
    ;; A mirror is its own inverse, and so is a half turn.
    (dolist (geometry '(((:turn 2))
                        ((:mirror t nil))
                        ((:mirror nil t))
                        ((:turn 1))
                        ((:turn 3))
                        ;; What a scanned negative actually needs: turned upside
                        ;; down and then mirrored left to right.
                        ((:turn 2) (:mirror t nil))
                        ((:mirror t t) (:turn 1) (:mirror nil t))))
      (let ((there (orfeus/gui::rect-through-geometry rect geometry)))
        (check (same (orfeus/gui::rect-through-geometry there geometry t) rect)
               (format nil "~S did not carry a rectangle back where it started"
                       geometry))
        (check (not (same there rect))
               (format nil "~S moved nothing at all" geometry))))
      ;; Nothing downstream means nothing to undo.
      (check (same (orfeus/gui::rect-through-geometry rect '()) rect)
             "An empty geometry moved the rectangle"))))

(defun test-eyedropper-reverses-graph-geometry ()
  "The film-base eyedropper's own point reversal, each piece checked
against what the native renderer actually does: NODE_ROTATE's and
NODE_FLIP's exact pixel permutations (see `quarter_turn_image` and
`apply_flip` in native/src/graphex.rs and native/src/render.rs), and
ROTATE_CROP_IMAGE's own source-sampling formula for a crop with an angle."
  (flet ((near (a b) (< (abs (- a b)) 1d-9)))
    ;; A turn sends the rotated output's own corners back to the input
    ;; corners a clockwise turn would have sent there: one turn clockwise
    ;; takes the input's top-left to the output's top-right (per
    ;; QUARTER-TURNS-ROTATE-CLOCKWISE-AND-LOSE-NOTHING in
    ;; native/src/graphex.rs), so reversing one turn must send the output's
    ;; own top-left back to the input's bottom-left.
    (multiple-value-bind (x y) (orfeus/gui::point-through-rotate-backward 0d0 0d0 1)
      (check (and (near x 0d0) (near y 1d0))
             "one turn back did not send the output's top-left to the input's bottom-left"))
    (multiple-value-bind (x y) (orfeus/gui::point-through-rotate-backward 0.3d0 0.4d0 2)
      (check (and (near x 0.7d0) (near y 0.6d0))
             "a half turn back did not move to the opposite corner"))
    (multiple-value-bind (x y) (orfeus/gui::point-through-rotate-backward 0.3d0 0.4d0 0)
      (check (and (near x 0.3d0) (near y 0.4d0)) "no turn moved the point"))
    ;; A turn of 1 then 3 (or 3 then 1) is the identity, each undoing the
    ;; other's own permutation.
    (multiple-value-bind (x y) (orfeus/gui::point-through-rotate-backward 0.3d0 0.4d0 1)
      (multiple-value-bind (x y) (orfeus/gui::point-through-rotate-backward x y 3)
        (check (and (near x 0.3d0) (near y 0.4d0))
               "turn 1 then turn 3 did not return to the start")))

    ;; A flip is its own inverse.
    (multiple-value-bind (x y) (orfeus/gui::point-through-flip 0.3d0 0.4d0 t nil)
      (check (and (near x 0.7d0) (near y 0.4d0)) "a horizontal flip missed its own axis"))
    (multiple-value-bind (x y) (orfeus/gui::point-through-flip 0.3d0 0.4d0 nil t)
      (check (and (near x 0.3d0) (near y 0.6d0)) "a vertical flip missed its own axis"))

    ;; A level crop (angle zero) is the ordinary crop-rect inverse.
    (multiple-value-bind (x y)
        (orfeus/gui::point-through-crop-backward 0.5d0 0.5d0 0.2d0 0.1d0 0.5d0 0.4d0 0.0d0
                                                 1000d0 800d0)
      (check (and (near x 0.45d0) (near y 0.3d0))
             "a level crop's centre sample did not land on its own rectangle's centre"))

    ;; A crop centred on the frame's own centre samples that same centre
    ;; back regardless of its angle: rotating about the frame's centre
    ;; leaves the centre point fixed.
    (dolist (angle '(0.0d0 12.0d0 -30.0d0 170.0d0))
      (multiple-value-bind (x y)
          (orfeus/gui::point-through-crop-backward 0.5d0 0.5d0 0.25d0 0.25d0 0.5d0 0.5d0 angle
                                                   1000d0 800d0)
        (check (and (near x 0.5d0) (near y 0.5d0))
               (format nil "angle ~A moved a frame-centred crop's own centre sample" angle))))

    ;; An angled, off-centre crop's own centre sample must actually move
    ;; with the angle, or the rotation term is doing nothing.
    (multiple-value-bind (x0 y0)
        (orfeus/gui::point-through-crop-backward 0.5d0 0.5d0 0.1d0 0.1d0 0.3d0 0.3d0 0.0d0
                                                 1000d0 800d0)
      (multiple-value-bind (x1 y1)
          (orfeus/gui::point-through-crop-backward 0.5d0 0.5d0 0.1d0 0.1d0 0.3d0 0.3d0 20.0d0
                                                   1000d0 800d0)
        (check (not (and (near x0 x1) (near y0 y1)))
               "a 20 degree angle did not move an off-centre crop's own centre sample")))

    ;; A hand-worked case pinning down the rotation's exact sign, not just
    ;; that it moves something: a square frame, a top-left-quadrant crop,
    ;; and a round 90 degree angle where sine and cosine are exact. The
    ;; crop's own output top-left corner sits at frame offset (-500, -500)
    ;; from the frame's centre; turned 90 degrees clockwise (sin=1, cos=0)
    ;; that reads source (0, 1000) exactly -- the frame's own bottom-left
    ;; corner. A sign error in either rotation term answers (0, 0) instead.
    (multiple-value-bind (x y)
        (orfeus/gui::point-through-crop-backward 0d0 0d0 0d0 0d0 0.5d0 0.5d0 90d0 1000d0 1000d0)
      (check (and (near x 0.0d0) (near y 1.0d0))
             (format nil "a 90 degree crop rotation answered (~A, ~A), not (0, 1)" x y)))

    ;; GRAPH-GEOMETRY-STEPS: a crop, a bypassed rotate (skipped), a real
    ;; rotate and a flip, in order; a colour node contributes nothing.
    (let* ((crop (orfeus:make-graph-node
                  :id 1 :kind :crop :inputs '(0)
                  :params (list :left 0.1d0 :top 0.1d0 :width 0.8d0 :height 0.8d0
                                :angle 0.0d0)))
           (bypassed-rotate (orfeus:make-graph-node
                             :id 2 :kind :rotate :inputs '(1)
                             :params (list :quarter-turns 2) :bypassed-p t))
           (color (orfeus:make-graph-node :id 3 :kind :negative :inputs '(2)
                                          :params (list 0.5d0 0.5d0 0.5d0 2.2d0 1.0d0)))
           (rotate (orfeus:make-graph-node
                    :id 4 :kind :rotate :inputs '(3)
                    :params (list :quarter-turns 1)))
           (flip (orfeus:make-graph-node
                  :id 5 :kind :flip :inputs '(4)
                  :params (list :horizontal t :vertical nil)))
           (graph (orfeus:make-processing-graph
                   :nodes (list crop bypassed-rotate color rotate flip)
                   :output 5)))
      (check (equal (orfeus/gui::graph-geometry-steps graph)
                    '((:crop 0.1d0 0.1d0 0.8d0 0.8d0 0.0d0)
                      (:rotate 1)
                      (:mirror t nil)))
             "graph-geometry-steps missed, kept a bypassed node, or misordered the steps")

      ;; RAW-POINT-FOR-DISPLAY-POINT composes all three, last node first:
      ;; undo the flip, then the turn, then the crop.
      (multiple-value-bind (x y)
          (orfeus/gui::raw-point-for-display-point graph 0.5d0 0.5d0 1000d0 800d0)
        ;; The crop is centred on the frame's own centre and the angle is
        ;; zero, and the turn and flip both fix the centre point too, so
        ;; the whole chain's own centre sample must land exactly there.
        (check (and (near x 0.5d0) (near y 0.5d0))
               "the composed reversal moved the centre sample"))

      ;; A graph with no geometry at all leaves the point untouched.
      (let ((flat (orfeus:make-processing-graph
                   :nodes (list (orfeus:make-graph-node
                                 :id 1 :kind :exposure :inputs '(0)
                                 :params (list :exposure 0.5d0)))
                   :output 1)))
        (multiple-value-bind (x y)
            (orfeus/gui::raw-point-for-display-point flat 0.3d0 0.4d0 1000d0 800d0)
          (check (and (near x 0.3d0) (near y 0.4d0))
                 "a graph with no geometry moved the point"))))))

(defun test-export-filename-overrides-the-automatic-name ()
  "A name typed for a single export pins the file, and clearing it lets go.

Stored relative, so the folder field still owns the folder: the core merges a
relative output path with the project's output directory, and an absolute one
would silently ignore whatever the Destination field said."
  (let* ((job (orfeus:make-photo-job :input-path #p"/photos/PB020123.ORF"))
         (project (orfeus:make-project
                   :output-directory #p"/exports/"
                   :photos (list job))))
    ;; With no override the name comes from the input.
    (check (string= "PB020123.jpg"
                    (file-namestring (orfeus::photo-job-render-output project job)))
           "An unnamed export did not keep the original filename")
    ;; A bare name gains the format's extension and stays in the folder.
    (setf (orfeus:photo-job-output-path job)
          (make-pathname :name "sunset" :type "jpg"))
    (let ((output (orfeus::photo-job-render-output project job)))
      (check (string= "sunset.jpg" (file-namestring output))
             "A typed name was not used")
      (check (equal '(:absolute "exports") (pathname-directory output))
             "A typed name escaped the destination folder"))
    ;; And clearing it returns to the automatic name.
    (setf (orfeus:photo-job-output-path job) nil)
    (check (string= "PB020123.jpg"
                    (file-namestring (orfeus::photo-job-render-output project job)))
           "Clearing the name did not restore the automatic one")))

(defun test-preset-bulk-application ()
  (let* ((jobs (loop for name in '("one" "two" "three")
                     collect (orfeus:make-photo-job
                              :input-path (make-pathname :name name :type "orf"))))
         (project (orfeus:make-project :output-directory #P"exports/"
                                       :photos jobs))
         (model (orfeus/gui:make-gui-model :project project)))
    (orfeus/gui:gui-model-set-selected-indices model '(0 2))
    (orfeus/gui:gui-model-set-setting model :exposure 1.5)
    (orfeus/gui:gui-model-toggle-stage model :film)
    ;; The gallery is global, so saving builds a preset for the store rather
    ;; than putting it in the project.
    (let ((saved (orfeus/gui:gui-model-save-preset model "Bright")))
      (check (null (orfeus:project-presets project))
             "Saving a preset wrote it into the project")
      (check (string= "Bright" (orfeus:processing-preset-name saved))
             "Saving a preset lost its name")
      (check (equal '(:film)
                    (orfeus:processing-preset-disabled-stages saved))
             "Saving a preset lost its bypass state")
      (check (= 1.5 (orfeus:processing-settings-exposure
                     (orfeus:processing-preset-settings saved)))
             "Saving a preset lost its settings")
      ;; Applying by name still reads a project's own presets, which is how an
      ;; older project file keeps working.
      (setf (orfeus:project-presets project) (list saved)))
    (dolist (job jobs)
      (setf (orfeus:photo-job-disabled-stages job) '()))
    (check (= 2 (orfeus/gui:gui-model-apply-preset model "Bright"))
           "Preset did not report every selected photo")
    (check (= 1.5 (getf (orfeus:photo-job-overrides (first jobs)) :exposure))
           "Preset did not apply to the first selected photo")
    (check (null (orfeus:photo-job-overrides (second jobs)))
           "Preset changed an unselected photo")
    (check (= 1.5 (getf (orfeus:photo-job-overrides (third jobs)) :exposure))
           "Preset did not apply to the last selected photo")
    (check (and (equal '(:film)
                       (orfeus:photo-job-disabled-stages (first jobs)))
                (null (orfeus:photo-job-disabled-stages (second jobs)))
                (equal '(:film)
                       (orfeus:photo-job-disabled-stages (third jobs))))
           "Preset did not apply bypass state only to selected photos")
    (orfeus/gui:gui-model-reset-selected model)
    (check (and (null (orfeus:photo-job-overrides (first jobs)))
                (null (orfeus:photo-job-overrides (third jobs)))
                (null (orfeus:photo-job-disabled-stages (first jobs)))
                (null (orfeus:photo-job-disabled-stages (third jobs))))
           "Bulk reset did not clear all selected photos")))

(defun test-grade-workflow ()
  (let* ((jobs (loop for name in '("one" "two" "three")
                     collect (orfeus:make-photo-job
                              :input-path (make-pathname :name name :type "orf"))))
         (project (orfeus:make-project :output-directory #P"exports/"
                                       :photos jobs))
         (model (orfeus/gui:make-gui-model :project project)))
    (orfeus/gui:gui-model-set-setting model :exposure 1.25)
    (orfeus/gui:gui-model-set-setting model :grain-amount 0.5)
    (check (eq :bypassed (orfeus/gui:gui-model-toggle-stage model :film))
           "Toggling a fresh stage did not report a bypass")
    (check (orfeus/gui:gui-model-stage-bypassed-p model :film)
           "Bypassed stage is not reported as bypassed")
    (check (= 0.0 (orfeus:processing-settings-grain-amount
                   (orfeus/gui:gui-model-render-settings model)))
           "Bypassed film stage still renders grain")
    (check (= 0.5 (orfeus/gui:gui-model-setting model :grain-amount))
           "Bypass forgot the underlying grade value")
    (check (orfeus/gui:gui-model-stage-adjusted-p model :exposure)
           "Adjusted exposure stage is not flagged")
    (check (not (orfeus/gui:gui-model-stage-adjusted-p model :tone))
           "Untouched tone stage is flagged as adjusted")
    (multiple-value-bind (grade disabled)
        (orfeus/gui:gui-model-copy-grade model)
      (orfeus/gui:gui-model-set-selected-indices model '(1 2))
      (check (= 2 (orfeus/gui:gui-model-paste-grade model grade disabled))
             "Paste did not report every selected photo"))
    (check (= 1.25 (getf (orfeus:photo-job-overrides (second jobs)) :exposure))
           "Pasted grade lost the exposure value")
    (check (equal '(:film) (orfeus:photo-job-disabled-stages (third jobs)))
           "Pasted grade lost the bypass list")
    (orfeus/gui:gui-model-set-selected-indices model '(1))
    (let ((preset (orfeus/gui:gui-model-grab-still model)))
      (check (string= "Still 001 (two)" (orfeus:processing-preset-name preset))
             "Grabbed still name was ~S" (orfeus:processing-preset-name preset))
      (check (equal (orfeus:photo-job-input-path (second jobs))
                    (orfeus:processing-preset-source-photo preset))
             "Grabbed still forgot its source photograph")
      (check (= 0.0 (orfeus:processing-settings-grain-amount
                     (orfeus:processing-preset-settings preset)))
             "Grabbed still captured a bypassed stage as active"))
    (orfeus/gui:gui-model-reset-selected model)
    (check (null (orfeus:photo-job-disabled-stages (second jobs)))
           "Reset kept the stage bypass")))

(defun test-node-graph-model ()
  (let* ((jobs (list (orfeus:make-photo-job :input-path #P"one.orf"
                                            :overrides '(:exposure 1.0))
                     (orfeus:make-photo-job :input-path #P"two.orf")))
         (project (orfeus:make-project :output-directory #P"exports/"
                                       :photos jobs))
         (model (orfeus/gui:make-gui-model :project project)))
    (orfeus/gui:gui-model-ensure-graph model)
    (check (orfeus:photo-job-graph (first jobs))
           "Conversion did not store a graph")
    (check (null (orfeus:photo-job-overrides (first jobs)))
           "Conversion kept flat overrides")
    (check (= 1.0 (orfeus/gui:gui-model-setting model :exposure))
           "Converted graph lost the exposure value")
    ;; Editing a stage without a node creates one at the chain end.
    (orfeus/gui:gui-model-set-setting model :tone-shadows 0.4)
    (check (= 0.4 (orfeus/gui:gui-model-setting model :tone-shadows))
           "Tone edit did not round trip through its node")
    ;; Duplicate kinds: a second exposure node edited through selection.
    (let ((node (orfeus/gui:gui-model-add-node model :exposure)))
      (orfeus/gui:gui-model-set-node-params model node '(:exposure 2.0))
      (check (= 2.0 (orfeus/gui:gui-model-setting model :exposure))
             "Selected node did not win key routing")
      (check (= 2 (count :exposure
                         (mapcar #'orfeus:graph-node-kind
                                 (orfeus:processing-graph-nodes
                                  (orfeus:photo-job-graph (first jobs))))))
             "Stacked exposure node is missing"))
    ;; Paste the graph across the selection.
    (orfeus/gui:gui-model-set-selected-indices model '(0 1))
    (let ((graph (orfeus/gui:gui-model-copy-graph model)))
      (check (= 2 (orfeus/gui:gui-model-paste-graph model graph))
             "Graph paste did not cover the selection"))
    (check (orfeus:photo-job-graph (second jobs))
           "Graph paste skipped the second photo")
    ;; Stills carry graphs; smart apply bypasses chosen kinds.
    (orfeus/gui:gui-model-set-selected-indices model '(0))
    (let ((preset (orfeus/gui:gui-model-grab-still model)))
      (check (orfeus:processing-preset-graph preset)
             "Grabbed still lost its node graph")
      (orfeus/gui:gui-model-set-selected-indices model '(1))
      (check (= 1 (orfeus/gui:gui-model-apply-preset-graph
                   model preset :bypass-kinds (list :optics)))
             "Smart apply did not report the selection")
      (let* ((applied (orfeus:photo-job-graph (second jobs)))
             (optics (find :optics (orfeus:processing-graph-nodes applied)
                           :key #'orfeus:graph-node-kind)))
        (check (or (null optics) (orfeus:graph-node-bypassed-p optics))
               "Smart apply left optics active")))
    (orfeus/gui:gui-model-reset-selected model)
    (check (null (orfeus:photo-job-graph (second jobs)))
           "Reset kept the node graph")))

(defun test-output-path-semantics ()
  (let* ((relative (orfeus:make-photo-job :input-path #P"one.orf" :output-path #P"nested/one.jpg"))
         (automatic (orfeus:make-photo-job :input-path #P"two.orf"))
         (absolute (orfeus:make-photo-job :input-path #P"three.orf" :output-path #P"/var/tmp/three.jpg"))
         (project (orfeus:make-project :output-directory #P"exports/"
                                       :photos (list relative automatic absolute)))
         (model (orfeus/gui:make-gui-model :project project)))
    (check (equal #P"exports/nested/one.jpg" (orfeus/gui::gui-photo-output-path model relative))
           "Relative output path did not use project output directory")
    (check (equal #P"exports/two.jpg" (orfeus/gui::gui-photo-output-path model automatic))
           "Automatic output path differs from core batch semantics")
    (check (equal #P"/var/tmp/three.jpg" (orfeus/gui::gui-photo-output-path model absolute))
           "Absolute output path changed")
    (check (orfeus/gui::gui-preview-event-current-p
            model (list :preview 4 0 relative #P"preview.jpg") 4)
           "Matching preview completion was rejected")
    (check (not (orfeus/gui::gui-preview-event-current-p
                 model (list :preview 3 0 relative #P"preview.jpg") 4))
           "Stale preview generation was accepted")
    (setf (orfeus/gui:gui-model-selected-index model) 1)
    (check (not (orfeus/gui::gui-preview-event-current-p
                 model (list :preview 4 0 relative #P"preview.jpg") 4))
           "Preview for the wrong selection was accepted")))

(defun test-preview-job-identity ()
  (let* ((first (orfeus:make-photo-job :input-path #P"duplicate.orf"))
         (second (orfeus:make-photo-job :input-path #P"duplicate.orf"))
         (project (orfeus:make-project :output-directory #P"exports/"
                                       :photos (list first second)))
         (model (orfeus/gui:make-gui-model :project project :selected-index 1)))
    (check (orfeus/gui::gui-preview-event-current-p
            model (list :preview 7 1 second #P"preview.jpg") 7)
           "Selected duplicate-path job preview was rejected")
    (check (not (orfeus/gui::gui-preview-event-current-p
                 model (list :preview 7 0 first #P"preview.jpg") 7))
           "Preview for a different duplicate-path job was accepted")
    (check (not (orfeus/gui::gui-preview-event-current-p
                 model (list :preview 7 1 first #P"preview.jpg") 7))
           "Preview with a mismatched job identity was accepted")))

(defun test-preview-directory ()
  ;; The persistent cache keys previews by content: renames keep the
  ;; fingerprint, and eviction clears out only stale files.
  (let* ((directory (merge-pathnames
                     (format nil "orfeus-preview-cache-~D-~D/"
                             (get-universal-time)
                             (random most-positive-fixnum))
                     (uiop:temporary-directory)))
         (original (merge-pathnames "photo-a.bin" directory))
         (renamed (merge-pathnames "photo-b.bin" directory)))
    (ensure-directories-exist directory)
    (unwind-protect
         (progn
           (with-open-file (stream original :direction :output
                                            :element-type '(unsigned-byte 8))
             (dotimes (index 200000)
               (write-byte (mod index 251) stream)))
           (let ((key (orfeus/gui::photo-content-key original)))
             (rename-file original renamed)
             (check (string= key (orfeus/gui::photo-content-key renamed))
                    "Renaming a photo changed its content key")
             (check (= 32 (length key)) "Content key is not a 128-bit digest")
             ;; A copy of a photograph must key the same, or interning it off a
             ;; card would throw away every preview already rendered for it.
             (let ((copied (merge-pathnames "copied.orf" directory)))
               (uiop:copy-file renamed copied)
               (check (string= key (orfeus/gui::photo-content-key copied))
                      "A copy of a photograph keyed differently")
               (delete-file copied))
             ;; A middle-only edit defeated the former head/tail sampler.
             (with-open-file (stream renamed :direction :io
                                             :if-exists :overwrite
                                             :element-type '(unsigned-byte 8))
               (file-position stream 100000)
               (write-byte (logxor #xff (read-byte stream)) stream))
             (check (not (string= key (orfeus/gui::photo-content-key renamed)))
                    "Middle-byte replacement reused a stale source digest"))
           (let ((old-file (merge-pathnames "old.jpg" directory))
                 (new-file (merge-pathnames "new.jpg" directory)))
             (with-open-file (stream old-file :direction :output)
               (write-line "old" stream))
             (with-open-file (stream new-file :direction :output)
               (write-line "new" stream))
             (sb-posix:utime (namestring old-file) 0 0)
             (orfeus/gui::evict-stale-previews directory)
             (check (null (probe-file old-file))
                    "Eviction kept an ancient preview")
             (check (probe-file new-file)
                    "Eviction deleted a fresh preview")))
      (uiop:delete-directory-tree directory :validate t
                                            :if-does-not-exist :ignore))))

(defun test-preview-status-percent ()
  (let* ((settings (orfeus:make-processing-settings
                    :lut-path #P"look.cube" :lut-strength 1.0))
         (project (orfeus:make-project :output-directory #P"exports/"
                                       :defaults settings))
         (model (orfeus/gui:make-gui-model :project project))
         (text (orfeus/gui::preview-status-text model)))
    (check (search "look.cube (100%)" text)
           "Preview status did not use one literal percent sign")
    (check (null (search "100%%" text))
           "Preview status contains a C-style doubled percent sign")
    (check (search (format nil "NR: edge-aware ~D%"
                           (round (* 100 (orfeus::processing-settings-noise-reduction
                                          settings))))
                   text)
           "Preview status does not name the denoiser that ran")
    ;; The two denoisers stack rather than one disabling the other, so the
    ;; status names both when both are actually active (the default
    ;; edge-aware amount, 0.45, is still in effect here alongside neural).
    (let* ((neural (orfeus:make-processing-settings
                    :neural-noise-reduction 0.5))
           (project (orfeus:make-project :output-directory #P"exports/"
                                         :defaults neural))
           (text (orfeus/gui::preview-status-text
                  (orfeus/gui:make-gui-model :project project))))
      (check (search "NR: edge-aware 45% + neural 50%" text)
             "Preview status does not report both active denoisers"))
    ;; With edge-aware explicitly off, only neural shows.
    (let* ((neural-only (orfeus:make-processing-settings
                         :noise-reduction 0.0 :neural-noise-reduction 0.5))
           (project (orfeus:make-project :output-directory #P"exports/"
                                         :defaults neural-only))
           (text (orfeus/gui::preview-status-text
                  (orfeus/gui:make-gui-model :project project))))
      (check (search "NR: neural 50%" text)
             "Preview status does not report the neural denoiser")
      (check (null (search "edge-aware" text))
             "Preview status reports a denoiser that did not run"))))

(defun test-preview-priority-order ()
  (check (equal '(0 1 2 3 4)
                (orfeus/gui::preview-priority-indices 5 0))
         "Preview priority omitted photos at the project start")
  (check (equal '(2 1 3 0 4)
                (orfeus/gui::preview-priority-indices 5 2))
         "Preview priority is not selected-first and distance-ordered")
  (check (equal '(4 3 2 1 0)
                (orfeus/gui::preview-priority-indices 5 4))
         "Preview priority omitted photos at the project end")
  (check (null (orfeus/gui::preview-priority-indices 0 0))
         "Empty project produced preview work"))

(defun test-thumbnail-hit-testing ()
  (dolist (case '((0 0 104 0)
                  (103 0 104 0)
                  (104 0 104 1)
                  (207 0 104 1)
                  (0 104 104 1)))
    (destructuring-bind (event-y scroll row-height expected) case
      (check (= expected
                (orfeus/gui::thumbnail-row-at event-y scroll row-height))
             "Thumbnail hit test selected the wrong row for ~S" case))))

(defun test-thumbnail-multi-selection ()
  (check (>= orfeus/gui::*left-sidebar-min-width* 240)
         "Photo sidebar is too narrow for selection controls")
  (check (orfeus/gui::thumbnail-toggle-hit-p 220 240)
         "Visible photo checkbox was not clickable")
  (check (not (orfeus/gui::thumbnail-toggle-hit-p 180 240))
         "Photo row body was mistaken for its checkbox")
  (check (= 218 (orfeus/gui::thumbnail-checkbox-x 0 240))
         "Photo checkbox geometry did not remain numeric and right-aligned")
  (multiple-value-bind (selection anchor)
      (orfeus/gui::thumbnail-selection-after-click '(1 4) 2 1 0)
    (check (equal '(2) selection) "Plain thumbnail click did not replace selection")
    (check (= 2 anchor) "Plain thumbnail click did not move the anchor"))
  (multiple-value-bind (selection anchor)
      (orfeus/gui::thumbnail-selection-after-click
       '(1 4) 2 1 orfeus/gui::+thumbnail-control-mask+)
    (check (equal '(2 1 4) selection) "Control-click did not add a thumbnail")
    (check (= 2 anchor) "Control-click did not move the anchor"))
  (multiple-value-bind (selection anchor)
      (orfeus/gui::thumbnail-selection-after-click
       '(1 2 4) 2 1 orfeus/gui::+thumbnail-control-mask+)
    (check (equal '(1 4) selection) "Control-click did not remove a thumbnail")
    (check (= 2 anchor) "Control-click removal did not move the anchor"))
  (multiple-value-bind (selection anchor)
      (orfeus/gui::thumbnail-selection-after-click
       '(1 4) 5 2 orfeus/gui::+thumbnail-shift-mask+)
    (check (equal '(2 3 4 5) selection) "Shift-click did not select an inclusive range")
    (check (= 2 anchor) "Shift-click did not preserve the anchor"))
  (check (equal '(1 4) (orfeus/gui::thumbnail-context-selection '(1 4) 4))
         "Right-clicking a selected thumbnail did not preserve the selection")
  (check (equal '(3) (orfeus/gui::thumbnail-context-selection '(1 4) 3))
         "Right-clicking an unselected thumbnail did not select only that row")
  (check (equal '(:export :apply-still :reset-edits :copy-paths :unfold :divider
                  :select-all :intern :remove)
                (loop for index below
                      (length (orfeus/gui::thumbnail-context-menu-items))
                      collect (orfeus/gui::thumbnail-context-action-at index)))
         "Photo context menu actions do not match their visible order")
  (check (null (orfeus/gui::thumbnail-context-action-at nil))
         "Dismissing the photo context menu produced an action"))

(defun test-bundled-film-lut-menu ()
  (let ((names (mapcar #'file-namestring (orfeus/gui::gui-bundled-lut-paths))))
    (check (equal names
                  ;; Sorted case-insensitively, so the Agfalike looks follow
                  ;; the Agfa stocks and the IWLTBAP ones land before Kodak.
                  '("agfa_apx_100.cube"
                    "agfa_apx_25.cube"
                    "agfa_precisa_100.cube"
                    "agfa_ultra_color_100.cube"
                    "agfa_vista_200.cube"
                    "Agfalike A.cube"
                    "Agfalike B.cube"
                    "Agfalike C.cube"
                    "Agfalike D.cube"
                    "Agfalike E.cube"
                    "Agfalike F.cube"
                    "Agfalike G.cube"
                    "Agfalike H.cube"
                    "IWLTBAP K25.cube"
                    "IWLTBAP K64.cube"
                    "IWLTBAP K99.cube"
                    "kodak_kodachrome_200.cube"
                    "kodak_kodachrome_25.cube"
                    "kodak_kodachrome_64.cube"
                    "kodak_kodachrome_64_generic.cube"
                    "Reala 500D.cube"))
           "Bundled LUT menu does not contain the pinned film set")))

(defun test-file-filter-syntax ()
  (let ((filter (orfeus/gui::fltk-file-filter "RAW photographs" "*.orf")))
    (check (char= #\Tab (char filter (length "RAW photographs")))
           "FLTK filter does not contain a real tab separator")
    (check (null (search "\\t" filter))
           "FLTK filter contains a literal backslash-t")))

(defun test-direct-open-workflow ()
  (check (eq :photo (orfeus/gui::gui-open-kind #P"photo.DNG"))
         "DNG was not classified as a photograph")
  (check (eq :project (orfeus/gui::gui-open-kind #P"project.sexp"))
         "S-expression was not classified as a project")
    (check (null (orfeus/gui::gui-open-kind #P"notes.txt"))
           "Unsupported extension was accepted")
    (dolist (name '("photo.NEF" "photo.CR3" "photo.ARW" "photo.RAF" "photo.RW2"))
      (check (eq :photo (orfeus/gui::gui-open-kind (pathname name)))
             "~A was not classified as a photograph" name))
  (let* ((inputs (list #P"/photos/one.orf" #P"/other/two.dng"))
         (project (orfeus/gui::gui-photos-project inputs))
         (jobs (orfeus:project-photos project)))
    (check (equal #P"/photos/orfeus-exports/"
                  (orfeus:project-output-directory project))
           "Direct photo output directory is not beside the first input")
    (check (equal inputs (mapcar #'orfeus:photo-job-input-path jobs))
           "Multi-photo project changed input order")
    (check (null (orfeus:processing-settings-lut-path
                  (orfeus:project-defaults project)))
           "Direct photo project started with a film LUT")))

(defun test-project-photo-mutations ()
  (let* ((first (orfeus:make-photo-job :input-path #P"/photos/one.orf"))
         (project (orfeus:make-project :output-directory #P"exports/"
                                       :photos (list first)))
         (model (orfeus/gui:make-gui-model :project project)))
    (multiple-value-bind (count first-index)
        (orfeus/gui:gui-model-add-photos
         model (list #P"/photos/one.orf" #P"/photos/two.orf" #P"/photos/three.dng"))
      (check (= count 2) "Adding photos did not skip the existing path")
      (check (= first-index 1) "First added photo index was incorrect")
      (check (= (orfeus/gui:gui-model-selected-index model) 1)
             "First added photo was not selected")
      (check (equal '(#P"/photos/one.orf" #P"/photos/two.orf" #P"/photos/three.dng")
                    (mapcar #'orfeus:photo-job-input-path
                            (orfeus:project-photos project)))
             "Adding photos changed order"))
    (check (equal '(1) (orfeus/gui:gui-model-selected-indices model))
           "First added photo was not the sole selection")
    (orfeus/gui:gui-model-set-selected-indices model '(1))
    (let ((removed (orfeus/gui:gui-model-remove-selected model)))
      (check (and (= 1 (length removed))
                  (equal #P"/photos/two.orf"
                         (orfeus:photo-job-input-path (first removed))))
             "Removing selected photo removed the wrong job")
      (check (= (orfeus/gui:gui-model-selected-index model) 1)
             "Selection was not clamped to the following photo"))
    (orfeus/gui:gui-model-set-selected-indices model '(0 1))
    (check (= 2 (length (orfeus/gui:gui-model-remove-selected model)))
           "Bulk removal did not remove every selected photo")
    (check (null (orfeus:project-photos project))
           "Removing all photos left a project entry")
    (check (= (orfeus/gui:gui-model-selected-index model) 0)
           "Empty project selection was not reset")))

(defun test-checkbox-normalization ()
  (let* ((job (orfeus:make-photo-job :input-path #P"one.orf"))
         (project (orfeus:make-project :output-directory #P"exports/"
                                       :photos (list job)))
         (model (orfeus/gui:make-gui-model :project project)))
    (orfeus/gui:gui-model-set-setting model :lens-correction-p 0)
    (check (null (getf (orfeus:photo-job-overrides job) :lens-correction-p))
           "Numeric checkbox zero was not normalized to NIL")
    (orfeus/gui:gui-model-set-setting model :lens-correction-p 1)
    (check (eq t (getf (orfeus:photo-job-overrides job) :lens-correction-p))
           "Numeric checkbox one was not normalized to T")))

(defun test-render-queue ()
  (let ((queue (orfeus/gui::make-gui-queue))
        (lock (sb-thread:make-mutex))
        (values '()))
    (unwind-protect
         (progn
           (orfeus/gui::enqueue-gui-task
            queue :export
            (lambda ()
              (sb-thread:with-mutex (lock) (push :export values))))
           (orfeus/gui::enqueue-gui-task
            queue :preview
            (lambda ()
              (sb-thread:with-mutex (lock) (push :preview values)))
            :replace-kind :preview)
           (loop repeat 100
                 until (sb-thread:with-mutex (lock) (member :export values))
                 do (sleep 0.01))
           (check (sb-thread:with-mutex (lock) (member :export values))
                  "Queue did not run export task"))
      (orfeus/gui::stop-gui-queue queue))))

(defun test-parallel-render-queue ()
  (let ((queue (orfeus/gui::make-gui-queue :workers 2))
        (release (sb-thread:make-semaphore :count 0))
        (lock (sb-thread:make-mutex))
        (started 0))
    (unwind-protect
         (progn
           (loop repeat 2
                 do (orfeus/gui::enqueue-gui-task
                     queue :preview
                     (lambda ()
                       (sb-thread:with-mutex (lock) (incf started))
                       (sb-thread:wait-on-semaphore release))))
           (loop repeat 100
                 until (sb-thread:with-mutex (lock) (= started 2))
                 do (sleep 0.01))
           (check (sb-thread:with-mutex (lock) (= started 2))
                  "Render queue did not execute two tasks concurrently"))
      (sb-thread:signal-semaphore release)
      (sb-thread:signal-semaphore release)
      (orfeus/gui::stop-gui-queue queue))))

(defun test-preview-cache-key ()
  (let* ((first (orfeus:make-processing-settings :exposure 0.0))
         (same (orfeus:make-processing-settings :exposure 0.0))
         (changed (orfeus:make-processing-settings :exposure 1.0))
         (agfa (orfeus:make-processing-settings
                :lut-path "agfa_precisa_100.cube" :lut-strength 1.0))
         (portra (orfeus:make-processing-settings
                  :lut-path "Presetpro - Portra 160.cube" :lut-strength 1.0))
         (directory #P"/tmp/")
         (key "0123456789abcdef")
         (other "fedcba9876543210"))
    (check (equal (orfeus/gui::preview-pathname directory key :after first)
                  (orfeus/gui::preview-pathname directory key :after same))
           "Equivalent preview settings did not share a cache path")
    (check (not (equal (orfeus/gui::preview-pathname directory key :after first)
                       (orfeus/gui::preview-pathname directory key :after changed)))
           "Edited preview settings reused a stale cache path")
    (check (not (equal (orfeus/gui::preview-pathname directory key :after first)
                       (orfeus/gui::preview-pathname directory key :after agfa)))
           "Adding a LUT reused the no-LUT preview cache path")
    (check (not (equal (orfeus/gui::preview-pathname directory key :after agfa)
                       (orfeus/gui::preview-pathname directory key :after portra)))
           "Distinct LUT paths reused one preview cache path")
    (check (not (equal (orfeus/gui::preview-pathname directory key :before first)
                       (orfeus/gui::preview-pathname directory key :after first)))
           "Before and After previews shared one cache path")
    (check (not (equal (orfeus/gui::preview-pathname directory key :after first)
                       (orfeus/gui::preview-pathname directory other :after first)))
           "Distinct photo content shared one preview cache path")
    (check (not (equal (orfeus/gui::preview-pathname directory key :after first
                                                       :max-width 1024)
                       (orfeus/gui::preview-pathname directory key :after first
                                                       :max-width 2048)))
           "Distinct preview dimensions shared one cache path")
    (check (= 64 (length (orfeus/gui::preview-settings-key first)))
           "Preview recipe key is not full SHA-256")))

(defun test-preview-cache-dependencies-and-permissions ()
  (let* ((directory (merge-pathnames
                     (format nil "orfeus-preview-security-~D/" (random most-positive-fixnum))
                     (uiop:temporary-directory)))
         (lut (merge-pathnames "look.cube" directory))
         (output (merge-pathnames "preview.jpg" directory))
         (coalesced (merge-pathnames "coalesced.jpg" directory))
         (raced (merge-pathnames "raced.jpg" directory))
         (session (merge-pathnames "session/" directory)))
    (ensure-directories-exist directory)
    (orfeus/gui::make-secure-preview-directory session)
    (unwind-protect
         (progn
           (orfeus/gui::protect-preview-cache-path directory #o700)
           (with-open-file (stream lut :direction :output :if-exists :supersede)
             (write-line "first LUT" stream))
           (let* ((settings (orfeus:make-processing-settings
                             :lut-path lut :lut-strength 1.0))
                  (first-key (orfeus/gui::preview-settings-key settings)))
             (with-open-file (stream lut :direction :output :if-exists :supersede)
               (write-line "replacement LUT" stream))
             (check (not (string= first-key
                                  (orfeus/gui::preview-settings-key settings)))
                    "Same-path LUT replacement reused a stale recipe key"))
           (let* ((node (orfeus:make-graph-node :id 1 :kind :exposure
                                                :params '(:exposure 1.0)
                                                :inputs '(0) :position '(10 20)))
                  (graph (orfeus:make-processing-graph :nodes (list node) :output 1))
                  (first-key (orfeus/gui::preview-settings-key graph)))
             (setf (orfeus:graph-node-position node) '(900 700)
                   (orfeus::graph-node-kind-states node)
                   '((:film :params (:lut-path "inactive.cube"
                                     :lut-strength 1.0))))
             (check (string= first-key (orfeus/gui::preview-settings-key graph))
                    "Editor-only graph state changed the render recipe key"))
           (orfeus/gui::call-with-preview-cache-fill
            output
            (lambda (temporary)
              (check (string-equal "jpg" (pathname-type temporary))
                     "Cache fill temporary lost the renderer output type")
              (with-open-file (stream temporary :direction :output
                                               :if-exists :supersede)
                (write-line "jpeg" stream))))
           (check (= #o700 (logand #o777 (sb-posix:stat-mode
                                          (sb-posix:stat (namestring directory)))))
                  "Preview cache directory is not mode 0700")
           (check (= #o600 (logand #o777 (sb-posix:stat-mode
                                          (sb-posix:stat (namestring output)))))
                  "Preview cache file is not mode 0600")
           (let* ((symbol 'orfeus/gui::protect-preview-cache-path)
                  (original (symbol-function symbol)))
             (unwind-protect
                  (progn
                    (setf (symbol-function symbol)
                          (lambda (pathname mode)
                            (declare (ignore pathname mode))
                            nil))
                    (check (not (orfeus/gui::preview-cache-hit-p output))
                           "A cache hit survived failed permission verification")
                    (check (not (probe-file output))
                           "An insecure cache hit was not removed"))
               (setf (symbol-function symbol) original)))
           (orfeus/gui::call-with-preview-cache-fill
            output
            (lambda (temporary)
              (with-open-file (stream temporary :direction :output)
                (write-line "jpeg" stream))))
           (let ((fills 0)
                 (lock (sb-thread:make-mutex)))
             (flet ((fill-cache ()
                      (orfeus/gui::call-with-preview-cache-fill
                       coalesced
                       (lambda (temporary)
                         (sb-thread:with-mutex (lock) (incf fills))
                         (sleep 0.05)
                         (with-open-file (stream temporary :direction :output)
                           (write-line "one fill" stream))))))
               (let ((first (sb-thread:make-thread #'fill-cache))
                     (second (sb-thread:make-thread #'fill-cache)))
                 (sb-thread:join-thread first)
                 (sb-thread:join-thread second)))
             (check (= 1 fills) "Concurrent preview fills were not coalesced"))
           (with-open-file (stream lut :direction :output :if-exists :supersede)
             (write-line "stable LUT" stream))
           (let* ((settings (orfeus:make-processing-settings
                             :lut-path lut :lut-strength 1.0))
                  (key (orfeus/gui::preview-settings-key settings))
                  (current-p (lambda ()
                               (string= key
                                        (orfeus/gui::preview-settings-key settings))))
                  (rejected-p nil))
             (handler-case
                 (orfeus/gui::call-with-preview-cache-fill
                  raced
                  (lambda (temporary)
                    (with-open-file (stream temporary :direction :output)
                      (write-line "rendered" stream))
                    (with-open-file (stream lut :direction :output
                                                :if-exists :supersede)
                      (write-line "changed during render" stream)))
                  :validation-function current-p)
               (error () (setf rejected-p t)))
             (check rejected-p "A LUT race published a mismatched cache entry")
             (check (not (probe-file raced))
                    "A cache entry survived failed post-render LUT validation")
             (with-open-file (stream lut :direction :output :if-exists :supersede)
               (write-line "stable again" stream))
             (setf key (orfeus/gui::preview-settings-key settings))
             (orfeus/gui::call-with-preview-cache-fill
              raced
              (lambda (temporary)
                (with-open-file (stream temporary :direction :output)
                  (write-line "rendered" stream))))
             (setf rejected-p nil)
             (handler-case
                 (orfeus/gui::materialize-preview-cache-hit
                  raced session
                  :validation-function
                  (lambda ()
                    (with-open-file (stream lut :direction :output
                                                :if-exists :supersede)
                      (write-line "changed during hit" stream))
                    (funcall current-p)))
               (error () (setf rejected-p t)))
             (check rejected-p "A LUT race materialized a mismatched cache hit")
             (check (null (uiop:directory-files session))
                    "A failed LUT hit validation retained a display copy"))
           (sb-posix:utime (namestring output) 0 0)
           (orfeus/gui::call-with-active-preview-cache-file
            output (lambda () (orfeus/gui::evict-stale-previews directory)))
           (check (probe-file output) "Eviction deleted an active cache hit"))
      (uiop:delete-directory-tree directory :validate t
                                           :if-does-not-exist :ignore))))

(defun test-preview-cache-recovery-and-generation-load ()
  (let* ((directory (merge-pathnames
                     (format nil "orfeus-preview-lock-~D/" (random most-positive-fixnum))
                     (uiop:temporary-directory)))
         (cache (merge-pathnames "hit.jpg" directory))
         (session (merge-pathnames "session/" directory))
         (lock (orfeus/gui::preview-lock-directory cache)))
    (ensure-directories-exist directory)
    (orfeus/gui::make-secure-preview-directory session)
    (unwind-protect
         (progn
           (sb-posix:mkdir (namestring lock) #o700)
           (with-open-file (stream (orfeus/gui::preview-lock-owner-pathname lock)
                                  :direction :output :if-exists :supersede)
             (write (list :pid 99999999
                          :created (get-universal-time)
                          :token "dead")
                    :stream stream))
           (let ((held (orfeus/gui::acquire-preview-lock cache :ignore-hit-p t
                                                               :timeout 1.0d0)))
             (check held "A fresh lock owned by a dead process was not reclaimed")
             (orfeus/gui::release-preview-lock held))
           (flet ((check-abandoned-lock (owner description)
                    (sb-posix:mkdir (namestring lock) #o700)
                    (when owner
                      (with-open-file
                          (stream (orfeus/gui::preview-lock-owner-pathname lock)
                                  :direction :output :if-exists :supersede)
                        (write owner :stream stream)))
                    (sb-posix:utime (namestring lock) 0 0)
                    (let* ((orfeus/gui::*preview-lock-owner-grace-seconds* 0)
                           (held (orfeus/gui::acquire-preview-lock
                                  cache :ignore-hit-p t :timeout 1.0d0)))
                      (check held "~A was not reclaimed after its grace" description)
                      (orfeus/gui::release-preview-lock held))))
             (check-abandoned-lock nil "An ownerless preview lock")
             (check-abandoned-lock '(:pid "bad" :created nil)
                                   "A malformed preview lock"))
           (with-open-file (stream cache :direction :output :if-exists :supersede)
             (write-line "jpeg" stream))
           (orfeus/gui::protect-preview-cache-path cache #o600)
           (let ((display (orfeus/gui::materialize-preview-cache-hit cache session)))
             (orfeus/gui::call-with-preview-key-lock
              cache (lambda () (delete-file cache)))
             (check (probe-file display)
                    "Materialized cache hit was lost during concurrent eviction")))
      (uiop:delete-directory-tree directory :validate t
                                            :if-does-not-exist :ignore)))
  (let ((queue (orfeus/gui::make-gui-queue))
        (release (sb-thread:make-semaphore)))
    (unwind-protect
         (progn
           (orfeus/gui::enqueue-gui-task queue :after
                                         (lambda () (sb-thread:wait-on-semaphore release))
                                         :generation 10)
           (orfeus/gui::enqueue-gui-task queue :after (lambda () nil)
                                         :generation 11)
           (sleep 0.02)
           (check (= 1 (orfeus/gui::gui-queue-load queue :generation 10))
                  "Generation progress omitted current foreground work")
           (check (= 1 (orfeus/gui::gui-queue-load queue :generation 11))
                  "Generation progress counted stale work"))
      (sb-thread:signal-semaphore release)
      (orfeus/gui::stop-gui-queue queue))))

(defun test-preview-progress-cancellation ()
  (multiple-value-bind (percent total generation)
      (orfeus/gui::preview-progress-state 2 10 8 7)
    (check (= 2 percent) "New preview generation inherited stale progress")
    (check (= 2 total) "New preview generation retained the old batch total")
    (check (= 8 generation) "New preview generation was not recorded"))
  (multiple-value-bind (percent total generation)
      (orfeus/gui::preview-progress-state 0 7 9 8)
    (declare (ignore generation))
    (check (and (zerop percent) (zerop total))
           "Cancelled preview generation did not reset progress")))

(defun test-preview-recipe-snapshot ()
  (let* ((points (list 0.0 0.0 0.33 0.25 0.66 0.75 1.0 1.0))
         (node (orfeus:make-graph-node :id 1 :kind :curves
                                      :params (list :red-points points)))
         (graph (orfeus:make-processing-graph :nodes (list node) :output 1))
         (snapshot (orfeus/gui::preview-recipe-snapshot graph))
         (snapshot-node (first (orfeus:processing-graph-nodes snapshot))))
    (setf (second points) 0.5
          (orfeus:graph-node-bypassed-p node) t)
    (check (= 0.0 (second (getf (orfeus:graph-node-params snapshot-node)
                                :red-points)))
           "Preview graph snapshot shared nested parameter storage")
    (check (not (orfeus:graph-node-bypassed-p snapshot-node))
           "Preview graph snapshot shared node state")
    (check (not (equal (orfeus/gui::preview-settings-key graph)
                       (orfeus/gui::preview-settings-key snapshot)))
           "Mutating the live graph also changed the preview snapshot"))
  (let* ((settings (orfeus:make-processing-settings :exposure 0.5))
         (snapshot (orfeus/gui::preview-recipe-snapshot settings)))
    (setf (orfeus:processing-settings-exposure settings) 1.5)
    (check (= 0.5 (orfeus:processing-settings-exposure snapshot))
           "Preview settings snapshot shared mutable state"))
  (check (orfeus/gui::crop-preview-current-p 7 7)
         "Current bypass preview generation was rejected")
  (check (not (orfeus/gui::crop-preview-current-p 8 7))
         "Stale cropped preview generation allowed crop interaction")
  (check (not (orfeus/gui::crop-preview-current-p 8 nil))
         "Missing bypass preview allowed crop interaction"))

(defun test-gallery-selection-provenance ()
  (let* ((project-preset (orfeus:make-processing-preset
                          :name "Shared" :settings
                          (orfeus:make-processing-settings :exposure 1.0)))
         (local-preset (orfeus:make-processing-preset
                        :name "Shared" :settings
                        (orfeus:make-processing-settings :exposure 2.0)))
         (project-still
           (orfeus/gui::make-project-gallery-still project-preset))
         (local-still (orfeus/gui::make-local-gallery-still local-preset))
         (stills (list project-still local-still))
         (local-key (orfeus/gui::gallery-selection-key stills 1)))
    (check (and (eq :local (first local-key))
                (equal (second local-key)
                       (second (orfeus/gui::gallery-still-key project-still))))
           "Gallery key lost same-name local provenance: ~S" local-key)
    (check (= 0 (orfeus/gui::gallery-selection-index
                 (list local-still project-still) local-key))
           "Gallery refresh did not re-find the selected local still")
    (check (null (orfeus/gui::gallery-selection-index
                  (list project-still) local-key))
           "Removed local still retargeted the same-name project still")
    (check (eq local-still
               (orfeus/gui::gallery-selected-still stills 1))
           "Visible gallery selection did not resolve to the local still")
    (let* ((job (orfeus:make-photo-job :input-path #P"target.orf"))
           (project (orfeus:make-project :output-directory #P"exports/"
                                         :photos (list job)
                                         :presets (list project-preset)))
           (model (orfeus/gui:make-gui-model :project project)))
      (orfeus/gui:gui-model-apply-preset-graph
       model (orfeus/gui::gallery-still-preset
              (orfeus/gui::gallery-selected-still stills 1)))
      (check (= 2.0 (orfeus/gui:gui-model-setting model :exposure))
             "Selected local still applied the same-name project preset"))
    (check (string= "local still"
                    (orfeus/gui::gallery-still-origin-description local-still))
           "Still status description lost provenance")
    ;; The looks shipped with Orfeus are a third origin: same name as a local
    ;; still, different key, and a whole graph to apply.
    (let ((bundled-still (orfeus/gui::make-bundled-gallery-still local-preset)))
      (check (string= "bundled still"
                      (orfeus/gui::gallery-still-origin-description bundled-still))
             "Bundled still description lost provenance")
      (check (not (equal (orfeus/gui::gallery-still-key bundled-still)
                         (orfeus/gui::gallery-still-key local-still)))
             "Bundled still shares its key with a same-name local still"))
    (let ((looks (orfeus:bundled-still-list)))
      (check (= 9 (length looks))
             "Expected nine bundled looks, found ~D" (length looks))
      (check (every (lambda (preset)
                      (find :film
                            (orfeus:processing-graph-nodes
                             (orfeus/gui::gui-model-preset-graph preset))
                            :key #'orfeus:graph-node-kind))
                    looks)
             "A bundled look has no film node to apply"))))

(defun test-empty-graph-editor-geometry ()
  (check (>= orfeus/gui::*inspector-min-height* 378)
         "Minimum inspector height clips the Curves reset control")
  (let ((unplaced (orfeus:make-graph-node :id 1 :kind :optics))
        (placed (orfeus:make-graph-node :id 2 :kind :exposure
                                        :position '(31.0 97.0))))
    (orfeus/gui::ensure-graph-node-positions (list unplaced placed))
    (check (equal (list 18.0
                        (float (+ 6 orfeus/gui::*graph-row-pitch*) 1.0))
                  (orfeus:graph-node-position unplaced))
           "Default graph node position was not assigned before dragging")
    (check (equal '(31.0 97.0) (orfeus:graph-node-position placed))
           "Existing dragged graph node position was replaced"))
  (let* ((job (orfeus:make-photo-job :input-path #P"legacy-flat.orf"))
         (project (orfeus:make-project :output-directory #P"exports/"
                                       :photos (list job)))
         (model (orfeus/gui:make-gui-model :project project))
         (node (orfeus/gui::graph-node-for-edit model 0)))
    (check node "Flat photo did not materialize a graph node for dragging")
    (check (orfeus:graph-node-position node)
           "Materialized graph node still had no drag position")
    (check (member node
                   (orfeus:processing-graph-nodes
                    (orfeus:photo-job-graph job)))
           "Positioned drag node did not belong to the stored graph"))
  (multiple-value-bind (x y width height)
      (orfeus/gui::graph-output-box-position '())
    (check (equal (list 18
                        (+ 34 orfeus/gui::*graph-well-height*)
                        orfeus/gui::*graph-node-width*
                        orfeus/gui::*graph-well-height*)
                  (list x y width height))
           "Empty graph OUT geometry failed: ~S"
           (list x y width height)))
  (let ((node (orfeus:make-graph-node :id 1 :kind :exposure
                                      :position '(30.0 70.0))))
    (multiple-value-bind (x y width height)
        (orfeus/gui::graph-output-box-position (list node))
      (declare (ignore x width height))
      (check (= (+ 70 orfeus/gui::*graph-node-height* 28) y)
             "Populated graph OUT geometry was ~D" y))))

(defun test-discard-pending-tasks ()
  (let ((queue (orfeus/gui::make-gui-queue))
        (ran-p nil))
    (unwind-protect
         (progn
           (orfeus/gui::enqueue-gui-task queue :blocker (lambda () (sleep 0.1)))
           (orfeus/gui::enqueue-gui-task queue :background
                                         (lambda () (setf ran-p t)))
           (orfeus/gui::discard-gui-tasks queue :background)
           (sleep 0.2)
           (check (not ran-p) "Discarded background task still ran"))
      (orfeus/gui::stop-gui-queue queue))))

(defun test-graph-view-signature ()
  ;; The signature drives the poll repaint, so it must change whenever the
  ;; editor should show something different: the reported bug was an added
  ;; photograph leaving "Open a photograph to grade" on screen.
  (let* ((first-job (orfeus:make-photo-job :input-path #P"one.orf"))
         (second-job (orfeus:make-photo-job :input-path #P"two.orf"))
         (graph (orfeus:default-processing-graph))
         (node (first (orfeus:processing-graph-nodes graph)))
         (empty (orfeus/gui::graph-view-signature nil nil nil))
         (opened (orfeus/gui::graph-view-signature first-job nil nil)))
    (check (not (equal empty opened))
           "Opening a photograph did not change the graph view signature")
    (check (equal opened (orfeus/gui::graph-view-signature first-job nil nil))
           "An unchanged graph view produced a different signature")
    (check (not (equal opened
                       (orfeus/gui::graph-view-signature second-job nil nil)))
           "Switching photographs did not change the signature")
    (let ((flat (orfeus/gui::graph-view-signature first-job nil nil))
          (graded (orfeus/gui::graph-view-signature first-job graph nil)))
      (check (not (equal flat graded))
             "Converting a photograph to a graph did not change the signature")
      (check (not (equal graded
                         (orfeus/gui::graph-view-signature first-job graph
                                                           node)))
             "Selecting a node did not change the signature")
      (orfeus:graph-insert-node graph (orfeus:processing-graph-output graph)
                                :exposure :params '(:exposure 1.0))
      (check (not (equal graded
                         (orfeus/gui::graph-view-signature first-job graph
                                                           nil)))
             "Adding a node did not change the signature"))))

(defun test-lightfast-root-layout-and-export-validation ()
  (let* ((layout (orfeus/gui::make-root-layout
                  :menu :toolbar :main :progress :status))
         (placements
           (lightfast:compute-layout layout
                                     (lightfast:make-rect :width 1000
                                                          :height 800)))
         (rect (lambda (target)
                 (lightfast:layout-placement-rect
                  (find target placements
                        :key #'lightfast:layout-placement-target)))))
    (flet ((check-rect (target x y width height)
             (let ((held (funcall rect target)))
               (check (equal (list x y width height)
                             (list (lightfast:rect-x held)
                                   (lightfast:rect-y held)
                                   (lightfast:rect-width held)
                                   (lightfast:rect-height held)))
                      "Root layout placed ~S at ~S" target held))))
      (check-rect :menu 0 0 1000 24)
      (check-rect :toolbar 0 24 1000 40)
      (check-rect :main 0 64 1000 708)
      (check-rect :progress 0 772 180 28)
      (check-rect :status 180 772 820 28)))
  (check (= 92 (orfeus/gui::parse-export-integer-value "" "Quality" 92 1 100))
         "Blank export value did not use its fallback")
  (check (= 85 (orfeus/gui::parse-export-integer-value "85" "Quality" 92 1 100))
         "Valid export value did not parse")
  (dolist (text '("85px" "-1" "101"))
    (check (handler-case
               (progn
                 (orfeus/gui::parse-export-integer-value text "Quality" 92 1 100)
                 nil)
             (error () t))
           "Invalid export value ~S was accepted" text))
  (let* ((settings (orfeus:make-export-settings
                    :jpeg-quality 91
                    :max-width 2048
                    :max-height 1536
                    :preserve-metadata-p t
                    :timestamp-filenames-p nil))
         (project (orfeus:make-project :output-directory #P"old/"
                                       :export-settings settings)))
    (check (handler-case
               (progn
                 (orfeus/gui::update-project-export-settings
                  project "new" :tiff "85px" "4096" "3072" nil t)
                 nil)
             (error () t))
           "Invalid export settings update did not signal")
    (check (equal #P"old/" (orfeus:project-output-directory project))
           "Invalid export settings update changed the destination")
    (check (and (= 91 (orfeus:export-settings-jpeg-quality settings))
                (= 2048 (orfeus:export-settings-max-width settings))
                (= 1536 (orfeus:export-settings-max-height settings))
                (eq :jpeg (orfeus:export-settings-format settings))
                (orfeus:export-settings-preserve-metadata-p settings)
                (not (orfeus:export-settings-timestamp-filenames-p settings)))
           "Invalid export settings update partially mutated settings")
    (orfeus/gui::update-project-export-settings
     project "new" :tiff "85" "4096" "0" nil t)
    (check (equal #P"new/" (orfeus:project-output-directory project))
           "Valid export settings update did not change the destination")
    (check (and (= 85 (orfeus:export-settings-jpeg-quality settings))
                (= 4096 (orfeus:export-settings-max-width settings))
                (null (orfeus:export-settings-max-height settings))
                (eq :tiff (orfeus:export-settings-format settings))
                (not (orfeus:export-settings-preserve-metadata-p settings))
                (orfeus:export-settings-timestamp-filenames-p settings))
           "Valid export settings update did not commit every field")
    (check (string= "tif" (orfeus:export-format-extension :tiff))
           "TIFF export format named the wrong extension")
    (check (and (eq :tiff (orfeus/gui::export-format-from-caption "16-bit TIFF"))
                (eq :jpeg (orfeus/gui::export-format-from-caption "nonsense"))
                (string= "16-bit TIFF"
                         (orfeus/gui::export-format-caption :tiff)))
           "Export format captions did not round-trip"))
  ;; The tone bands are laid out by Lightfast's flex engine rather than by
  ;; hand-computed columns, so assert the geometry it produces: seven equal
  ;; columns, each with a fixed-width slider centred between caption and value.
  (let* ((bands (loop for index below 7
                      collect (orfeus/gui::tone-band-layout
                               (list :label index)
                               (list :slider index)
                               (list :input index))))
         (placements (lightfast:compute-layout
                      (orfeus/gui::tone-bands-layout bands)
                      (lightfast:make-rect :x 14 :y 92
                                           :width 306 :height 300)))
         (rect (lambda (role index)
                 (loop for placement in placements
                       when (equal (list role index)
                                   (lightfast:layout-placement-target placement))
                         return (lightfast:layout-placement-rect placement))))
         (labels* (loop for index below 7 collect (funcall rect :label index)))
         (sliders (loop for index below 7 collect (funcall rect :slider index)))
         (inputs (loop for index below 7 collect (funcall rect :input index))))
    (check (notany #'null (append labels* sliders inputs))
           "Tone band layout did not place every widget")
    ;; Leftover pixels are spread one per column rather than dropped, so equal
    ;; columns may differ by one.
    (let ((widths (mapcar #'lightfast:rect-width labels*)))
      (check (<= (- (reduce #'max widths) (reduce #'min widths)) 1)
             "Tone band columns came out unequal"))
    (check (every (lambda (slider)
                    (= orfeus/gui::*tone-slider-width*
                       (lightfast:rect-width slider)))
                  sliders)
           "Tone band slider stretched instead of keeping its width")
    (check (every (lambda (slider caption)
                    (= (- (lightfast:rect-x slider) (lightfast:rect-x caption))
                       (floor (- (lightfast:rect-width caption)
                                 orfeus/gui::*tone-slider-width*)
                              2)))
                  sliders labels*)
           "Tone band slider was not centred in its column")
    (check (every (lambda (caption slider value)
                    (and (<= (+ (lightfast:rect-y caption)
                                (lightfast:rect-height caption))
                             (lightfast:rect-y slider))
                         (<= (+ (lightfast:rect-y slider)
                                (lightfast:rect-height slider))
                             (lightfast:rect-y value))))
                  labels* sliders inputs)
           "Tone band rows overlapped one another")
    (check (loop for (first second) on labels*
                 always (or (null second)
                            (<= (+ (lightfast:rect-x first)
                                   (lightfast:rect-width first))
                                (lightfast:rect-x second))))
           "Tone band columns overlapped one another")
    ;; Every column together must still fit the rectangle it was given.
    (check (<= (+ (lightfast:rect-x (car (last labels*)))
                  (lightfast:rect-width (car (last labels*))))
               320)
           "Tone bands overflowed the panel they were laid out in"))
  (check (orfeus/gui::gallery-generation-event-current-p
          '(:still-error 4 "failed") 4)
         "Current still error was rejected")
  (check (not (orfeus/gui::gallery-generation-event-current-p
               '(:still-error 3 "stale") 4))
         "Stale still error was accepted"))

(defun test-session-settings-and-recent-projects ()
  ;; What a session leaves for the next: validated on the way in, capped.
  (let ((pathname (format nil "/tmp/orfeus-session-~D-~D.sexp"
                          (get-universal-time) (random 100000))))
    (check (orfeus/gui::session-write-settings
            (list :project-directory "/photos/2026/" :junk 1
                  :recent-projects (loop for index below 12
                                         collect (format nil "/p~D/project.sexp" index)))
            pathname)
           "Session settings did not write")
    (let ((read (orfeus/gui::session-read-settings pathname)))
      (check (equal "/photos/2026/" (getf read :project-directory))
             "The project folder did not come back")
      (check (= orfeus/gui::*recent-project-limit* (length (getf read :recent-projects)))
             "Recent projects were not capped")
      (check (null (getf read :junk)) "An unknown setting came back"))
    (delete-file pathname))
  (check (null (orfeus/gui::session-read-settings "/nonexistent/orfeus-session.sexp"))
         "A missing file did not read as nothing")
  ;; A project opened again moves to the front; the list never outgrows the menu.
  (check (equal '("/b/project.sexp" "/a/project.sexp" "/c/project.sexp")
                (orfeus/gui::session-remember-project
                 '("/a/project.sexp" "/b/project.sexp" "/c/project.sexp")
                 #P"/b/project.sexp"))
         "A reopened project did not move to the front")
  (check (= orfeus/gui::*recent-project-limit*
            (length (orfeus/gui::session-remember-project
                     (loop for index below 20 collect (format nil "/p~D.sexp" index))
                     "/new.sexp")))
         "Remembering did not cap the list")
  ;; Projects whose files are gone drop out; present ones stay.
  (let ((present (format nil "/tmp/orfeus-session-present-~D.sexp" (random 100000))))
    (with-open-file (stream present :direction :output :if-exists :supersede)
      (write-line "()" stream))
    (check (equal (list present)
                  (orfeus/gui::session-existing-projects
                   (list "/nowhere/gone.sexp" present)))
           "A missing project was kept or a present one dropped")
    (delete-file present))
  ;; The menu line: folder and file, numbered, FLTK's mnemonic marker doubled.
  (check (string= "&3 fotecky/project.sexp"
                  (orfeus/gui::recent-project-label 3 "/root/project/fotecky/project.sexp"))
         "The label did not name the folder and file")
  (check (string= "&1 a&&b/x.sexp"
                  (orfeus/gui::recent-project-label 1 "/home/a&b/x.sexp"))
         "The mnemonic marker in a name was not doubled"))

(defun run-tests ()
  (test-lightfast-root-layout-and-export-validation)
  (test-model-settings)
  (test-photo-graded-p)
  (test-lens-profile-setting-reaches-the-optics-node)
  (test-cursor-walks-past-a-marked-selection)
  (test-photographs-sort-and-keep-their-places)
  (test-a-turned-crop-stays-inside-the-frame)
  (test-crop-sizing-keeps-the-crop-level-correct)
  (test-the-picker-decides-without-a-window)
  (test-picker-scopes-capture-dates-and-does-not-re-ask)
  (test-session-settings-and-recent-projects)
  (test-display-copies-are-let-go-when-nothing-shows-them)
  (test-stale-session-directories-are-swept)
  (test-hdr-frames-are-seeded-once)
  (test-modified-flag)
  (test-undo-history)
  (test-undo-after-a-removal-keeps-the-project-and-its-survivors)
  (test-dust-goes-in-front-of-the-negative)
  (test-a-fresh-film-node-starts-at-full-lut-strength)
  (test-a-node-resets-to-its-defaults)
  (test-brackets-fold-unfold-and-undo)
  (test-one-to-one-waits-for-the-native-frame)
  (test-graph-node-placement)
  (test-thumbnail-context-menu)
  (test-node-adds-land-where-they-are-legal)
  (test-retyping-moves-a-node-into-its-domain)
  (test-node-body-tiers)
  (test-crop-aspect-and-default)
  (test-viewport-render-bound)
  (test-draft-preview-covers-the-view)
  (test-crop-rect-follows-downstream-geometry)
  (test-eyedropper-reverses-graph-geometry)
  (test-export-filename-overrides-the-automatic-name)
  (test-curve-spline-shapes)
  (test-preset-bulk-application)
  (test-grade-workflow)
  (test-node-graph-model)
  (test-output-path-semantics)
  (test-preview-job-identity)
  (test-preview-directory)
  (test-preview-status-percent)
  (test-preview-priority-order)
  (test-thumbnail-hit-testing)
  (test-thumbnail-multi-selection)
  (test-graph-view-signature)
  (test-bundled-film-lut-menu)
  (test-file-filter-syntax)
  (test-direct-open-workflow)
  (test-project-photo-mutations)
  (test-checkbox-normalization)
  (test-render-queue)
  (test-parallel-render-queue)
  (test-preview-cache-key)
  (test-preview-cache-dependencies-and-permissions)
  (test-preview-cache-recovery-and-generation-load)
  (test-preview-progress-cancellation)
  (test-preview-recipe-snapshot)
  (test-gallery-selection-provenance)
  (test-empty-graph-editor-geometry)
  (test-discard-pending-tasks)
  t)
