(in-package #:orfeus/tests)

(defun project-deep-copy-is-independent-p ()
  "A deep project copy must share no structure an edit could reach."
  (let* ((graph (orfeus:default-processing-graph))
         (job (orfeus:make-photo-job :input-path #P"one.orf"
                                     :overrides '(:exposure 1.0)
                                     :disabled-stages '(:film)
                                     :graph graph))
         (preset (orfeus:make-processing-preset
                  :name "look"
                  :settings (orfeus:make-processing-settings :exposure 0.5)
                  :disabled-stages '(:optics)
                  :graph (orfeus:graph-copy graph)))
         (project (orfeus:make-project :output-directory #P"exports/"
                                       :defaults (orfeus:make-processing-settings
                                                  :exposure 2.0)
                                       :presets (list preset)
                                       :photos (list job)))
         (copy (orfeus:copy-project-deep project)))
    ;; Mutate every mutable place in the original.
    (setf (orfeus:photo-job-overrides job) '(:exposure 9.0)
          (orfeus:photo-job-disabled-stages job) '()
          (orfeus:processing-settings-exposure (orfeus:project-defaults project)) 9.0
          (orfeus:processing-preset-disabled-stages preset) '()
          (orfeus:processing-settings-exposure
           (orfeus:processing-preset-settings preset)) 9.0)
    (dolist (node (orfeus:processing-graph-nodes graph))
      (setf (orfeus:graph-node-bypassed-p node) t))
    (let ((copied-job (first (orfeus:project-photos copy)))
          (copied-preset (first (orfeus:project-presets copy))))
      (and (equal '(:exposure 1.0) (orfeus:photo-job-overrides copied-job))
           (equal '(:film) (orfeus:photo-job-disabled-stages copied-job))
           (= 2.0 (orfeus:processing-settings-exposure
                   (orfeus:project-defaults copy)))
           (equal '(:optics) (orfeus:processing-preset-disabled-stages
                              copied-preset))
           (= 0.5 (orfeus:processing-settings-exposure
                   (orfeus:processing-preset-settings copied-preset)))
           (notany #'orfeus:graph-node-bypassed-p
                   (orfeus:processing-graph-nodes
                    (orfeus:photo-job-graph copied-job)))
           (notany #'orfeus:graph-node-bypassed-p
                   (orfeus:processing-graph-nodes
                    (orfeus:processing-preset-graph copied-preset)))))))

(defun photo-job-with-camera-crop-inserts-a-crop-node-p ()
  "PHOTO-JOB-WITH-CAMERA-CROP must append a :CROP node carrying the given
rectangle to the default graph and make it the graph's own output, and must
leave a photo job with a plain, ungraphed default pipeline when there is no
camera crop to apply."
  (let* ((cropped (orfeus:photo-job-with-camera-crop
                   #P"one.orf" (list 0.125d0 0.0d0 0.75d0 1.0d0)))
         (graph (orfeus:photo-job-graph cropped))
         (crop-node (and graph
                         (find :crop (orfeus:processing-graph-nodes graph)
                               :key #'orfeus:graph-node-kind)))
         (uncropped (orfeus:photo-job-with-camera-crop #P"two.orf" nil)))
    (and graph
         crop-node
         (eql (orfeus:processing-graph-output graph)
              (orfeus:graph-node-id crop-node))
         (equal (list :left 0.125d0 :top 0.0d0 :width 0.75d0 :height 1.0d0
                      :angle 0.0)
                (orfeus:graph-node-params crop-node))
         (null (orfeus:photo-job-graph uncropped)))))

(defun project-render-batches-in-order-p ()
  "PROJECT-RENDER must report completions and failures in project order.

Every photograph here is missing, so each render fails: that exercises ordering,
the failure list, and both ON-ERROR modes without needing real RAW files."
  (let* ((photos (loop for index below 7
                       collect (orfeus:make-photo-job
                                :input-path (make-pathname
                                             :name (format nil "absent-~D" index)
                                             :type "orf"))))
         (project (orfeus:make-project
                   :output-directory (merge-pathnames
                                      "orfeus-render-order/"
                                      (uiop:temporary-directory))
                   :photos photos))
         (seen '()))
    (multiple-value-bind (completed failures)
        (orfeus:project-render project :on-error :continue
                                       :progress-callback
                                       (lambda (index total photo output)
                                         (declare (ignore total output))
                                         (push (cons index photo) seen)))
      (and (null completed)
           ;; Every photograph attempted exactly once, and reported in order.
           (= (length photos) (length failures))
           (equal photos (mapcar #'car failures))
           (= (length photos) (length seen))
           (equal (loop for index from 1 to (length photos) collect index)
                  (sort (mapcar #'car seen) #'<))
           ;; Aborting still signals, and never reports a completion.
           (handler-case
               (progn (orfeus:project-render project :on-error :abort) nil)
             (error () t))
           ))))

(defun interned-raw-store-behaves-p ()
  "Interning must be idempotent, collision-safe, atomic, and repoint the job."
  (let* ((root (merge-pathnames "orfeus-intern-check/" (uiop:temporary-directory)))
         (store (merge-pathnames "store/" root))
         (first-card (merge-pathnames "card-a/_6040106.ORF" root))
         (second-card (merge-pathnames "card-b/_6040106.ORF" root)))
    (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore)
    (dolist (path (list first-card second-card))
      (ensure-directories-exist path))
    (ensure-directories-exist store)
    (with-open-file (stream first-card :direction :output)
      (write-string "one" stream))
    (with-open-file (stream second-card :direction :output)
      (write-string "another" stream))
    (unwind-protect
         (let ((first-interned (orfeus:intern-raw-file first-card
                                                       :directory store))
               (second-interned (orfeus:intern-raw-file second-card
                                                        :directory store)))
           (and
            ;; Two cards hold the same filename and different photographs.
            (not (equal first-interned second-interned))
            (orfeus:photo-interned-p first-interned :directory store)
            (not (orfeus:photo-interned-p first-card :directory store))
            ;; Interning twice, or interning what is already interned, copies
            ;; nothing further.
            (equal first-interned
                   (orfeus:intern-raw-file first-card :directory store))
            (equal first-interned
                   (orfeus:intern-raw-file first-interned :directory store))
            (string= "one" (with-open-file (stream first-interned)
                             (read-line stream)))
            ;; The atomic rename must leave nothing behind.
            (null (remove-if-not
                   (lambda (path) (equal "tmp" (pathname-type path)))
                   (directory (merge-pathnames "*.*" store))))
            ;; A job follows its copy, which is the whole point.
            (let ((job (orfeus:make-photo-job :input-path second-card)))
              (orfeus:intern-photo-job job :directory store)
              (and (orfeus:photo-interned-p (orfeus:photo-job-input-path job)
                                            :directory store)
                   (equal second-interned (orfeus:photo-job-input-path job))))
            ;; A photograph that is not there cannot be interned.
            (handler-case
                (progn (orfeus:intern-raw-file
                        (merge-pathnames "absent.ORF" root) :directory store)
                       nil)
              (error () t))))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))))

(defun test-temporary-pathname (suffix)
  (merge-pathnames
   (format nil "orfeus-test-~D-~D.~A"
           (get-universal-time) (random most-positive-fixnum) suffix)
   #P"/tmp/"))

(defun project-test-value ()
  (make-project
   :output-directory #P"exports/"
   :defaults (make-processing-settings :exposure 0.75 :grain-amount 0.12
                                       :tone-shadows 0.6 :tone-highlights -0.4
                                       :lens-correction-strength 0.65)
   :photos (list (make-photo-job
                  :input-path #P"input/example.orf"
                  :overrides '(:exposure -0.25 :lut-strength 0.8)))))

(defun project-round-trip-p ()
  (let* ((original (project-test-value))
         (decoded (sexp->project (project->sexp original))))
    (and (= 4 (second (project->sexp original)))
         (= 0.75 (processing-settings-exposure
                  (project-defaults decoded)))
         (= 0.65 (processing-settings-lens-correction-strength
                  (project-defaults decoded)))
         (= 0.6 (orfeus:processing-settings-tone-shadows
                 (project-defaults decoded)))
         (= -0.4 (orfeus:processing-settings-tone-highlights
                  (project-defaults decoded)))
         (= 1 (length (project-photos decoded)))
         (equal '(:exposure -0.25 :lut-strength 0.8)
                (photo-job-overrides (first (project-photos decoded)))))))

(defun export-settings-round-trip-p ()
  (let* ((project (make-project
                   :output-directory #P"exports/"
                   :export-settings (make-export-settings
                                     :jpeg-quality 84
                                     :max-width 2400
                                     :max-height 1600
                                     :preserve-metadata-p nil)))
         (decoded (sexp->project (project->sexp project)))
         (settings (project-export-settings decoded)))
    (and (= 84 (export-settings-jpeg-quality settings))
         (= 2400 (export-settings-max-width settings))
         (= 1600 (export-settings-max-height settings))
         (null (export-settings-preserve-metadata-p settings)))))

(defun avif-export-format-round-trips-p ()
  (let* ((project (make-project
                   :output-directory #P"exports/"
                   :export-settings (make-export-settings :format :avif)))
         (decoded (sexp->project (project->sexp project))))
    (and (eq :avif (export-settings-format (project-export-settings decoded)))
         (string= "avif" (export-format-extension :avif))
         (eq :avif (orfeus::render-output-format #P"/tmp/frame.avif"))
         (handler-case
             (progn (orfeus::sexp->export-settings '(:format :tga)) nil)
           (invalid-project-data () t)))))

(defun webp-export-format-round-trips-p ()
  (let* ((project (make-project
                   :output-directory #P"exports/"
                   :export-settings (make-export-settings :format :webp)))
         (decoded (sexp->project (project->sexp project))))
    (and (eq :webp (export-settings-format (project-export-settings decoded)))
         (string= "webp" (export-format-extension :webp))
         (eq :webp (orfeus::render-output-format #P"/tmp/frame.webp")))))

(defun demosaic-choice-round-trips-p ()
  (let* ((settings (make-processing-settings
                    :demosaic :ppg
                    :lens-correction-p nil
                    :chromatic-aberration-correction-p nil))
         (graph (settings->graph settings))
         (optics (find :optics (processing-graph-nodes graph)
                       :key #'graph-node-kind))
         (project (make-project :output-directory #P"exports/"
                                :defaults settings))
         (decoded (sexp->project (project->sexp project))))
    (and (eq :rcd (processing-settings-demosaic (make-processing-settings)))
         ;; A graph that does not say, or has no optics node, develops by the
         ;; default method.
         (eq :rcd (nth-value 2 (orfeus::graph-optics-overrides
                                (default-processing-graph))))
         (eq :rcd (nth-value 2 (orfeus::graph-optics-overrides
                                (make-processing-graph))))
         ;; Asking for the other method is reason enough for an optics node.
         optics
         (eq :ppg (getf (graph-node-params optics) :demosaic))
         (eq :ppg (nth-value 2 (orfeus::graph-optics-overrides graph)))
         (eq :ppg (processing-settings-demosaic (project-defaults decoded)))
         (= 2 (orfeus::frame-flags nil :rcd nil))
         (= 3 (orfeus::frame-flags t :rcd nil))
         (= 0 (orfeus::frame-flags nil :ppg nil))
         ;; Durable by default, and clear when a caller says the write is
         ;; disposable -- a preview-cache entry, not a photograph to lose.
         (= 6 (orfeus::frame-flags nil :rcd))
         (= 4 (orfeus::frame-flags nil :ppg))
         (not (orfeus::processing-value-valid-p :demosaic :amaze))
         (handler-case
             (progn
               (sexp->project
                (project->sexp
                 (make-project :output-directory #P"exports/"
                               :defaults (make-processing-settings
                                          :demosaic :amaze))))
               nil)
           (invalid-project-data () t)))))

(defun processing-presets-round-trip-p ()
  (let* ((project
           (make-project
            :output-directory #P"exports/"
            :presets (list (make-processing-preset
                            :name "Night"
                            :settings (make-processing-settings
                                       :exposure 1.25
                                       :noise-reduction 0.8)
                            :disabled-stages '(:film)))))
         (decoded (sexp->project (project->sexp project)))
         (preset (first (project-presets decoded))))
    (and (= 1 (length (project-presets decoded)))
         (string= "Night" (processing-preset-name preset))
         (= 1.25 (processing-settings-exposure
                  (processing-preset-settings preset)))
         (equal '(:film) (processing-preset-disabled-stages preset)))))

(defun neural-noise-reduction-round-trip-p ()
  (let* ((project
           (make-project
            :output-directory #P"exports/"
            :defaults (make-processing-settings :neural-noise-reduction 0.4)
            :photos (list (make-photo-job
                           :input-path #P"input/example.orf"
                           :overrides '(:neural-noise-reduction 0.9)))))
         (decoded (sexp->project (project->sexp project)))
         (effective (processing-settings-with-overrides
                     (project-defaults decoded)
                     (photo-job-overrides (first (project-photos decoded))))))
    (and (= 0.4 (processing-settings-neural-noise-reduction
                 (project-defaults decoded)))
         (= 0.9 (processing-settings-neural-noise-reduction effective))
         (handler-case
             (progn (sexp->processing-settings '(:neural-noise-reduction 1.5))
                    nil)
           (invalid-project-data () t))
         (= 0.0 (processing-settings-neural-noise-reduction
                 (make-processing-settings))))))

(defun grade-stages-partition-setting-keys-p ()
  (let ((stage-keys (loop for stage in (grade-stages)
                          append (grade-stage-keys stage)))
        (identity-keys (loop for (key nil) on orfeus::*stage-identity-plist*
                             by #'cddr collect key)))
    (and (null (set-difference stage-keys orfeus::*processing-setting-keys*))
         (null (set-difference orfeus::*processing-setting-keys* stage-keys))
         (= (length stage-keys) (length (remove-duplicates stage-keys)))
         (null (set-exclusive-or stage-keys identity-keys)))))

(defun stage-bypass-renders-identity-p ()
  (let* ((project
           (make-project
            :output-directory #P"exports/"
            :photos (list (make-photo-job
                           :input-path #P"input/example.orf"
                           :overrides '(:exposure 1.5 :noise-reduction 0.8
                                        :lut-path "film.cube" :lut-strength 1.0)
                           :disabled-stages '(:exposure :film)))))
         (photo (first (project-photos project)))
         (rendered (photo-render-settings project photo)))
    (and (= 0.0 (processing-settings-exposure rendered))
         (null (processing-settings-lut-path rendered))
         (= 0.0 (processing-settings-lut-strength rendered))
         (= 0.8 (processing-settings-noise-reduction rendered))
         ;; The underlying grade is remembered, only rendering bypasses it.
         (equal '(:exposure 1.5 :noise-reduction 0.8
                  :lut-path "film.cube" :lut-strength 1.0)
                (photo-job-overrides photo))
         (handler-case
             (progn (orfeus::disabled-stages-validate '(:no-such-stage)) nil)
           (invalid-project-data () t)))))

(defun disabled-stages-round-trip-p ()
  (let* ((original
           (make-project
            :output-directory #P"exports/"
            :photos (list (make-photo-job
                           :input-path #P"input/example.orf"
                           :disabled-stages '(:tone :optics)))))
         (decoded (sexp->project (project->sexp original))))
    (and (equal '(:tone :optics)
                (photo-job-disabled-stages (first (project-photos decoded))))
         (handler-case
             (progn
               (sexp->project
                '(:orfeus-project 1
                  :output-directory "exports/"
                  :defaults (:exposure 0.0)
                  :export-settings (:jpeg-quality 92)
                  :photos ((:input "a.orf" :disabled-stages (:bogus)))))
               nil)
           (invalid-project-data () t)))))

(defun grade-copy-paste-p ()
  (let* ((settings (make-processing-settings :exposure 0.7 :tone-shadows 0.4
                                             :grain-amount 0.3))
         (grade (settings-grade-plist settings '(:exposure :tone)))
         (target (make-photo-job :input-path #P"b.orf"
                                 :overrides '(:noise-reduction 0.5))))
    (photo-job-apply-grade target grade '(:film))
    (and (= 0.7 (getf grade :exposure))
         (= 0.4 (getf grade :tone-shadows))
         (null (member :grain-amount grade))
         (= 0.7 (getf (photo-job-overrides target) :exposure))
         (= 0.5 (getf (photo-job-overrides target) :noise-reduction))
         (equal '(:film) (photo-job-disabled-stages target))
         (= 0.7 (processing-settings-exposure
                 (photo-render-settings
                  (make-project :output-directory #P"exports/"
                                :photos (list target))
                  target))))))

(defun still-preset-source-photo-round-trip-p ()
  (let ((pathname (test-temporary-pathname "sexp")))
    (unwind-protect
         (progn
           (project-write
            (make-project
             :output-directory #P"exports/"
             :presets (list (make-processing-preset
                             :name "Still 001 (example)"
                             :settings (make-processing-settings :exposure 0.5)
                             :source-photo #P"input/example.orf")))
            pathname)
           (let* ((project (project-read pathname))
                  (preset (first (project-presets project)))
                  (base (uiop:pathname-directory-pathname pathname)))
             (equal (processing-preset-source-photo preset)
                    (merge-pathnames #P"input/example.orf" base))))
      (when (probe-file pathname)
        (delete-file pathname)))))

(defun bundled-stills-load-and-resolve-p ()
  "The looks shipped in data/stills read, validate, name LUTs that exist, and
start with the graph a fresh photograph gets, grade for grade."
  (let* ((stills (bundled-still-list))
         (default (processing-graph-nodes
                   (settings->graph (make-processing-settings)))))
    (and (equal (mapcar #'processing-preset-name stills)
                '("Agfalike A" "Agfalike B" "Agfalike C" "Agfalike D"
                  "Agfalike E" "Agfalike F" "Agfalike G" "Agfalike H"
                  "Reala 500D"))
         (every (lambda (preset)
                  (let* ((graph (processing-preset-graph preset))
                         (nodes (and graph (processing-graph-nodes graph)))
                         (film (find :film nodes :key #'graph-node-kind))
                         (lut (and film (getf (graph-node-params film) :lut-path))))
                    (and graph
                         (progn (graph-validate graph) t)
                         (null (processing-preset-source-photo preset))
                         ;; The LUT is named relative to data/ in the file and
                         ;; comes back resolved to the bundled copy.
                         (stringp lut)
                         (uiop:absolute-pathname-p (pathname lut))
                         (probe-file lut)
                         (every (lambda (node)
                                  (let ((twin (find (graph-node-kind node) nodes
                                                    :key #'graph-node-kind)))
                                    (and twin
                                         (equal (graph-node-params twin)
                                                (graph-node-params node)))))
                                default))))
                stills)
         ;; Clarity is an Agfalike-family trait, not a requirement of every
         ;; bundled still; Reala 500D deliberately has none.
         (every (lambda (preset)
                  (find :clarity
                        (processing-graph-nodes (processing-preset-graph preset))
                        :key #'graph-node-kind))
                (remove "Reala 500D" stills
                        :key #'processing-preset-name :test #'string=))
         (let ((d (find "Agfalike D" stills :key #'processing-preset-name
                                            :test #'string=)))
           (and d (find :dehaze (processing-graph-nodes (processing-preset-graph d))
                        :key #'graph-node-kind)
                t)))))

(defun still-store-round-trip-p ()
  (let ((directory (merge-pathnames
                    (format nil "orfeus-still-store-~D-~D/"
                            (get-universal-time)
                            (random most-positive-fixnum))
                    #P"/tmp/")))
    (ensure-directories-exist directory)
    (unwind-protect
         (let* ((lut-target (merge-pathnames "target.cube" directory))
                (lut-link (merge-pathnames "linked.cube" directory))
                (graph (settings->graph
                        (make-processing-settings
                         :lut-path (namestring lut-link)
                         :lut-strength 1.0)))
                (first (make-processing-preset
                        :name "A B" :source-photo #P"input/example.orf"
                        :settings (make-processing-settings :lut-path "film.cube")
                        :graph graph))
                (second (make-processing-preset :name "A-B"))
                (thumbnail-source (merge-pathnames "source.jpg" directory)))
           (with-open-file (stream lut-target :direction :output
                                              :if-exists :supersede)
             (write-line "TITLE test" stream))
           (sb-posix:symlink (namestring lut-target) (namestring lut-link))
           (setf (orfeus::graph-node-kind-states
                  (first (processing-graph-nodes graph)))
                 `((:film :params (:lut-path ,(namestring lut-link)))))
           (with-open-file (stream thumbnail-source :direction :output
                                                   :element-type '(unsigned-byte 8)
                                                   :if-exists :supersede)
             (write-sequence #(1 2 3 4 5) stream))
           (still-store-write first :directory directory)
           (still-store-write second :directory directory)
           (still-store-write-thumbnail "A B" thumbnail-source
                                        :directory directory)
           (let* ((loaded (still-store-list :directory directory))
                  (stored-first (find "A B" loaded
                                      :key #'processing-preset-name
                                      :test #'string=))
                  (stored-nodes (processing-graph-nodes
                                 (processing-preset-graph stored-first)))
                  (film (find :film stored-nodes :key #'graph-node-kind))
                  (dormant (assoc :film
                                  (orfeus::graph-node-kind-states
                                   (first stored-nodes)))))
             (and (= 2 (length loaded))
                  (not (string= (still-store-identity "A B")
                                (still-store-identity "A-B")))
                  (handler-case
                      (progn
                        (still-store-write second :directory directory
                                                  :if-exists :error)
                        nil)
                    (error () t))
                  (uiop:absolute-pathname-p
                   (processing-preset-source-photo stored-first))
                  (equal (namestring (truename lut-target))
                         (getf (graph-node-params film) :lut-path))
                  (equal (namestring (truename lut-target))
                         (getf (getf (rest dormant) :params) :lut-path))
                  (progn
                    (setf (processing-preset-name first) "Renamed")
                    (still-store-rename first "A B" :directory directory)
                    (let ((names (mapcar #'processing-preset-name
                                        (still-store-list :directory directory))))
                      (and (member "Renamed" names :test #'string=)
                           (member "A-B" names :test #'string=)
                           (probe-file
                            (orfeus:still-store-thumbnail-pathname
                             "Renamed" :directory directory))
                           (not (probe-file
                                 (orfeus:still-store-thumbnail-pathname
                                  "A B" :directory directory))))))
                  (progn
                    (setf (processing-preset-name second) "Renamed")
                    (handler-case
                        (progn
                          (still-store-rename second "A-B"
                                              :directory directory)
                          nil)
                      (error () t)))
                  (progn
                    (still-store-delete "Renamed" :directory directory)
                    (let ((remaining (still-store-list :directory directory)))
                      (and (= 1 (length remaining))
                           (string= "A-B" (processing-preset-name
                                            (first remaining)))))))))
      (uiop:delete-directory-tree directory :validate t
                                            :if-does-not-exist :ignore))))

(defun still-names-increment-p ()
  (let* ((photo (make-photo-job :input-path #P"input/example.orf"))
         (project (make-project
                   :output-directory #P"exports/"
                   :photos (list photo)
                   :presets (list (make-processing-preset
                                   :name "Still 001 (example)")))))
    (string= "Still 002 (example)"
             (next-still-preset-name project photo))))

(defun branched-test-graph ()
  "Source -> exposure -> (tone branch) blended back over the exposure result."
  (make-processing-graph
   :nodes (list (make-graph-node :id 1 :kind :exposure
                                 :params '(:exposure 1.0) :inputs '(0))
                (make-graph-node :id 2 :kind :tone
                                 :params '(:tone-shadows 0.5) :inputs '(1))
                (make-graph-node :id 3 :kind :blend
                                 :opacity 0.25 :inputs '(1 2)))
   :output 3))

(defun graph-round-trip-p ()
  (let* ((graph (graph-validate (branched-test-graph)))
         (decoded (sexp->graph (graph->sexp graph)))
         (blend (graph-find-node decoded 3)))
    (and (= 3 (length (processing-graph-nodes decoded)))
         (equal '(1 2) (graph-node-inputs blend))
         (= 0.25 (graph-node-opacity blend))
         (equal '(:exposure 1.0)
                (graph-node-params (graph-find-node decoded 1)))
         (= 3 (processing-graph-output decoded)))))

(defun graph-validation-rejects-p ()
  (flet ((rejected-p (graph)
           (handler-case (progn (graph-validate graph) nil)
             (invalid-project-data () t))))
    (and
     ;; Forward reference.
     (rejected-p (make-processing-graph
                  :nodes (list (make-graph-node :id 1 :kind :exposure
                                                :params '() :inputs '(2)))
                  :output 1))
     ;; Key from a foreign stage.
     (rejected-p (make-processing-graph
                  :nodes (list (make-graph-node :id 1 :kind :exposure
                                                :params '(:tone-whites 1.0)
                                                :inputs '(0)))
                  :output 1))
     ;; A scene-linear filter consuming film output. Tone shaping is allowed
     ;; there now — see GRAPH-TONE-SHAPING-AFTER-FILM-P — but an exposure is
     ;; still refused, because it means something only in linear light.
     (rejected-p (make-processing-graph
                  :nodes (list (make-graph-node :id 1 :kind :film
                                                :params '(:grain-amount 0.5)
                                                :inputs '(0))
                               (make-graph-node :id 2 :kind :exposure
                                                :params '(:exposure 0.5)
                                                :inputs '(1)))
                  :output 2))
     ;; Blend consuming film output.
     (rejected-p (make-processing-graph
                  :nodes (list (make-graph-node :id 1 :kind :film
                                                :params '(:grain-amount 0.5)
                                                :inputs '(0))
                               (make-graph-node :id 2 :kind :blend
                                                :opacity 0.5 :inputs '(0 1)))
                  :output 2))
     ;; Out-of-range blend opacity.
     (rejected-p (make-processing-graph
                  :nodes (list (make-graph-node :id 1 :kind :blend
                                                :opacity 1.5 :inputs '(0 0)))
                  :output 1))
     ;; Lens correction must run in the uncropped sensor geometry.
     (rejected-p (make-processing-graph
                  :nodes (list (make-graph-node
                                :id 1 :kind :crop
                                :params '(:left 0.1 :top 0.1
                                          :width 0.8 :height 0.8)
                                :inputs '(0))
                               (make-graph-node :id 2 :kind :optics
                                                :params '()
                                                :inputs '(1)))
                  :output 2))
     ;; Film chained after film stays legal.
     (not (rejected-p (make-processing-graph
                       :nodes (list (make-graph-node :id 1 :kind :film
                                                     :params '(:grain-amount 0.2)
                                                     :inputs '(0))
                                    (make-graph-node :id 2 :kind :film
                                                     :params '(:grain-amount 0.1)
                                                     :inputs '(1)))
                       :output 2))))))

(defun optics-tier-ordering-p ()
  "OPTICS must precede every other scene-linear node, not only a crop -- the
OPTICS tier colour's own promise -- except the domain-propagating kinds
already free to sit on either side of a film node, which get the same
freedom here."
  (flet ((rejected-p (graph)
           (handler-case (progn (graph-validate graph) nil)
             (invalid-project-data () t))))
    (and
     ;; Optics reading white balance's output: rejected.
     (rejected-p (make-processing-graph
                  :nodes (list (make-graph-node :id 1 :kind :white-balance
                                                :params '(:white-balance-temperature 5000.0
                                                          :white-balance-tint 0.0)
                                                :inputs '(0))
                               (make-graph-node :id 2 :kind :optics
                                                :params '() :inputs '(1)))
                  :output 2))
     ;; Optics reading noise reduction's output: rejected.
     (rejected-p (make-processing-graph
                  :nodes (list (make-graph-node :id 1 :kind :noise-reduction
                                                :params '(:noise-reduction 0.4
                                                          :neural-noise-reduction 0.0)
                                                :inputs '(0))
                               (make-graph-node :id 2 :kind :optics
                                                :params '() :inputs '(1)))
                  :output 2))
     ;; Optics reading a domain-propagating kind's output, which itself
     ;; reads the raw source: legal, same freedom a film node grants it.
     (not (rejected-p (make-processing-graph
                       :nodes (list (make-graph-node :id 1 :kind :tone
                                                     :params '(:tone-shadows 0.3)
                                                     :inputs '(0))
                                    (make-graph-node :id 2 :kind :optics
                                                     :params '() :inputs '(1)))
                       :output 2)))
     ;; A domain-propagating kind does not launder a spent branch: optics
     ;; behind tone behind white balance is still rejected.
     (rejected-p (make-processing-graph
                  :nodes (list (make-graph-node :id 1 :kind :white-balance
                                                :params '(:white-balance-temperature 5000.0
                                                          :white-balance-tint 0.0)
                                                :inputs '(0))
                               (make-graph-node :id 2 :kind :tone
                                                :params '(:tone-shadows 0.3)
                                                :inputs '(1))
                               (make-graph-node :id 3 :kind :optics
                                                :params '() :inputs '(2)))
                  :output 3))
     ;; GRAPH-OPTICS-TIER-SPENT-P agrees directly.
     (let ((graph (make-processing-graph
                   :nodes (list (make-graph-node :id 1 :kind :white-balance
                                                 :params '(:white-balance-temperature 5000.0
                                                           :white-balance-tint 0.0)
                                                 :inputs '(0))
                                (make-graph-node :id 2 :kind :tone
                                                 :params '(:tone-shadows 0.3)
                                                 :inputs '(1)))
                   :output 2)))
       (and (not (graph-optics-tier-spent-p graph 0))
            (graph-optics-tier-spent-p graph 1)
            (graph-optics-tier-spent-p graph 2)))
     ;; GRAPH-INSERTION-POINT clamps an OPTICS request upstream of the noise
     ;; reduction in the default graph, landing right after the existing
     ;; optics node -- the furthest downstream position still legal -- rather
     ;; than failing outright.
     (let* ((graph (default-processing-graph))
            (optics (first (processing-graph-nodes graph))))
       (eql (graph-node-id optics)
            (graph-insertion-point
             graph (processing-graph-output graph) :optics))))))

(defun optics-tier-migration-p ()
  "SEXP->GRAPH repairs a project saved before optics-before-everything was
enforced instead of rejecting it outright -- it used to check only that
optics preceded a crop, so a project built under that looser rule can have
white balance (or anything else scene-linear) ahead of optics on disk."
  (let* ((old-sexp
           '(:nodes
             ((:id 1 :kind :white-balance
               :params (:white-balance-temperature 5200.0 :white-balance-tint 0.0)
               :inputs (0))
              (:id 2 :kind :optics :params () :inputs (1))
              (:id 3 :kind :sharpen
               :params (:sharpen-amount 0.5 :sharpen-radius 1.5 :sharpen-threshold 2.0)
               :inputs (2)))
             :output 3))
         (graph (sexp->graph old-sexp)))
    (and
     ;; Optics moved to the front; white balance and sharpen keep their own
     ;; relative order and every parameter, just renumbered around the move.
     (equal '(:optics :white-balance :sharpen)
            (mapcar #'graph-node-kind (processing-graph-nodes graph)))
     (equal '(:white-balance-temperature 5200.0 :white-balance-tint 0.0)
            (graph-node-params (graph-find-node graph 2)))
     (equal '(:sharpen-amount 0.5 :sharpen-radius 1.5 :sharpen-threshold 2.0)
            (graph-node-params (graph-find-node graph 3)))
     ;; A longer spent chain (white balance, then a flexible tone node that
     ;; does not launder it) still lands optics right at the front.
     (equal '(:optics :white-balance :tone)
            (mapcar #'graph-node-kind
                    (processing-graph-nodes
                     (sexp->graph
                      '(:nodes
                        ((:id 1 :kind :white-balance
                          :params (:white-balance-temperature 5200.0 :white-balance-tint 0.0)
                          :inputs (0))
                         (:id 2 :kind :tone :params (:tone-shadows 0.3) :inputs (1))
                         (:id 3 :kind :optics :params () :inputs (2)))
                        :output 3)))))
     ;; Already-legal graphs are not touched beyond the usual round trip.
     (equal '(:optics :noise-reduction)
            (mapcar #'graph-node-kind
                    (processing-graph-nodes
                     (sexp->graph (graph->sexp (default-processing-graph)))))))))

(defun settings-graph-conversion-p ()
  (let* ((settings (make-processing-settings :exposure 0.5
                                             :noise-reduction 0.4
                                             :lens-correction-p nil
                                             :chromatic-aberration-correction-p nil
                                             :lut-strength 0.0))
         (graph (settings->graph settings '(:noise-reduction)))
         (nodes (processing-graph-nodes graph)))
    ;; The bypassed noise reduction, exposure, and the sharpening every
    ;; photograph gets by default, in pipeline order -- noise reduction before
    ;; exposure so dragging exposure live never recomputes it needlessly.
    (and (= 3 (length nodes))
         (equal '(:noise-reduction :exposure :sharpen)
                (mapcar #'graph-node-kind nodes))
         (graph-node-bypassed-p (first nodes))
         (not (graph-node-bypassed-p (second nodes)))
         ;; The bypassed node drops out of the effective plan.
         (= 2 (length (graph-effective-nodes graph))))))

(defun default-settings-sharpen-like-the-camera-p ()
  "Untouched settings sharpen by the calibrated amount, after noise reduction."
  (let* ((graph (settings->graph (make-processing-settings)))
         (kinds (mapcar #'graph-node-kind (processing-graph-nodes graph)))
         (sharpen (find :sharpen (processing-graph-nodes graph)
                        :key #'graph-node-kind)))
    (and (equal '(:optics :noise-reduction :sharpen) kinds)
         (equal '(0.5 1.5 2.0)
                (orfeus::graph-node-program-parameters sharpen))
         ;; Turned off, the stage leaves the graph.
         (equal '(:optics :noise-reduction)
                (mapcar #'graph-node-kind
                        (processing-graph-nodes
                         (settings->graph
                          (make-processing-settings :sharpen-amount 0.0))))))))

(defun legacy-sharpen-parameters-read-back-p ()
  "Sharpen nodes saved under the graph-only parameter names still read."
  (let ((node (orfeus::sexp->graph-node
               '(:id 3 :kind :sharpen :inputs (2)
                 :params (:amount 1.0 :radius 0.8 :threshold 3.0)
                 :kind-states ((:sharpen :params (:amount 0.5)))))))
    (and (equal '(:sharpen-amount 1.0 :sharpen-radius 0.8 :sharpen-threshold 3.0)
                (graph-node-params node))
         (equal '(:sharpen-amount 0.5)
                (getf (rest (assoc :sharpen (orfeus::graph-node-kind-states node)))
                      :params)))))

(defun graph-editing-p ()
  (let ((graph (graph-validate
                (make-processing-graph
                 :nodes (list (make-graph-node :id 1 :kind :exposure
                                               :params '(:exposure 1.0)
                                               :inputs '(0))
                              (make-graph-node :id 2 :kind :tone
                                               :params '(:tone-shadows 0.5)
                                               :inputs '(1)))
                 :output 2))))
    ;; Insert white balance right after the source.
    (graph-insert-node graph 0 :white-balance
                       :params '(:white-balance-tint 3.0))
    (unless (equal '(:white-balance :exposure :tone)
                   (mapcar #'graph-node-kind (processing-graph-nodes graph)))
      (return-from graph-editing-p nil))
    ;; Reorder: pull tone above exposure.
    (let ((tone (find :tone (processing-graph-nodes graph)
                      :key #'graph-node-kind)))
      (unless (graph-swap-with-upstream graph (graph-node-id tone))
        (return-from graph-editing-p nil)))
    (unless (equal '(:white-balance :tone :exposure)
                   (mapcar #'graph-node-kind (processing-graph-nodes graph)))
      (return-from graph-editing-p nil))
    ;; Drop the white balance again; tone must inherit the source input.
    (let ((wb (find :white-balance (processing-graph-nodes graph)
                    :key #'graph-node-kind)))
      (graph-delete-node graph (graph-node-id wb)))
    (unless (and (equal '(:tone :exposure)
                        (mapcar #'graph-node-kind
                                (processing-graph-nodes graph)))
                 (equal '(0) (graph-node-inputs
                              (first (processing-graph-nodes graph)))))
      (return-from graph-editing-p nil))
    ;; Blend the graded result against the untouched source.
    (let ((exposure (find :exposure (processing-graph-nodes graph)
                          :key #'graph-node-kind)))
      (graph-insert-node graph (graph-node-id exposure) :blend
                         :opacity 0.5))
    (let ((blend (find :blend (processing-graph-nodes graph)
                       :key #'graph-node-kind)))
      (and blend
           (eql (processing-graph-output graph) (graph-node-id blend))
           (= 3 (length (graph-effective-nodes graph)))
           (progn (graph-validate graph) t)))))

(defun content-digest-is-stable-and-complete-p ()
  "Content keys are pinned, and every byte still reaches them.

The key names cached previews and interned originals on disk, so a change to the
algorithm silently orphans every artefact a user already has. These values were
captured from the implementation that shipped them; a mismatch here is a
deliberate decision to invalidate caches, not a passing detail. The lengths
straddle the chunk boundary and whole-word alignment, because the second lane
mixes in each word's index within its chunk and the tail is folded separately."
  (let ((pinned '((7 . "5C4123D7FEAD98FC000367000002E4DC")
                  (8 . "8B09C3E001C270DF86385708DAD08C13")
                  (9 . "0408CCA2FD65F3B586385608DAD08A60")
                  (1048576 . "C1C8FDAE075223251B42222ECCDEE329")
                  (1048583 . "D6848E6898BD98FC1B42232ECCDEE4DC")
                  (3145731 . "DE8E80DBACCCA74C180179F9A4D6DE10"))))
    (flet ((write-pattern (path length &key (edit-at nil))
             (with-open-file (stream path :direction :output
                                          :element-type '(unsigned-byte 8)
                                          :if-exists :supersede)
               (dotimes (index length)
                 (write-byte (if (eql index edit-at)
                                 (mod (1+ (* index 37)) 256)
                                 (mod (* index 37) 256))
                             stream)))
             path))
      (and
       (loop for (length . digest) in pinned
             always (let ((path (test-temporary-pathname "bin")))
                      (unwind-protect
                           (progn (write-pattern path length)
                                  (forget-content-key path)
                                  (string= digest (file-content-key path)))
                        (when (probe-file path) (delete-file path)))))
       ;; A single byte changed in the middle has to move the key: a sampled
       ;; digest once let exactly this through.
       (let ((path (test-temporary-pathname "bin")))
         (unwind-protect
              (let (before after)
                (write-pattern path 3145731)
                (forget-content-key path)
                (setf before (file-content-key path))
                (write-pattern path 3145731 :edit-at 1572866)
                (forget-content-key path)
                (setf after (file-content-key path))
                (not (string= before after)))
           (when (probe-file path) (delete-file path))))))))

(defun graph-curves-p ()
  (let* ((graph (default-processing-graph))
         (points (list 0.0 0.05 0.3 0.5 0.7 0.9 1.0 1.0))
         (node (graph-insert-node graph (processing-graph-output graph)
                                  :curves
                                  :params (list :red-points points))))
    (and (graph-validate graph)
         ;; The wire format leads with one point count per channel, then the
         ;; points, so a shaped red can sit beside three untouched channels
         ;; that each cost only their two endpoints.
         (let ((params (orfeus::graph-node-program-parameters node)))
           (and (= 24 (length params))
                (equal '(4.0 2.0 2.0 2.0) (subseq params 0 4))
                (= 0.05 (nth 5 params))
                (equal '(0.0 0.0 1.0 1.0) (subseq params 12 16))
                (equal '(0.0 0.0 1.0 1.0) (subseq params 20 24))))
         (eql 10 (rest (assoc :curves orfeus::*graph-node-kind-codes*)))
         ;; Points survive the project S-expression round trip.
         (let* ((decoded (sexp->graph (graph->sexp graph)))
                (twin (find :curves (processing-graph-nodes decoded)
                            :key #'graph-node-kind)))
           (equal points (getf (graph-node-params twin) :red-points)))
         ;; A channel may be as short as its two endpoints: four channels of
         ;; two points is sixteen floats behind the four counts.
         (let ((two (graph-insert-node (default-processing-graph) 2 :curves
                                       :params '(:blue-points (0.0 0.0 0.4 1.0)))))
           (= 20 (length (orfeus::graph-node-program-parameters two))))
         ;; Descending positions are rejected.
         (handler-case
             (progn
               (graph-insert-node
                (default-processing-graph) 2 :curves
                :params '(:green-points
                          (0.0 0.0 0.6 0.5 0.3 0.7 1.0 1.0)))
               nil)
           (invalid-project-data () t))
         ;; So is a lone point, and so is a channel past the native ceiling.
         (handler-case
             (progn (graph-insert-node (default-processing-graph) 2 :curves
                                       :params '(:red-points (0.5 0.5)))
                    nil)
           (invalid-project-data () t))
         (handler-case
             (let ((over (1+ *maximum-curve-points*)))
               (graph-insert-node
                (default-processing-graph) 2 :curves
                :params (list :red-points
                              (loop for index below over
                                    append (list (/ index (float over))
                                                 (/ index (float over))))))
               nil)
           (invalid-project-data () t)))))

(defun film-irradiation-amount-encodes-and-defaults-p ()
  "A film node's irradiation amount reaches the native program as its own,
fifth parameter, defaulting to zero when the key is absent -- the same
fallback every other film parameter already gets from the stage's identity
plist."
  (let* ((graph (default-processing-graph))
         (bare (graph-insert-node graph (processing-graph-output graph) :film
                                  :params '(:grain-amount 0.2)))
         (glowing (graph-insert-node graph (processing-graph-output graph)
                                    :film
                                    :params '(:grain-amount 0.2
                                              :irradiation-amount 0.4))))
    (and (= 0.0 (fifth (orfeus::graph-node-program-parameters bare)))
         (= 0.4 (fifth (orfeus::graph-node-program-parameters glowing))))))

(defun film-adjacency-amount-encodes-and-defaults-p ()
  "A film node's adjacency amount reaches the native program as its own,
sixth parameter, defaulting to zero when the key is absent."
  (let* ((graph (default-processing-graph))
         (bare (graph-insert-node graph (processing-graph-output graph) :film
                                  :params '(:grain-amount 0.2)))
         (textured (graph-insert-node graph (processing-graph-output graph)
                                      :film
                                      :params '(:grain-amount 0.2
                                                :adjacency-amount 0.6))))
    (and (= 0.0 (sixth (orfeus::graph-node-program-parameters bare)))
         (= 0.6 (sixth (orfeus::graph-node-program-parameters textured))))))

(defun graph-domain-placement-p ()
  "Display-space tracking, and the insertion point derived from it.

A film node converts its branch to display space; only crops, further film
nodes, and untyped containers may read that. Placement has to know the same rule
GRAPH-VALIDATE enforces, or it puts nodes where validation then refuses them."
  (let* ((graph (default-processing-graph))
         (linear (processing-graph-output graph))
         (film (graph-node-id
                (graph-insert-node graph linear :film
                                   :params '(:lut-path nil :lut-strength 0.0
                                             :grain-amount 0.2
                                             :grain-size 1.0))))
         (crop (graph-node-id
                (graph-insert-node graph film :crop
                                   :params '(:left 0.1 :top 0.1 :width 0.8
                                             :height 0.8 :angle 0.0)))))
    (and
     ;; The source and the grade chain are scene-linear; film and anything
     ;; downstream that keeps its domain are not.
     (not (graph-display-domain-p graph *graph-source-id*))
     (not (graph-display-domain-p graph linear))
     (graph-display-domain-p graph film)
     (graph-display-domain-p graph crop)
     ;; Kinds that may live in display space keep the position asked for.
     (graph-kind-accepts-display-p :crop)
     (graph-kind-accepts-display-p :film)
     (graph-kind-accepts-display-p :node)
     (not (graph-kind-accepts-display-p :curves))
     (not (graph-kind-accepts-display-p :exposure))
     (eql crop (graph-insertion-point graph crop :crop))
     (eql crop (graph-insertion-point graph crop :film))
     ;; A scene-linear kind walks upstream past the crop and the film node to
     ;; the last position it is legal, rather than failing where it was asked.
     (eql linear (graph-insertion-point graph crop :curves))
     (eql linear (graph-insertion-point graph film :exposure))
     ;; Already legal positions are left alone.
     (eql linear (graph-insertion-point graph linear :tone))
     (eql *graph-source-id*
          (graph-insertion-point graph *graph-source-id* :white-balance)))))

(defun graph-insertable-kinds-p ()
  "The kinds a position will accept, which is what the context menu offers.

Decided by trial insertion rather than by restating the rules, so it tracks all
of them at once: the film domain, optics refusing a cropped branch, and a blend
whose two branches would disagree about geometry. A menu that offered the rest
and then quietly relocated them would be lying about where a click puts things."
  (let* ((graph (default-processing-graph))
         (linear (processing-graph-output graph))
         (film (graph-node-id
                (graph-insert-node graph linear :film
                                   :params '(:lut-path nil :lut-strength 0.0
                                             :grain-amount 0.2
                                             :grain-size 1.0))))
         (display-crop (graph-node-id
                        (graph-insert-node graph film :crop
                                           :params '(:left 0.1 :top 0.1
                                                     :width 0.8 :height 0.8
                                                     :angle 0.0))))
         (all (graph-node-kinds)))
    (and
     ;; A scene-linear, uncropped position accepts everything except optics,
     ;; which already has noise reduction ahead of it here (the default
     ;; graph's own second node) -- the OPTICS tier's promise that nothing
     ;; scene-linear runs ahead of it, same rule the crop case below checks
     ;; from a different angle.
     (null (set-difference (remove :optics all) (graph-insertable-kinds graph linear)))
     (not (member :optics (graph-insertable-kinds graph linear)))
     ;; Below the film transform: another film node, a crop and a rotation,
     ;; which are indifferent to which domain they reframe, plus the four that
     ;; shape tone. Shaping tone after a look is the point of a look — without
     ;; it there is nowhere to lift a shadow the look buried.
     (let ((below '(:film :crop :rotate :flip :tone :curves :contrast :sharpen
                    :saturation :luminance :hue :cast :grading)))
       (and (null (set-difference (graph-insertable-kinds graph film) below))
            (null (set-difference below (graph-insertable-kinds graph film)))
            (null (set-difference (graph-insertable-kinds graph display-crop)
                                  below))))
     ;; Every offered kind really does insert, and every withheld one really
     ;; does not: the menu and the validator must not disagree either way.
     (every (lambda (kind) (graph-can-insert-p graph film kind))
            (graph-insertable-kinds graph film))
     (notany (lambda (kind) (graph-can-insert-p graph film kind))
             (set-difference all (graph-insertable-kinds graph film)))
     ;; On a scene-linear branch a crop still excludes optics, which cannot read
     ;; a cropped input, and a blend, whose other branch would be uncropped.
     (let* ((plain (default-processing-graph))
            (crop (graph-node-id
                   (graph-insert-node plain (processing-graph-output plain)
                                      :crop
                                      :params '(:left 0.1 :top 0.1 :width 0.8
                                                :height 0.8 :angle 0.0))))
            (offered (graph-insertable-kinds plain crop)))
       (and (not (member :optics offered))
            (not (member :blend offered))
            (member :curves offered)
            (member :exposure offered)))
     ;; A rotation reframes for the same reason, so it excludes the same two.
     (let* ((turned (default-processing-graph))
            (rotate (graph-node-id
                     (graph-insert-node turned (processing-graph-output turned)
                                        :rotate
                                        :params '(:quarter-turns 1))))
            (offered (graph-insertable-kinds turned rotate)))
       (and (not (member :optics offered))
            (not (member :blend offered))
            (member :curves offered)
            (member :crop offered))))))

(defun graph-node-workflow-p ()
  ;; The Resolve-style flow: New Node (untyped) -> assign a correction.
  (let* ((graph (default-processing-graph))
         (node (graph-insert-node graph (processing-graph-output graph)
                                  :node)))
    (and (graph-validate graph)
         ;; Untyped nodes are invisible to the render program.
         (= 2 (length (graph-effective-nodes graph)))
         (graph-set-node-kind graph (graph-node-id node) :exposure)
         (eq :exposure (graph-node-kind node))
         (= 3 (length (graph-effective-nodes graph)))
         ;; Retyping into a blend gains a source-fed second branch.
         (graph-set-node-kind graph (graph-node-id node) :blend)
         (= 2 (length (graph-node-inputs node)))
         (eql 0 (second (graph-node-inputs node)))
         ;; Positions ride through S-expression round trips.
         (progn (setf (orfeus:graph-node-position node) (list 40.0 96.0))
                (let* ((decoded (sexp->graph (graph->sexp graph)))
                       (twin (find :blend (processing-graph-nodes decoded)
                                   :key #'graph-node-kind)))
                  (equal '(40.0 96.0) (orfeus:graph-node-position twin))))
         ;; Unknown kinds are rejected.
         (handler-case
             (progn (graph-set-node-kind graph (graph-node-id node) :bogus)
                    nil)
           (invalid-project-data () t)))))

(defun graph-position-validation-p ()
  (let* ((graph (default-processing-graph))
         (node (first (processing-graph-nodes graph))))
    (and
     (every (lambda (position)
              (setf (orfeus:graph-node-position node) position)
              (handler-case (progn (graph->sexp graph) nil)
                (invalid-project-data () t)))
            (list '(1.0) '(1.0 2.0 3.0) '(1.0 bogus) '(100001 0)
                   #(1.0 2.0) '(1.0 . 2.0)))
     (progn
       (setf (orfeus:graph-node-position node) '(12.5 -8.0))
       (equal '(12.5 -8.0)
              (orfeus:graph-node-position
               (first (processing-graph-nodes
                       (sexp->graph (graph->sexp graph))))))))))

(defun graph-render-identity-p ()
  (let* ((graph (default-processing-graph))
         (node (first (processing-graph-nodes graph)))
         (before (orfeus:graph->render-sexp graph)))
    (setf (orfeus:graph-node-position node) '(200.0 -75.0)
          (orfeus::graph-node-kind-states node)
          '((:film :params (:lut-path "inactive.cube" :lut-strength 1.0))))
    (and (equal before (orfeus:graph->render-sexp graph))
         (not (equal (graph->sexp (default-processing-graph))
                     (graph->sexp graph))))))

(defun graph-kind-state-recovery-p ()
  (let* ((graph (graph-validate
                 (make-processing-graph
                  :nodes (list
                          (make-graph-node :id 1 :kind :tone
                                           :params '(:tone-shadows 0.2)
                                           :inputs '(0))
                          (make-graph-node :id 2 :kind :white-balance
                                           :params '(:white-balance-tint 2.0)
                                           :inputs '(0))
                          (make-graph-node :id 3 :kind :exposure
                                           :params '(:exposure 1.25)
                                           :inputs '(1)))
                  :output 3)))
         (node (graph-find-node graph 3)))
    (and
     (graph-set-node-kind graph 3 :blend)
     (graph-set-blend-input graph 3 2)
     (progn (setf (graph-node-opacity node) 0.7) t)
     (graph-set-node-kind graph 3 :exposure)
     (equal '(:exposure 1.25) (graph-node-params node))
     (graph-set-node-kind graph 3 :tone)
     (progn (setf (graph-node-params node) '(:tone-shadows 0.6)) t)
     (graph-set-node-kind graph 3 :blend)
     (= 0.7 (graph-node-opacity node))
     (eql 2 (second (graph-node-inputs node)))
     ;; Saved configurations remain portable, including across another switch.
     (let* ((decoded (sexp->graph (graph->sexp graph)))
            (twin (graph-find-node decoded 3)))
       (and (graph-set-node-kind decoded 3 :tone)
            (equal '(:tone-shadows 0.6) (graph-node-params twin))
            (graph-set-node-kind decoded 3 :exposure)
            (equal '(:exposure 1.25) (graph-node-params twin)))))))

(defun graph-kind-state-deletion-remap-p ()
  (let* ((graph
           (graph-validate
            (make-processing-graph
             :nodes (list
                     (make-graph-node :id 5 :kind :tone
                                      :params '(:tone-shadows 0.2) :inputs '(0))
                     (make-graph-node :id 10 :kind :exposure
                                      :params '(:exposure 0.5) :inputs '(5))
                     (make-graph-node
                      :id 20 :kind :tone :params '(:tone-highlights 0.3)
                      :inputs '(10)
                      :kind-states
                      '((:blend :opacity 0.6 :second-input 10))))
             :output 20)))
         (tail (graph-find-node graph 20)))
    (graph-delete-node graph 10)
    (let* ((renumbered (find tail (processing-graph-nodes graph)))
           (blend (assoc :blend (orfeus::graph-node-kind-states renumbered))))
      (and (= 2 (graph-node-id renumbered))
           (eql 1 (getf (rest blend) :second-input))))))

(defun graph-rewire-inputs-p ()
  (let* ((graph (default-processing-graph))
         (optics (first (processing-graph-nodes graph)))
         (nr (second (processing-graph-nodes graph))))
    (and ;; NR reads the source directly; optics hangs as a side branch.
         (graph-set-primary-input graph (graph-node-id nr)
                                  *graph-source-id*)
         (eql 0 (first (graph-node-inputs nr)))
         ;; The output can move to any node.
         (graph-set-output graph (graph-node-id optics))
         (eql (graph-node-id optics) (processing-graph-output graph))
         ;; Wiring optics downstream of noise reduction rolls back untouched:
         ;; the OPTICS tier's own promise is that nothing scene-linear runs
         ;; ahead of it, not only that the graph stays acyclic (a genuine
         ;; cycle, via a blend's second input, is covered by
         ;; GRAPH-REWIRE-P).
         (let ((before (graph->sexp graph)))
           (and (handler-case
                    (progn (graph-set-primary-input
                            graph (graph-node-id optics)
                            (graph-node-id nr))
                           nil)
                  (invalid-project-data () t))
                (equal before (graph->sexp graph)))))))

(defun graph-rewire-p ()
  (let ((graph (graph-validate
                (make-processing-graph
                 :nodes (list (make-graph-node :id 1 :kind :optics
                                               :params '(:lens-correction-p t)
                                               :inputs '(0))
                              (make-graph-node :id 2 :kind :noise-reduction
                                               :params '(:noise-reduction 0.4)
                                               :inputs '(1))
                              (make-graph-node :id 3 :kind :tone
                                               :params '(:tone-shadows 0.5)
                                               :inputs '(2)))
                 :output 3))))
    (flet ((kind-node (kind)
             (find kind (processing-graph-nodes graph)
                   :key #'graph-node-kind))
           (kinds ()
             (mapcar #'graph-node-kind (processing-graph-nodes graph))))
      ;; Drag the tail node to the head of the chain.
      (unless (graph-move-node-after graph (graph-node-id (kind-node :tone))
                                     *graph-source-id*)
        (return-from graph-rewire-p nil))
      (unless (equal '(:tone :optics :noise-reduction) (kinds))
        (return-from graph-rewire-p nil))
      ;; Moving a node onto its own input is a no-op.
      (when (graph-move-node-after graph (graph-node-id (kind-node :optics))
                                   (graph-node-id (kind-node :tone)))
        (return-from graph-rewire-p nil))
      ;; Drag the head node back into the middle.
      (unless (graph-move-node-after graph (graph-node-id (kind-node :tone))
                                     (graph-node-id (kind-node :optics)))
        (return-from graph-rewire-p nil))
      (unless (equal '(:optics :tone :noise-reduction) (kinds))
        (return-from graph-rewire-p nil))
      ;; A mid-chain blend can rewire its second branch to an upstream
      ;; node, and wiring it downstream (a cycle) rolls back untouched.
      (let ((blend (graph-insert-node
                    graph (graph-node-id (kind-node :optics)) :blend
                    :opacity 0.5)))
        (unless (graph-set-blend-input
                 graph (graph-node-id blend)
                 (graph-node-id (kind-node :optics)))
          (return-from graph-rewire-p nil))
        (let ((before (graph->sexp graph)))
          (and (handler-case
                   (progn (graph-set-blend-input
                           graph (graph-node-id blend)
                           (graph-node-id (kind-node :noise-reduction)))
                          nil)
                 (error () t))
               (equal before (graph->sexp graph))
               (progn (graph-validate graph) t)))))))

(defun graph-edit-rollback-and-copy-p ()
  (let* ((graph (graph-validate
                 (make-processing-graph
                  :nodes (list
                          (make-graph-node :id 1 :kind :exposure
                                           :params '(:exposure 0.5)
                                           :inputs '(0))
                          (make-graph-node :id 2 :kind :film
                                           :params '(:lut-path "film.cube")
                                           :inputs '(1)))
                  :output 2)))
         (before (graph->sexp graph))
         (points (list 0.0 0.0 0.33 0.4 0.67 0.8 1.0 1.0))
         (curve-graph (make-processing-graph))
         (curve (graph-insert-node curve-graph 0 :curves
                                   :params (list :red-points points)))
         (copy (orfeus:graph-copy curve-graph))
         (copied-curve (first (processing-graph-nodes copy))))
    (and
     ;; Inserting a scene-linear node after film fails without mutating GRAPH.
     (handler-case
         (progn (graph-insert-node graph 2 :exposure
                                   :params '(:exposure 1.0))
                nil)
       (invalid-project-data () t))
     (equal before (graph->sexp graph))
     ;; Film nodes cannot cross either side of a swap.
     (null (graph-swap-with-upstream graph 2))
     (equal before (graph->sexp graph))
     ;; Insertion and graph copies own nested curve point lists.
     (progn
       (setf (second points) 0.2)
       (= 0.0 (second (getf (graph-node-params curve) :red-points))))
     (progn
       (setf (second (getf (graph-node-params copied-curve) :red-points)) 0.3)
       (= 0.0 (second (getf (graph-node-params curve) :red-points)))))))

(defun graph-crop-branch-compatibility-p ()
  (let* ((crop '(:left 0.1 :top 0.1 :width 0.8 :height 0.8))
         (graph (graph-validate
                 (make-processing-graph
                  :nodes (list
                          (make-graph-node :id 1 :kind :crop
                                           :params (copy-list crop) :inputs '(0))
                          (make-graph-node :id 2 :kind :crop
                                           :params (copy-list crop) :inputs '(0))
                          (make-graph-node :id 3 :kind :blend
                                           :inputs '(1 2) :opacity 0.5))
                  :output 3)))
         (before (graph->sexp graph)))
    (and
     ;; Equal crops on separate branches have compatible image geometry.
     (graph-validate graph)
     ;; Removing one branch's crop is rejected and leaves every wire intact.
     (handler-case
         (progn (graph-delete-node graph 1) nil)
       (invalid-project-data () t))
     (equal before (graph->sexp graph))
     ;; Moving one crop below the other is likewise incompatible and atomic.
     (handler-case
         (progn (graph-move-node-after graph 2 1) nil)
       (invalid-project-data () t))
     (equal before (graph->sexp graph))
     (graph-validate graph)
     ;; A bypassed crop resolves to its input, so it cannot disguise a
     ;; geometry mismatch against an active crop.
     (handler-case
         (progn
           (graph-validate
            (make-processing-graph
             :nodes (list
                     (make-graph-node :id 1 :kind :crop
                                      :params (copy-list crop) :inputs '(0))
                     (make-graph-node :id 2 :kind :crop
                                      :params (copy-list crop) :inputs '(0)
                                      :bypassed-p t)
                     (make-graph-node :id 3 :kind :blend
                                      :inputs '(1 2) :opacity 0.5))
             :output 3))
           nil)
       (invalid-project-data () t))
     ;; Bypassed filters and blends both inherit only their first input's
     ;; effective geometry, irrespective of their inactive crop branches.
     (graph-validate
      (make-processing-graph
       :nodes (list
               (make-graph-node :id 1 :kind :crop
                                :params (copy-list crop) :inputs '(0)
                                :bypassed-p t)
               (make-graph-node :id 2 :kind :crop
                                :params '(:left 0.2 :top 0.2
                                          :width 0.6 :height 0.6)
                                :inputs '(0) :bypassed-p t)
               (make-graph-node :id 3 :kind :blend
                                :inputs '(1 2) :opacity 0.5)
               (make-graph-node :id 4 :kind :crop
                                :params (copy-list crop) :inputs '(3))
               (make-graph-node :id 5 :kind :blend
                                :inputs '(4 0) :opacity 0.5
                                :bypassed-p t))
       :output 5)))))

(defun photo-graph-round-trip-p ()
  (let* ((original
           (make-project
            :output-directory #P"exports/"
            :photos (list (make-photo-job
                           :input-path #P"input/example.orf"
                           :graph (branched-test-graph)))))
         (decoded (sexp->project (project->sexp original)))
         (graph (photo-job-graph (first (project-photos decoded)))))
    (and graph
         (= 3 (length (processing-graph-nodes graph)))
         (eql 4 (second (project->sexp original)))
         ;; Versions 1 through 3 migrate without graph kind history.
         (every (lambda (version)
                  (null (photo-job-graph
                         (first (project-photos
                                 (sexp->project
                                  `(:orfeus-project ,version
                                    :output-directory "exports/"
                                    :defaults (:exposure 0.0)
                                    :export-settings (:jpeg-quality 92)
                                    :photos ((:input "a.orf")))))))))
                '(1 2 3)))))

(defun timestamped-output-names-p ()
  (let* ((first (make-photo-job :input-path #P"one/photo.orf"))
         (second (make-photo-job :input-path #P"two/photo.orf"))
         (project (make-project
                   :output-directory #P"/tmp/orfeus-exports/"
                   :export-settings (make-export-settings
                                     :timestamp-filenames-p t)
                   :photos (list first second))))
    (and (string= "20260802-183512"
                  (orfeus::timestamp-token "2026:08:02 18:35:12"))
         (null (orfeus::timestamp-token "no digits here"))
         ;; Without readable EXIF the original name survives untouched.
         (equal #P"/tmp/orfeus-exports/photo.jpg"
                (photo-job-render-output project first))
         ;; Equal timestamp/name pairs from different directories cannot collide.
         (let ((original (symbol-function 'orfeus::photo-capture-timestamp)))
           (unwind-protect
                (progn
                  (setf (symbol-function 'orfeus::photo-capture-timestamp)
                        (lambda (pathname)
                          (declare (ignore pathname))
                          "20260802-183512"))
                  (let* ((duplicate (make-photo-job
                                     :input-path #P"three/foo.orf"))
                         (same (make-photo-job
                                :input-path #P"four/foo.orf"))
                         (literal-suffix (make-photo-job
                                          :input-path #P"five/foo-2.orf"))
                         (collision-project
                           (make-project
                            :output-directory #P"/tmp/orfeus-exports/"
                            :export-settings (make-export-settings
                                              :timestamp-filenames-p t)
                            :photos (list duplicate same literal-suffix))))
                    (and (equal #P"/tmp/orfeus-exports/20260802-183512-photo.jpg"
                                (photo-job-render-output project first))
                         (equal #P"/tmp/orfeus-exports/20260802-183512-photo-2.jpg"
                                (photo-job-render-output project second))
                         ;; The duplicate's generated -2 name reserves that
                         ;; final stem against a later literal foo-2 input.
                         (equal #P"/tmp/orfeus-exports/20260802-183512-foo.jpg"
                                (photo-job-render-output collision-project duplicate))
                         (equal #P"/tmp/orfeus-exports/20260802-183512-foo-2.jpg"
                                (photo-job-render-output collision-project same))
                         (equal #P"/tmp/orfeus-exports/20260802-183512-foo-2-2.jpg"
                                (photo-job-render-output collision-project
                                                         literal-suffix)))))
             (setf (symbol-function 'orfeus::photo-capture-timestamp) original)))
         (let ((decoded (sexp->project (project->sexp project))))
           (export-settings-timestamp-filenames-p
            (project-export-settings decoded))))))

(defun old-project-export-defaults-p ()
  (let* ((decoded
           (sexp->project
            '(:orfeus-project 1
              :output-directory "exports/"
              :defaults (:exposure 0.0
                         :white-balance-temperature nil
                         :white-balance-tint 0.0
                         :noise-reduction 0.35
                         :lens-correction-p t
                         :lens-correction-strength 1.0
                         :chromatic-aberration-correction-p t
                         :lut-path nil :lut-strength 1.0
                         :grain-amount 0.0 :grain-size 1.0)
              :photos ())))
         (settings (project-export-settings decoded)))
    (and (= 92 (export-settings-jpeg-quality settings))
         (null (export-settings-max-width settings))
         (null (export-settings-max-height settings))
         (export-settings-preserve-metadata-p settings)
         (null (project-presets decoded)))))

(defun project-file-round-trip-p ()
  (let ((pathname (test-temporary-pathname "sexp")))
    (unwind-protect
         (progn
           (project-write (project-test-value) pathname)
           (and (not (search "#A(" (uiop:read-file-string pathname)))
                (search "\"exports/\"" (uiop:read-file-string pathname))
                (project-round-trip-p-from (project-read pathname))))
      (when (probe-file pathname)
        (delete-file pathname)))))

(defun project-round-trip-p-from (project)
  (and (= 0.75 (processing-settings-exposure (project-defaults project)))
       (= 1 (length (project-photos project)))))

(defun project-write-is-atomic-p ()
  "A write whose rename cannot complete leaves whatever was already at the
target path untouched and does not leak its own temporary file; a write that
succeeds leaves no temporary file behind either."
  (let* ((directory (merge-pathnames
                     (format nil "orfeus-test-~D-~D/"
                             (get-universal-time) (random most-positive-fixnum))
                     #P"/tmp/"))
         (pathname (merge-pathnames "project.sexp" directory))
         ;; An existing directory at the target name makes the final RENAME
         ;; fail (EISDIR) regardless of how this test runs.
         (blocking (merge-pathnames "project.sexp/" directory)))
    (ensure-directories-exist blocking)
    (unwind-protect
         (let ((failed (handler-case
                           (progn (project-write (project-test-value) pathname) nil)
                         (error () t))))
           (and failed
                (probe-file blocking)
                (null (directory (merge-pathnames "*.tmp" directory)))
                (progn
                  (uiop:delete-directory-tree blocking :validate t)
                  (project-write (project-test-value) pathname)
                  (and (project-round-trip-p-from (project-read pathname))
                       (null (directory (merge-pathnames "*.tmp" directory)))))))
      (ignore-errors (uiop:delete-directory-tree directory :validate t)))))

(defun project-autosave-pathname-p ()
  "An autosave sidecar sits beside a pathed project as a hidden dotfile, and
a project with no path yet gets Orfeus's one untitled slot."
  (let ((sidecar (project-autosave-pathname #P"/tmp/example/My Trip.sexp")))
    (and (equal ".My Trip" (pathname-name sidecar))
         (equal "sexp.autosave" (pathname-type sidecar))
         (equal (uiop:pathname-directory-pathname sidecar)
                (uiop:pathname-directory-pathname #P"/tmp/example/My Trip.sexp"))
         (equal "untitled.sexp.autosave"
                (file-namestring (project-autosave-pathname nil))))))

(defun project-autosave-recovery-decisions-p ()
  (let* ((directory (merge-pathnames
                     (format nil "orfeus-test-~D-~D/"
                             (get-universal-time) (random most-positive-fixnum))
                     #P"/tmp/"))
         (project-path (merge-pathnames "project.sexp" directory))
         (autosave-path (merge-pathnames "project.sexp.autosave" directory)))
    (ensure-directories-exist directory)
    (unwind-protect
         (and
          ;; Nothing saved anywhere yet: nothing to recover.
          (not (project-autosave-recoverable-p autosave-path project-path))
          ;; An untitled project (no saved path) with an autosave: recover.
          (progn (with-open-file (s autosave-path :direction :output)
                   (write-string "x" s))
                 (project-autosave-recoverable-p autosave-path nil))
          ;; A save after that autosave: nothing newer to recover.
          (progn (with-open-file (s project-path :direction :output)
                   (write-string "y" s))
                 (sleep 1.1)
                 (with-open-file (s project-path :direction :output
                                                 :if-exists :supersede)
                   (write-string "y2" s))
                 (not (project-autosave-recoverable-p autosave-path project-path)))
          ;; An autosave written after that save: recover again.
          (progn (sleep 1.1)
                 (with-open-file (s autosave-path :direction :output
                                                  :if-exists :supersede)
                   (write-string "x2" s))
                 (project-autosave-recoverable-p autosave-path project-path)))
      (ignore-errors (uiop:delete-directory-tree directory :validate t)))))

(defun project-reader-evaluation-disabled-p ()
  (let ((pathname (test-temporary-pathname "sexp")))
    (unwind-protect
         (progn
           (with-open-file (stream pathname
                                   :direction :output
                                   :if-exists :supersede)
             (write-string "#.(error \"reader evaluation escaped\")" stream))
           (handler-case
               (progn (project-read pathname) nil)
             (reader-error () t)))
      (when (probe-file pathname)
        (delete-file pathname)))))

(defun invalid-project-rejected-p ()
  (handler-case
      (progn
        (sexp->project '(:orfeus-project 99))
        nil)
    (invalid-project-data () t)))

(defun lens-description-selection-p ()
  (and (string= "Olympus M.Zuiko 12-45mm"
                (uiop:symbol-call '#:orfeus '#:preferred-lens-description
                                  (format nil "Unknown~%Olympus M.Zuiko 12-45mm~%")))
       (string= "Ultron 0.7x"
                (uiop:symbol-call '#:orfeus '#:preferred-lens-description
                                  (format nil "None~%Ultron 0.7x~%")))))

(defun capture-description-formatting-p ()
  (and (string= "OM-1 | ISO 200 | f/5.6 | 1/50"
                (uiop:symbol-call '#:orfeus '#:capture-description
                                  "OM-1" "200" "5.6" "1/50"))
       (string= "PEN-F | ISO 800"
                (uiop:symbol-call '#:orfeus '#:capture-description
                                  "PEN-F" "800" "-" "-"))
       (null (uiop:symbol-call '#:orfeus '#:capture-description
                               "-" "" "none" "unknown"))
       ;; The developed size joins the line when it is known, with its megapixels.
       (string= "OM-1 | ISO 200 | f/5.6 | 1/50 | 5184×3888 (20 MP)"
                (uiop:symbol-call '#:orfeus '#:capture-description
                                  "OM-1" "200" "5.6" "1/50" '(5184 . 3888)))
       ;; Width and height come in pairs, the first complete pair winning.
       (equal '(8160 . 6120)
              (uiop:symbol-call '#:orfeus '#:parsed-dimensions
                                '("8160" "6120" "-" "-" "8180" "6132")))
       (equal '(10400 . 7792)
              (uiop:symbol-call '#:orfeus '#:parsed-dimensions
                                '("-" "-" "-" "-" "10400" "7792")))
       (null (uiop:symbol-call '#:orfeus '#:parsed-dimensions
                               '("-" "-" "0" "12")))))

(defun adapted-lens-aliases-p ()
  (multiple-value-bind (model reducer crop-factor)
      (resolve-lens-profile-alias "Ultron 0.7x")
    (and (string= model "Voigtlander Ultron 40mm f/2 SLII Aspherical")
         (= reducer 0.71)
         (= crop-factor 2.0))))

(defun lens-alias-reader-evaluation-disabled-p ()
  (let ((pathname (test-temporary-pathname "sexp")))
    (unwind-protect
         (progn
           (with-open-file (stream pathname :direction :output
                                           :if-exists :supersede)
             (write-string "#.(error \"reader evaluation escaped\")" stream))
           (handler-case
               (progn (lens-profile-aliases-read pathname) nil)
             (reader-error () t)))
      (when (probe-file pathname)
        (delete-file pathname)))))

(defun lens-alias-save-round-trip-p ()
  "Saving a nickname writes a file the reader accepts and the resolver honours."
  (let ((pathname (test-temporary-pathname "sexp"))
        (previous (uiop:getenv "ORFEUS_LENS_ALIASES")))
    (unwind-protect
         (progn
           (setf (uiop:getenv "ORFEUS_LENS_ALIASES") (namestring pathname))
           (lens-profile-alias-save "Olympus Zuiko 21mm"
                                    "Olympus OM Zuiko Auto-W 21mm f/3.5" 2.0)
           ;; A second save of the same nickname replaces, not appends.
           (lens-profile-alias-save "Olympus Zuiko 21mm"
                                    "Olympus OM Zuiko Auto-W 21mm f/2" 2.0)
           (let ((aliases (lens-profile-aliases-read pathname)))
             (and (= 1 (length aliases))
                  (multiple-value-bind (model reducer crop-factor)
                      (resolve-lens-profile-alias "olympus zuiko 21MM")
                    (and (string= model "Olympus OM Zuiko Auto-W 21mm f/2")
                         (= reducer 1.0)
                         (= crop-factor 2.0)))
                  ;; The built-in list still answers behind the file.
                  (adapted-lens-aliases-p))))
      (if previous
          (setf (uiop:getenv "ORFEUS_LENS_ALIASES") previous)
          (sb-posix:unsetenv "ORFEUS_LENS_ALIASES"))
      (when (probe-file pathname)
        (delete-file pathname)))))

(defun interned-display-names-drop-the-digest-p ()
  "The filmstrip and the export show the card's filename, not the store's."
  (let ((interned #P"/store/0123456789ab-_6040106.ORF"))
    (and (string= "_6040106.ORF"
                  (orfeus:photo-display-name interned :interned-p t))
         (string= "_6040106"
                  (orfeus:photo-display-stem interned :interned-p t))
         ;; Not interned: a name that merely looks like one is left alone.
         (string= "0123456789ab-_6040106.ORF"
                  (orfeus:photo-display-name interned :interned-p nil))
         ;; Interned under a name no digest was put ahead of.
         (string= "P9054674.ORF"
                  (orfeus:photo-display-name #P"/store/P9054674.ORF"
                                             :interned-p t)))))

(defun roll-angle-reads-as-the-camera-level-p ()
  "ExifTool's RollAngle comes through as degrees, zero included; n/a as nothing."
  (and (= -1.7 (orfeus::parsed-roll-angle "-1.7"))
       (= 0.0 (orfeus::parsed-roll-angle "0"))
       (= 6.3 (orfeus::parsed-roll-angle "6.3"))
       (null (orfeus::parsed-roll-angle "n/a"))
       (null (orfeus::parsed-roll-angle "-"))
       (null (orfeus::parsed-roll-angle nil))
       (null (orfeus::parsed-roll-angle "1e9"))
       ;; Asked for where the reader looks for it.
       (string= "-RollAngle" (nth 14 orfeus::*photo-metadata-tags*))))

(defun missing-lens-profile-warning-can-be-switched-off-p ()
  "The once-per-photograph warning obeys the switch the interface throws."
  (let ((pathname (format nil "/nowhere/~D.ORF" (get-universal-time))))
    (flet ((warned-p (report-p)
             (let ((orfeus::*report-missing-lens-profiles* report-p)
                   (warned nil))
               (handler-bind ((orfeus::lens-profile-unavailable
                                (lambda (condition)
                                  (setf warned t)
                                  (muffle-warning condition))))
                 (orfeus::warn-lens-profile-once pathname "no such lens"))
               warned)))
      (and (not (warned-p nil))
           ;; Switched off, nothing was recorded either: the first report
           ;; with the switch on still gets through, and only the first.
           (warned-p t)
           (not (warned-p t))))))

(defun lens-listing-keeps-the-calibration-crop-apart-p ()
  "A listing's crop is the profile's calibration crop, named as such, so that it
cannot be mistaken for the body's the way the picker once did."
  (let ((listed (orfeus::lens-profile-record
                 (format nil "Nokton~CNokton 28~CVoigtländer~CDT~C1.000~C28~C28~CLeica M~C0"
                         #\Tab #\Tab #\Tab #\Tab #\Tab #\Tab #\Tab #\Tab)
                 :crop-factor-key :calibration-crop-factor))
        (matched (orfeus::lens-profile-record
                  (format nil "Nokton~CNokton 28~CVoigtländer~CDT~C2.000"
                          #\Tab #\Tab #\Tab #\Tab))))
    (and (= 1.0 (getf listed :calibration-crop-factor))
         (null (getf listed :crop-factor))
         (= 2.0 (getf matched :crop-factor))
         (getf matched :distortion-p)
         (getf matched :chromatic-aberration-p)
         (not (getf matched :vignetting-p)))))

(defun lens-resolution-prefers-the-hand-set-profile-p ()
  "A profile chosen by hand replaces the nickname alias, reducer and all."
  (multiple-value-bind (profile reducer crop focal)
      (orfeus::photo-lens-resolution #P"/nonexistent/photo.orf"
                             "Carl Zeiss Makro-Planar T* 2/50 ZF.2" 50.0)
    (and (string= profile "Carl Zeiss Makro-Planar T* 2/50 ZF.2")
         (= reducer 1.0) (null crop) (= focal 50.0))))

(defun fringing-source-reaches-the-program-p ()
  "The optics node's third parameter says where colour fringing comes from."
  (flet ((third-parameter (&rest params)
           (third (orfeus::graph-node-program-parameters
                   (make-graph-node :id 1 :kind :optics :params params
                                    :inputs (list 0))))))
    (and (= 0.0 (third-parameter :chromatic-aberration-correction-p nil))
         (= 1.0 (third-parameter :chromatic-aberration-correction-p t))
         (= 1.0 (third-parameter :chromatic-aberration-correction-p t
                                 :chromatic-aberration-source :measured))
         (= 2.0 (third-parameter :chromatic-aberration-correction-p t
                                 :chromatic-aberration-source :profile)))))

(defun missing-profile-keeps-measured-fringing-p ()
  "Losing the lens profile drops only what the profile drives."
  (let* ((graph (make-processing-graph
                 :nodes (list (make-graph-node
                               :id 1 :kind :optics
                               :params (list :lens-correction-p t
                                             :chromatic-aberration-correction-p t
                                             :chromatic-aberration-source :measured
                                             :lens-distortion 0.1)
                               :inputs (list 0)))
                 :output 1))
         (params (graph-node-params
                  (first (processing-graph-nodes
                          (orfeus::graph-without-lens-profile graph)))))
         (settings (make-processing-settings
                    :lens-correction-p t
                    :chromatic-aberration-correction-p t
                    :chromatic-aberration-source :profile)))
    (and (null (getf params :lens-correction-p))
         (getf params :chromatic-aberration-correction-p)
         (= 0.1 (getf params :lens-distortion))
         ;; Read from the profile, fringing does go with it.
         (not (orfeus::graph-active-optics-p
               (make-processing-graph
                :nodes (list (make-graph-node
                              :id 1 :kind :optics
                              :params (list :chromatic-aberration-correction-p t)
                              :inputs (list 0)))
                :output 1)))
         (orfeus::graph-active-optics-p
          (make-processing-graph
           :nodes (list (make-graph-node
                         :id 1 :kind :optics
                         :params (list :chromatic-aberration-correction-p t
                                       :chromatic-aberration-source :profile)
                         :inputs (list 0)))
           :output 1))
         (eq :profile (processing-settings-chromatic-aberration-source settings))
         (equal (getf (orfeus::processing-settings->sexp
                       (orfeus::sexp->processing-settings
                        (orfeus::processing-settings->sexp settings)))
                      :chromatic-aberration-source)
                :profile))))

(defun processing-overrides-p ()
  (let ((settings
          (processing-settings-with-overrides
           (make-processing-settings :exposure 0.5 :grain-amount 0.0)
           '(:exposure -1.0 :grain-amount 0.2))))
    (and (= -1.0 (processing-settings-exposure settings))
         (= 0.2 (processing-settings-grain-amount settings)))))

(defun tonal-settings-default-and-validation-p ()
  (let* ((old (sexp->project
               '(:orfeus-project 1 :output-directory "exports/"
                 :defaults (:exposure 0.0) :photos ())))
         (settings (project-defaults old)))
    (and (zerop (orfeus:processing-settings-tone-blacks settings))
         (zerop (orfeus:processing-settings-tone-midtones settings))
         (zerop (orfeus:processing-settings-tone-whites settings))
         (handler-case
             (progn
               (processing-settings-with-overrides settings '(:tone-shadows 2.1))
               nil)
           (invalid-project-data () t)))))

(defun project-relative-paths-p ()
  (let ((pathname (test-temporary-pathname "sexp")))
    (unwind-protect
         (progn
           (project-write
            (make-project
             :output-directory #P"exports/"
             :presets (list
                       (make-processing-preset
                        :name "Graph preset"
                        :graph (graph-validate
                                (make-processing-graph
                                 :nodes (list
                                         (make-graph-node
                                          :id 1 :kind :film
                                          :params '(:lut-path "preset.cube")
                                          :inputs '(0)
                                          :kind-states
                                          '((:film :params
                                             (:lut-path "preset-dormant.cube")))))
                                 :output 1))))
             :photos (list
                      (make-photo-job
                       :input-path #P"input.orf"
                       :graph (graph-validate
                               (make-processing-graph
                                :nodes (list
                                        (make-graph-node
                                         :id 1 :kind :film
                                         :params '(:lut-path "photo.cube")
                                         :inputs '(0)
                                         :kind-states
                                         '((:film :params
                                            (:lut-path "photo-dormant.cube")))))
                                :output 1)))))
            pathname)
           (let* ((project (project-read pathname))
                  (base (uiop:pathname-directory-pathname pathname))
                  (photo (first (project-photos project)))
                  (preset (first (project-presets project)))
                  (photo-node (first (processing-graph-nodes
                                      (photo-job-graph photo))))
                  (preset-node (first (processing-graph-nodes
                                       (processing-preset-graph preset)))))
             (and (equal (project-output-directory project)
                         (merge-pathnames #P"exports/" base))
                  (equal (photo-job-input-path photo)
                         (merge-pathnames #P"input.orf" base))
                  (string= (getf (graph-node-params photo-node) :lut-path)
                           (namestring (merge-pathnames #P"photo.cube" base)))
                  (string= (getf (getf (rest (assoc :film
                                                    (orfeus::graph-node-kind-states
                                                     photo-node)))
                                        :params)
                                 :lut-path)
                           (namestring
                            (merge-pathnames #P"photo-dormant.cube" base)))
                  (string= (getf (graph-node-params preset-node) :lut-path)
                           (namestring (merge-pathnames #P"preset.cube" base)))
                  (string= (getf (getf (rest (assoc :film
                                                    (orfeus::graph-node-kind-states
                                                     preset-node)))
                                        :params)
                                 :lut-path)
                           (namestring
                            (merge-pathnames #P"preset-dormant.cube" base))))))
      (when (probe-file pathname)
        (delete-file pathname)))))

(defun photo-job-render-output-semantics-p ()
  (let* ((project (make-project :output-directory #P"/tmp/orfeus-exports/"))
         (automatic (make-photo-job :input-path #P"source/photo.orf"))
         (relative (make-photo-job :input-path #P"source/photo.orf"
                                   :output-path #P"edited.tiff"))
         (absolute (make-photo-job :input-path #P"source/photo.orf"
                                   :output-path #P"/tmp/custom-output.jpg")))
    (and (equal (photo-job-render-output project automatic)
                #P"/tmp/orfeus-exports/photo.jpg")
         (equal (photo-job-render-output project relative)
                #P"/tmp/orfeus-exports/edited.tiff")
         (equal (photo-job-render-output project absolute)
                #P"/tmp/custom-output.jpg"))))

(defun negative-workflow-graph-p ()
  (let* ((graph (graph-validate
                 (make-processing-graph
                  :nodes (list (make-graph-node
                                :id 1 :kind :crop
                                :params '(:left 0.1 :top 0.1
                                          :width 0.8 :height 0.8)
                                :inputs '(0))
                               (make-graph-node
                                :id 2 :kind :color-subtract
                                :params '(:red 0.9 :green 0.62 :blue 0.5)
                                :inputs '(1))
                               (make-graph-node
                                :id 3 :kind :white-balance
                                :params '(:white-balance-temperature 5500.0
                                          :white-balance-tint 0.0)
                                :inputs '(2)))
                  :output 3)))
         (decoded (sexp->graph (graph->sexp graph)))
         (bytes (orfeus::graph->program-bytes decoded)))
    (and (= 3 (length (processing-graph-nodes decoded)))
         (equal '(:red 0.9 :green 0.62 :blue 0.5)
                (graph-node-params (graph-find-node decoded 2)))
         ;; Wire codes 9 (crop) and 8 (color subtract) in program order.
         (= 9 (elt bytes 12))
         (plusp (length bytes))
         (flet ((rejected-p (nodes)
                  (handler-case
                      (progn (graph-validate (make-processing-graph
                                              :nodes nodes
                                              :output (graph-node-id
                                                       (first (last nodes)))))
                             nil)
                    (invalid-project-data () t))))
           (and
            ;; Color components outside 0..4 are rejected.
            (rejected-p (list (make-graph-node
                               :id 1 :kind :color-subtract
                               :params '(:red 5.0) :inputs '(0))))
            ;; Crops cannot leave the frame.
            (rejected-p (list (make-graph-node
                               :id 1 :kind :crop
                               :params '(:left 0.8 :width 0.5)
                               :inputs '(0))))
            ;; Color subtraction stays scene-linear.
            (rejected-p (list (make-graph-node
                               :id 1 :kind :film
                               :params '(:grain-amount 0.2) :inputs '(0))
                              (make-graph-node
                               :id 2 :kind :color-subtract
                               :params '(:red 1.0) :inputs '(1)))))))))

(defun negative-node-validates-and-encodes-p ()
  "A negative node carries a film base, a paper gamma and a balance, refuses
what a print cannot mean, and reaches the executor as kind 15 with its defaults
filled in."
  (flet ((rejected-p (params &optional (input-kind :crop))
           (handler-case
               (progn
                 (graph-validate
                  (make-processing-graph
                   :nodes (list (make-graph-node
                                 :id 1 :kind input-kind
                                 :params (if (eq input-kind :film)
                                             '(:grain-amount 0.2)
                                             '(:left 0.1 :top 0.1
                                               :width 0.8 :height 0.8))
                                 :inputs '(0))
                                (make-graph-node
                                 :id 2 :kind :negative
                                 :params params :inputs '(1)))
                   :output 2))
                 nil)
             (invalid-project-data () t))))
    (let* ((graph (graph-validate
                   (make-processing-graph
                    :nodes (list (make-graph-node
                                  :id 1 :kind :negative
                                  :params '(:red 0.31 :green 0.11 :blue 0.06)
                                  :inputs '(0)))
                    :output 1)))
           (decoded (sexp->graph (graph->sexp graph)))
           (bytes (orfeus::graph->program-bytes decoded)))
      (and (equal '(:red 0.31 :green 0.11 :blue 0.06)
                  (graph-node-params (graph-find-node decoded 1)))
           ;; Wire code 15, five parameters: the base and the two defaults.
           (= 15 (elt bytes 12))
           (= 5 (elt bytes 24))
           (member :negative (graph-node-kinds))
           (not (rejected-p '(:red 0.31 :green 0.11 :blue 0.06 :gamma 2.2
                              :balance 1.0)))
           ;; Zero base means measured; nothing else about it is optional.
           (not (rejected-p '(:gamma 1.6)))
           (rejected-p '(:gamma 0.5))
           (rejected-p '(:balance 1.5))
           (rejected-p '(:red 5.0))
           (rejected-p '(:hue 0.5))
           ;; Like any inversion, it works on the scene, not on a film look.
           (rejected-p '(:gamma 2.2) :film)))))

(defun vignette-node-validates-and-encodes-p ()
  "A vignette node carries an amount, a midpoint, a feather and a roundness,
refuses values off their ranges, fills its defaults in, and reaches the
executor as kind 18 with four parameters."
  (flet ((rejected-p (params &optional (input-kind :crop))
           (handler-case
               (progn
                 (graph-validate
                  (make-processing-graph
                   :nodes (list (make-graph-node
                                 :id 1 :kind input-kind
                                 :params (if (eq input-kind :film)
                                             '(:grain-amount 0.2)
                                             '(:left 0.1 :top 0.1
                                               :width 0.8 :height 0.8))
                                 :inputs '(0))
                                (make-graph-node
                                 :id 2 :kind :vignette
                                 :params params :inputs '(1)))
                   :output 2))
                 nil)
             (invalid-project-data () t))))
    (let* ((params '(:amount -0.4 :roundness 0.5))
           (graph (graph-validate
                   (make-processing-graph
                    :nodes (list (make-graph-node
                                  :id 1 :kind :vignette
                                  :params params :inputs '(0)))
                    :output 1)))
           (decoded (sexp->graph (graph->sexp graph)))
           (bytes (orfeus::graph->program-bytes decoded)))
      (and (equal params (graph-node-params (graph-find-node decoded 1)))
           ;; Wire code 18, four parameters, defaults filled in.
           (= 18 (elt bytes 12))
           (= 4 (elt bytes 24))
           (member :vignette (graph-node-kinds))
           (equal '(:amount -0.25 :midpoint 0.5 :feather 0.5 :roundness 0.0)
                  (vignette-default-params))
           (not (rejected-p (vignette-default-params)))
           (not (rejected-p '()))
           (rejected-p '(:amount 1.5))
           (rejected-p '(:midpoint 2))
           (rejected-p '(:feather -0.1))
           (rejected-p '(:roundness 3))
           (rejected-p '(:size 3))
           ;; Scene-linear light only: it multiplies, as a lens does.
           (rejected-p '(:amount -0.3) :film)))))

(defun clarity-node-validates-and-encodes-p ()
  "A clarity node carries an amount and a radius, refuses values off their
ranges, fills its defaults in, and reaches the executor as kind 19."
  (flet ((rejected-p (params &optional (input-kind :crop))
           (handler-case
               (progn
                 (graph-validate
                  (make-processing-graph
                   :nodes (list (make-graph-node
                                 :id 1 :kind input-kind
                                 :params (if (eq input-kind :film)
                                             '(:grain-amount 0.2)
                                             '(:left 0.1 :top 0.1
                                               :width 0.8 :height 0.8))
                                 :inputs '(0))
                                (make-graph-node
                                 :id 2 :kind :clarity
                                 :params params :inputs '(1)))
                   :output 2))
                 nil)
             (invalid-project-data () t))))
    (let* ((params '(:amount 0.5))
           (graph (graph-validate
                   (make-processing-graph
                    :nodes (list (make-graph-node
                                  :id 1 :kind :clarity
                                  :params params :inputs '(0)))
                    :output 1)))
           (decoded (sexp->graph (graph->sexp graph)))
           (bytes (orfeus::graph->program-bytes decoded)))
      (and (equal params (graph-node-params (graph-find-node decoded 1)))
           (= 19 (elt bytes 12))
           (= 2 (elt bytes 24))
           (member :clarity (graph-node-kinds))
           (equal '(:amount 0.25 :radius 150.0) (clarity-default-params))
           (not (rejected-p (clarity-default-params)))
           (not (rejected-p '()))
           (rejected-p '(:amount 2))
           (rejected-p '(:radius 5))
           (rejected-p '(:radius 5000))
           (rejected-p '(:size 3))
           (rejected-p '(:amount 0.3) :film)))))

(defun dehaze-node-validates-and-encodes-p ()
  "A dehaze node carries an amount, refuses one off its range, fills its
default in, and reaches the executor as kind 20."
  (flet ((rejected-p (params &optional (input-kind :crop))
           (handler-case
               (progn
                 (graph-validate
                  (make-processing-graph
                   :nodes (list (make-graph-node
                                 :id 1 :kind input-kind
                                 :params (if (eq input-kind :film)
                                             '(:grain-amount 0.2)
                                             '(:left 0.1 :top 0.1
                                               :width 0.8 :height 0.8))
                                 :inputs '(0))
                                (make-graph-node
                                 :id 2 :kind :dehaze
                                 :params params :inputs '(1)))
                   :output 2))
                 nil)
             (invalid-project-data () t))))
    (let* ((params '(:amount 0.6))
           (graph (graph-validate
                   (make-processing-graph
                    :nodes (list (make-graph-node
                                  :id 1 :kind :dehaze
                                  :params params :inputs '(0)))
                    :output 1)))
           (decoded (sexp->graph (graph->sexp graph)))
           (bytes (orfeus::graph->program-bytes decoded)))
      (and (equal params (graph-node-params (graph-find-node decoded 1)))
           (= 20 (elt bytes 12))
           (= 1 (elt bytes 24))
           (member :dehaze (graph-node-kinds))
           (equal '(:amount 0.3) (dehaze-default-params))
           (not (rejected-p (dehaze-default-params)))
           (not (rejected-p '()))
           (rejected-p '(:amount 2))
           (rejected-p '(:amount -1.5))
           (rejected-p '(:radius 3))
           (rejected-p '(:amount 0.3) :film)))))

(defun saturation-node-validates-and-encodes-p ()
  "A saturation node carries a global amount and eight band adjustments,
refuses one off its -1..1 range, fills its defaults in, reaches the executor
as kind 21 with nine parameters in band order, and -- unlike a dehaze, a
vignette, or anything else that only means something in scene-linear light --
is just as valid after a film node as before one, the same as contrast."
  (flet ((rejected-p (params &optional (input-kind :crop))
           (handler-case
               (progn
                 (graph-validate
                  (make-processing-graph
                   :nodes (list (make-graph-node
                                 :id 1 :kind input-kind
                                 :params (if (eq input-kind :film)
                                             '(:grain-amount 0.2)
                                             '(:left 0.1 :top 0.1
                                               :width 0.8 :height 0.8))
                                 :inputs '(0))
                                (make-graph-node
                                 :id 2 :kind :saturation
                                 :params params :inputs '(1)))
                   :output 2))
                 nil)
             (invalid-project-data () t))))
    (let* ((params '(:amount 0.4 :red -0.2 :orange -0.3 :yellow -0.1
                     :green 0.1 :aqua 0.1 :blue 0.0 :purple 0.0 :magenta 0.0))
           (graph (graph-validate
                   (make-processing-graph
                    :nodes (list (make-graph-node
                                  :id 1 :kind :saturation
                                  :params params :inputs '(0)))
                    :output 1)))
           (decoded (sexp->graph (graph->sexp graph)))
           (bytes (orfeus::graph->program-bytes decoded)))
      (and (equal params (graph-node-params (graph-find-node decoded 1)))
           (= 21 (elt bytes 12))
           (= 9 (elt bytes 24))
           (member :saturation (graph-node-kinds))
           (equal '(:amount 0.0 :red 0.0 :orange 0.0 :yellow 0.0 :green 0.0
                    :aqua 0.0 :blue 0.0 :purple 0.0 :magenta 0.0)
                  (saturation-default-params))
           (not (rejected-p (saturation-default-params)))
           (not (rejected-p '()))
           (rejected-p '(:amount 2))
           (rejected-p '(:red -1.5))
           (rejected-p '(:magenta 1.1))
           (rejected-p '(:unknown-key 0.1))
           ;; A colour grade, not a scene-linear correction: valid after film.
           (not (rejected-p (saturation-default-params) :film))))))

(defun luminance-node-validates-and-encodes-p ()
  "A luminance node carries eight band adjustments, refuses one off its -1..1
range, fills its defaults in, reaches the executor as kind 22 with eight
parameters in band order, and -- the same colour grade as saturation, not a
scene-linear correction -- is just as valid after a film node as before one."
  (flet ((rejected-p (params &optional (input-kind :crop))
           (handler-case
               (progn
                 (graph-validate
                  (make-processing-graph
                   :nodes (list (make-graph-node
                                 :id 1 :kind input-kind
                                 :params (if (eq input-kind :film)
                                             '(:grain-amount 0.2)
                                             '(:left 0.1 :top 0.1
                                               :width 0.8 :height 0.8))
                                 :inputs '(0))
                                (make-graph-node
                                 :id 2 :kind :luminance
                                 :params params :inputs '(1)))
                   :output 2))
                 nil)
             (invalid-project-data () t))))
    (let* ((params '(:red -0.2 :orange -0.3 :yellow -0.1
                     :green 0.1 :aqua 0.1 :blue 0.0 :purple 0.0 :magenta 0.0))
           (graph (graph-validate
                   (make-processing-graph
                    :nodes (list (make-graph-node
                                  :id 1 :kind :luminance
                                  :params params :inputs '(0)))
                    :output 1)))
           (decoded (sexp->graph (graph->sexp graph)))
           (bytes (orfeus::graph->program-bytes decoded)))
      (and (equal params (graph-node-params (graph-find-node decoded 1)))
           (= 22 (elt bytes 12))
           (= 8 (elt bytes 24))
           (member :luminance (graph-node-kinds))
           (equal '(:red 0.0 :orange 0.0 :yellow 0.0 :green 0.0
                    :aqua 0.0 :blue 0.0 :purple 0.0 :magenta 0.0)
                  (luminance-default-params))
           (not (rejected-p (luminance-default-params)))
           (not (rejected-p '()))
           (rejected-p '(:red -1.5))
           (rejected-p '(:magenta 1.1))
           (rejected-p '(:unknown-key 0.1))
           ;; A colour grade, not a scene-linear correction: valid after film.
           (not (rejected-p (luminance-default-params) :film))))))

(defun hue-node-validates-and-encodes-p ()
  "A hue node carries eight band turns, refuses one off its -1..1 range, fills
its defaults in, reaches the executor as kind 23 with eight parameters in band
order, and -- the same colour grade as saturation and luminance, not a
scene-linear correction -- is just as valid after a film node as before one."
  (flet ((rejected-p (params &optional (input-kind :crop))
           (handler-case
               (progn
                 (graph-validate
                  (make-processing-graph
                   :nodes (list (make-graph-node
                                 :id 1 :kind input-kind
                                 :params (if (eq input-kind :film)
                                             '(:grain-amount 0.2)
                                             '(:left 0.1 :top 0.1
                                               :width 0.8 :height 0.8))
                                 :inputs '(0))
                                (make-graph-node
                                 :id 2 :kind :hue
                                 :params params :inputs '(1)))
                   :output 2))
                 nil)
             (invalid-project-data () t))))
    (let* ((params '(:red -0.2 :orange -0.3 :yellow -0.1
                     :green 0.1 :aqua 0.1 :blue 0.0 :purple 0.0 :magenta 0.0))
           (graph (graph-validate
                   (make-processing-graph
                    :nodes (list (make-graph-node
                                  :id 1 :kind :hue
                                  :params params :inputs '(0)))
                    :output 1)))
           (decoded (sexp->graph (graph->sexp graph)))
           (bytes (orfeus::graph->program-bytes decoded)))
      (and (equal params (graph-node-params (graph-find-node decoded 1)))
           (= 23 (elt bytes 12))
           (= 8 (elt bytes 24))
           (member :hue (graph-node-kinds))
           (equal '(:red 0.0 :orange 0.0 :yellow 0.0 :green 0.0
                    :aqua 0.0 :blue 0.0 :purple 0.0 :magenta 0.0)
                  (hue-default-params))
           (not (rejected-p (hue-default-params)))
           (not (rejected-p '()))
           (rejected-p '(:red -1.5))
           (rejected-p '(:magenta 1.1))
           (rejected-p '(:unknown-key 0.1))
           ;; A colour grade, not a scene-linear correction: valid after film.
           (not (rejected-p (hue-default-params) :film))))))

(defun cast-node-validates-and-encodes-p ()
  "A cast node carries eight band pulls, refuses one off its -1..1 range, fills
its defaults in, reaches the executor as kind 24 with eight parameters in band
order, and -- the same colour grade as saturation, luminance and hue, not a
scene-linear correction -- is just as valid after a film node as before one."
  (flet ((rejected-p (params &optional (input-kind :crop))
           (handler-case
               (progn
                 (graph-validate
                  (make-processing-graph
                   :nodes (list (make-graph-node
                                 :id 1 :kind input-kind
                                 :params (if (eq input-kind :film)
                                             '(:grain-amount 0.2)
                                             '(:left 0.1 :top 0.1
                                               :width 0.8 :height 0.8))
                                 :inputs '(0))
                                (make-graph-node
                                 :id 2 :kind :cast
                                 :params params :inputs '(1)))
                   :output 2))
                 nil)
             (invalid-project-data () t))))
    (let* ((params '(:red -0.2 :orange -0.3 :yellow -0.1
                     :green 0.1 :aqua 0.1 :blue 0.0 :purple 0.0 :magenta 0.0))
           (graph (graph-validate
                   (make-processing-graph
                    :nodes (list (make-graph-node
                                  :id 1 :kind :cast
                                  :params params :inputs '(0)))
                    :output 1)))
           (decoded (sexp->graph (graph->sexp graph)))
           (bytes (orfeus::graph->program-bytes decoded)))
      (and (equal params (graph-node-params (graph-find-node decoded 1)))
           (= 24 (elt bytes 12))
           (= 8 (elt bytes 24))
           (member :cast (graph-node-kinds))
           (equal '(:red 0.0 :orange 0.0 :yellow 0.0 :green 0.0
                    :aqua 0.0 :blue 0.0 :purple 0.0 :magenta 0.0)
                  (cast-default-params))
           (not (rejected-p (cast-default-params)))
           (not (rejected-p '()))
           (rejected-p '(:red -1.5))
           (rejected-p '(:magenta 1.1))
           (rejected-p '(:unknown-key 0.1))
           ;; A colour grade, not a scene-linear correction: valid after film.
           (not (rejected-p (cast-default-params) :film))))))

(defun grading-node-validates-and-encodes-p ()
  "A grading node carries an independent hue, saturation and luminance for
shadows, midtones and highlights, plus a balance, refuses a value off its own
range -- hue 0..360, saturation 0..1, luminance and balance -1..1 -- fills
its defaults in, reaches the executor as kind 27 with ten parameters in
order, and -- the same colour grade as saturation, luminance, hue and cast,
reading brightness instead of hue band -- is just as valid after a film node
as before one."
  (flet ((rejected-p (params &optional (input-kind :crop))
           (handler-case
               (progn
                 (graph-validate
                  (make-processing-graph
                   :nodes (list (make-graph-node
                                 :id 1 :kind input-kind
                                 :params (if (eq input-kind :film)
                                             '(:grain-amount 0.2)
                                             '(:left 0.1 :top 0.1
                                               :width 0.8 :height 0.8))
                                 :inputs '(0))
                                (make-graph-node
                                 :id 2 :kind :grading
                                 :params params :inputs '(1)))
                   :output 2))
                 nil)
             (invalid-project-data () t))))
    (let* ((params '(:shadow-hue 210.0 :shadow-saturation 0.2 :shadow-luminance -0.1
                     :midtone-hue 0.0 :midtone-saturation 0.0 :midtone-luminance 0.0
                     :highlight-hue 45.0 :highlight-saturation 0.15 :highlight-luminance 0.1
                     :balance 0.0))
           (graph (graph-validate
                   (make-processing-graph
                    :nodes (list (make-graph-node
                                  :id 1 :kind :grading
                                  :params params :inputs '(0)))
                    :output 1)))
           (decoded (sexp->graph (graph->sexp graph)))
           (bytes (orfeus::graph->program-bytes decoded)))
      (and (equal params (graph-node-params (graph-find-node decoded 1)))
           (= 27 (elt bytes 12))
           (= 10 (elt bytes 24))
           (member :grading (graph-node-kinds))
           (equal '(:shadow-hue 0.0 :shadow-saturation 0.0 :shadow-luminance 0.0
                    :midtone-hue 0.0 :midtone-saturation 0.0 :midtone-luminance 0.0
                    :highlight-hue 0.0 :highlight-saturation 0.0 :highlight-luminance 0.0
                    :balance 0.0)
                  (grading-default-params))
           (not (rejected-p (grading-default-params)))
           (not (rejected-p '()))
           (rejected-p '(:shadow-hue -1.0))
           (rejected-p '(:shadow-hue 361.0))
           (rejected-p '(:midtone-saturation -0.1))
           (rejected-p '(:midtone-saturation 1.1))
           (rejected-p '(:highlight-luminance -1.1))
           (rejected-p '(:balance 1.1))
           (rejected-p '(:unknown-key 0.1))
           ;; A colour grade, not a scene-linear correction: valid after film.
           (not (rejected-p (grading-default-params) :film))))))

(defun calibration-node-validates-and-encodes-p ()
  "A calibration node carries three primaries' hue and saturation, refuses one
off its -1..1 range, fills its defaults in, reaches the executor as kind 25
with six parameters, and -- unlike saturation, luminance, hue and cast, a
property of the as-shot scene rather than a look -- is rejected after a film
node."
  (flet ((rejected-p (params &optional (input-kind :crop))
           (handler-case
               (progn
                 (graph-validate
                  (make-processing-graph
                   :nodes (list (make-graph-node
                                 :id 1 :kind input-kind
                                 :params (if (eq input-kind :film)
                                             '(:grain-amount 0.2)
                                             '(:left 0.1 :top 0.1
                                               :width 0.8 :height 0.8))
                                 :inputs '(0))
                                (make-graph-node
                                 :id 2 :kind :calibration
                                 :params params :inputs '(1)))
                   :output 2))
                 nil)
             (invalid-project-data () t))))
    (let* ((params '(:red-hue 0.2 :red-saturation 0.1 :green-hue -0.15
                     :green-saturation 0.25 :blue-hue -0.4 :blue-saturation -0.2))
           (graph (graph-validate
                   (make-processing-graph
                    :nodes (list (make-graph-node
                                  :id 1 :kind :calibration
                                  :params params :inputs '(0)))
                    :output 1)))
           (decoded (sexp->graph (graph->sexp graph)))
           (bytes (orfeus::graph->program-bytes decoded)))
      (and (equal params (graph-node-params (graph-find-node decoded 1)))
           (= 25 (elt bytes 12))
           (= 6 (elt bytes 24))
           (member :calibration (graph-node-kinds))
           (equal '(:red-hue 0.0 :red-saturation 0.0 :green-hue 0.0
                    :green-saturation 0.0 :blue-hue 0.0 :blue-saturation 0.0)
                  (calibration-default-params))
           (not (rejected-p (calibration-default-params)))
           (not (rejected-p '()))
           (rejected-p '(:red-hue -1.5))
           (rejected-p '(:blue-saturation 1.1))
           (rejected-p '(:unknown-key 0.1))
           ;; A property of the as-shot scene, not a look: rejected after film.
           (rejected-p (calibration-default-params) :film)))))

(defun softness-node-validates-and-encodes-p ()
  "A softness node carries an amount and a radius, refuses values off their
ranges -- amount 0..1, unlike clarity's -1..1, since there is no sharpening
direction here -- fills its defaults in, and reaches the executor as kind 26,
rejected after a film node like clarity and dehaze."
  (flet ((rejected-p (params &optional (input-kind :crop))
           (handler-case
               (progn
                 (graph-validate
                  (make-processing-graph
                   :nodes (list (make-graph-node
                                 :id 1 :kind input-kind
                                 :params (if (eq input-kind :film)
                                             '(:grain-amount 0.2)
                                             '(:left 0.1 :top 0.1
                                               :width 0.8 :height 0.8))
                                 :inputs '(0))
                                (make-graph-node
                                 :id 2 :kind :softness
                                 :params params :inputs '(1)))
                   :output 2))
                 nil)
             (invalid-project-data () t))))
    (let* ((params '(:amount 0.5 :radius 5.0))
           (graph (graph-validate
                   (make-processing-graph
                    :nodes (list (make-graph-node
                                  :id 1 :kind :softness
                                  :params params :inputs '(0)))
                    :output 1)))
           (decoded (sexp->graph (graph->sexp graph)))
           (bytes (orfeus::graph->program-bytes decoded)))
      (and (equal params (graph-node-params (graph-find-node decoded 1)))
           (= 26 (elt bytes 12))
           (= 2 (elt bytes 24))
           (member :softness (graph-node-kinds))
           (equal '(:amount 0.25 :radius 3.0) (softness-default-params))
           (not (rejected-p (softness-default-params)))
           (not (rejected-p '()))
           (rejected-p '(:amount -0.1))
           (rejected-p '(:amount 1.1))
           (rejected-p '(:radius 0.3))
           (rejected-p '(:radius 25))
           (rejected-p '(:unknown-key 0.1))
           (rejected-p (softness-default-params) :film)))))

(defun dust-node-validates-and-encodes-p ()
  "A dust node carries a speck size, a contrast and which specks it looks for,
refuses what cannot be dust, and reaches the executor as kind 17 with three
parameters, the specks as a code."
  (flet ((rejected-p (params &optional (input-kind :crop))
           (handler-case
               (progn
                 (graph-validate
                  (make-processing-graph
                   :nodes (list (make-graph-node
                                 :id 1 :kind input-kind
                                 :params (if (eq input-kind :film)
                                             '(:grain-amount 0.2)
                                             '(:left 0.1 :top 0.1
                                               :width 0.8 :height 0.8))
                                 :inputs '(0))
                                (make-graph-node
                                 :id 2 :kind :dust
                                 :params params :inputs '(1)))
                   :output 2))
                 nil)
             (invalid-project-data () t))))
    (let* ((params '(:size 8 :contrast 1.0 :specks :light))
           (graph (graph-validate
                   (make-processing-graph
                    :nodes (list (make-graph-node
                                  :id 1 :kind :dust
                                  :params params :inputs '(0)))
                    :output 1)))
           (decoded (sexp->graph (graph->sexp graph)))
           (bytes (orfeus::graph->program-bytes decoded)))
      (and (equal params (graph-node-params (graph-find-node decoded 1)))
           ;; Wire code 17, three parameters, the third the code for light.
           (= 17 (elt bytes 12))
           (= 3 (elt bytes 24))
           (equal '(0 0 128 63) (coerce (subseq bytes 36 40) 'list))
           (member :dust (graph-node-kinds))
           (equal '(:size 12.0 :contrast 0.3 :specks :dark)
                  (orfeus:dust-default-params))
           (eq :light (getf (orfeus:dust-default-params :specks :light) :specks))
           (not (rejected-p (orfeus:dust-default-params)))
           ;; Every parameter has a default.
           (not (rejected-p '()))
           (rejected-p '(:size 1))
           (rejected-p '(:size 100))
           (rejected-p '(:contrast 0))
           (rejected-p '(:contrast 4))
           (rejected-p '(:specks :purple))
           (rejected-p '(:radius 3))
           ;; Scene-linear only, like the negative it serves.
           (rejected-p (orfeus:dust-default-params) :film)))))

(defun hdr-node-validates-and-encodes-p ()
  "An HDR node carries a lift, a strength, a pivot and a shadow cap, refuses
what the camera's modes cannot mean, reaches the executor as kind 16 with four
parameters, and the two camera presets are what was measured off the OM-1."
  (flet ((rejected-p (params &optional (input-kind :crop))
           (handler-case
               (progn
                 (graph-validate
                  (make-processing-graph
                   :nodes (list (make-graph-node
                                 :id 1 :kind input-kind
                                 :params (if (eq input-kind :film)
                                             '(:grain-amount 0.2)
                                             '(:left 0.1 :top 0.1
                                               :width 0.8 :height 0.8))
                                 :inputs '(0))
                                (make-graph-node
                                 :id 2 :kind :hdr
                                 :params params :inputs '(1)))
                   :output 2))
                 nil)
             (invalid-project-data () t))))
    (let* ((graph (graph-validate
                   (make-processing-graph
                    :nodes (list (make-graph-node
                                  :id 1 :kind :hdr
                                  :params (orfeus:hdr-preset-params :hdr2)
                                  :inputs '(0)))
                    :output 1)))
           (decoded (sexp->graph (graph->sexp graph)))
           (bytes (orfeus::graph->program-bytes decoded)))
      (and (equal (orfeus:hdr-preset-params :hdr2)
                  (graph-node-params (graph-find-node decoded 1)))
           ;; Wire code 16, four parameters.
           (= 16 (elt bytes 12))
           (= 4 (elt bytes 24))
           (member :hdr (graph-node-kinds))
           ;; The camera's modes as measured: HDR1 eases the log slope to 0.6
           ;; about middle grey, HDR2 to 0.2 about a brighter pivot.
           (= 0.4 (getf (orfeus:hdr-preset-params :hdr1) :strength))
           (= 0.8 (getf (orfeus:hdr-preset-params :hdr2) :strength))
           (< (getf (orfeus:hdr-preset-params :hdr1) :pivot)
              (getf (orfeus:hdr-preset-params :hdr2) :pivot))
           (null (orfeus:hdr-preset-params :hdr3))
           (not (rejected-p (orfeus:hdr-preset-params :hdr1)))
           ;; Every parameter has a default.
           (not (rejected-p '()))
           (rejected-p '(:strength 1.5))
           (rejected-p '(:pivot 0.0))
           (rejected-p '(:shadows -1.0))
           (rejected-p '(:lift 9.0))
           (rejected-p '(:gamma 2.0))
           ;; It reasons about scene luminance, so not after a film look.
           (rejected-p (orfeus:hdr-preset-params :hdr1) :film)))))

(defun hdr-mode-reads-from-the-camera-jpeg-p ()
  "The OM-1 marks HDR frames only in the JPEG it writes beside the RAW: the
reader finds that file, asks it too, and reads the mark as a mode."
  (let* ((root (merge-pathnames
                (format nil "orfeus-hdr-sibling-~D/" (get-universal-time))
                (uiop:temporary-directory)))
         (raw (merge-pathnames "P1.ORF" root))
         (jpeg (merge-pathnames "P1.JPG" root))
         (lonely (merge-pathnames "P2.ORF" root)))
    (ensure-directories-exist root)
    (unwind-protect
         (progn
           (dolist (file (list raw jpeg lonely))
             (with-open-file (stream file :direction :output
                                          :if-exists :supersede)
               (write-line "x" stream)))
           (and (eq :hdr1 (orfeus::parsed-hdr-mode "HDR1"))
                (eq :hdr2 (orfeus::parsed-hdr-mode "HDR2"))
                (null (orfeus::parsed-hdr-mode "No"))
                (null (orfeus::parsed-hdr-mode "-"))
                (null (orfeus::parsed-hdr-mode nil))
                ;; Asked for where the reader looks for it.
                (string= "-StackedImage" (nth 15 orfeus::*photo-metadata-tags*))
                (equal (truename jpeg) (orfeus::photo-sibling-jpeg raw))
                (null (orfeus::photo-sibling-jpeg lonely))
                (null (orfeus::photo-sibling-jpeg jpeg))))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))))

(defun graph-program-bytes-p ()
  (let* ((graph (make-processing-graph
                 :nodes (list (make-graph-node :id 1 :kind :exposure
                                               :params '(:exposure 0.5)
                                               :inputs '(0)))
                 :output 1))
         (bytes (orfeus::graph->program-bytes graph)))
    (equalp bytes
            ;; magic "ORFG", version 9, one node: exposure(2), input 0,
            ;; no second input, one parameter 0.5f0, no string.
            (coerce #(#x4F #x52 #x46 #x47  9 0 0 0  1 0 0 0
                      2 0 0 0  0 0 0 0  #xFF #xFF #xFF #xFF
                      1 0 0 0  0 0 0 #x3F  0 0 0 0)
                    '(simple-array (unsigned-byte 8) (*))))))

(defun graph-program-prunes-bypassed-nodes-p ()
  (let* ((graph (make-processing-graph
                 :nodes (list (make-graph-node :id 1 :kind :exposure
                                               :params '(:exposure 0.5)
                                               :inputs '(0)
                                               :bypassed-p t)
                              (make-graph-node :id 2 :kind :tone
                                               :params '(:tone-whites 0.3)
                                               :inputs '(1)))
                 :output 2))
         (bytes (orfeus::graph->program-bytes graph)))
    ;; Only the tone node survives, reading straight from the source.
    (and (= 1 (elt bytes 8))
         (= 4 (elt bytes 12))
         (= 0 (elt bytes 16)))))

(defun graph-render-rejects-input-as-output-p ()
  (let ((pathname (test-temporary-pathname "orf"))
        (contents "source pixels must survive"))
    (unwind-protect
         (progn
           (with-open-file (stream pathname
                                   :direction :output
                                   :if-exists :supersede)
             (write-string contents stream))
           (let ((rejected
                   (handler-case
                       (progn
                         (render-photo pathname pathname nil
                                       :graph (default-processing-graph)
                                       :if-exists :supersede)
                         nil)
                     (raw-render-error () t))))
             (and rejected
                  (string= contents
                           (uiop:read-file-string pathname)))))
      (when (probe-file pathname)
        (delete-file pathname)))))

(defun render-rejects-input-as-output-p ()
  (let ((pathname (test-temporary-pathname "orf"))
        (contents "source pixels must survive"))
    (unwind-protect
         (progn
           (with-open-file (stream pathname
                                   :direction :output
                                   :if-exists :supersede)
             (write-string contents stream))
           (let ((rejected
                   (handler-case
                       (progn
                         (render-photo pathname pathname
                                       (make-processing-settings)
                                       :if-exists :supersede)
                         nil)
                     (raw-render-error () t))))
             (and rejected
                  (with-open-file (stream pathname :direction :input)
                    (string= contents (read-line stream nil ""))))))
      (when (probe-file pathname)
        (delete-file pathname)))))

(defun render-accepts-unbounded-nil-dimensions-p ()
  (let ((input (test-temporary-pathname "orf"))
        (output (test-temporary-pathname "jpg")))
    (unwind-protect
         (progn
           (with-open-file (stream input :direction :output :if-exists :supersede)
             (write-string "not a raw" stream))
           (handler-case
               (progn
                 (render-photo input output (make-processing-settings)
                               :max-width nil :max-height nil
                               :preserve-metadata-p nil)
                 nil)
             (raw-render-error () t)
             (type-error () nil)))
      (dolist (pathname (list input output))
        (when (probe-file pathname)
          (delete-file pathname))))))

(defun preview-does-not-overwrite-p ()
  (let ((input (test-temporary-pathname "orf"))
        (output (test-temporary-pathname "jpg"))
        (contents "keep this export"))
    (unwind-protect
         (progn
           (with-open-file (stream input :direction :output
                                         :if-exists :supersede)
             (write-string "raw" stream))
           (with-open-file (stream output :direction :output
                                          :if-exists :supersede)
             (write-string contents stream))
           (let ((rejected
                   (handler-case
                       (progn
                         (render-preview input output
                                         (make-processing-settings))
                         nil)
                     (output-file-exists () t))))
             (and rejected
                  (with-open-file (stream output :direction :input)
                    (string= contents (read-line stream nil ""))))))
      (dolist (pathname (list input output))
        (when (probe-file pathname)
          (delete-file pathname))))))

(defun embedded-preview-rejects-missing-image-p ()
  (let ((input (test-temporary-pathname "txt"))
        (output (test-temporary-pathname "jpg")))
    (unwind-protect
         (progn
           (with-open-file (stream input :direction :output
                                         :if-exists :supersede)
             (write-string "not a photograph" stream))
           (and (handler-case
                    (progn
                      (photo-extract-embedded-preview input output
                                                      :if-exists :supersede)
                      nil)
                  (raw-render-error () t))
                (not (probe-file output))))
      (dolist (pathname (list input output))
        (when (probe-file pathname)
          (delete-file pathname))))))

(defun publish-race-does-not-clobber-p ()
  (let ((temporary (test-temporary-pathname "jpg"))
        (output (test-temporary-pathname "jpg")))
    (unwind-protect
         (progn
           (with-open-file (stream temporary :direction :output
                                             :if-exists :supersede)
             (write-string "new render" stream))
           (with-open-file (stream output :direction :output
                                          :if-exists :supersede)
             (write-string "racing writer" stream))
           (let ((rejected
                   (handler-case
                       (progn
                         (uiop:symbol-call '#:orfeus '#:render-publish
                                           temporary output :error)
                         nil)
                     (output-file-exists () t))))
             (and rejected
                  (with-open-file (stream output :direction :input)
                    (string= "racing writer" (read-line stream nil ""))))))
      (dolist (pathname (list temporary output))
        (when (probe-file pathname)
          (delete-file pathname))))))

(defun write-test-bytes (pathname bytes)
  (with-open-file (stream pathname :direction :output
                                   :if-exists :supersede
                                   :if-does-not-exist :create
                                   :element-type '(unsigned-byte 8))
    (write-sequence bytes stream)))

(defun copy-test-bytes (input output)
  (with-open-file (source input :direction :input
                                :element-type '(unsigned-byte 8))
    (with-open-file (target output :direction :output
                                   :if-exists :error
                                   :if-does-not-exist :create
                                   :element-type '(unsigned-byte 8))
      (let ((buffer (make-array 4096 :element-type '(unsigned-byte 8))))
        (loop for count = (read-sequence buffer source)
              while (plusp count)
              do (write-sequence buffer target :end count))))))

(defun focus-verdict-reading-p ()
  "A blur radius past the threshold reads soft; a featureless frame reads
neither way."
  (flet ((report (blur typical judgeable)
           (orfeus::%make-photo-focus-report :blur-radius blur
                                             :typical-blur typical
                                             :judgeable judgeable)))
    (and
     ;; Where the real photographs measured.
     (eq :sharp (orfeus:focus-verdict (report 0.45 1.2 0.8)))
     (eq :sharp (orfeus:focus-verdict (report 0.73 1.1 0.9)))
     ;; A whole pixel of blur at viewing size, which reads about 1.1.
     (eq :soft (orfeus:focus-verdict (report 1.15 2.0 0.8)))
     (eq :soft (orfeus:focus-verdict (report 4.9 4.9 0.6)))
     ;; A frame of sky has nothing in it to be sharp or soft, and saying
     ;; `blurry' about one would be a guess dressed as a measurement.
     (eq :unknown (orfeus:focus-verdict (report 8.0 8.0 0.0)))
     (eq :unknown (orfeus:focus-verdict (report 4.0 4.0 0.01)))
     (eq :unknown (orfeus:focus-verdict nil))
     ;; The threshold is a parameter, and moving it moves the verdict.
     (eq :sharp (orfeus:focus-verdict (report 1.15 2.0 0.8) :threshold 2.0))
     (eq :soft (orfeus:focus-verdict (report 0.45 1.2 0.8) :threshold 0.2))
     ;; Only a soft frame is worth a word in the filmstrip, and it names the
     ;; number it was judged on.
     (search "soft" (orfeus:focus-description (report 1.4 2.0 0.8)))
     (search "1.4" (orfeus:focus-description (report 1.4 2.0 0.8)))
     (search "sharp" (orfeus:focus-description (report 0.45 1.2 0.8)))
     (null (orfeus:focus-description nil)))))

(defun bracket-detection-p ()
  "The camera's drive mode names a bracket's frames, and only a whole run of
them, starting at its first shot, is merged."
  (let ((base 3989487541))
    (flet ((brackets (entries) (orfeus:group-brackets entries)))
      (and
       ;; Measured on OM-1 files: the automatic exposure bracket, shots 1-3.
       (eql 1 (orfeus::parsed-bracket-shot "5 1 32 0 4 39"))
       (eql 3 (orfeus::parsed-bracket-shot "5 3 32 0 4 39"))
       ;; Exposure bracketing on older bodies, bit 0.
       (eql 2 (orfeus::parsed-bracket-shot "5 2 1"))
       ;; Single shot, sequential, a white balance bracket, nothing at all.
       (null (orfeus::parsed-bracket-shot "0 0 0 0 0 1"))
       (null (orfeus::parsed-bracket-shot "0 0 0 0 4 33"))
       (null (orfeus::parsed-bracket-shot "5 2 2"))
       (null (orfeus::parsed-bracket-shot "-"))
       (string= "-Olympus:DriveMode#" (nth 24 orfeus::*photo-metadata-tags*))
       ;; Two brackets back to back, a stray frame between.
       (equal '(("a" "b" "c") ("e" "f" "g" "h" "i"))
              (brackets (list (list "a" base 1) (list "b" base 2)
                              (list "c" (+ base 1) 3) (list "d" (+ base 9) nil)
                              (list "e" (+ base 20) 1) (list "f" (+ base 20) 2)
                              (list "g" (+ base 20) 3) (list "h" (+ base 21) 4)
                              (list "i" (+ base 21) 5))))
       ;; A bracket missing its first frame, and one whose frames are minutes
       ;; apart, are not merged; a lone first shot is not a bracket.
       (null (brackets (list (list "b" base 2) (list "c" base 3))))
       (null (brackets (list (list "a" base 1) (list "b" (+ base 300) 2))))
       (null (brackets (list (list "a" base 1) (list "x" base nil))))))))

(defun bracket-round-trip-p ()
  "A photograph standing for a bracket keeps its frames through a save, and the
renderer is told about them."
  (let* ((frames '(#p"/tmp/a1.ORF" #p"/tmp/a2.ORF" #p"/tmp/a3.ORF"))
         (job (orfeus:photo-job-set-bracket
               (orfeus:make-photo-job :input-path (first frames)) frames))
         (back (orfeus::sexp->photo-job (orfeus::photo-job->sexp job))))
    (unwind-protect
         (and (equal (mapcar #'namestring frames)
                     (mapcar #'namestring (orfeus:photo-job-bracket back)))
              (equal (mapcar #'namestring frames)
                     (mapcar #'namestring (orfeus:bracket-frames (first frames))))
              (search (format nil "~%") (orfeus::render-source-namestring
                                         (first frames)))
              (progn (orfeus:photo-job-set-bracket back nil)
                     (null (orfeus:bracket-frames (first frames)))))
      (orfeus:photo-job-set-bracket back nil))))

(defun burst-grouping-p ()
  "Frames close in time and alike belong together; the rest do not."
  (let ((base 3989487541))
    (flet ((group (entries &rest arguments)
             (apply #'orfeus:group-captures entries arguments)))
      (and
       ;; A burst: one second apart, near-identical signatures.
       (equal '(("a" "b" "c"))
              (group (list (list "a" base 0)
                           (list "b" (+ base 1) 1)
                           (list "c" (+ base 2) 3))))
       ;; The same frames with a long pause in the middle are two moments.
       (equal '(("a" "b") ("c"))
              (group (list (list "a" base 0)
                           (list "b" (+ base 1) 1)
                           (list "c" (+ base 60) 3))))
       ;; Taken a second apart but of different things: a photographer turning
       ;; around is not shooting a burst.
       (equal '(("a") ("b"))
              (group (list (list "a" base 0)
                           (list "b" (+ base 1) #xFFFFFFFF))))
       ;; A burst that pans stays one group: each frame is judged against the
       ;; one before it, not against where the sequence started.
       (equal '(("a" "b" "c"))
              (group (list (list "a" base #b0000)
                           (list "b" (+ base 1) #b0111)
                           (list "c" (+ base 2) #b1111))
                     :distance 3))
       ;; A frame whose capture time could not be read cannot be shown to
       ;; belong with anything, and must not drag its neighbours together.
       (equal '(("a") ("b") ("c"))
              (group (list (list "a" base 0)
                           (list "b" nil 0)
                           (list "c" (+ base 1) 0))))
       ;; An unsigned frame is grouped on the clock alone rather than being
       ;; treated as maximally different.
       (equal '(("a" "b"))
              (group (list (list "a" base 0) (list "b" (+ base 1) nil))))
       ;; And the index reports each frame's place in its burst.
       (let ((index (orfeus:group-index-of
                     (group (list (list "a" base 0)
                                  (list "b" (+ base 1) 1)
                                  (list "c" (+ base 600) 1))))))
         (and (equal '(0 0 2) (gethash "a" index))
              (equal '(0 1 2) (gethash "b" index))
              (equal '(1 0 1) (gethash "c" index))))))))

(defun star-rating-reading-p ()
  "A camera's zero means unrated, and nothing outside one to five is a rating."
  (and (null (orfeus::parsed-rating "0"))
       (null (orfeus::parsed-rating "-"))
       (null (orfeus::parsed-rating nil))
       (null (orfeus::parsed-rating "6"))
       (eql 3 (orfeus::parsed-rating "3"))
       (eql 5 (orfeus::parsed-rating "5"))
       ;; ExifTool prints the percentage form with a suffix on some files.
       (eql 4 (orfeus::parsed-rating "4 stars"))))

(defun capture-time-parsing-p ()
  (let ((seconds (orfeus::capture-universal-time "2026:08:02 18:35:12")))
    (and seconds
         (multiple-value-bind (second minute hour day month year)
             (decode-universal-time seconds)
           (and (= second 12) (= minute 35) (= hour 18)
                (= day 2) (= month 8) (= year 2026)))
         (null (orfeus::capture-universal-time "not a date")))))

(defun bundled-film-luts-match-pinned-digests-p ()
  (let* ((directory (asdf:system-relative-pathname "orfeus" #P"data/luts/"))
         (expected
           '(("Agfalike A.cube" . "8381f82ff4228da6432f9410d1c728423da369d18a90baf485c24add9cb09d4a")
             ("Agfalike B.cube" . "b3901c5adbdf19b7c0019128948fa85f4008a8d603e09e9422a0e88b171fdabc")
             ("Agfalike C.cube" . "6aa10e8313f4577a7c4b8f94e6c7c9fffd9d1bf0b79327780c9338048a3b73bf")
             ("Agfalike D.cube" . "ee8d594648a28d91c17b1346919a98bb5bfbc36edc6accde19cc8cc9c8fc8be8")
             ("Agfalike E.cube" . "9942b385b1f48acba2e4095c2dc2a2552d15dcec19b36c6f6d9c72c3e9e98f7c")
             ("Agfalike F.cube" . "a3e3768eae7a513130fae405b02c74cb8e63b5f534aba942075ae5c0a336f07c")
             ("Agfalike G.cube" . "74e7c2693c03371038d104b689d3431d83a2dbe5de62b571a9f5ae553aa06a0b")
             ("Agfalike H.cube" . "3baf9435dce93473ea7627e667e9ddbb963f31e5badc15c3cef2b48a6e49eeb7")
             ("IWLTBAP K25.cube" . "4065c4c9cdbe1df5e37f43538710ae340e877879ccf31875f91e0702d2bc03c4")
             ("IWLTBAP K64.cube" . "da2e5731e0bff919d56fe188b78dcde963034dd1f9ba76d23a1f0cbefc49c852")
             ("IWLTBAP K99.cube" . "2ad878a5611621f9f5748a3d58e14b8832ccf2d23d788bab3f904c56f1b804f6")
             ("agfa_apx_100.cube" . "61f692f928d3809a77af2249035f771e47150964ac7243e9a217438cd2ca2858")
             ("agfa_apx_25.cube" . "5779cd44a2ea912085653054f12ae270343b87e918e27c63113afc52cebbb2cd")
             ("agfa_precisa_100.cube" . "712dd96ca82535164751ee432548ea4f619218d3025ffcbd2411eb1fbd10c2bb")
             ("agfa_ultra_color_100.cube" . "5c15b98ef31e836ce371a7725f1740ba7ecbe1e8aef6aaba89024b1d3b00e17b")
             ("agfa_vista_200.cube" . "b65848b3e217bbb57ca998f0460fe0d6c631228872ad49574d85e07ffeb3548e")
             ("kodak_kodachrome_200.cube" . "0026d0685796cf2f5cef438633e109f2895abed96a33e614575528f540dbf0cd")
             ("kodak_kodachrome_25.cube" . "70a9f8106de3a5e87fb2b5e478d708407429d064945b769be8913a814653523e")
             ("kodak_kodachrome_64.cube" . "6fce987295dac264a689a8ef1b1b3a407f26ffcb3f6d81a356ebc5d9c565d0b4")
             ("kodak_kodachrome_64_generic.cube" . "19cacda68131b43e153cee643c02e9fd015ec1f6e7b74fa95b7c2168b0979935")
             ("Reala 500D.cube" . "593977d784ae3d52df4328460159a4c73cbfce520ea68097116d89413709304a"))))
    (and (= (length expected) (length (directory (merge-pathnames "*.cube" directory))))
         (every (lambda (entry)
                  (let ((path (merge-pathnames (first entry) directory)))
                    (and (probe-file path)
                         (string-equal
                          (rest entry)
                          (ironclad:byte-array-to-hex-string
                           (ironclad:digest-file :sha256 path))))))
                expected))))

(defun cli-version-p ()
  (let ((output (make-string-output-stream))
        (errors (make-string-output-stream)))
    (and (zerop (cli-run '("--version")
                         :output-stream output
                         :error-stream errors))
         (search (orfeus-version) (get-output-stream-string output))
         (string= "" (get-output-stream-string errors))
         ;; The release number is declared once, in the system definition, and
         ;; everything that reports a build starts from it.
         (let ((version (orfeus-version))
               (description (orfeus-build-description)))
           (and (not (string= "unknown" version))
                (eql 0 (search version description))
                ;; A revision, when one can be found, is named after the version
                ;; rather than instead of it.
                (or (null (orfeus-build-commit))
                    (search (orfeus-build-commit) description)))))))

(defun cli-rejects-unknown-command-p ()
  (let ((output (make-string-output-stream))
        (errors (make-string-output-stream)))
    (and (= 2 (cli-run '("wat")
                       :output-stream output
                       :error-stream errors))
         (search "Unknown command" (get-output-stream-string errors)))))

(defun dng-directory-replacement-p ()
  "Verified originals replace DNGs one at a time and never clobber an ORF."
  (let* ((root (merge-pathnames "orfeus-dng-replace-check/"
                                (uiop:temporary-directory)))
         (first-dng (merge-pathnames "one.DNG" root))
         (second-dng (merge-pathnames "nested/two.dNg" root))
         (blocked-dng (merge-pathnames "taken.dng" root))
         (first-orf (merge-pathnames "one.ORF" root))
         (second-orf (merge-pathnames "nested/two.ORF" root))
         (blocked-orf (merge-pathnames "taken.ORF" root)))
    (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore)
    (unwind-protect
         (progn
           (dolist (pathname (list first-dng second-dng blocked-dng blocked-orf))
             (ensure-directories-exist pathname))
           (loop for (pathname content) in
                 (list (list first-dng "first")
                       (list second-dng "second")
                       (list blocked-dng "blocked")
                       (list blocked-orf "already present"))
                 do (with-open-file (stream pathname :direction :output)
                      (write-string content stream)))
           (let ((extractions 0)
                 (progress '()))
             (multiple-value-bind (completed failures)
                 (orfeus::dng-replace-directory-originals-using-functions
                  root
                  (lambda (input output &key if-exists)
                    (unless (eq :error if-exists)
                      (error "Unexpected output policy: ~S" if-exists))
                    (incf extractions)
                    (uiop:copy-file input output))
                  (lambda (input)
                    (format nil "~A.ORF" (pathname-name input)))
                  :progress-callback
                  (lambda (index total input output condition)
                    (push (list index total input output condition) progress)))
               (let ((progress (nreverse progress)))
                 (and (= 2 (length completed))
                      (= 1 (length failures))
                      (= 2 extractions)
                      (not (probe-file first-dng))
                      (not (probe-file second-dng))
                      (probe-file first-orf)
                      (probe-file second-orf)
                      (probe-file blocked-dng)
                      (string= "already present"
                               (uiop:read-file-string blocked-orf))
                      (typep (rest (first failures)) 'output-file-exists)
                      (equal '(1 2 3) (mapcar #'first progress))
                      (every (lambda (record) (= 3 (second record))) progress)
                      (= 1 (count-if #'fifth progress))))))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore)))))

(defun cli-restores-empty-directory-p ()
  "The CLI accepts the directory command and reports an empty scan."
  (let ((root (merge-pathnames "orfeus-empty-dng-replace-check/"
                               (uiop:temporary-directory)))
        (output (make-string-output-stream))
        (errors (make-string-output-stream)))
    (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore)
    (unwind-protect
         (progn
           (ensure-directories-exist (merge-pathnames "placeholder" root))
           (and (zerop (cli-run (list "restore-originals" (namestring root))
                                :output-stream output
                                :error-stream errors))
                (search "Replaced 0 DNG files; 0 failures."
                        (get-output-stream-string output))
                (string= "" (get-output-stream-string errors))
                (string= "[##############################] 100% 1/1"
                         (orfeus::cli-progress-bar 1 1))))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))))

(defun generic-raw-file-types-p ()
  "Return true when every rawler RAW type passes the import gate."
  (and (raw-file-type-p "NEF")
       (raw-file-type-p "cr3")
       (raw-file-type-p "ARW")
       (raw-file-type-p "raf")
       (raw-file-pathname-p #P"/photos/frame.NEF")
       (raw-file-pathname-p #P"frame.rw2")
       (not (raw-file-type-p "jpg"))
       (not (raw-file-pathname-p #P"notes.txt"))
       (every #'raw-file-type-p *raw-file-types*)
       (= (length *raw-file-types*)
          (length (remove-duplicates *raw-file-types* :test #'string=)))))

(defun run-tests ()
  "Run the dependency-free Orfeus test suite."
  (let ((failures 0))
    (flet ((check (description predicate)
             (format t "~:[not ok~;ok~] - ~A~%" predicate description)
             (unless predicate
               (incf failures))))
      (check "system exposes a version"
             (and (stringp (orfeus-version))
                  (plusp (length (orfeus-version)))))
    (check "generic RAW file types are accepted" (generic-raw-file-types-p))
      (check "project S-expressions round trip" (project-round-trip-p))
      (check "deep project copies share nothing an edit can reach"
             (project-deep-copy-is-independent-p))
      (check "a camera's aspect crop becomes a graph's own crop node"
             (photo-job-with-camera-crop-inserts-a-crop-node-p))
      (check "interning copies a RAW off its card exactly once"
             (interned-raw-store-behaves-p))
      (check "batch renders report in project order"
             (project-render-batches-in-order-p))
      (check "project files round trip" (project-file-round-trip-p))
      (check "project writes are atomic" (project-write-is-atomic-p))
      (check "autosave sidecar paths are derived correctly"
             (project-autosave-pathname-p))
      (check "autosave recovery is offered only when it is newer"
             (project-autosave-recovery-decisions-p))
      (check "export settings round trip" (export-settings-round-trip-p))
      (check "AVIF export format round trips" (avif-export-format-round-trips-p))
      (check "WebP export format round trips" (webp-export-format-round-trips-p))
      (check "demosaic choice round trips" (demosaic-choice-round-trips-p))
      (check "processing presets round trip" (processing-presets-round-trip-p))
      (check "neural noise reduction round trips and validates"
             (neural-noise-reduction-round-trip-p))
      (check "grade stages partition the setting keys"
             (grade-stages-partition-setting-keys-p))
      (check "bypassed stages render as identity yet keep their grade"
             (stage-bypass-renders-identity-p))
      (check "disabled stages round trip and reject unknown names"
             (disabled-stages-round-trip-p))
      (check "grades copy selectively and paste onto photos"
             (grade-copy-paste-p))
      (check "still presets remember and resolve their source photo"
             (still-preset-source-photo-round-trip-p))
      (check "still names increment past taken gallery names"
             (still-names-increment-p))
      (check "the local still store writes, renames, and deletes stills"
             (still-store-round-trip-p))
      (check "the bundled stills load and start from the default graph"
             (bundled-stills-load-and-resolve-p))
      (check "graphs round trip through S-expressions"
             (graph-round-trip-p))
      (check "graph validation rejects malformed graphs"
             (graph-validation-rejects-p))
      (check "optics precedes every scene-linear node, not only a crop"
             (optics-tier-ordering-p))
      (check "a project saved under the looser optics rule still opens"
             (optics-tier-migration-p))
      (check "settings convert to equivalent linear graphs"
             (settings-graph-conversion-p))
      (check "untouched settings sharpen like the camera, after noise reduction"
             (default-settings-sharpen-like-the-camera-p))
      (check "sharpen nodes saved under their old parameter names read back"
             (legacy-sharpen-parameters-read-back-p))
      (check "graph editing inserts, reorders, deletes, and blends"
             (graph-editing-p))
      (check "nodes splice anywhere and invalid wires roll back"
             (graph-rewire-p))
      (check "a position offers exactly the kinds it accepts"
             (graph-insertable-kinds-p))
      (check "display-space tracking places nodes where they are legal"
             (graph-domain-placement-p))
      (check "untyped nodes pass through until a correction is assigned"
             (graph-node-workflow-p))
      (check "graph positions validate before portable serialization"
             (graph-position-validation-p))
      (check "render graph identity ignores editor-only positions"
             (graph-render-identity-p))
      (check "node kind switching preserves portable prior settings"
             (graph-kind-state-recovery-p))
      (check "deletion remaps dormant blend inputs through the replacement"
             (graph-kind-state-deletion-remap-p))
      (check "primary inputs and the output rewire with rollback"
             (graph-rewire-inputs-p))
      (check "failed graph edits roll back and graph copies own nested params"
             (graph-edit-rollback-and-copy-p))
      (check "blends require compatible crop geometry on both branches"
             (graph-crop-branch-compatibility-p))
      (check "bursts group by clock and likeness together" (burst-grouping-p))
      (check "brackets come from the drive mode, whole runs only"
             (bracket-detection-p))
      (check "a bracket's frames survive a save" (bracket-round-trip-p))
      (check "a blur radius past the threshold reads soft"
             (focus-verdict-reading-p))
      (check "an unrated frame reads as unrated" (star-rating-reading-p))
      (check "capture times parse to a comparable instant" (capture-time-parsing-p))
      (check "content digests are pinned and cover every byte"
             (content-digest-is-stable-and-complete-p))
      (check "curves nodes validate, serialize, and round trip"
             (graph-curves-p))
      (check "a film node's irradiation amount encodes and defaults to zero"
             (film-irradiation-amount-encodes-and-defaults-p))
      (check "a film node's adjacency amount encodes and defaults to zero"
             (film-adjacency-amount-encodes-and-defaults-p))
      (check "photo graphs round trip as project version 4"
             (photo-graph-round-trip-p))
      (check "graphs serialize to the native program format"
             (graph-program-bytes-p))
      (check "bypassed nodes drop out of serialized programs"
             (graph-program-prunes-bypassed-nodes-p))
      (check "graph rendering never replaces its input"
             (graph-render-rejects-input-as-output-p))
      (check "negative-inversion graphs validate and serialize"
             (negative-workflow-graph-p))
      (check "a negative node validates its print and encodes with defaults"
             (negative-node-validates-and-encodes-p))
      (check "HDR node validates, encodes as kind 16, and carries the camera's modes"
             (hdr-node-validates-and-encodes-p))
      (check "dehaze node validates, encodes and defaults"
             (dehaze-node-validates-and-encodes-p))
      (check "saturation node validates, encodes, defaults, and follows a look"
             (saturation-node-validates-and-encodes-p))
      (check "luminance node validates, encodes, defaults, and follows a look"
             (luminance-node-validates-and-encodes-p))
      (check "hue node validates, encodes, defaults, and follows a look"
             (hue-node-validates-and-encodes-p))
      (check "cast node validates, encodes, defaults, and follows a look"
             (cast-node-validates-and-encodes-p))
      (check "grading node validates, encodes, defaults, and follows a look"
             (grading-node-validates-and-encodes-p))
      (check "calibration node validates, encodes, defaults, and precedes a look"
             (calibration-node-validates-and-encodes-p))
      (check "clarity node validates, encodes and defaults"
             (clarity-node-validates-and-encodes-p))
      (check "softness node validates, encodes and defaults"
             (softness-node-validates-and-encodes-p))
      (check "vignette node validates, encodes and defaults"
             (vignette-node-validates-and-encodes-p))
      (check "dust node validates, encodes and defaults"
             (dust-node-validates-and-encodes-p))
      (check "timestamped output names format and round trip"
             (timestamped-output-names-p))
      (check "old projects receive export defaults" (old-project-export-defaults-p))
      (check "project-relative paths resolve beside the project"
             (project-relative-paths-p))
      (check "project reads disable reader evaluation"
             (project-reader-evaluation-disabled-p))
      (check "invalid project versions are rejected"
             (invalid-project-rejected-p))
      (check "lens metadata skips unidentified values"
             (lens-description-selection-p))
      (check "capture metadata formats compactly"
             (capture-description-formatting-p))
      (check "adapted lens nicknames resolve portable Lensfun mappings"
             (adapted-lens-aliases-p))
      (check "lens alias reads disable reader evaluation"
             (lens-alias-reader-evaluation-disabled-p))
      (check "saving a lens alias writes a readable file the resolver honours"
             (lens-alias-save-round-trip-p))
      (check "interned photographs are shown under the card's filename"
             (interned-display-names-drop-the-digest-p))
      (check "a missing lens profile is reported once, and not at all when told not to"
             (missing-lens-profile-warning-can-be-switched-off-p))
      (check "the camera's roll angle reads as degrees of level"
             (roll-angle-reads-as-the-camera-level-p))
      (check "HDR mode is read from the camera's JPEG beside the RAW"
             (hdr-mode-reads-from-the-camera-jpeg-p))
      (check "a lens listing names the calibration crop apart from the body's"
             (lens-listing-keeps-the-calibration-crop-apart-p))
      (check "a hand-set lens profile replaces the nickname alias"
             (lens-resolution-prefers-the-hand-set-profile-p))
      (check "the fringing source is encoded in the optics program"
             (fringing-source-reaches-the-program-p))
      (check "losing the lens profile keeps measured fringing correction"
             (missing-profile-keeps-measured-fringing-p))
      (check "per-photo overrides produce effective settings"
             (processing-overrides-p))
      (check "tonal settings default safely and reject invalid ranges"
             (tonal-settings-default-and-validation-p))
      (check "photo outputs follow project path semantics"
             (photo-job-render-output-semantics-p))
      (check "rendering never replaces its input"
             (render-rejects-input-as-output-p))
      (check "NIL export bounds mean unbounded dimensions"
             (render-accepts-unbounded-nil-dimensions-p))
      (check "preview does not overwrite an existing export"
             (preview-does-not-overwrite-p))
      (check "embedded preview extraction rejects files without an image"
             (embedded-preview-rejects-missing-image-p))
      (check "a racing writer is not clobbered at publish time"
             (publish-race-does-not-clobber-p))
      (check "bundled film LUTs match pinned digests"
             (bundled-film-luts-match-pinned-digests-p))
      (check "embedded originals replace DNGs without clobbering existing RAWs"
             (dng-directory-replacement-p))
      (check "CLI restores an empty DNG directory" (cli-restores-empty-directory-p))
      (check "CLI reports its version" (cli-version-p))
      (check "CLI rejects unknown commands" (cli-rejects-unknown-command-p)))
    (zerop failures)))
