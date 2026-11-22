(in-package #:orfeus)

(defvar *native-library* nil
  "The loaded CFFI library handle for the Orfeus Rust bridge.")

(defmacro with-native-float-traps (&body body)
  "Run BODY with the floating-point traps SBCL arms by default disabled.

Required around every call into the render library, and not only around the ones
that obviously compute: Rust reaches for infinities and NaNs routinely, and a
trap raised in foreign code is not something SBCL can recover from — the process
dies with SIGFPE.

The subtle part is that the trap state leaks past the call. Rayon builds its
global thread pool lazily, on first use, and those workers inherit the
floating-point control word of whichever thread happened to create them. So one
unmasked entry point that reaches Rayon arms the traps for every worker in the
process, and the crash then surfaces in some unrelated render later on. That is
exactly what happened when the DNG extractor started inflating its blocks in
parallel: extraction ran unmasked, it became the first Rayon user in a GUI
session, and the next render died in a thread SBCL did not even know about."
  #+sbcl
  `(sb-int:with-float-traps-masked (:invalid :divide-by-zero :overflow
                                    :underflow :inexact)
     ,@body)
  #-sbcl
  `(progn ,@body))

(defcfun ("orfeus_bridge_abi_version" %native-bridge-abi-version) :uint32)

(defcfun ("orfeus_dng_original_filename" %dng-original-filename) :int32
  (dng-path :string)
  (filename-buffer :pointer)
  (filename-capacity :size)
  (error-buffer :pointer)
  (error-capacity :size))

(defcfun ("orfeus_dng_extract_original" %dng-extract-original) :int32
  (dng-path :string)
  (output-path :string)
  (error-buffer :pointer)
  (error-capacity :size))

(defmacro with-optional-foreign-string ((pointer value) &body body)
  "Bind POINTER to a foreign string holding VALUE, or a null pointer when VALUE
is NIL. Render structs carry several optional strings, and nesting the CFFI
form by hand for each of them buried the call it guards."
  (let ((text (gensym "TEXT")))
    `(let ((,text ,value))
       (if ,text
           (with-foreign-string (,pointer ,text :encoding :utf-8)
             ,@body)
           (let ((,pointer (null-pointer)))
             ,@body)))))

(defcfun ("orfeus_raw_render_capabilities_v1"
          %raw-render-capabilities-v1) :uint32)

(defcstruct render-frame-v1
  (struct-size :uint32)
  (version :uint32)
  (output-format :uint32)
  (max-width :uint32)
  (max-height :uint32)
  (jpeg-quality :uint32)
  (grain-seed :uint64)
  (focal-reducer :float)
  (lens-crop-factor :float)
  (lens-profile-model :pointer)
  ;; Bit 0 asks the bridge to develop a draft: half resolution, binning each
  ;; sensor quad rather than interpolating every photosite. Set for previews,
  ;; never for anything the user keeps.
  (flags :uint32)
  ;; The lens to correct for when the RAW container names none of its own.
  (lens-name :pointer)
  ;; Called as the render passes each stage, on the calling thread, with the
  ;; context pointer, a stage name, and how far along it is.
  (progress :pointer)
  (progress-context :pointer)
  ;; The part of the frame to develop, as left, top, width and height in
  ;; fractions of the oriented frame. All zeros means the whole of it.
  (viewport :float :count 4)
  ;; The focal length to read the profile at when the photograph records none,
  ;; in millimetres; zero defers to the file.
  (focal-length :float))

(defcfun ("orfeus_raw_render_v3" %raw-render-v3) :int32
  (input-path :string)
  (output-path :string)
  (frame (:pointer (:struct render-frame-v1)))
  (graph :pointer)
  (graph-length :size)
  (cache-mode :uint32)
  (out-narrowed :pointer)
  (error-buffer :pointer)
  (error-capacity :size))

(defcfun ("orfeus_raw_render_rgb_v1" %raw-render-rgb-v1) :int32
  (input-path :string)
  (frame (:pointer (:struct render-frame-v1)))
  (graph :pointer)
  (graph-length :size)
  (buffer :pointer)
  (capacity :size)
  (out-width :pointer)
  (out-height :pointer)
  (out-narrowed :pointer)
  (cache-mode :uint32)
  (error-buffer :pointer)
  (error-capacity :size))

(defparameter +frame-flag-draft+ 1
  "RENDER-FRAME-V1 flag asking the bridge to develop at half resolution.")

(defparameter +frame-flag-rcd+ 2
  "RENDER-FRAME-V1 flag asking for the RCD demosaic; clear, the bridge uses PPG.")

(defparameter +frame-flag-durable+ 4
  "RENDER-FRAME-V1 flag asking the bridge to fsync a file write before
returning. An export or anything else kept wants that; a disposable preview
cache entry does not, and the fsyncs it then skips are themselves most of a
cache write's own latency.")

(defun frame-flags (draft-p demosaic &optional (durable-p t))
  "The RENDER-FRAME-V1 flag word for a DRAFT-P render developed by DEMOSAIC,
fsynced before returning when DURABLE-P."
  (logior (if draft-p +frame-flag-draft+ 0)
          (if (eq demosaic :rcd) +frame-flag-rcd+ 0)
          (if durable-p +frame-flag-durable+ 0)))

(defparameter *native-error-buffer-size* 1024
  "Bytes reserved for a diagnostic returned by the Rust bridge.")

(defparameter *native-filename-buffer-size* 4096
  "Bytes reserved for an embedded original filename.")

(defun native-library-candidates ()
  (remove nil
          (list (uiop:getenv "ORFEUS_NATIVE_LIBRARY")
                (namestring
                 (asdf:system-relative-pathname
                  '#:orfeus "native/target/release/liborfeus_native.so"))
                (namestring
                 (asdf:system-relative-pathname
                  '#:orfeus "native/target/debug/liborfeus_native.so")))
))

(defun native-library-load ()
  (or *native-library*
      (let ((paths (native-library-candidates))
            (last-cause "no candidate exists"))
        (dolist (path paths)
          (when (probe-file path)
            (handler-case
                (return-from native-library-load
                  (setf *native-library* (load-foreign-library path)))
              (error (condition)
                (setf last-cause condition)))))
        (error 'native-library-unavailable
               :paths paths
               :cause last-cause))))

(defun native-bridge-available-p ()
  "Return true when the Rust native bridge can be loaded."
  (handler-case
      (progn
        (native-library-load)
        t)
    (native-library-unavailable () nil)))

(defun native-bridge-version ()
  "Return the loaded Rust bridge ABI version."
  (native-library-load)
  (%native-bridge-abi-version))

(defcfun ("orfeus_gpu_warm_up" %gpu-warm-up) :void)

(defun native-gpu-warm-up ()
  "Start building the Vulkan compute context on a background thread.

Vulkan initialization costs enough to show on a session's first renders. This
returns at once, so a caller can spend it during startup instead."
  (when (native-bridge-available-p)
    (sb-int:with-float-traps-masked (:invalid :divide-by-zero :overflow
                                     :underflow :inexact)
      (%gpu-warm-up))
    t))

(defun native-error-message (buffer)
  (foreign-string-to-lisp buffer :encoding :utf-8))

(defparameter *required-render-capabilities* #b110111
  "Render features required by the Common Lisp core.")

(defun native-render-require-compatible ()
  (let ((version (native-bridge-version)))
    (unless (>= version 2)
      (error 'native-library-incompatible
             :message (format nil "bridge ABI ~D does not provide raw render v2"
                              version))))
  (let ((capabilities
          (handler-case
              (%raw-render-capabilities-v1)
            (error (condition)
              (error 'native-library-incompatible
                     :message (format nil
                                      "render capability query failed: ~A"
                                      condition))))))
    (unless (= *required-render-capabilities*
               (logand capabilities *required-render-capabilities*))
      (error 'native-library-incompatible
             :message (format nil "capabilities 0x~X lack required mask 0x~X"
                              capabilities *required-render-capabilities*)))
    capabilities))

(defcfun ("orfeus_analyze_negative_frame_v1" %analyze-negative-frame-v1) :int32
  (input-path :string)
  (cache-mode :uint32)
  (results :pointer)
  (error-buffer :pointer)
  (error-capacity :size))

(defcfun ("orfeus_embedded_preview_v1" %embedded-preview-v1) :int32
  (input-path :string)
  (output-path :string)
  (max-edge :uint32)
  (quality :uint32)
  (results :pointer)
  (error-buffer :pointer)
  (error-capacity :size))

(defcfun ("orfeus_analyze_level_v1" %analyze-level-v1) :int32
  (input-path :string)
  (cache-mode :uint32)
  (results :pointer)
  (error-buffer :pointer)
  (error-capacity :size))

(defcfun ("orfeus_sample_linear_v1" %sample-linear-v1) :int32
  (input-path :string)
  (cache-mode :uint32)
  (x :float)
  (y :float)
  (radius :float)
  (rgb :pointer)
  (error-buffer :pointer)
  (error-capacity :size))

(defun analyze-negative-frame (input-pathname &key cache-p)
  "Detect a scanned negative's central tile, film-base color, and tilt.

Returns three values: the crop rectangle (left top width height) in oriented
normalized coordinates, the scene-linear base color (red green blue), and
the straightening angle in degrees for a crop node."
  (native-library-load)
  (with-foreign-pointer (results (* 8 4))
    (with-foreign-pointer (error-buffer *native-error-buffer-size*)
      (let ((status
              #+sbcl
              (sb-int:with-float-traps-masked
                  (:invalid :divide-by-zero :overflow :underflow :inexact)
                (%analyze-negative-frame-v1
                 (namestring input-pathname)
                 (if cache-p 1 0)
                 results error-buffer *native-error-buffer-size*))
              #-sbcl
              (%analyze-negative-frame-v1
               (namestring input-pathname)
               (if cache-p 1 0)
               results error-buffer *native-error-buffer-size*)))
        (unless (zerop status)
          (error 'raw-render-error
                 :input-pathname input-pathname
                 :output-pathname input-pathname
                 :status status
                 :message (native-error-message error-buffer)))
        (values (loop for index below 4
                      collect (mem-aref results :float index))
                (loop for index from 4 below 7
                      collect (mem-aref results :float index))
                (mem-aref results :float 7))))))

(defun photo-embedded-preview (input-pathname output-pathname
                               &key (max-edge 320) (quality 82))
  "Write the camera's own JPEG preview of INPUT-PATHNAME to OUTPUT-PATHNAME.

No sensor data is developed: the JPEG the camera wrote into the container is
found, decoded, bounded to MAX-EDGE pixels on its longer side and turned the
way the file's orientation says, so it stands the way a develop would. Tens of
milliseconds where a develop is a second; the picture is the camera's
rendering, not Orfeus's. Returns the written width and height."
  (native-library-load)
  (with-foreign-pointer (results (* 2 4))
    (with-foreign-pointer (error-buffer *native-error-buffer-size*)
      (let ((status
              #+sbcl
              (sb-int:with-float-traps-masked
                  (:invalid :divide-by-zero :overflow :underflow :inexact)
                (%embedded-preview-v1
                 (namestring input-pathname) (namestring output-pathname)
                 max-edge quality
                 results error-buffer *native-error-buffer-size*))
              #-sbcl
              (%embedded-preview-v1
               (namestring input-pathname) (namestring output-pathname)
               max-edge quality
               results error-buffer *native-error-buffer-size*)))
        (unless (zerop status)
          (error 'raw-render-error
                 :input-pathname input-pathname
                 :output-pathname output-pathname
                 :status status
                 :message (native-error-message error-buffer)))
        (values (mem-aref results :uint32 0)
                (mem-aref results :uint32 1))))))

(defun analyze-level (input-pathname &key cache-p)
  "Read the tilt of INPUT-PATHNAME's picture from its own straight edges.

Returns two values: the crop angle in degrees that levels the picture (positive
turns it clockwise, as the crop node does), and a confidence — how many times
the winning angle's strongest line outweighs the run of angles'. Under about
two there was no straight edge to read and the angle is noise; zero says the
tilt lies beyond the ten degrees searched. Callers decide what to tell the
photographer."
  (native-library-load)
  (with-foreign-pointer (results (* 2 4))
    (with-foreign-pointer (error-buffer *native-error-buffer-size*)
      (let ((status
              #+sbcl
              (sb-int:with-float-traps-masked
                  (:invalid :divide-by-zero :overflow :underflow :inexact)
                (%analyze-level-v1
                 (namestring input-pathname)
                 (if cache-p 1 0)
                 results error-buffer *native-error-buffer-size*))
              #-sbcl
              (%analyze-level-v1
               (namestring input-pathname)
               (if cache-p 1 0)
               results error-buffer *native-error-buffer-size*)))
        (unless (zerop status)
          (error 'raw-render-error
                 :input-pathname input-pathname
                 :output-pathname input-pathname
                 :status status
                 :message (native-error-message error-buffer)))
        (values (mem-aref results :float 0)
                (mem-aref results :float 1))))))

(defun sample-photo-linear-color (input-pathname x y
                                  &key (radius 0.01) cache-p)
  "Average the scene-linear color around oriented normalized point X, Y."
  (native-library-load)
  (with-foreign-pointer (rgb (* 3 4))
    (with-foreign-pointer (error-buffer *native-error-buffer-size*)
      (let ((status
              #+sbcl
              (sb-int:with-float-traps-masked
                  (:invalid :divide-by-zero :overflow :underflow :inexact)
                (%sample-linear-v1
                 (namestring input-pathname)
                 (if cache-p 1 0)
                 (float x 0.0) (float y 0.0) (float radius 0.0)
                 rgb error-buffer *native-error-buffer-size*))
              #-sbcl
              (%sample-linear-v1
               (namestring input-pathname)
               (if cache-p 1 0)
               (float x 0.0) (float y 0.0) (float radius 0.0)
               rgb error-buffer *native-error-buffer-size*)))
        (unless (zerop status)
          (error 'raw-render-error
                 :input-pathname input-pathname
                 :output-pathname input-pathname
                 :status status
                 :message (native-error-message error-buffer)))
        (loop for index below 3
              collect (mem-aref rgb :float index))))))

(defparameter *graph-node-kind-codes*
  '((:white-balance . 1) (:exposure . 2) (:noise-reduction . 3)
    (:tone . 4) (:optics . 5) (:film . 6) (:blend . 7)
    (:color-subtract . 8) (:crop . 9) (:curves . 10) (:rotate . 11)
    (:contrast . 12) (:sharpen . 13) (:flip . 14) (:negative . 15)
    (:hdr . 16) (:dust . 17) (:vignette . 18)
    (:clarity . 19) (:dehaze . 20) (:saturation . 21) (:luminance . 22)
    (:hue . 23) (:cast . 24) (:calibration . 25) (:softness . 26) (:grading . 27))
  "Wire codes of graph node kinds in the native program format.")

(defconstant +graph-program-magic+ #x4746524F
  "Little-endian magic of a serialized graph program, spelling ORFG.")

(defconstant +graph-program-version+ 9
  "Serialized graph program version.

2 added the curves node's luma channel; 3 made each curve channel variable
length behind a header of four point counts; 4 added the rotate node; 5 added
the contrast and sharpen nodes; 6 added the flip node; 7 added
the optics node's hand-set distortion; 8 the optics node's fringing source and
the sharpen node's own parameters; 9 the negative node.")

(defun graph-boolean-parameter (value)
  (if value 1.0 0.0))

(defvar *render-progress-hook* nil
  "Called with a stage name and a fraction while a render runs, or NIL.

Bound around the native call rather than passed as a context pointer: the
bridge invokes the callback on the thread that called in, so a dynamic binding
reaches it and there is nothing to keep alive across threads.")
(declaim (type (or null function) *render-progress-hook*))

;; Wrapped in its own LOCALLY, not a declaration inside the callback body: a
;; MUFFLE-CONDITIONS placed in the body doesn't reach the "doing SAP to
;; pointer coercion" note on NAME, since that coercion is part of
;; DEFCALLBACK's own macroexpansion binding a :STRING parameter, outside the
;; body's own lexical scope. Four other things were tried first and didn't
;; touch it: NAME as a raw :POINTER converted by hand instead of CFFI's own
;; :STRING sugar (the note just moved to the manual conversion); a locally
;; lowered SPEED policy; the same MUFFLE-CONDITIONS declared in the body
;; instead of out here; and extracting the whole body to a plain function.
(locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (cffi:defcallback render-progress-trampoline :void
      ((context :pointer) (name :string) (fraction :float))
    (declare (ignore context))
    ;; Nothing may escape from here. An unwinding condition would tear
    ;; through Rust's stack, and a status line is not worth that.
    (ignore-errors
      (let ((hook *render-progress-hook*))
        (when hook
          (funcall (the function hook) name fraction))))))

(defun graph-node-program-parameters (node)
  "Return NODE's packed parameter list and its optional string payload."
  (flet ((parameter (key)
           (or (getf (graph-node-params node) key)
               (getf *stage-identity-plist* key))))
    (ecase (graph-node-kind node)
      (:white-balance
       (values (list (or (parameter :white-balance-temperature) 0.0)
                     (parameter :white-balance-tint))
               nil))
      (:exposure
       (values (list (parameter :exposure)) nil))
      (:noise-reduction
       (values (list (parameter :noise-reduction)
                     (parameter :neural-noise-reduction)
                     (parameter :detail))
               nil))
      (:tone
       (values (list (parameter :tone-blacks) (parameter :tone-shadows)
                     (parameter :tone-dark-mids) (parameter :tone-midtones)
                     (parameter :tone-light-mids) (parameter :tone-highlights)
                     (parameter :tone-whites))
               nil))
      (:optics
       ;; The third parameter names where colour fringing is corrected from:
       ;; 0 nowhere, 1 measured from the frame, 2 read from the lens profile.
       (values (list (graph-boolean-parameter (parameter :lens-correction-p))
                     (parameter :lens-correction-strength)
                     (cond ((not (parameter :chromatic-aberration-correction-p))
                            0.0)
                           ((eq :profile (parameter :chromatic-aberration-source))
                            2.0)
                           (t 1.0))
                     (float (or (parameter :lens-distortion) 0.0) 1.0))
               nil))
      (:film
       (let ((lut-path (parameter :lut-path))
             (lut-strength (parameter :lut-strength)))
         (values (list (if lut-path lut-strength 0.0)
                       (parameter :grain-amount)
                       (parameter :grain-size)
                       (parameter :grain-highlight-retention)
                       (parameter :irradiation-amount)
                       (parameter :adjacency-amount))
                 (when lut-path (namestring lut-path)))))
      (:blend
       (values (list (graph-node-opacity node)) nil))
      (:color-subtract
       (let ((params (graph-node-params node)))
         (values (list (getf params :red 1.0)
                       (getf params :green 1.0)
                       (getf params :blue 1.0))
                 nil)))
      (:negative
       ;; A base left at zero is measured from the frame by the executor.
       (let ((params (graph-node-params node)))
         (values (list (getf params :red 0.0)
                       (getf params :green 0.0)
                       (getf params :blue 0.0)
                       (getf params :gamma *negative-default-gamma*)
                       (getf params :balance *negative-default-balance*))
                 nil)))
      (:hdr
       ;; Absent parameters take the camera's HDR1, the milder mode.
       (let ((params (graph-node-params node))
             (preset (hdr-preset-params :hdr1)))
         (values (list (float (getf params :lift (getf preset :lift)) 1.0)
                       (float (getf params :strength (getf preset :strength)) 1.0)
                       (float (getf params :pivot (getf preset :pivot)) 1.0)
                       (float (getf params :shadows (getf preset :shadows)) 1.0))
                 nil)))
      (:dust
       ;; Which specks, as the executor's code: 0 dark, 1 light, 2 both.
       (let ((params (graph-node-params node))
             (defaults (dust-default-params)))
         (values (list (float (getf params :size (getf defaults :size)) 1.0)
                       (float (getf params :contrast (getf defaults :contrast)) 1.0)
                       (ecase (getf params :specks (getf defaults :specks))
                         (:dark 0.0)
                         (:light 1.0)
                         (:both 2.0)))
                 nil)))
      (:vignette
       (let ((params (graph-node-params node))
             (defaults (vignette-default-params)))
         (values (mapcar (lambda (key)
                           (float (getf params key (getf defaults key)) 1.0))
                         *vignette-keys*)
                 nil)))
      (:clarity
       (let ((params (graph-node-params node))
             (defaults (clarity-default-params)))
         (values (mapcar (lambda (key)
                           (float (getf params key (getf defaults key)) 1.0))
                         *clarity-keys*)
                 nil)))
      (:dehaze
       (values (list (float (getf (graph-node-params node) :amount
                                  (getf (dehaze-default-params) :amount))
                            1.0))
               nil))
      (:saturation
       (let ((params (graph-node-params node))
             (defaults (saturation-default-params)))
         (values (mapcar (lambda (key)
                           (float (getf params key (getf defaults key)) 1.0))
                         *saturation-keys*)
                 nil)))
      (:luminance
       (let ((params (graph-node-params node))
             (defaults (luminance-default-params)))
         (values (mapcar (lambda (key)
                           (float (getf params key (getf defaults key)) 1.0))
                         *luminance-keys*)
                 nil)))
      (:hue
       (let ((params (graph-node-params node))
             (defaults (hue-default-params)))
         (values (mapcar (lambda (key)
                           (float (getf params key (getf defaults key)) 1.0))
                         *hue-keys*)
                 nil)))
      (:cast
       (let ((params (graph-node-params node))
             (defaults (cast-default-params)))
         (values (mapcar (lambda (key)
                           (float (getf params key (getf defaults key)) 1.0))
                         *cast-keys*)
                 nil)))
      (:calibration
       (let ((params (graph-node-params node))
             (defaults (calibration-default-params)))
         (values (mapcar (lambda (key)
                           (float (getf params key (getf defaults key)) 1.0))
                         *calibration-keys*)
                 nil)))
      (:softness
       (let ((params (graph-node-params node))
             (defaults (softness-default-params)))
         (values (mapcar (lambda (key)
                           (float (getf params key (getf defaults key)) 1.0))
                         *softness-keys*)
                 nil)))
      (:grading
       (let ((params (graph-node-params node))
             (defaults (grading-default-params)))
         (values (mapcar (lambda (key)
                           (float (getf params key (getf defaults key)) 1.0))
                         *grading-keys*)
                 nil)))
      (:crop
       (let ((params (graph-node-params node)))
         (values (list (getf params :left 0.0)
                       (getf params :top 0.0)
                       (getf params :width 1.0)
                       (getf params :height 1.0)
                       (getf params :angle 0.0))
                 nil)))
      (:rotate
       (values (list (float (getf (graph-node-params node) :quarter-turns 0)
                           1.0))
               nil))
      (:flip
       (let ((params (graph-node-params node)))
         (values (list (graph-boolean-parameter (getf params :horizontal))
                       (graph-boolean-parameter (getf params :vertical)))
                 nil)))
      (:contrast
       (let ((params (graph-node-params node)))
         (values (list (float (getf params :contrast 1.0) 1.0)
                       (float (getf params :pivot 0.435) 1.0))
                 nil)))
      (:sharpen
       (let ((params (graph-node-params node)))
         (values (list (float (or (getf params :sharpen-amount)
                                  (getf *stage-identity-plist* :sharpen-amount))
                              1.0)
                       (float (or (getf params :sharpen-radius)
                                  (getf *stage-identity-plist* :sharpen-radius))
                              1.0)
                       (float (or (getf params :sharpen-threshold)
                                  (getf *stage-identity-plist* :sharpen-threshold))
                              1.0))
                 nil)))
      (:curves
       ;; Four point counts, then the points themselves. Channels are variable
       ;; length, so the header is the only thing that says where one ends.
       (let* ((params (graph-node-params node))
              (channels (loop for key in *curve-channel-keys*
                              collect (or (getf params key)
                                          *identity-curve-points*))))
         (values (append (mapcar (lambda (points)
                                   (float (floor (length points) 2) 1.0))
                                 channels)
                         (loop for points in channels
                               append (mapcar (lambda (value) (float value 1.0))
                                              points)))
                 nil))))))

(defun graph->program-bytes (graph)
  "Serialize GRAPH's effective nodes into the native program format."
  (let ((nodes (graph-effective-nodes graph))
        (bytes (make-array 0 :element-type '(unsigned-byte 8)
                             :adjustable t :fill-pointer t)))
    (labels ((emit-u32 (value)
               (let ((value (logand value #xFFFFFFFF)))
                 (dotimes (shift 4)
                   (vector-push-extend (ldb (byte 8 (* shift 8)) value) bytes))))
             (emit-f32 (value)
               (emit-u32 (logand (sb-kernel:single-float-bits
                                  (float value 1.0f0))
                                 #xFFFFFFFF)))
             (emit-text (text)
               (if text
                   (let ((octets (sb-ext:string-to-octets
                                  text :external-format :utf-8)))
                     (emit-u32 (length octets))
                     (loop for octet across octets
                           do (vector-push-extend octet bytes)))
                   (emit-u32 0))))
      (emit-u32 +graph-program-magic+)
      (emit-u32 +graph-program-version+)
      (emit-u32 (length nodes))
      (let ((ordinals (make-hash-table)))
        (setf (gethash 0 ordinals) 0)
        (loop for node in nodes
              for ordinal from 1
              do (setf (gethash (graph-node-id node) ordinals) ordinal))
        (dolist (node nodes)
          (multiple-value-bind (parameters text)
              (graph-node-program-parameters node)
            (emit-u32 (rest (assoc (graph-node-kind node)
                                   *graph-node-kind-codes*)))
            (emit-u32 (gethash (first (graph-node-inputs node)) ordinals))
            (emit-u32 (if (graph-node-blend-p node)
                          (gethash (second (graph-node-inputs node)) ordinals)
                          #xFFFFFFFF))
            (emit-u32 (length parameters))
            (mapc #'emit-f32 parameters)
            (emit-text text)))))
    (coerce bytes '(simple-array (unsigned-byte 8) (*)))))

(defun native-raw-render-graph (input-pathname output-pathname graph
                                &key lens-profile-model lens-name focal-reducer
                                  lens-focal-length
                                  lens-crop-factor (grain-seed 0)
                                  (max-width 0) (max-height 0)
                                  (jpeg-quality 92) output-format cache-p
                                  draft-p viewport progress
                                  (durable-p t)
                                  (demosaic (getf *stage-identity-plist*
                                                  :demosaic)))
  "Render INPUT-PATHNAME through the node GRAPH via the version 3 bridge.

DURABLE-P asks the bridge to fsync the written file before returning. An
export wants that; a preview-cache entry does not, since losing one costs a
re-render rather than a photograph, and the fsyncs it then skips were
themselves most of a cache write's own latency.

DRAFT-P asks the bridge to develop at half resolution. Only a preview may.

VIEWPORT, when given, is a list of four fractions of the oriented frame — left,
top, width, height — and asks for only that part of it. A zoomed preview shows a
fraction of the frame, and developing the rest is the largest waste left in the
interactive path. Never given for an export: an export is the whole photograph
by definition.

Returns OUTPUT-PATHNAME and a second value: whether the delivered file is
actually a window of a larger frame rather than the whole of it. A caller
cannot reliably recover this from the file's own pixel dimensions, since a
genuine window that keeps one whole dimension of the frame is the same size
as that frame on that axis."
  (native-library-load)
  (native-render-require-compatible)
  (unless (>= (native-bridge-version) 3)
    (error 'native-library-incompatible
           :message "bridge ABI does not provide raw render v3"))
  (let ((program (graph->program-bytes graph)))
    (flet ((invoke (lens-pointer name-pointer)
             (with-foreign-object (frame '(:struct render-frame-v1))
               (flet ((setting (name value)
                        (setf (foreign-slot-value
                               frame '(:struct render-frame-v1) name)
                              value)))
                 (setting 'struct-size
                          (foreign-type-size '(:struct render-frame-v1)))
                 (setting 'version 1)
                 (setting 'output-format (ecase output-format
                                           (:jpeg 1)
                                           (:tiff 2)
                                           (:avif 3)
                                           (:webp 4)))
                 (setting 'max-width max-width)
                 (setting 'max-height max-height)
                 (setting 'jpeg-quality jpeg-quality)
                 (setting 'grain-seed grain-seed)
                 (setting 'focal-reducer (float (or focal-reducer 1.0) 0.0))
                 (setting 'lens-crop-factor
                          (float (or lens-crop-factor 0.0) 0.0))
                 (setting 'lens-profile-model lens-pointer)
                 (setting 'lens-name name-pointer)
                 (setting 'flags (frame-flags draft-p demosaic durable-p))
                 (setting 'progress
                          (if progress
                              (cffi:callback render-progress-trampoline)
                              (cffi:null-pointer)))
                 (setting 'progress-context (cffi:null-pointer))
                 (let ((slot (cffi:foreign-slot-pointer
                              frame '(:struct render-frame-v1) 'viewport))
                       (values (or viewport '(0.0 0.0 0.0 0.0))))
                   (loop for index below 4
                         for value in values
                         do (setf (mem-aref slot :float index)
                                  (float value 0.0))))
                 (setting 'focal-length
                          (float (or lens-focal-length 0.0) 0.0)))
               (with-foreign-pointer (buffer (length program))
                 (loop for octet across program
                       for index from 0
                       do (setf (mem-aref buffer :uint8 index) octet))
                 (with-foreign-object (out-narrowed :uint32)
                   (setf (cffi:mem-ref out-narrowed :uint32) 0)
                   (with-foreign-pointer (error-buffer
                                          *native-error-buffer-size*)
                     (let ((status
                             #+sbcl
                             (sb-int:with-float-traps-masked
                                 (:invalid :divide-by-zero :overflow
                                  :underflow :inexact)
                               (%raw-render-v3
                                (render-source-namestring input-pathname)
                                (namestring output-pathname)
                                frame buffer (length program)
                                (if cache-p 1 0) out-narrowed error-buffer
                                *native-error-buffer-size*))
                             #-sbcl
                             (%raw-render-v3
                              (render-source-namestring input-pathname)
                              (namestring output-pathname)
                              frame buffer (length program)
                              (if cache-p 1 0) out-narrowed error-buffer
                              *native-error-buffer-size*)))
                       (unless (zerop status)
                         (error 'raw-render-error
                                :input-pathname input-pathname
                                :output-pathname output-pathname
                                :status status
                                :message (native-error-message
                                          error-buffer)))
                       (plusp (cffi:mem-ref out-narrowed :uint32)))))))))
      (let ((*render-progress-hook* progress))
        (with-optional-foreign-string (lens-pointer lens-profile-model)
          (with-optional-foreign-string (name-pointer lens-name)
            (values output-pathname
                    (invoke lens-pointer name-pointer))))))))

(defun native-raw-render-graph-rgb (input-pathname graph rgb-buffer capacity
                                    &key lens-profile-model lens-name
                                      focal-reducer lens-focal-length
                                      lens-crop-factor (grain-seed 0)
                                      (max-width 0) (max-height 0) cache-p
                                      draft-p viewport progress
                                      (demosaic (getf *stage-identity-plist*
                                                      :demosaic)))
  "Render INPUT-PATHNAME through GRAPH into the foreign RGB-BUFFER.

The live-preview hot path: no JPEG encode and no file. Returns the oriented
image width and height, and whether the delivered image is actually a
window of a larger frame rather than the whole of it, as three values. A
caller cannot reliably recover the third from the first two alone, since a
genuine window that keeps one whole dimension of the frame is the same
size as that frame on that axis."
  (native-library-load)
  (native-render-require-compatible)
  (unless (>= (native-bridge-version) 3)
    (error 'native-library-incompatible
           :message "bridge ABI does not provide raw render v3"))
  (let ((program (graph->program-bytes graph)))
    (flet ((invoke (lens-pointer name-pointer)
             (with-foreign-object (frame '(:struct render-frame-v1))
               (flet ((setting (name value)
                        (setf (foreign-slot-value
                               frame '(:struct render-frame-v1) name)
                              value)))
                 (setting 'struct-size
                          (foreign-type-size '(:struct render-frame-v1)))
                 (setting 'version 1)
                 (setting 'output-format 1)
                 (setting 'max-width max-width)
                 (setting 'max-height max-height)
                 (setting 'jpeg-quality 92)
                 (setting 'grain-seed grain-seed)
                 (setting 'focal-reducer (float (or focal-reducer 1.0) 0.0))
                 (setting 'lens-crop-factor
                          (float (or lens-crop-factor 0.0) 0.0))
                 (setting 'lens-profile-model lens-pointer)
                 (setting 'lens-name name-pointer)
                 (setting 'flags (frame-flags draft-p demosaic))
                 (setting 'progress
                          (if progress
                              (cffi:callback render-progress-trampoline)
                              (cffi:null-pointer)))
                 (setting 'progress-context (cffi:null-pointer))
                 (let ((slot (cffi:foreign-slot-pointer
                              frame '(:struct render-frame-v1) 'viewport))
                       (values (or viewport '(0.0 0.0 0.0 0.0))))
                   (loop for index below 4
                         for value in values
                         do (setf (mem-aref slot :float index)
                                  (float value 0.0))))
                 (setting 'focal-length
                          (float (or lens-focal-length 0.0) 0.0)))
               (with-foreign-pointer (program-buffer (length program))
                 (loop for octet across program
                       for index from 0
                       do (setf (mem-aref program-buffer :uint8 index) octet))
                 (with-foreign-object (out-width :uint32)
                   (with-foreign-object (out-height :uint32)
                     (with-foreign-object (out-narrowed :uint32)
                       (setf (cffi:mem-ref out-narrowed :uint32) 0)
                       (with-foreign-pointer (error-buffer
                                              *native-error-buffer-size*)
                         (let ((status
                                 #+sbcl
                                 (sb-int:with-float-traps-masked
                                     (:invalid :divide-by-zero :overflow
                                      :underflow :inexact)
                                   (%raw-render-rgb-v1
                                    (render-source-namestring input-pathname)
                                    frame program-buffer (length program)
                                    rgb-buffer capacity
                                    out-width out-height out-narrowed
                                    (if cache-p 1 0) error-buffer
                                    *native-error-buffer-size*))
                                 #-sbcl
                                 (%raw-render-rgb-v1
                                  (render-source-namestring input-pathname)
                                  frame program-buffer (length program)
                                  rgb-buffer capacity
                                  out-width out-height out-narrowed
                                  (if cache-p 1 0) error-buffer
                                  *native-error-buffer-size*)))
                           (unless (zerop status)
                             (error 'raw-render-error
                                    :input-pathname input-pathname
                                    :output-pathname nil
                                    :status status
                                    :message (native-error-message
                                              error-buffer)))
                           (values
                            (cffi:mem-ref out-width :uint32)
                            (cffi:mem-ref out-height :uint32)
                            (plusp (cffi:mem-ref out-narrowed :uint32))))))))))))
      (with-optional-foreign-string (lens-pointer lens-profile-model)
        (with-optional-foreign-string (name-pointer lens-name)
          (invoke lens-pointer name-pointer))))))

(defcfun ("orfeus_raw_decode_v1" %raw-decode-v1) :int32
  (input-path :string)
  (flags :uint32)
  (max-width :uint32)
  (max-height :uint32)
  (cache-mode :uint32)
  (error-buffer :pointer)
  (error-capacity :size))

(defun native-raw-decode (input-pathname &key (max-width 0) (max-height 0)
                                           draft-p (cache-p t))
  "Decode INPUT-PATHNAME into the bridge's cache without rendering anything.

Returns T when the decode succeeded. A caller runs this to spend a wait it
would otherwise sit through — reading the lens description out of the file, in
practice — on work the render is about to need anyway."
  (native-library-load)
  ;; Without the cache the decode has nowhere to land and the render would do
  ;; it again, so there is nothing to gain and a whole image to waste.
  (unless (and cache-p (>= (native-bridge-version) 4))
    (return-from native-raw-decode nil))
  (with-foreign-pointer (error-buffer *native-error-buffer-size*)
    (zerop (with-native-float-traps
             (%raw-decode-v1 (namestring input-pathname)
                             (if draft-p +frame-flag-draft+ 0)
                             max-width max-height (if cache-p 1 0)
                             error-buffer *native-error-buffer-size*)))))

(defcfun ("orfeus_raw_as_shot_kelvin_v1" %raw-as-shot-kelvin-v1) :int32
  (input-path :string)
  (cache-mode :uint32)
  (kelvin :pointer)
  (error-buffer :pointer)
  (error-capacity :size))

(defun native-as-shot-kelvin (input-pathname &key (cache-p t))
  "Return the colour temperature INPUT-PATHNAME's camera balanced for, or NIL.

NIL when the file's metadata does not identify one, which is also what a bridge
too old to answer reports."
  (native-library-load)
  (when (< (native-bridge-version) 5)
    (return-from native-as-shot-kelvin nil))
  (with-foreign-object (kelvin :float)
    (with-foreign-pointer (error-buffer *native-error-buffer-size*)
      (let ((status (with-native-float-traps
                      (%raw-as-shot-kelvin-v1 (namestring input-pathname)
                                              (if cache-p 1 0) kelvin
                                              error-buffer
                                              *native-error-buffer-size*))))
        (when (zerop status)
          (let ((value (cffi:mem-ref kelvin :float)))
            (when (plusp value) value)))))))

(defcfun ("orfeus_raw_oriented_dimensions_v1" %raw-oriented-dimensions-v1) :int32
  (input-path :string)
  (cache-mode :uint32)
  (out-width :pointer)
  (out-height :pointer)
  (error-buffer :pointer)
  (error-capacity :size))

(defun native-oriented-dimensions (input-pathname &key (cache-p t))
  "Return INPUT-PATHNAME's own oriented pixel dimensions, or NIL.

Width and height after the file's EXIF orientation turns the sensor's own
axes, matching what a render of it delivers once oriented -- the frame a
graph's crop, rotate and flip nodes, and whatever a preview shows on
screen, all measure themselves against. NIL from a bridge too old to
answer, the same as any other failure here."
  (native-library-load)
  (when (< (native-bridge-version) 12)
    (return-from native-oriented-dimensions nil))
  (with-foreign-object (out-width :uint32)
    (with-foreign-object (out-height :uint32)
      (with-foreign-pointer (error-buffer *native-error-buffer-size*)
        (let ((status (with-native-float-traps
                        (%raw-oriented-dimensions-v1
                         (namestring input-pathname) (if cache-p 1 0)
                         out-width out-height
                         error-buffer *native-error-buffer-size*))))
          (when (zerop status)
            (values (cffi:mem-ref out-width :uint32)
                    (cffi:mem-ref out-height :uint32))))))))

(defcfun ("orfeus_raw_camera_aspect_crop_v1" %raw-camera-aspect-crop-v1) :int32
  (input-path :string)
  (output :pointer)
  (output-capacity :size)
  (error-buffer :pointer)
  (error-capacity :size))

(defparameter *camera-aspect-crop-buffer-size* 128)

(defun native-camera-aspect-crop (input-pathname)
  "Return the in-camera aspect-ratio crop INPUT-PATHNAME's maker notes record,
as a list (LEFT TOP WIDTH HEIGHT), each 0..1 in the same display-oriented
fractions a :CROP node's params already use -- or NIL when the file names no
such crop, asks for the full 4:3 frame, is not an Olympus/OM System RAW, or
the loaded bridge predates this.

The OM-1 and Pen-F let a photograph be shot pre-cropped -- 1:1, 16:9, 3:2,
3:4 -- on top of the sensor's native 4:3; the RAW pixel data is never
physically cropped, only a maker-note tag records the rectangle meant. Reading
it costs one small read of the file's own maker notes, nothing like a RAW
decode."
  (native-library-load)
  (when (< (native-bridge-version) 13)
    (return-from native-camera-aspect-crop nil))
  (with-foreign-pointer (output *camera-aspect-crop-buffer-size*)
    (with-foreign-pointer (error-buffer *native-error-buffer-size*)
      (let ((status (with-native-float-traps
                      (%raw-camera-aspect-crop-v1
                       (namestring input-pathname)
                       output *camera-aspect-crop-buffer-size*
                       error-buffer *native-error-buffer-size*))))
        (when (zerop status)
          (let ((text (foreign-string-to-lisp output :encoding :utf-8)))
            (when (plusp (length text))
              (mapcar (lambda (field)
                        (let ((*read-eval* nil)
                              (*read-default-float-format* 'double-float))
                          (float (read-from-string field) 1.0d0)))
                      (uiop:split-string text :separator '(#\Tab))))))))))

(defcfun ("orfeus_image_signature_v1" %image-signature-v1) :int32
  (path :string)
  (signature :pointer)
  (error-buffer :pointer)
  (error-capacity :size))

(defun native-image-signature (pathname)
  "Return a 64-bit perceptual signature of the image at PATHNAME, or NIL."
  (native-library-load)
  (when (< (native-bridge-version) 6)
    (return-from native-image-signature nil))
  (with-foreign-object (signature :uint64)
    (with-foreign-pointer (error-buffer *native-error-buffer-size*)
      (let ((status (with-native-float-traps
                      (%image-signature-v1 (namestring pathname) signature
                                           error-buffer
                                           *native-error-buffer-size*))))
        (when (zerop status)
          (cffi:mem-ref signature :uint64))))))

(defcfun ("orfeus_image_focus_v1" %image-focus-v1) :int32
  (path :string)
  (focus :pointer)
  (error-buffer :pointer)
  (error-capacity :size))

(defun native-image-focus (pathname)
  "Return how well PATHNAME is focused, as three values, or NIL.

The values are the blur radius of the best-focused part of the frame in pixels
at a 1600-pixel long edge, the same for the middling part, and how much of the
frame carried enough edge structure to judge at all. Read the radius as unknown
when that last one is near zero: a frame of sky says nothing about focus."
  (native-library-load)
  (when (< (native-bridge-version) 7)
    (return-from native-image-focus nil))
  (with-foreign-object (focus :float 3)
    (with-foreign-pointer (error-buffer *native-error-buffer-size*)
      (let ((status (with-native-float-traps
                      (%image-focus-v1 (namestring pathname) focus
                                       error-buffer
                                       *native-error-buffer-size*))))
        (when (zerop status)
          (values (cffi:mem-aref focus :float 0)
                  (cffi:mem-aref focus :float 1)
                  (cffi:mem-aref focus :float 2)))))))


(defcfun ("orfeus_lens_profile_match_v1" %lens-profile-match-v1) :int32
  (make :string)
  (model :string)
  (lens-name :string)
  (focal :float)
  (explicit-profile :pointer)
  (focal-reducer :float)
  (crop-factor :float)
  (output :pointer)
  (output-capacity :size)
  (error-buffer :pointer)
  (error-capacity :size))

(defcfun ("orfeus_lens_profiles_v1" %lens-profiles-v1) :int32
  (make :string)
  (model :string)
  (query :string)
  (focal :float)
  (output :pointer)
  (output-capacity :size)
  (error-buffer :pointer)
  (error-capacity :size))

(defparameter *lens-listing-buffer-size* (* 256 1024)
  "Where a lens profile listing starts; it grows when the bridge asks.")

(defun lens-profile-record (line &key (crop-factor-key :crop-factor))
  "Parse one tab-separated lens profile LINE from the bridge into a plist.

The fifth field is stored under CROP-FACTOR-KEY: a match reports the crop the
correction would use, a listing the crop the profile was calibrated on, and the
two are not the same number for a full-frame lens on a Four Thirds body."
  (let ((fields (uiop:split-string line :separator '(#\Tab))))
    (flet ((field (index) (nth index fields))
           (number (index)
             (let ((text (nth index fields)))
               (and text (plusp (length text))
                    (ignore-errors
                      (let ((*read-eval* nil)
                            (*read-default-float-format* 'single-float))
                        (float (read-from-string text) 1.0)))))))
      (let ((letters (or (field 3) "")))
        (list :model (field 0)
              :display (field 1)
              :maker (field 2)
              :distortion-p (and (find #\D letters) t)
              :chromatic-aberration-p (and (find #\T letters) t)
              :vignetting-p (and (find #\V letters) t)
              crop-factor-key (number 4)
              :focal-min (number 5)
              :focal-max (number 6)
              :mounts (field 7)
              :mountable-p (equal (field 8) "1"))))))

(defun native-lens-profile-match (&key make model lens-name focal profile
                                    (focal-reducer 1.0) crop-factor)
  "Return the lens profile the bridge would correct with, or NIL and why not.

The first value is a plist with :MODEL, :DISPLAY, :MAKER, :DISTORTION-P,
:CHROMATIC-ABERRATION-P, :VIGNETTING-P and :CROP-FACTOR; the second, when the
first is NIL, is the message a render would have failed with. Asked before a
render so a photograph on a lens the database does not know is rendered once,
without the profile, rather than twice."
  (native-library-load)
  (when (< (native-bridge-version) 10)
    (return-from native-lens-profile-match
      (values nil "the native bridge predates lens profile lookup")))
  (with-optional-foreign-string (profile-pointer profile)
    (with-foreign-pointer (output 4096)
      (with-foreign-pointer (error-buffer *native-error-buffer-size*)
        (let ((status (with-native-float-traps
                        (%lens-profile-match-v1
                         (or make "") (or model "") (or lens-name "")
                         (float (or focal 0.0) 0.0)
                         profile-pointer
                         (float (or focal-reducer 1.0) 0.0)
                         (float (or crop-factor 0.0) 0.0)
                         output 4096
                         error-buffer *native-error-buffer-size*))))
          (if (zerop status)
              (lens-profile-record
               (foreign-string-to-lisp output :encoding :utf-8))
              (values nil (native-error-message error-buffer))))))))

(defun native-lens-profiles (&key make model query focal)
  "List lens profiles for a chooser, as plists like NATIVE-LENS-PROFILE-MATCH's
with :FOCAL-MIN, :FOCAL-MAX, :MOUNTS and :MOUNTABLE-P besides — and
:CALIBRATION-CROP-FACTOR, the crop of the body the profile was measured on, in
place of :CROP-FACTOR: a listing has no body to apply the profile to, and the
picker once wrote a full-frame lens's 1.0 down as the body's.

With a QUERY, every profile whose maker or name contains all of its words;
without one, every profile a body of MAKE and MODEL can mount. Profiles the body
can mount come first, then those that cover FOCAL."
  (native-library-load)
  (when (< (native-bridge-version) 10)
    (return-from native-lens-profiles '()))
  (loop with capacity = *lens-listing-buffer-size*
        repeat 6
        do (with-foreign-pointer (output capacity)
             (with-foreign-pointer (error-buffer *native-error-buffer-size*)
               (let ((status (with-native-float-traps
                               (%lens-profiles-v1
                                (or make "") (or model "") (or query "")
                                (float (or focal 0.0) 0.0)
                                output capacity
                                error-buffer *native-error-buffer-size*))))
                 (cond ((zerop status)
                        (return
                          (mapcar (lambda (line)
                                    (lens-profile-record
                                     line
                                     :crop-factor-key :calibration-crop-factor))
                                  (remove ""
                                          (uiop:split-string
                                           (foreign-string-to-lisp
                                            output :encoding :utf-8)
                                           :separator '(#\Newline))
                                          :test #'string=))))
                       ((= status 7)
                        ;; The listing did not fit: come back with more room.
                        (setf capacity (* 4 capacity)))
                       (t
                        (error 'raw-render-error
                               :input-pathname nil
                               :output-pathname nil
                               :status status
                               :message (native-error-message error-buffer)))))))
        finally (return '())))

(defun dng-original-filename (pathname)
  "Return the embedded original filename recorded by DNG PATHNAME."
  (native-library-load)
  (with-foreign-pointer (filename-buffer *native-filename-buffer-size*)
    (with-foreign-pointer (error-buffer *native-error-buffer-size*)
      (let ((status (with-native-float-traps
                      (%dng-original-filename
                       (namestring pathname)
                       filename-buffer *native-filename-buffer-size*
                       error-buffer *native-error-buffer-size*))))
        (unless (zerop status)
          (error 'dng-original-error
                 :pathname pathname
                 :status status
                 :message (native-error-message error-buffer)))
        (foreign-string-to-lisp filename-buffer :encoding :utf-8)))))

(defun dng-extract-original (dng-pathname output-pathname
                             &key (if-exists :error))
  "Extract and digest-verify the original RAW from DNG-PATHNAME.

OUTPUT-PATHNAME is never the input file. IF-EXISTS accepts :ERROR or
:SUPERSEDE. The output is written only after successful decompression and
verification by the Rust bridge."
  (when (probe-file output-pathname)
    (ecase if-exists
      (:error (restart-case
                  (error 'output-file-exists :pathname output-pathname)
                (overwrite ()
                  :report "Replace the existing output file.")))
      (:supersede nil)))
  (native-library-load)
  (with-foreign-pointer (error-buffer *native-error-buffer-size*)
    (let ((status (with-native-float-traps
                    (%dng-extract-original
                     (namestring dng-pathname)
                     (namestring output-pathname)
                     error-buffer *native-error-buffer-size*))))
      (unless (zerop status)
        (error 'dng-original-error
               :pathname dng-pathname
               :output-pathname output-pathname
               :status status
               :message (native-error-message error-buffer)))))
  output-pathname)
