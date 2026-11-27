(in-package #:orfeus)

(defparameter *raw-file-types*
  '("3fr" "ari" "arw" "cr2" "cr3" "crm" "crw" "dcr" "dcs" "dng" "erf"
    "fff" "iiq" "kdc" "mef" "mos" "mrw" "nef" "nrw" "orf" "ori" "pef"
    "qtk" "raf" "raw" "rw2" "rwl" "srw" "x3f")
  "Lower-case RAW extensions the rawler decoder accepts.

Mirrors rawler 0.7.2's SUPPORTED_FILES_EXT. Keep this list in step with the
rawler version pinned in native/Cargo.toml.")

(defun raw-file-type-p (type)
  "Return true when TYPE names a RAW file Orfeus can import."
  (and type
       (stringp type)
       (member (string-downcase type) *raw-file-types* :test #'string=)
       t))

(defun raw-file-pathname-p (pathname)
  "Return true when PATHNAME names a RAW file Orfeus can import."
  (raw-file-type-p (pathname-type pathname)))
