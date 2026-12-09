(cl:defpackage #:peterson-vankoughnett/build
  (:documentation "Build and test the SBCL executable without mixing release and development FASLs.")
  (:use #:cl))

(cl:in-package #:peterson-vankoughnett/build)

(require ':asdf)

#+win32
(defun stage-windows-runtime (root)
  ;; A dynamically linked SBCL needs its zstd DLL even for an uncompressed
  ;; image. Ask the loader for the actual module; PATH may contain other builds.
  (let ((module (sb-alien:alien-funcall
                 (sb-alien:extern-alien "GetModuleHandleA" (function sb-sys:system-area-pointer sb-alien:c-string))
                 "libzstd.dll")))
    (unless (zerop (sb-sys:sap-int module))
      (let* ((capacity 32768)
             (buffer (make-array (* 2 capacity) :element-type '(unsigned-byte 8)))
             (source (sb-sys:with-pinned-objects (buffer)
                       (let ((n (sb-alien:alien-funcall
                                 (sb-alien:extern-alien "GetModuleFileNameW"
                                   (function sb-alien:unsigned-long sb-sys:system-area-pointer
                                             sb-sys:system-area-pointer sb-alien:unsigned-long))
                                 module (sb-sys:vector-sap buffer) capacity)))
                         (unless (< 0 n capacity) (error "Cannot locate the loaded libzstd.dll."))
                         (sb-ext:octets-to-string buffer :end (* 2 n) :external-format ':utf-16le)))))
        (uiop:copy-file source (ensure-directories-exist (merge-pathnames #p"build/libzstd.dll" root)))))))

(let* ((root (uiop:pathname-directory-pathname *load-truename*))
       (cache (merge-pathnames #p"build/release-cache/" root))
       (args (uiop:command-line-arguments)))
  (cond
    ((equal args '("clean"))
     (uiop:delete-file-if-exists (merge-pathnames #+win32 "build/pv.exe" #-win32 "build/pv" root))
     #+win32 (uiop:delete-file-if-exists (merge-pathnames "build/libzstd.dll" root))
     (uiop:delete-directory-tree cache :validate t :if-does-not-exist ':ignore))
    (t
     (unless (member args '(nil ("release") ("test")) :test #'equal)
       (error "Usage: sbcl --script build.lisp [release|test|clean]"))
     (pushnew ':coalton-release *features*)
     (asdf:initialize-output-translations
      `(:output-translations (t (,cache :implementation)) :ignore-inherited-configuration))
     (load (merge-pathnames "load.lisp" root))
     (unless (uiop:symbol-call '#:coalton-impl/settings '#:coalton-release-p)
       (error "Refusing to build the release executable with Coalton in development mode."))
     (cond
       ((equal args '("test"))
        (asdf:test-system "peterson-vankoughnett")
        (let* ((exe (asdf:output-file 'asdf:program-op "peterson-vankoughnett/cli"))
               (output (uiop:run-program (list (uiop:native-namestring exe) "5" "25" "35")
                                         :directory (uiop:temporary-directory)
                                         :environment (remove "PATH" (sb-ext:posix-environ) :test #'string-equal
                                                              :key (lambda (s) (subseq s 0 (position #\= s))))
                                         :output ':string :error-output *error-output*)))
          (unless (search "obstructed at order 29" output)
            (error "Standalone executable returned unexpected output:~%~A" output))))
       (t
        #+win32 (stage-windows-runtime root)
        (format t "~&Release target: ~A~%" (asdf:output-file 'asdf:program-op "peterson-vankoughnett/cli"))
        (asdf:make "peterson-vankoughnett/cli"))))))
