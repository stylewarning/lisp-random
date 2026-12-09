(cl:defpackage #:peterson-vankoughnett/loader
  (:documentation "Bootstrap the engine in a fresh Lisp using the selected Coalton checkout without changing branches.")
  (:use #:cl))

(cl:in-package #:peterson-vankoughnett/loader)

(require ':asdf)

(let* ((here (uiop:pathname-directory-pathname *load-truename*))
       (root (uiop:ensure-directory-pathname
              (or (uiop:getenvp "COALTON_HOME")
                  (merge-pathnames #p".deps/coalton/" here))))
       (branch "stylewarning-numerics-library-redesign")
       (revision "70de52556e24833b2e359c10b7b3feed5df41278"))
  (unless (probe-file (merge-pathnames "coalton.asd" root))
    (error "No Coalton checkout at ~A. Set COALTON_HOME or follow the README." root))
  (flet ((git-ref (&rest args)
           (uiop:run-program (append (list "git" "-C" (uiop:native-namestring root)
                                           "rev-parse") args)
                             :output ':string :error-output *error-output*)))
    (unless (or (string= branch (string-right-trim '(#\Return #\Newline)
                                                   (git-ref "--abbrev-ref" "HEAD")))
                (string= revision (string-right-trim '(#\Return #\Newline) (git-ref "HEAD"))))
      (error "~A must be on ~A or at the tested revision ~A." root branch revision)))
  (unless (find-package '#:ql)
    (let* ((file #p"quicklisp/setup.lisp")
           (setup (or (probe-file (merge-pathnames file (user-homedir-pathname)))
                      ;; MSYS Make may set HOME to a different directory from native SBCL.
                      #+win32 (let ((profile (uiop:getenvp "USERPROFILE")))
                                (when profile
                                  (probe-file (merge-pathnames file (uiop:ensure-directory-pathname profile))))))))
      (when setup (load setup))))
  (push (truename root) asdf:*central-registry*)
  (dolist (name '("coalton-compiler" "coalton-asdf" "coalton"))
    (unless (equalp (truename root) (truename (asdf:system-source-directory name)))
      (error "ASDF selected ~A outside ~A. Start a fresh Lisp." name root)))
  (asdf:load-asd (merge-pathnames "peterson-vankoughnett.asd" here)))

(asdf:load-system "peterson-vankoughnett")
