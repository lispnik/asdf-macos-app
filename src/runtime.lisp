;;;; runtime.lisp -- code that survives the image dump and runs inside the .app.

(in-package #:asdf-macos-app)

(defvar *bundle-root* nil
  "Pathname of the .app directory this image is running from, or NIL.")

(defvar *entry-point* nil
  "User entry point, stashed before the dump. A string, symbol or function.")

(defvar *log-to-file* t
  "When true, *standard-output* and *error-output* are redirected to
~/Library/Logs/<bundle-name>.log, since Finder-launched apps have no tty.
Set from the system's :BUNDLE-LOG option at dump time.")

(defvar *log-max-bytes* 1048576
  "Rotate the log once it exceeds this. NIL disables rotation, which means an
app that logs on every launch grows a file forever.")

(defvar *app-name* "app")

(defvar *helpers* '()
  "The bundle's helper executables: (name entry-point log-p) for each, the entry
point resolved before the dump.  A helper is another copy of the runtime in
Contents/MacOS/, sharing the application's core; the toplevel tells which it is
running as by the name it was started under.")

(defun running-in-bundle-p () (and *bundle-root* t))

(defun bundle-root ()
  (or *bundle-root*
      (setf *bundle-root* (locate-bundle-root))))

(defun locate-bundle-root ()
  "Walk up from the running executable looking for Foo.app/Contents/MacOS/exe,
or Foo.appex/Contents/MacOS/exe for a helper inside an app extension."
  (let* ((exe (or (ignore-errors (uiop:argv0))
                  #+sbcl (namestring sb-ext:*runtime-pathname*)))
         (dirs (and exe (pathname-directory (uiop:parse-native-namestring exe)))))
    (when (and dirs (>= (length dirs) 4))
      (let ((tail (last dirs 2))
            (appdir (car (last dirs 3))))
        (when (and (equal (first tail) "Contents")
                   (equal (second tail) "MacOS")
                   (stringp appdir)
                   (or (uiop:string-suffix-p appdir ".app")
                       (uiop:string-suffix-p appdir ".appex")))
          (make-pathname :directory (butlast dirs 2)
                         :name nil :type nil :version nil))))))

(defun bundle-subdir (&rest components)
  (let ((root (bundle-root)))
    (when root
      (uiop:merge-pathnames*
       (uiop:parse-unix-namestring (format nil "~{~a/~}" components))
       root))))

(defun bundle-resource (&optional relative)
  "Pathname of Contents/Resources, or of RELATIVE within it."
  (let ((res (bundle-subdir "Contents" "Resources")))
    (if (and res relative)
        (uiop:merge-pathnames* (uiop:parse-unix-namestring relative) res)
        res)))

(defun bundle-frameworks ()
  (bundle-subdir "Contents" "Frameworks"))

;;; ------------------------------------------------------------------
;;; toplevel

(defun resolve-entry-point (spec)
  (etypecase spec
    (function spec)
    (symbol (fdefinition spec))
    (string
     (let ((sym (uiop:safe-read-from-string spec :package :cl-user)))
       (unless (and (symbolp sym) (fboundp sym))
         (error "Entry point ~s does not name a function." spec))
       (fdefinition sym)))))

(defun register-foreign-directory ()
  "Push Contents/Frameworks onto CFFI's search path, if CFFI is present."
  (let ((dir (bundle-frameworks))
        (pkg (find-package "CFFI")))
    (when (and dir pkg)
      (let ((var (find-symbol "*FOREIGN-LIBRARY-DIRECTORIES*" pkg)))
        (when (and var (boundp var))
          (pushnew dir (symbol-value var) :test #'equal))))))

(defun use-bundled-contribs ()
  "Make Contents/Resources/sbcl/ SBCL's home, if the bundle has contribs there.

SBCL finds its home at startup, relative to the runtime: ../lib/sbcl/ from
Contents/MacOS/, which a bundle cannot have (see +CONTRIB-HOME+).  Left alone it
finds nothing, and REQUIRE has nowhere to look."
  (let ((home (bundle-resource "sbcl/")))
    (when (and home (uiop:directory-exists-p (uiop:subpathname home "contrib/")))
      (setf sb-sys::*sbcl-homedir-pathname* home))))

;;; The bundle's paths, before anything else restores ---------------------------
;;;
;;; Libraries that close their foreign libraries before the dump and reopen them
;;; in a restore hook -- im does, so the saved image records none of them -- do
;;; it before the toplevel runs.  If Contents/Frameworks is only added to CFFI's
;;; search path in the toplevel, such a library is reopened from CFFI's default
;;; directories instead: /opt/homebrew/lib on a Mac with Homebrew, which leaves
;;; the process with Homebrew's copy beside the bundle's, and nothing at all on
;;; a Mac without it.  So the bundle's paths are set up in a restore hook of
;;; their own, put where it runs before every other one.

(defun %bundle-restore-hook ()
  "Find the bundle, put Contents/Frameworks first on CFFI's search path, and
make Contents/Resources/sbcl/ SBCL's home.  Runs first of the restore hooks."
  (setf *bundle-root* (locate-bundle-root))
  (register-foreign-directory)
  (use-bundled-contribs))

(defun %library-init-hook ()
  "Run when a core with callable exports starts in an extension: what
UIOP:RESTORE-IMAGE would have run, there being no toplevel to run it."
  (uiop:call-image-restore-hook))

(defun install-bundle-restore-hook ()
  "Make %BUNDLE-RESTORE-HOOK the first restore hook to run.  UIOP runs them in
the order they were registered, the reverse of the list, so it goes last in the
list; called just before the dump, when every other hook is registered."
  (setf uiop:*image-restore-hook*
        (append (remove '%bundle-restore-hook uiop:*image-restore-hook*)
                (list '%bundle-restore-hook))))

(defparameter +log-override-variable+ "MACOS_APP_LOG"
  "Environment variable that redirects the app's log. Useful for debugging a
shipped bundle, and for tests that must not write to the real home directory.")

(defun app-log-file ()
  (let ((override (uiop:getenv +log-override-variable+)))
    (if (and override (plusp (length override)))
        (uiop:parse-native-namestring override)
        (merge-pathnames (format nil "Library/Logs/~a.log" *app-name*)
                         (user-homedir-pathname)))))

(defun rotate-log (log)
  "Keep one previous generation, so a long-lived app cannot fill the disk."
  (let ((size (ignore-errors
               (with-open-file (s log :element-type '(unsigned-byte 8))
                 (file-length s)))))
    (when (and size *log-max-bytes* (> size *log-max-bytes*))
      (ignore-errors
       (uiop:rename-file-overwriting-target
        log (make-pathname :type (format nil "~a.1" (or (pathname-type log) "log"))
                           :defaults log))))))

(defun clean-arguments (args)
  "Finder used to pass -psn_0_NNNN; drop anything that looks like it."
  (remove-if (lambda (a) (and (stringp a) (uiop:string-prefix-p "-psn_" a)))
             args))

(defun executable-name-of (argv0)
  "The file name the process was started as, from ARGV0."
  (and argv0 (plusp (length argv0))
       (let ((slash (position #\/ argv0 :from-end t)))
         (if slash (subseq argv0 (1+ slash)) argv0))))

(defun running-executable ()
  "The path of the executable this process is running.

Not UIOP:ARGV0, which answers argv[0] only in an image dumped as an
executable, and the bundle's is a core beside a runtime: there it answers NIL,
whatever the process was started as.  SBCL's *RUNTIME-PATHNAME* is the
runtime's own path, which for a helper is the helper's."
  (or #+sbcl (and sb-ext:*runtime-pathname* (namestring sb-ext:*runtime-pathname*))
      (ignore-errors (uiop:argv0))))

(defun started-as-helper (&optional (executable (running-executable)))
  "The entry of *HELPERS* this process was started as, or NIL for the
application itself."
  (let ((name (executable-name-of executable)))
    (and name (assoc name *helpers* :test #'string=))))

(defun %app-toplevel ()
  "The dumped image's entry point. Sets up the bundle environment, then
calls the user's entry point -- or a helper's, when started as one."
  ;; Done already by %BUNDLE-RESTORE-HOOK, and again in case something
  ;; removed it from the restore hooks; each step is idempotent.
  (%bundle-restore-hook)
  ;; Finder launches with cwd = /
  (setf *default-pathname-defaults* (user-homedir-pathname))
  (let* ((helper (started-as-helper))
         (entry (if helper (second helper) *entry-point*))
         (log (and (if helper (third helper) *log-to-file*)
                   (running-in-bundle-p) (app-log-file))))
    (flet ((go! ()
             (setf uiop:*command-line-arguments*
                   (clean-arguments uiop:*command-line-arguments*))
             (funcall (resolve-entry-point entry))))
      (handler-case
          (if log
              (progn
                (ensure-directories-exist log)
                (rotate-log log)
                (with-open-file (out log :direction :output
                                         :if-exists :append
                                         :if-does-not-exist :create)
                  (let ((*standard-output* out)
                        (*error-output* out)
                        (*trace-output* out))
                    (go!))))
              (go!))
        (error (e)
          (when log
            (ignore-errors
             (with-open-file (out log :direction :output
                                      :if-exists :append
                                      :if-does-not-exist :create)
               (format out "~&Fatal: ~a~%" e)
               (uiop:print-backtrace :stream out :condition e))))
          (uiop:quit 70))))
    (uiop:quit 0)))
