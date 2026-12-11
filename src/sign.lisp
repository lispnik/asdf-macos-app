;;;; sign.lisp -- codesign, entitlements, notarization.

(in-package #:asdf-macos-app)

(defparameter +sbcl-entitlements+
  '(:dict
    ;; SBCL allocates writable-executable memory for compiled code.
    ("com.apple.security.cs.allow-unsigned-executable-memory" . :true)
    ("com.apple.security.cs.allow-jit"                        . :true)
    ;; Needed to dlopen dylibs we bundled ourselves.
    ("com.apple.security.cs.disable-library-validation"       . :true))
  "The minimum a hardened-runtime SBCL image needs in order to start.")

(defun entitlements-file (spec)
  (let ((e (spec-entitlements spec)))
    (etypecase e
      (null nil)
      (pathname e)
      (string (pathname e))
      (symbol
       (assert (eq e :sbcl-default))
       (let ((p (uiop:subpathname (resources-dir spec) "entitlements.plist")))
         (lint-plist (write-plist +sbcl-entitlements+ p))
         p)))))

(defun codesign (path identity &key entitlements hardened (timestamp t) identifier)
  "Sign PATH.  ENTITLEMENTS is a file, :PRESERVE to keep the ones it is signed
with already, or NIL for none."
  (run (append (list "/usr/bin/codesign" "--force" "--sign" identity)
               (when hardened '("--options" "runtime"))
               ;; ad-hoc signatures cannot be timestamped
               (when (and timestamp (not (string= identity "-"))) '("--timestamp"))
               (when identifier (list "--identifier" identifier))
               (cond ((eq entitlements :preserve)
                      '("--preserve-metadata=entitlements"))
                     (entitlements
                      (list "--entitlements" (uiop:native-namestring entitlements))))
               (list (string-right-trim "/" (uiop:native-namestring path))))))

(defun codesign-nested (path identity entitlements &key hardened identifier)
  "Sign nested code with ENTITLEMENTS, a form ENTITLEMENTS-FORM answers: a DSL
form is written to a temporary file for codesign and removed afterwards, so
that it is not left in the bundle as an unsealed file."
  (if (and (consp entitlements) (eq (car entitlements) :dict))
      (uiop:with-temporary-file (:pathname file :type "plist" :keep nil)
        (lint-plist (write-plist entitlements file))
        (codesign path identity :entitlements file :hardened hardened
                                :identifier identifier))
      (codesign path identity :entitlements entitlements :hardened hardened
                              :identifier identifier)))

(defparameter +code-bundle-types+ '("framework" "xpc" "app" "appex" "bundle")
  "Directory extensions that codesign treats as a unit rather than walking.")

(defun code-bundle-directory-p (directory)
  (let ((name (car (last (pathname-directory
                          (uiop:ensure-directory-pathname directory))))))
    (and (stringp name)
         (member (pathname-type (pathname name)) +code-bundle-types+
                 :test #'equal))))

(defun path-depth (path)
  (length (pathname-directory (uiop:ensure-directory-pathname path))))

(defun bundle-executable-name (bundle)
  "CFBundleExecutable from BUNDLE's Contents/Info.plist, or NIL."
  (let ((plist (uiop:subpathname bundle "Contents/Info.plist")))
    (when (probe-file plist)
      (multiple-value-bind (out err code)
          (run (list "/usr/bin/plutil" "-extract" "CFBundleExecutable" "raw" "-o" "-"
                     (uiop:native-namestring plist))
               :ignore-error-status t)
        (declare (ignore err))
        (and (zerop code) (string-trim '(#\Newline #\Space) out))))))

(defparameter +nested-code-directories+
  '("Frameworks/" "PlugIns/" "XPCServices/" "Helpers/" "Library/")
  "Where in a bundle's Contents/ code of its own may be nested.")

(defun collect-bundle-contents (bundle)
  "The code nested inside BUNDLE, which codesign does not sign when it signs
BUNDLE: what is in its Contents/MacOS/ besides its own executable and the core
link, and what is under the directories nested code goes in."
  (let ((contents (uiop:subpathname bundle "Contents/")))
    (when (uiop:directory-exists-p contents)
      ;; With no Info.plist to say, the executable is named as the bundle is.
      (let ((skip (list (or (bundle-executable-name bundle)
                            (pathname-name (car (last (pathname-directory bundle)))))
                        +core-name+)))
        (append (remove-if (lambda (path)
                             (member (file-namestring path) skip :test #'equal))
                           (let ((macos (uiop:subpathname contents "MacOS/")))
                             (and (uiop:directory-exists-p macos)
                                  (uiop:directory-files macos))))
                (loop for sub in +nested-code-directories+
                      append (collect-nested-code (uiop:subpathname contents sub))))))))

(defun collect-nested-code (directory)
  "Signable items under DIRECTORY.  A bundle is one item, and the code nested
inside it more; anything else is descended into.  An .appex from Xcode may
carry frameworks of its own, signed with another identity, and re-signing the
.appex alone leaves them so -- which notarization refuses."
  (let ((directory (uiop:ensure-directory-pathname directory)))
    (when (uiop:directory-exists-p directory)
      (append (uiop:directory-files directory)
              (loop for d in (uiop:subdirectories directory)
                    append (if (code-bundle-directory-p d)
                               (cons d (collect-bundle-contents d))
                               (collect-nested-code d)))))))

(defun nested-code-paths (spec)
  "Everything inside the bundle that must be signed before the bundle itself.
Globbing Frameworks/*.dylib is not enough: .framework and .xpc bundles, helper
executables beside the main one, and login items all count as nested code."
  (let* ((main (executable-path spec))
         (main-name (file-namestring main))
         ;; The core link is not nested code.  It is a symlink to a resource,
         ;; and codesign seals it as one when the bundle is signed; handed to
         ;; codesign on its own it is neither a Mach-O nor a bundle and the
         ;; signature fails.
         (skip (list main-name +core-name+))
         (paths (append (collect-nested-code (frameworks-dir spec))
                        (remove-if (lambda (path)
                                     (member (file-namestring path) skip
                                             :test #'equal))
                                   (uiop:directory-files (macos-dir spec)))
                        ;; with what is inside each: helpers and the libraries
                        ;; they open, a plug-in's own frameworks
                        (collect-nested-code (plugins-dir spec))
                        (collect-nested-code
                         (uiop:subpathname (contents-dir spec) "Library/")))))
    ;; deepest first, so an enclosing bundle is signed after its contents
    (sort (remove-duplicates paths :test #'equal) #'> :key #'path-depth)))

(defun sign-bundle (spec)
  "Sign nested code first, then the bundle. Apple deprecated --deep; do it by hand."
  (let ((identity (spec-signing-identity spec)))
    (when (and identity (not (macos-p)))
      (note "not on macOS: bundle left unsigned")
      (return-from sign-bundle nil))
    (when identity
      (let* ((adhoc (string= identity "-"))
             (hardened (and (spec-hardened-runtime-p spec) (not adhoc)))
             (ent (entitlements-file spec)))
        ;; nested code, innermost first: helpers, plug-ins and extensions with
        ;; entitlements of their own, the rest with none
        (dolist (path (nested-code-paths spec))
          (multiple-value-bind (entitlements identifier) (nested-signing spec path)
            (codesign-nested path identity entitlements
                             :hardened hardened :identifier identifier)))
        ;; the bundle itself signs Contents/MacOS/<exe>
        (codesign (spec-root spec) identity
                  :entitlements ent
                  :hardened (or hardened (spec-hardened-runtime-p spec)))
        (verify-signature spec)))))

(defun verify-signature (spec)
  (multiple-value-bind (out err code)
      (run (list "/usr/bin/codesign" "--verify" "--deep" "--strict" "--verbose=2"
                 (string-right-trim "/" (uiop:native-namestring (spec-root spec))))
           :ignore-error-status t)
    (declare (ignore out))
    (unless (zerop code)
      (barf "codesign --verify failed:~%~a~%~
             Signature details:~%~a~%~
             If the failure mentions the main executable, the appended SBCL ~
             core may have been disturbed."
            err (signature-details spec)))
    t))

(defun signature-details (spec)
  "codesign -dvvv output, for the error message. Writes to stderr."
  (multiple-value-bind (out err)
      (run (list "/usr/bin/codesign" "-dvvv" "--entitlements" ":-"
                 (string-right-trim "/" (uiop:native-namestring (spec-root spec))))
           :ignore-error-status t)
    (if (plusp (length err)) err out)))

(defun notarize (app &key keychain-profile (staple t))
  "Submit APP to Apple's notary service and staple the ticket.
KEYCHAIN-PROFILE is a profile previously stored with
  xcrun notarytool store-credentials"
  (let ((app (uiop:ensure-directory-pathname app)))
    (when (incomplete-bundle-p app)
      (barf "~a was assembled without the macOS toolchain (Contents/~a is ~
             present). There is nothing here worth notarising."
            (uiop:native-namestring app) *incomplete-build-marker*))
    (let ((zip (make-pathname :type "zip"
                              :name (car (last (pathname-directory app)))
                              :directory (butlast (pathname-directory app)))))
      (run (list "/usr/bin/ditto" "-c" "-k" "--keepParent"
                 (string-right-trim "/" (uiop:native-namestring app))
                 (uiop:native-namestring zip)))
      (run (list "/usr/bin/xcrun" "notarytool" "submit"
                 (uiop:native-namestring zip)
                 "--keychain-profile" keychain-profile
                 "--wait"))
      (when staple
        (run (list "/usr/bin/xcrun" "stapler" "staple"
                   (string-right-trim "/" (uiop:native-namestring app)))))
      app)))
