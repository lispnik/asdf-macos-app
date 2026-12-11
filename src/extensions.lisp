;;;; extensions.lisp -- helpers, plug-ins and app extensions inside the bundle.
;;;;
;;;; Three kinds of code beside the application's own, each signed before the
;;;; bundle with entitlements of its own:
;;;;
;;;;   :BUNDLE-HELPERS     more copies of the SBCL runtime, in Contents/MacOS/
;;;;                       or inside app extensions.  In the application's
;;;;                       MacOS/ they share its core -- the runtime finds
;;;;                       sbcl.core beside itself, and the link to it is there
;;;;                       already -- so each costs the runtime's size, not the
;;;;                       core's.  The toplevel tells which it was started as
;;;;                       by name, and calls that helper's entry point.
;;;;
;;;;                       The way to run Lisp from an app extension: a
;;;;                       sandboxed extension may start a helper signed with
;;;;                       com.apple.security.inherit, which runs in the
;;;;                       extension's sandbox.  That sandbox lets it read its
;;;;                       own .appex and not the application around it, so
;;;;                       such a helper goes inside the extension (:IN), with
;;;;                       a copy of the core: a clone on APFS, which shares
;;;;                       the original's blocks and takes no more space.
;;;;
;;;;   :BUNDLE-PLUGINS     bundles built elsewhere -- an .appex from Xcode, say
;;;;                       -- copied into Contents/PlugIns/ and signed again
;;;;                       with this bundle's identity.
;;;;
;;;;   :BUNDLE-EXTENSIONS  .appex bundles built here from Swift or Objective-C
;;;;                       sources with the command line tools, Info.plist and
;;;;                       all, so that a Quick Look preview or a Finder
;;;;                       extension needs no Xcode project.
;;;;
;;;;                       With :LISP, the extension runs Lisp in its own
;;;;                       process.  Some extensions may not start another
;;;;                       program at all -- Quick Look's are refused even
;;;;                       /bin/echo -- so a helper is no use to them.  Such an
;;;;                       extension links SBCL's runtime (libsbcl.a, from an
;;;;                       SBCL built --with-sb-linkable-runtime) and carries a
;;;;                       second core, dumped with :CALLABLE-EXPORTS: calling
;;;;                       asdf_macos_app_start_lisp() loads it, and each export
;;;;                       is then a C function pointer.

(in-package #:asdf-macos-app)

;;; ------------------------------------------------------------------
;;; entitlements

(defparameter +sandbox-entitlements+
  '(("com.apple.security.app-sandbox" . :true))
  "What every app extension must have: the App Sandbox.")

(defparameter +inherit-entitlements+
  '(("com.apple.security.app-sandbox" . :true)
    ("com.apple.security.inherit"     . :true))
  "A helper started by a sandboxed process, running in that process's sandbox.
A program so signed cannot be started any other way: started from a shell it
is killed while the sandbox is set up, because it has no sandbox to inherit.")

(defun sbcl-entitlement-pairs ()
  (cdr +sbcl-entitlements+))

(defun entitlements-form (entitlements &key sbcl)
  "The plist DSL form for an entitlements designator, or NIL for none, or
:PRESERVE.  SBCL adds the keys an SBCL runtime needs under the hardened
runtime to the keyword designators."
  (flet ((dict (pairs)
           `(:dict ,@pairs ,@(when sbcl (sbcl-entitlement-pairs)))))
    (cond ((null entitlements) nil)
          ((eq entitlements :preserve) :preserve)
          ((eq entitlements :sbcl-default) +sbcl-entitlements+)
          ((eq entitlements :sandbox) (dict +sandbox-entitlements+))
          ((eq entitlements :inherit) (dict +inherit-entitlements+))
          ((and (consp entitlements) (eq (car entitlements) :dict)) entitlements)
          ((or (pathnamep entitlements) (stringp entitlements)) (pathname entitlements))
          (t (barf "Entitlements ~s: give NIL, :SANDBOX, :INHERIT, :SBCL-DEFAULT, ~
                    :PRESERVE, a pathname, or a (:DICT ...) form." entitlements)))))

;;; ------------------------------------------------------------------
;;; the specs

(defun check-file-name (name what)
  (unless (and (stringp name) (plusp (length name))
               (not (find #\/ name)) (not (member name '("." "..") :test #'string=)))
    (barf "~a name ~s must be a plain file name." what name))
  name)

(defun parse-helper (entry)
  "A helper is (NAME :ENTRY-POINT E [:ENTITLEMENTS X] [:LOG BOOL] [:IDENTIFIER S]
[:IN NAME-OR-NAMES])."
  (unless (and (consp entry) (stringp (car entry)))
    (barf "A helper is (\"name\" :entry-point \"package:function\" ...), not ~s." entry))
  (destructuring-bind (name &key entry-point (entitlements :inherit) log identifier in)
      entry
    (check-file-name name "Helper")
    (unless entry-point
      (barf "Helper ~s needs an :ENTRY-POINT." name))
    (entitlements-form entitlements)    ; refused now rather than when signing
    (let ((in (if (listp in) in (list in))))
      (unless (every #'stringp in)
        (barf "Helper ~s: :IN names extensions or plug-ins, by name: ~s." name in))
      (make-helper-spec :name name :entry-point entry-point :entitlements entitlements
                        :log-p log :identifier identifier :in in))))

(defun parse-plugin (entry base)
  "A plug-in is a path, or (PATH :ENTITLEMENTS X), relative to BASE."
  (destructuring-bind (path &key (entitlements :sandbox))
      (if (consp entry) entry (list entry))
    (entitlements-form entitlements)
    (make-plugin-spec :source (uiop:ensure-directory-pathname (merge-pathnames path base))
                      :entitlements entitlements)))

(defun swift-identifier-p (name)
  (and (plusp (length name))
       (or (alpha-char-p (char name 0)) (char= #\_ (char name 0)))
       (every (lambda (c) (or (alphanumericp c) (char= c #\_))) name)))

(defun c-identifier-p (name)
  (and (stringp name) (plusp (length name))
       (or (alpha-char-p (char name 0)) (char= #\_ (char name 0)))
       (every (lambda (c) (or (and (alphanumericp c) (< (char-code c) 128)) (char= c #\_)))
              name)))

(defun export-c-name (symbol-name)
  "The C name a Lisp export is known by, guessed as SBCL guesses an alien
name: wpg-browser::wpg-render-png is wpg_render_png."
  (let ((name (subseq symbol-name (1+ (or (position #\: symbol-name :from-end t) -1)))))
    (substitute #\_ #\- (string-downcase name))))

(defun size-argument-p (string)
  "Whether STRING is a size the SBCL runtime accepts, as its parse_size_arg
does: a positive number of megabytes, or one followed by KB, MB, GB or TB (or
KiB ...), in any case.  The runtime refuses anything else with lose(), and
in an extension that is the first time Lisp is started."
  (and (stringp string)
       (let ((end (or (position-if-not #'digit-char-p string) (length string))))
         (and (plusp end)
              (plusp (parse-integer string :end end))
              (member (subseq string end)
                      '("" "KB" "KIB" "MB" "MIB" "GB" "GIB" "TB" "TIB")
                      :test #'string-equal)))))

(defun parse-lisp (name lisp base)
  "An extension's :LISP, (:EXPORTS (...) [:HEADER H] [:DYNAMIC-SPACE-SIZE S]).
An export is \"package::symbol\", or (\"c_name\" \"package::symbol\"), naming
something DEFINE-ALIEN-CALLABLE defined."
  (destructuring-bind (&key exports header (dynamic-space-size "512MB")) lisp
    (unless exports
      (barf "Extension ~s: :LISP needs :EXPORTS, the alien callables C may call." name))
    (let ((exports
            (mapcar (lambda (export)
                      (multiple-value-bind (c-name symbol)
                          (cond ((stringp export) (values (export-c-name export) export))
                                ((and (consp export) (= 2 (length export))
                                      (every #'stringp export))
                                 (values (first export) (second export)))
                                (t (barf "Extension ~s: export ~s is not \"package::symbol\" ~
                                          or (\"c_name\" \"package::symbol\")." name export)))
                        (unless (c-identifier-p c-name)
                          (barf "Extension ~s: ~s is not a C name." name c-name))
                        (cons c-name symbol)))
                    exports)))
      (when (find "asdf_macos_app_start_lisp" exports :key #'car :test #'string=)
        (barf "Extension ~s: asdf_macos_app_start_lisp is the glue's own." name))
      (unless (size-argument-p dynamic-space-size)
        (barf "Extension ~s: :DYNAMIC-SPACE-SIZE is a string such as \"512MB\", not ~s."
              name dynamic-space-size))
      (make-lisp-spec :exports exports
                      :header (and header (merge-pathnames header base))
                      :dynamic-space-size dynamic-space-size))))

(defun parse-extension (entry base)
  "An extension is (NAME :SOURCES (...) :EXTENSION-POINT P :PRINCIPAL-CLASS C
[:ATTRIBUTES (:DICT ...)] [:IDENTIFIER S] [:FRAMEWORKS (...)]
[:MINIMUM-SYSTEM-VERSION V] [:INFO-PLIST ALIST] [:ENTITLEMENTS X] [:LISP L])."
  (unless (and (consp entry) (stringp (car entry)))
    (barf "An extension is (\"Name\" :sources (...) :extension-point ... ), not ~s." entry))
  (destructuring-bind (name &key sources extension-point principal-class attributes
                              identifier frameworks minimum-system-version info-plist
                              (entitlements :sandbox) lisp)
      entry
    (check-file-name name "Extension")
    (unless (swift-identifier-p name)
      (barf "Extension name ~s is also its module name, so letters, digits and _ only."
            name))
    (unless sources (barf "Extension ~s needs :SOURCES." name))
    (unless extension-point (barf "Extension ~s needs an :EXTENSION-POINT." name))
    (unless principal-class (barf "Extension ~s needs a :PRINCIPAL-CLASS." name))
    (entitlements-form entitlements)
    (let ((sources (mapcar (lambda (s) (merge-pathnames s base)) sources)))
      (let ((kinds (remove-duplicates (mapcar #'pathname-type sources) :test #'equal)))
        (unless (or (equal kinds '("swift")) (equal kinds '("m")))
          (barf "Extension ~s: the sources must be all .swift or all .m, not ~{~a~^, ~}."
                name kinds)))
      (make-extension-spec :name name :sources sources :point extension-point
                           :class principal-class :attributes attributes
                           :given-identifier identifier :frameworks frameworks
                           :minimum-system-version minimum-system-version
                           :info-plist info-plist :entitlements entitlements
                           :lisp (and lisp (parse-lisp name lisp base))))))

(defun check-helper-names (spec)
  (let ((names (mapcar #'helper-name (spec-helpers spec))))
    (dolist (name names)
      (when (member name (list (spec-executable-name spec) +core-name+) :test #'string=)
        (barf "Helper ~s would replace the bundle's ~a." name
              (if (string= name +core-name+) "core link" "executable")))
      (when (> (count name names :test #'string=) 1)
        (barf "Two helpers are called ~s." name)))))

;;; ------------------------------------------------------------------
;;; helpers

(defun nested-bundle-root (spec name)
  "The root of the extension or plug-in called NAME, which a helper may go in."
  (or (loop for extension in (spec-extensions spec)
            when (string= name (extension-name extension))
              return (extension-root spec extension))
      (loop for plugin in (spec-plugins spec)
            for root = (plugin-destination spec plugin)
            when (string= name (pathname-name (pathname (car (last (pathname-directory root))))))
              return root)
      (barf "A helper is to go in ~s, which is no extension or plug-in of this bundle." name)))

(defun helper-paths (spec helper)
  "Every place HELPER is installed."
  (if (helper-in helper)
      (mapcar (lambda (name)
                (uiop:subpathname (nested-bundle-root spec name)
                                  (format nil "Contents/MacOS/~a" (helper-name helper))))
              (helper-in helper))
      (list (uiop:subpathname (macos-dir spec) (helper-name helper)))))

(defun helper-bundle-roots (spec)
  "The roots of the nested bundles some helper goes in, once each."
  (remove-duplicates (loop for helper in (spec-helpers spec)
                           append (mapcar (lambda (name) (nested-bundle-root spec name))
                                          (helper-in helper)))
                     :test #'same-directory-p))

(defun clone-file (from to)
  "Copy FROM to TO as an APFS clone where the volume can, which shares FROM's
blocks until either is written; as a plain copy where it cannot."
  (let ((from (uiop:native-namestring from))
        (to (uiop:native-namestring to)))
    (unless (zerop (nth-value 2 (run (list "/bin/cp" "-c" from to) :ignore-error-status t)))
      (run (list "/bin/cp" from to)))))

(defun give-core (spec root)
  "Put the application's core in the nested bundle at ROOT, as its runtime
expects it: Contents/Resources/sbcl.core, linked from Contents/MacOS/.  A link
out of the nested bundle would not do: the sandbox lets an extension read its
own bundle and not the application's."
  (let ((core (uiop:subpathname root (format nil "Contents/Resources/~a" +core-name+)))
        (link (uiop:subpathname root (format nil "Contents/MacOS/~a" +core-name+))))
    (unless (probe-file core)
      (ensure-directories-exist core)
      (clone-file (core-path spec) core))
    (ignore-errors (delete-file link))
    (ensure-directories-exist link)
    (run (list "/bin/ln" "-s" (format nil "../Resources/~a" +core-name+)
               (uiop:native-namestring link)))))

(defun install-helpers (spec)
  "A copy of the bundle's runtime for each helper, as it is after linking and
stripping: the same Mach-O, so the same build ID.  In the application's
MacOS/ it finds the application's core; in an extension, a copy of it."
  (check-helper-names spec)
  (let ((exe (executable-path spec)))
    (dolist (helper (spec-helpers spec))
      (dolist (name (helper-in helper))
        (when (find name (lisp-extensions spec) :key #'extension-name :test #'string=)
          (barf "Helper ~s cannot go in ~s, which runs Lisp itself with a core of its own."
                (helper-name helper) name))
        (when (string= name (helper-name helper))
          (barf "Helper ~s would replace the executable of the extension it goes in."
                (helper-name helper)))
        (give-core spec (nested-bundle-root spec name)))
      (dolist (path (helper-paths spec helper))
        (ensure-directories-exist path)
        (run (list "/bin/cp" "-p" (uiop:native-namestring exe)
                   (uiop:native-namestring path)))
        (run (list "/bin/chmod" "755" (uiop:native-namestring path)))))))

(defun resolved-helpers (spec)
  "*HELPERS* for SPEC: each entry point resolved now, so that a typo fails
the build rather than the helper."
  (check-helper-names spec)
  (mapcar (lambda (helper)
            (list (helper-name helper)
                  (handler-case (resolve-entry-point (helper-entry-point helper))
                    (error (e)
                      (barf "Helper ~s: entry point ~s is not callable: ~a"
                            (helper-name helper) (helper-entry-point helper) e)))
                  (helper-log-p helper)))
          (spec-helpers spec)))

;;; ------------------------------------------------------------------
;;; plug-ins

(defun plugin-destination (spec plugin)
  (uiop:subpathname (plugins-dir spec)
                    (format nil "~a/" (car (last (pathname-directory (plugin-source plugin)))))))

(defun install-plugins (spec)
  (let ((seen '()))
    (dolist (plugin (spec-plugins spec))
      (let ((source (plugin-source plugin))
            (destination (plugin-destination spec plugin)))
        (unless (uiop:directory-exists-p source)
          (barf "Plug-in ~a does not exist." (uiop:native-namestring source)))
        (unless (code-bundle-directory-p source)
          (barf "Plug-in ~a is not a bundle: its name must end in one of ~{.~a~^, ~}."
                (uiop:native-namestring source) +code-bundle-types+))
        (when (member destination seen :test #'equal)
          (barf "Two plug-ins are called ~a." (car (last (pathname-directory destination)))))
        (push destination seen)
        (ensure-directories-exist (plugins-dir spec))
        ;; ditto keeps symlinks, modes and extended attributes as a bundle needs.
        (run (list "/usr/bin/ditto" (uiop:native-namestring source)
                   (uiop:native-namestring destination)))))))

;;; ------------------------------------------------------------------
;;; extensions built here

(defun extension-root (spec extension)
  (uiop:subpathname (plugins-dir spec) (format nil "~a.appex/" (extension-name extension))))

(defun extension-identifier (spec extension)
  (or (extension-given-identifier extension)
      (format nil "~a.~a" (spec-identifier spec) (extension-name extension))))

(defun extension-minimum-system (spec extension)
  (or (extension-minimum-system-version extension) (spec-minimum-system-version spec)))

(defun swift-extension-p (extension)
  (equal "swift" (pathname-type (first (extension-sources extension)))))

(defun extension-principal-class (extension)
  "A Swift class is known to the runtime by its module and its name."
  (let ((class (extension-class extension)))
    (if (and (swift-extension-p extension) (not (find #\. class)))
        (format nil "~a.~a" (extension-name extension) class)
        class)))

(defun extension-info-plist-form (spec extension)
  "The extension's Info.plist.  Its versions must be the application's, or
the system refuses to load it."
  (plist-merge
   `(:dict
     ("CFBundleDevelopmentRegion"     . "en")
     ("CFBundleInfoDictionaryVersion" . "6.0")
     ("CFBundlePackageType"           . "XPC!")
     ("CFBundleName"                  . ,(extension-name extension))
     ("CFBundleDisplayName"           . ,(extension-name extension))
     ("CFBundleExecutable"            . ,(extension-name extension))
     ("CFBundleIdentifier"            . ,(extension-identifier spec extension))
     ("CFBundleVersion"               . ,(sanitize-version (spec-version spec) "Version"))
     ("CFBundleShortVersionString"    . ,(sanitize-version
                                          (or (spec-short-version spec) (spec-version spec))
                                          "Short version"))
     ("LSMinimumSystemVersion"        . ,(extension-minimum-system spec extension))
     ("NSExtension"
      . (:dict
         ("NSExtensionPointIdentifier" . ,(extension-point extension))
         ("NSExtensionPrincipalClass"  . ,(extension-principal-class extension))
         ,@(when (extension-attributes extension)
             `(("NSExtensionAttributes" . ,(extension-attributes extension)))))))
   (extension-info-plist extension)))

(defun host-architecture ()
  (if (search "ARM" (string-upcase (machine-type))) "arm64" "x86_64"))

(defun libsbcl-path (&key (home (sb-int:sbcl-homedir-pathname)))
  "The SBCL runtime as a static library, which an extension running Lisp links:
installed by an SBCL built --with-sb-linkable-runtime, and named in sbcl.mk."
  (let* ((mk (and home (uiop:subpathname home "sbcl.mk")))
         (vars (and mk (probe-file mk) (read-make-variables mk)))
         (library (first (words (or (cdr (assoc "LIBSBCL" vars :test #'string=)) ""))))
         (path (and library (uiop:subpathname home library))))
    (unless (and path (probe-file path))
      (barf "An extension with :LISP links SBCL's runtime, and this SBCL has none to ~
             link~@[ in ~a~]: rebuild SBCL with --with-sb-linkable-runtime."
            (and home (uiop:native-namestring home))))
    ;; The core the extension loads is this SBCL's -- a freshly dumped core is
    ;; refused otherwise, see CHECK-CORE-BUILD-ID -- and starts only under a
    ;; runtime with the same build ID.  A libsbcl.a left over from another
    ;; build of SBCL in the same home would link, and fail at the first call.
    (let ((id (running-build-id)))
      (unless (and id (file-contains-octets-p path (map '(vector (unsigned-byte 8))
                                                        #'char-code id)))
        (barf "~a is not from this SBCL's build (~a); a core dumped here would ~
               refuse to start under it."
              (uiop:native-namestring path) id)))
    (values path (words (or (cdr (assoc "LIBS" vars :test #'string=)) "")))))

(defun lisp-glue-source (lisp &optional (exports (lisp-exports lisp)))
  "C that defines what the core fills in -- a variable for each of EXPORTS --
and
asdf_macos_app_start_lisp(), which loads the core once and answers 0, or not
0 if it could not.  The core is the extension's own Resources/sbcl.core: the
sandbox lets an extension read its own bundle and not the application's.
--disable-ldb, so that a fatal error ends the process rather than waiting at
SBCL's low-level debugger for input that will never come.

EXPORTS is every export of the core, not only LISP's own: the extensions share
one core, and as it starts it writes each of its exports into the variable of
that name.  A variable this extension did not define is no variable at all,
and the write to it faults inside initialize_lisp."
  (with-output-to-string (s)
    (format s "/* Written by asdf-macos-app.  Do not edit. */~%~
               #include <CoreFoundation/CoreFoundation.h>~%~
               #include <dispatch/dispatch.h>~%~
               #include <limits.h>~%~%~
               extern int initialize_lisp(int argc, char *argv[], char *envp[]);~%~
               extern char **environ;~%~%~
               /* Set by the core as it starts: :CALLABLE-EXPORTS. */~%")
    (dolist (export exports)
      (format s "void *~a;~%" (car export)))
    (format s "~%static int lisp_status = -1;~%~%~
               int asdf_macos_app_start_lisp(void) {~%~
               ~4tstatic dispatch_once_t once;~%~
               ~4tdispatch_once(&once, ^{~%~
               ~8tchar core[PATH_MAX];~%~
               ~8tCFURLRef url = CFBundleCopyResourceURL(CFBundleGetMainBundle(),~%~
               ~8t                                       CFSTR(\"sbcl\"), CFSTR(\"core\"), NULL);~%~
               ~8tBoolean found = url && CFURLGetFileSystemRepresentation(url, true, (UInt8 *)core, sizeof core);~%~
               ~8tif (url) CFRelease(url);~%~
               ~8tif (!found) { lisp_status = 1; return; }~%~
               ~8tchar *argv[] = {\"lisp\", \"--core\", core, \"--noinform\", \"--disable-ldb\",~%~
               ~8t                \"--lose-on-corruption\", \"--dynamic-space-size\", \"~a\",~%~
               ~8t                \"--end-runtime-options\", NULL};~%~
               ~8tlisp_status = initialize_lisp(9, argv, environ);~%~
               ~4t});~%~
               ~4treturn lisp_status;~%~
               }~%"
            (lisp-dynamic-space-size lisp))))

(defun extension-compile-command (spec extension output &key glue)
  "The command that compiles and links the extension's executable.  An app
extension has no main of its own: NSExtensionMain, in Foundation, is its entry
point, and -application-extension keeps it to the API extensions may use.  GLUE
is the object LISP-GLUE-SOURCE compiled to, for an extension running Lisp."
  (let* ((minimum (extension-minimum-system spec extension))
         (lisp (extension-lisp extension))
         (frameworks (loop for f in (extension-frameworks extension)
                           append (list "-framework" f)))
         (sources (mapcar #'uiop:native-namestring (extension-sources extension))))
    (multiple-value-bind (libsbcl libs) (if lisp (libsbcl-path) (values nil nil))
      (if (swift-extension-p extension)
          (append (list "/usr/bin/xcrun" "swiftc" "-O" "-parse-as-library"
                        "-application-extension"
                        "-module-name" (extension-name extension)
                        "-target" (format nil "~a-apple-macos~a" (host-architecture) minimum)
                        "-Xlinker" "-e" "-Xlinker" "_NSExtensionMain"
                        "-framework" "Foundation")
                  frameworks
                  (when (and lisp (lisp-header lisp))
                    (list "-import-objc-header" (uiop:native-namestring (lisp-header lisp))))
                  (list "-o" (uiop:native-namestring output))
                  sources
                  (when lisp
                    (append (list (uiop:native-namestring glue)
                                  "-Xlinker" "-force_load"
                                  "-Xlinker" (uiop:native-namestring libsbcl))
                            libs)))
          (append (list "/usr/bin/xcrun" "clang" "-O2" "-fobjc-arc" "-fapplication-extension"
                        "-arch" (host-architecture)
                        (format nil "-mmacosx-version-min=~a" minimum)
                        "-Wl,-e,_NSExtensionMain" "-framework" "Foundation")
                  frameworks
                  (list "-o" (uiop:native-namestring output))
                  sources
                  (when lisp
                    (append (list (uiop:native-namestring glue)
                                  (format nil "-Wl,-force_load,~a"
                                          (uiop:native-namestring libsbcl)))
                            libs)))))))

(defun compile-lisp-glue (spec extension object)
  "Write and compile the extension's glue to OBJECT, outside the bundle."
  (uiop:with-temporary-file (:pathname source :type "c" :keep nil
                             :stream out :direction :output)
    (write-string (lisp-glue-source (extension-lisp extension) (library-exports spec)) out)
    :close-stream
    (run (list "/usr/bin/xcrun" "clang" "-O2" "-c" "-fblocks"
               "-arch" (host-architecture)
               (format nil "-mmacosx-version-min=~a" (extension-minimum-system spec extension))
               "-o" (uiop:native-namestring object)
               (uiop:native-namestring source)))))

(defun build-extension (spec extension)
  (let* ((root (extension-root spec extension))
         (exe (uiop:subpathname root (format nil "Contents/MacOS/~a"
                                             (extension-name extension))))
         (lisp (extension-lisp extension)))
    (dolist (source (append (extension-sources extension)
                            (and lisp (lisp-header lisp) (list (lisp-header lisp)))))
      (unless (probe-file source)
        (barf "Extension ~a: no source ~a." (extension-name extension)
              (uiop:native-namestring source))))
    (ensure-directories-exist exe)
    (lint-plist (write-plist (extension-info-plist-form spec extension)
                             (uiop:subpathname root "Contents/Info.plist")))
    (note "compiling the ~a extension" (extension-name extension))
    (if lisp
        (uiop:with-temporary-file (:pathname glue :type "o" :keep nil)
          (compile-lisp-glue spec extension glue)
          (run (extension-compile-command spec extension exe :glue glue)))
        (run (extension-compile-command spec extension exe)))
    root))

;;; ------------------------------------------------------------------
;;; the core an extension running Lisp loads

(defun lisp-extensions (spec)
  (remove nil (spec-extensions spec) :key #'extension-lisp))

(defun library-exports (spec)
  "Every extension's exports, (\"c_name\" . \"package::symbol\"), once each:
the extensions share one core.  One C name for two symbols is refused: the core
would fill the one variable twice, and whichever came last would be called."
  (let ((exports (remove-duplicates (loop for extension in (lisp-extensions spec)
                                          append (lisp-exports (extension-lisp extension)))
                                    :test #'equal :from-end t)))
    (loop for (export . rest) on exports
          for clash = (find (car export) rest :key #'car :test #'string=)
          when clash
            do (barf "The export ~a is both ~a and ~a." (car export) (cdr export) (cdr clash)))
    exports))

(defun library-core-path (spec)
  "Where the library core is put down while the bundle is assembled, before it
goes into the extensions."
  (uiop:subpathname (resources-dir spec) "library.core"))

(defun extension-core-path (spec extension &key final)
  (uiop:subpathname (if final
                        (uiop:subpathname (spec-final-root spec)
                                          (format nil "Contents/PlugIns/~a.appex/"
                                                  (extension-name extension)))
                        (extension-root spec extension))
                    (format nil "Contents/Resources/~a" +core-name+)))

(defun install-library-cores (spec core)
  "Give each extension running Lisp the library CORE, as its Resources/sbcl.core:
moved into the first, and cloned from it into the rest.  The manifest of the
libraries it had open goes beside each, for RELOCATE-FOREIGN-LIBRARIES to copy
them into that extension's Frameworks/, and for the next build to tell whether
the core may be used again."
  (let ((first-core nil)
        (manifest (library-manifest-path spec)))
    (dolist (extension (lisp-extensions spec))
      (let ((destination (extension-core-path spec extension)))
        (ensure-directories-exist destination)
        (if first-core
            (clone-file first-core destination)
            (progn (run (list "/bin/mv" (uiop:native-namestring core)
                              (uiop:native-namestring destination)))
                   (setf first-core destination)))
        (when (probe-file manifest)
          (uiop:copy-file manifest (uiop:merge-pathnames* +foreign-manifest-name+ destination)))))
    (when (probe-file manifest)
      (delete-file manifest))))

(defun check-nested-bundle-names (spec)
  "Refuse two extensions of one name, and an extension with a plug-in's: both
go in Contents/PlugIns/, and the second would be written over the first."
  (let ((names (mapcar #'extension-name (spec-extensions spec))))
    (dolist (name names)
      (when (> (count name names :test #'string=) 1)
        (barf "Two extensions are called ~s." name))))
  (dolist (extension (spec-extensions spec))
    (dolist (plugin (spec-plugins spec))
      (when (same-directory-p (extension-root spec extension)
                              (plugin-destination spec plugin))
        (barf "The extension ~s and the plug-in ~a would both be ~a.appex."
              (extension-name extension)
              (uiop:native-namestring (plugin-source plugin))
              (extension-name extension))))))

(defun build-extensions (spec)
  (check-nested-bundle-names spec)
  (dolist (extension (spec-extensions spec))
    (build-extension spec extension)))

;;; ------------------------------------------------------------------
;;; how each is signed

(defun same-directory-p (a b)
  (equal (uiop:native-namestring (uiop:ensure-directory-pathname a))
         (uiop:native-namestring (uiop:ensure-directory-pathname b))))

(defun nested-signing (spec path)
  "How PATH, a piece of nested code, is signed: (values ENTITLEMENTS
IDENTIFIER), ENTITLEMENTS a form ENTITLEMENTS-FORM answers.  Plain nested
code -- libraries, frameworks -- has none."
  (let ((name (file-namestring path)))
    ;; RETURN-FROM rather than OR, which keeps only the first value of all
    ;; but its last form.
    (dolist (helper (spec-helpers spec))
      (when (and (not (uiop:directory-pathname-p path))
                 (member (uiop:native-namestring path)
                         (mapcar #'uiop:native-namestring (helper-paths spec helper))
                         :test #'equal))
        (return-from nested-signing
          (values (entitlements-form (helper-entitlements helper) :sbcl t)
                  (or (helper-identifier helper)
                      (format nil "~a.~a" (spec-identifier spec) name))))))
    (dolist (plugin (spec-plugins spec))
      (when (same-directory-p path (plugin-destination spec plugin))
        (return-from nested-signing
          (values (entitlements-form (plugin-entitlements plugin)) nil))))
    (dolist (extension (spec-extensions spec))
      (when (same-directory-p path (extension-root spec extension))
        (return-from nested-signing
          (values (entitlements-form (extension-entitlements extension)
                                     :sbcl (and (extension-lisp extension) t))
                  nil))))
    ;; Code inside a plug-in built elsewhere keeps the entitlements it was
    ;; built with: an XPC service in an Xcode .appex has its own.
    (let ((native (uiop:native-namestring path)))
      (dolist (plugin (spec-plugins spec))
        (when (uiop:string-prefix-p (uiop:native-namestring (plugin-destination spec plugin))
                                    native)
          (return-from nested-signing (values :preserve nil)))))
    (values nil nil)))
