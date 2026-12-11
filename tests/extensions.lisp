;;;; tests/extensions.lisp -- :bundle-helpers, :bundle-plugins, :bundle-extensions.

(in-package #:asdf-macos-app-tests)

;;; ------------------------------------------------------------------
;;; parsing, without building

(defun spec-with (&rest keys)
  (apply #'app::make-app-spec :root #p"/tmp/X.app/" :final-root #p"/tmp/X.app/"
                              :name "X" :identifier "com.example.x"
                              :executable-name "x" :version "1.2.3" keys))

(deftest helpers-are-parsed
  (let ((helper (app::parse-helper '("render" :entry-point "pkg:render"))))
    (is= "render" (app::helper-name helper))
    (is= "pkg:render" (app::helper-entry-point helper))
    ;; a helper is for a sandboxed extension to start, unless said otherwise
    (is= :inherit (app::helper-entitlements helper))
    ;; and talks over its standard output, not the log
    (is (not (app::helper-log-p helper))))
  (signals app:app-build-error (app::parse-helper '("render")))
  (signals app:app-build-error (app::parse-helper '("a/b" :entry-point "p:f")))
  (signals app:app-build-error (app::parse-helper "render"))
  (signals app:app-build-error
    (app::parse-helper '("render" :entry-point "p:f" :entitlements :bogus))))

(deftest helpers-may-go-inside-extensions
  (let* ((extension (app::parse-extension '("Preview" :sources ("a.swift") :extension-point "p"
                                            :principal-class "C")
                                          #p"/src/"))
         (spec (spec-with :extensions (list extension)))
         (outside (app::parse-helper '("render" :entry-point "p:f")))
         (inside (app::parse-helper '("render" :entry-point "p:f" :in "Preview"))))
    (is= '("/tmp/X.app/Contents/MacOS/render")
         (mapcar #'namestring (app::helper-paths spec outside)))
    (is= '("/tmp/X.app/Contents/PlugIns/Preview.appex/Contents/MacOS/render")
         (mapcar #'namestring (app::helper-paths spec inside)))
    (is= '("Preview") (app::helper-in (app::parse-helper '("r" :entry-point "p:f"
                                                            :in ("Preview")))))
    (signals app:app-build-error
      (app::helper-paths spec (app::parse-helper '("r" :entry-point "p:f" :in "Nope"))))
    (signals app:app-build-error
      (app::parse-helper '("r" :entry-point "p:f" :in (42))))))

(deftest helper-names-may-not-clash
  (flet ((spec (&rest names)
           (spec-with :helpers (mapcar (lambda (n) (app::parse-helper
                                                    (list n :entry-point "p:f")))
                                       names))))
    (is (null (app::check-helper-names (spec "one" "two"))))
    (signals app:app-build-error (app::check-helper-names (spec "x")))
    (signals app:app-build-error (app::check-helper-names (spec "sbcl.core")))
    (signals app:app-build-error (app::check-helper-names (spec "one" "one")))))

(deftest entitlement-designators
  (is= nil (app::entitlements-form nil))
  (is= :preserve (app::entitlements-form :preserve))
  (let ((sandbox (app::entitlements-form :sandbox)))
    (is (assoc "com.apple.security.app-sandbox" (cdr sandbox) :test #'equal))
    (is (not (assoc "com.apple.security.inherit" (cdr sandbox) :test #'equal))))
  (let ((inherit (app::entitlements-form :inherit :sbcl t)))
    (is (assoc "com.apple.security.inherit" (cdr inherit) :test #'equal))
    ;; an SBCL runtime under the hardened runtime needs these as well
    (is (assoc "com.apple.security.cs.allow-jit" (cdr inherit) :test #'equal)))
  (is (pathnamep (app::entitlements-form "x.entitlements")))
  (is= '(:dict ("k" . :true)) (app::entitlements-form '(:dict ("k" . :true))))
  (signals app:app-build-error (app::entitlements-form 42)))

(deftest extensions-are-parsed
  (let ((e (app::parse-extension '("Preview" :sources ("a.swift" "b.swift")
                                   :extension-point "com.apple.quicklook.preview"
                                   :principal-class "PreviewProvider")
                                 #p"/src/")))
    (is= '("/src/a.swift" "/src/b.swift")
         (mapcar #'namestring (app::extension-sources e)))
    (is= :sandbox (app::extension-entitlements e)))
  (flet ((bad (entry)
           (signals app:app-build-error (app::parse-extension entry #p"/src/"))))
    (bad '("Preview" :extension-point "p" :principal-class "C"))
    (bad '("Preview" :sources ("a.swift") :principal-class "C"))
    (bad '("Preview" :sources ("a.swift") :extension-point "p"))
    ;; the name is the Swift module's too
    (bad '("My Preview" :sources ("a.swift") :extension-point "p" :principal-class "C"))
    (bad '("Preview" :sources ("a.swift" "b.m") :extension-point "p" :principal-class "C"))))

(deftest extension-info-plist
  (let* ((e (app::parse-extension
             '("Preview" :sources ("a.swift")
               :extension-point "com.apple.quicklook.preview"
               :principal-class "PreviewProvider"
               :minimum-system-version "12.0"
               :attributes (:dict ("QLIsDataBasedPreview" . :true))
               :info-plist (("Extra" . "yes")))
             #p"/src/"))
         (form (app::extension-info-plist-form (spec-with :short-version "1.2") e))
         (pairs (cdr form))
         (extension (cdr (cdr (assoc "NSExtension" pairs :test #'equal)))))
    (flet ((value (key) (cdr (assoc key pairs :test #'equal))))
      (is= "XPC!" (value "CFBundlePackageType"))
      (is= "com.example.x.Preview" (value "CFBundleIdentifier"))
      (is= "Preview" (value "CFBundleExecutable"))
      ;; the application's versions, or the extension is not loaded
      (is= "1.2.3" (value "CFBundleVersion"))
      (is= "1.2" (value "CFBundleShortVersionString"))
      (is= "12.0" (value "LSMinimumSystemVersion"))
      (is= "yes" (value "Extra")))
    (is= "com.apple.quicklook.preview"
         (cdr (assoc "NSExtensionPointIdentifier" extension :test #'equal)))
    ;; a Swift class is found by module and name
    (is= "Preview.PreviewProvider"
         (cdr (assoc "NSExtensionPrincipalClass" extension :test #'equal)))
    (is= '(:dict ("QLIsDataBasedPreview" . :true))
         (cdr (assoc "NSExtensionAttributes" extension :test #'equal)))))

(deftest objective-c-classes-keep-their-names
  (let ((e (app::parse-extension '("Preview" :sources ("a.m") :extension-point "p"
                                   :principal-class "WPGPreview")
                                 #p"/src/")))
    (is= "WPGPreview" (app::extension-principal-class e))
    (is (find "-fapplication-extension"
              (app::extension-compile-command (spec-with) e #p"/tmp/out")
              :test #'equal))))

(deftest extensions-start-in-nsextensionmain
  (let* ((e (app::parse-extension '("Preview" :sources ("a.swift") :extension-point "p"
                                    :principal-class "C" :frameworks ("QuickLookUI"))
                                  #p"/src/"))
         (command (app::extension-compile-command (spec-with) e #p"/tmp/out")))
    (is (search '("-Xlinker" "_NSExtensionMain") command :test #'equal))
    (is (search '("-framework" "QuickLookUI") command :test #'equal))
    (is (find "-application-extension" command :test #'equal))
    (is (search '("-module-name" "Preview") command :test #'equal))))

(deftest helpers-are-chosen-by-the-name-they-are-started-as
  (let ((app::*helpers* '(("render" :render nil) ("index" :index t))))
    (is= :render (second (app::started-as-helper "/A.app/Contents/MacOS/render")))
    (is= :index (second (app::started-as-helper "index")))
    (is (null (app::started-as-helper "/A.app/Contents/MacOS/app")))
    (is (null (app::started-as-helper nil)))))

(deftest nested-code-includes-plugins
  (with-scratch-bundle (spec
                        "Contents/MacOS/scratch"
                        "Contents/MacOS/render"
                        "Contents/PlugIns/Preview.appex/Contents/MacOS/Preview"
                        "Contents/PlugIns/Preview.appex/Contents/Frameworks/libx.dylib")
    (setf (app::spec-helpers spec)
          (list (app::parse-helper '("render" :entry-point "p:f")))
          (app::spec-extensions spec)
          (list (app::parse-extension '("Preview" :sources ("a.swift") :extension-point "p"
                                        :principal-class "C")
                                      #p"/src/")))
    (let* ((paths (app::nested-code-paths spec))
           (names (basenames paths)))
      ;; the extension is signed as a unit, with its entitlements
      (is (member "Preview.appex" names :test #'equal))
      (is (not (member "Preview" names :test #'equal)))
      ;; and what is inside it is signed too, before it
      (is (member "libx.dylib" names :test #'equal))
      (is (< (position "libx.dylib" names :test #'equal)
             (position "Preview.appex" names :test #'equal)))
      (let ((appex (find "Preview.appex" paths :key (lambda (p) (first (basenames (list p))))
                                                   :test #'equal)))
        (is (assoc "com.apple.security.app-sandbox"
                   (cdr (app::nested-signing spec appex)) :test #'equal)))
      (let ((helper (find "render" paths :key #'file-namestring :test #'equal)))
        (multiple-value-bind (entitlements identifier) (app::nested-signing spec helper)
          (is (assoc "com.apple.security.inherit" (cdr entitlements) :test #'equal))
          (is= "com.example.s.render" identifier))))))

(deftest code-inside-a-plugin-keeps-its-entitlements
  (with-scratch-bundle (spec
                        "Contents/MacOS/scratch"
                        "Contents/PlugIns/Other.appex/Contents/MacOS/Other"
                        "Contents/PlugIns/Other.appex/Contents/XPCServices/S.xpc/Contents/MacOS/S"
                        "Contents/PlugIns/Other.appex/Contents/Frameworks/libx.dylib")
    (setf (app::spec-plugins spec)
          (list (app::parse-plugin "/elsewhere/Other.appex" #p"/")))
    (let* ((paths (app::nested-code-paths spec))
           (names (basenames paths)))
      (is (member "S.xpc" names :test #'equal))
      (is (member "libx.dylib" names :test #'equal))
      ;; the plug-in itself is signed with the entitlements given for it
      (dolist (name '("S.xpc" "libx.dylib"))
        (is= :preserve (app::nested-signing
                        spec (find name paths :key (lambda (p) (first (basenames (list p))))
                                              :test #'equal))))
      (is (consp (app::nested-signing
                  spec (find "Other.appex" paths :key (lambda (p) (first (basenames (list p))))
                                                 :test #'equal)))))))

(deftest an-extension-may-not-share-a-plugins-name
  (let ((spec (spec-with :plugins (list (app::parse-plugin "/b/Preview.appex" #p"/"))
                         :extensions (list (app::parse-extension
                                            '("Preview" :sources ("a.m") :extension-point "p"
                                              :principal-class "C")
                                            #p"/src/")))))
    (signals app:app-build-error (app::check-nested-bundle-names spec))
    (setf (app::spec-plugins spec) (list (app::parse-plugin "/b/Other.appex" #p"/")))
    (is (null (app::check-nested-bundle-names spec)))))

;;; ------------------------------------------------------------------
;;; built

(defun codesign-entitlements (path)
  (nth-value 0 (app::run (list "/usr/bin/codesign" "-d" "--entitlements" "-" "--xml"
                               (string-right-trim "/" (uiop:native-namestring path)))
                         :ignore-error-status t)))

(defun plist-value (plist key)
  (string-trim '(#\Newline #\Space)
               (app::run (list "/usr/bin/plutil" "-extract" key "raw" "-o" "-"
                               (uiop:native-namestring plist)))))

(defun run-helper (bundle name input &rest arguments)
  "Run the helper NAME with INPUT on its standard input, and answer what it
printed.  SBCL_HOME is stripped as RUN-BUNDLE explains, and so is the log
override, which a helper ignores."
  (uiop:run-program (cons (uiop:native-namestring
                           (uiop:subpathname bundle (format nil "Contents/MacOS/~a" name)))
                          arguments)
                    :input (make-string-input-stream input)
                    :output :string
                    :environment
                    (remove-if (lambda (e) (or (uiop:string-prefix-p "SBCL_HOME=" e)
                                               (uiop:string-prefix-p "MACOS_APP_LOG=" e)))
                               (sb-ext:posix-environ))))

(defun make-prebuilt-plugin (dir)
  "A minimal .appex as another tool would leave it: an Info.plist and an
executable, unsigned."
  (let* ((root (uiop:subpathname dir "Prebuilt.appex/"))
         (exe (uiop:subpathname root "Contents/MacOS/Prebuilt"))
         (source (uiop:subpathname dir "prebuilt.c")))
    (ensure-directories-exist exe)
    (with-open-file (s source :direction :output :if-exists :supersede)
      (write-line "int main(void) { return 0; }" s))
    (app::run (list "/usr/bin/xcrun" "clang" "-o" (uiop:native-namestring exe)
                    (uiop:native-namestring source)))
    (app::write-plist '(:dict ("CFBundleIdentifier" . "com.example.fixture.Prebuilt")
                              ("CFBundleExecutable" . "Prebuilt")
                              ("CFBundlePackageType" . "XPC!"))
                      (uiop:subpathname root "Contents/Info.plist"))
    root))

(deftest helpers-plugins-and-extensions-are-built-signed-and-run
  "One build with each kind: a helper that runs, one that is sandboxed, a
plug-in copied in, and an extension compiled from Swift; all signed, and the
bundle's signature strict."
  (if (not (app::macos-p))
      (is t)
      (with-fixture (dir)
        (let ((plugin (make-prebuilt-plugin (app-dir dir))))
          (replace-in-file
           (fixture-asd dir) ":bundle-log t"
           (format nil ":bundle-log t :code-signing-identity \"-\"
  :bundle-helpers ((\"fixture-helper\" :entry-point \"macos-app-test-fixture:helper-main\"
                    :entitlements nil)
                   (\"fixture-sandboxed\" :entry-point \"macos-app-test-fixture:helper-main\")
                   (\"fixture-inside\" :entry-point \"macos-app-test-fixture:helper-main\"
                    :entitlements nil :in \"FixtureThumbnails\"))
  :bundle-plugins (~s)
  :bundle-extensions ((\"FixtureThumbnails\" :sources (\"ext/Thumbnailer.swift\")
                       :extension-point \"com.apple.quicklook.thumbnail\"
                       :principal-class \"Thumbnailer\"
                       :frameworks (\"QuickLookThumbnailing\")
                       :minimum-system-version \"12.0\"
                       :attributes (:dict (\"QLSupportedContentTypes\"
                                           . (:array \"com.example.fixture-doc\"))
                                          (\"QLThumbnailMinimumDimension\" . 0))))"
                   (uiop:native-namestring plugin))))
        (clear-fixture-systems)
        (let* ((bundle (build-fixture))
               (macos (uiop:subpathname bundle "Contents/MacOS/"))
               (appex (uiop:subpathname bundle "Contents/PlugIns/FixtureThumbnails.appex/"))
               (prebuilt (uiop:subpathname bundle "Contents/PlugIns/Prebuilt.appex/")))
          ;; The whole bundle verifies, nested code and all.
          (is (zerop (nth-value 2 (app::run (list "/usr/bin/codesign" "--verify" "--deep"
                                                  "--strict"
                                                  (uiop:native-namestring bundle))
                                            :ignore-error-status t))))
          ;; A helper is the runtime, not another core: the same size but for
          ;; its signature.
          (flet ((size (name)
                   (with-open-file (s (uiop:subpathname macos name)
                                      :element-type '(unsigned-byte 8))
                     (file-length s))))
            (is (< (abs (- (size "fixture") (size "fixture-helper"))) 16384)))
          ;; It runs its own entry point, with its arguments and input, and
          ;; writes to standard output.
          ;; --noinform first, or the runtime prints its banner on the
          ;; output the caller reads.
          (let ((output (run-helper bundle "fixture-helper" (format nil "piped~%")
                                    "--noinform" "--size" "64")))
            (is (uiop:string-prefix-p "HELPER-OK LIB-LINKED --size 64 piped" output)))
          ;; Inside the extension, with a core of its own to find.
          (is (probe-file (uiop:subpathname appex "Contents/Resources/sbcl.core")))
          (let ((output (run-helper bundle "../PlugIns/FixtureThumbnails.appex/Contents/MacOS/fixture-inside"
                                    (format nil "inside~%") "--noinform")))
            (is (uiop:string-prefix-p "HELPER-OK LIB-LINKED  inside" output)))
          ;; The application is still itself.
          (is (search "FIXTURE-OK" (run-bundle bundle dir)))
          ;; The sandboxed helper inherits a sandbox, under its own identifier.
          (let ((entitlements (codesign-entitlements (uiop:subpathname macos "fixture-sandboxed"))))
            (is (search "com.apple.security.inherit" entitlements))
            (is (search "com.apple.security.app-sandbox" entitlements)))
          (is (search "Identifier=com.example.fixture.fixture-sandboxed"
                      (nth-value 1 (app::run (list "/usr/bin/codesign" "-dv"
                                                   (uiop:native-namestring
                                                    (uiop:subpathname macos "fixture-sandboxed")))
                                             :ignore-error-status t))))
          ;; The extension: compiled, described, sandboxed.
          (is (probe-file (uiop:subpathname appex "Contents/MacOS/FixtureThumbnails")))
          (let ((plist (uiop:subpathname appex "Contents/Info.plist")))
            (is= "FixtureThumbnails.Thumbnailer"
                 (plist-value plist "NSExtension.NSExtensionPrincipalClass"))
            (is= "com.example.fixture.FixtureThumbnails" (plist-value plist "CFBundleIdentifier"))
            (is= "3.1.4" (plist-value plist "CFBundleVersion")))
          (is (search "com.apple.security.app-sandbox" (codesign-entitlements appex)))
          ;; The plug-in: copied and signed, sandboxed by default.
          (is (probe-file (uiop:subpathname prebuilt "Contents/MacOS/Prebuilt")))
          (is (search "com.apple.security.app-sandbox" (codesign-entitlements prebuilt)))))))

(deftest a-helper-named-like-the-application-fails-before-the-dump
  (with-fixture (dir)
    (replace-in-file (fixture-asd dir) ":bundle-log t"
                     ":bundle-log t :bundle-helpers ((\"fixture\" :entry-point \"cl:list\"))")
    (clear-fixture-systems)
    (let ((msg (failed-build-message dir)))
      (is msg)
      (is (search "would replace the bundle's executable" msg)))))

(deftest a-helper-with-no-such-entry-point-fails-the-build
  (with-fixture (dir)
    (replace-in-file (fixture-asd dir) ":bundle-log t"
                     ":bundle-log t :bundle-helpers ((\"h\" :entry-point \"macos-app-test-fixture:nope\"))")
    (clear-fixture-systems)
    (let ((msg (failed-build-message dir)))
      (is msg)
      (is (search "not callable" msg)))))

;;; ------------------------------------------------------------------
;;; extensions running Lisp

(deftest lisp-is-parsed
  (let* ((e (app::parse-extension
             '("Thumbs" :sources ("a.m") :extension-point "p" :principal-class "C"
               :lisp (:exports ("pkg::render-png" ("draw" "pkg::draw-it"))
                      :header "x.h"))
             #p"/src/"))
         (lisp (app::extension-lisp e)))
    (is= '(("render_png" . "pkg::render-png") ("draw" . "pkg::draw-it"))
         (app::lisp-exports lisp))
    (is= "/src/x.h" (namestring (app::lisp-header lisp)))
    (is= "512MB" (app::lisp-dynamic-space-size lisp)))
  (flet ((bad (lisp)
           (signals app:app-build-error
             (app::parse-extension `("T" :sources ("a.m") :extension-point "p"
                                     :principal-class "C" :lisp ,lisp)
                                   #p"/src/"))))
    (bad '(:header "x.h"))
    (bad '(:exports (("not a c name" "p::f"))))
    (bad '(:exports (42)))
    (bad '(:exports (("asdf_macos_app_start_lisp" "p::f"))))
    (bad '(:exports ("p::f") :dynamic-space-size 512))
    (dolist (size '("" "MB" "GB12" "5K5M" "512M" "0MB"))
      (bad `(:exports ("p::f") :dynamic-space-size ,size))))
  (dolist (size '("512MB" "1gb" "2GiB" "4096"))
    (is (app::size-argument-p size))))

(deftest one-c-name-is-one-export
  (flet ((spec-of (&rest exports-lists)
           (spec-with :extensions
                      (loop for exports in exports-lists
                            for i from 0
                            collect (app::parse-extension
                                     `(,(format nil "E~d" i) :sources ("a.m") :extension-point "p"
                                       :principal-class "C" :lisp (:exports ,exports))
                                     #p"/src/")))))
    ;; the same export in two extensions is one
    (is= '(("f" . "p::f") ("g" . "p::g"))
         (app::library-exports (spec-of '("p::f") '("p::f" "p::g"))))
    ;; one C name for two symbols is not
    (signals app:app-build-error
      (app::library-exports (spec-of '(("render" "a::render")) '(("render" "b::render")))))
    (signals app:app-build-error
      (app::library-exports (spec-of '(("render" "a::render") ("render" "b::render")))))))

(deftest lisp-glue-defines-each-export-and-loads-the-extensions-core
  (let ((glue (app::lisp-glue-source
               (app::make-lisp-spec :exports '(("render_png" . "p::render-png")
                                               ("draw" . "p::draw"))
                                    :dynamic-space-size "256MB"))))
    (is (search "void *render_png;" glue))
    (is (search "void *draw;" glue))
    (is (search "int asdf_macos_app_start_lisp(void)" glue))
    (is (search "CFSTR(\"sbcl\"), CFSTR(\"core\")" glue))
    (is (search "\"256MB\"" glue))
    ;; a fatal error must end the process, not wait for ldb's input
    (is (search "--disable-ldb" glue)))
  ;; every export of the shared core, which writes them all as it starts
  (let ((glue (app::lisp-glue-source
               (app::make-lisp-spec :exports '(("a_fn" . "p::a")) :dynamic-space-size "1GB")
               '(("a_fn" . "p::a") ("b_fn" . "p::b")))))
    (is (search "void *a_fn;" glue))
    (is (search "void *b_fn;" glue))))

(deftest lisp-extensions-link-libsbcl
  (if (not (ignore-errors (app::libsbcl-path)))
      (is t)
      (let* ((e (app::parse-extension '("Thumbs" :sources ("a.swift") :extension-point "p"
                                        :principal-class "C"
                                        :lisp (:exports ("p::f") :header "h.h"))
                                      #p"/src/"))
             (command (app::extension-compile-command (spec-with) e #p"/tmp/out"
                                                      :glue #p"/tmp/glue.o")))
        (is (search '("-import-objc-header" "/src/h.h") command :test #'equal))
        (is (find "/tmp/glue.o" command :test #'equal))
        (is (search '("-Xlinker" "-force_load") command :test #'equal))
        (is (find-if (lambda (w) (search "libsbcl.a" w)) command)))))

(deftest helpers-may-not-go-in-an-extension-running-lisp
  (let* ((e (app::parse-extension '("Thumbs" :sources ("a.m") :extension-point "p"
                                    :principal-class "C" :lisp (:exports ("p::f")))
                                  #p"/src/"))
         (spec (spec-with :extensions (list e)
                          :helpers (list (app::parse-helper
                                          '("h" :entry-point "p:f" :in "Thumbs"))))))
    (signals app:app-build-error (app::install-helpers spec))))

(defun call-export-from-c (core dir)
  "Load CORE as an extension would, from a C program linked with libsbcl, and
call its fixture_add export.  Answers what the program printed."
  (multiple-value-bind (libsbcl libs) (app::libsbcl-path)
    (let ((source (uiop:subpathname dir "host.c"))
          (host (uiop:subpathname dir "host")))
      (with-open-file (s source :direction :output :if-exists :supersede)
        (format s "#include <stdio.h>~%~
                   extern int initialize_lisp(int, char **, char **);~%~
                   int (*fixture_add)(int, int);~%~
                   int main(int argc, char **argv, char **envp) {~%~
                   ~2tchar *lisp[] = {\"host\", \"--core\", argv[1], \"--noinform\", ~
                                      \"--disable-ldb\", \"--end-runtime-options\", 0};~%~
                   ~2tif (initialize_lisp(6, lisp, envp)) return 2;~%~
                   ~2tprintf(\"SUM %d\\n\", fixture_add(1, 2));~%~
                   ~2treturn 0;~%}~%"))
      (app::run (append (list "/usr/bin/xcrun" "clang" "-o" (uiop:native-namestring host)
                              (uiop:native-namestring source)
                              (format nil "-Wl,-force_load,~a" (uiop:native-namestring libsbcl)))
                        libs))
      (uiop:run-program (list (uiop:native-namestring host) (uiop:native-namestring core))
                        :output :string
                        :environment (remove-if (lambda (e) (uiop:string-prefix-p "SBCL_HOME=" e))
                                                (sb-ext:posix-environ))))))

(deftest an-extension-running-lisp-is-built-with-its-own-core
  (if (not (and (app::macos-p) (ignore-errors (app::libsbcl-path))))
      (is t)
      (with-fixture (dir)
        (replace-in-file
         (fixture-asd dir) ":bundle-log t"
         ":bundle-log t :code-signing-identity \"-\"
  :bundle-extensions ((\"LispThumbs\" :sources (\"ext/LispThumbnailer.m\")
                       :extension-point \"com.apple.quicklook.thumbnail\"
                       :principal-class \"LispThumbnailer\"
                       :frameworks (\"QuickLookThumbnailing\")
                       :minimum-system-version \"12.0\"
                       :attributes (:dict (\"QLSupportedContentTypes\"
                                           . (:array \"com.example.fixture-doc\")))
                       :lisp (:exports (\"macos-app-test-fixture::fixture-add\"))))")
        (clear-fixture-systems)
        (multiple-value-bind (bundle output) (build-fixture)
          (let* ((appex (uiop:subpathname bundle "Contents/PlugIns/LispThumbs.appex/"))
                 (core (uiop:subpathname appex "Contents/Resources/sbcl.core"))
                 (exe (uiop:subpathname appex "Contents/MacOS/LispThumbs")))
            (is (zerop (nth-value 2 (app::run (list "/usr/bin/codesign" "--verify" "--deep"
                                                    "--strict" (uiop:native-namestring bundle))
                                              :ignore-error-status t))))
            ;; Its own core, by this SBCL; none left in the application's Resources.
            (is (probe-file core))
            (is (app::core-from-this-sbcl-p core))
            (is (not (probe-file (uiop:subpathname bundle "Contents/Resources/library.core"))))
            ;; The runtime is linked in, and the export is a variable to fill.
            (let ((symbols (app::run (list "/usr/bin/nm" (uiop:native-namestring exe)))))
              (is (search " _initialize_lisp" symbols))
              (is (search " _fixture_add" symbols))
              (is (search " _asdf_macos_app_start_lisp" symbols)))
            ;; Signed to run SBCL, sandboxed.
            (let ((entitlements (codesign-entitlements appex)))
              (is (search "com.apple.security.app-sandbox" entitlements))
              (is (search "com.apple.security.cs.allow-jit" entitlements)))
            ;; The core answers C: 1 + 2 + the length of LIB-LINKED.
            (is (search "SUM 13" (call-export-from-c core dir)))
            ;; The next build reuses it.
            (is (not (search "library core is current" output)))
            (multiple-value-bind (again second-output) (build-fixture)
              (declare (ignore again))
              (is (search "library core is current" second-output))))))))
