;;; External user customizations.

(in-package :vend)

(defparameter +local-registry+ #p".vend-registry")

(fn config-home (-> pathname))
(defun config-home ()
  "The path to this user's global config. Respects $XDG_CONFIG_HOME."
  (f:ensure-directory (or (ext:getenv "XDG_CONFIG_HOME")
                          (f:join (ext:getenv "HOME") ".config"))))

#+nil
(config-home)

(fn vend-config-dir (-> pathname))
(defun vend-config-dir ()
  "The path to vend's global config, whether or not it actually exists."
  (f:ensure-directory (f:join (config-home) "vend")))

#+nil
(vend-config-dir)

;; --- Custom Registries --- ;;

(fn global-registry-path (-> pathname))
(defun global-registry-path ()
  "The path to vend's global registry override, whether or not it actually exists."
  (f:join (vend-config-dir) "registry"))

#+nil
(global-registry-path)

(fn project-local-registry-path (-> pathname))
(defun project-local-registry-path ()
  "An absolute path to a project-local registry override file, whether or not it actually exists."
  (f:join (ext:getcwd) +local-registry+))

#+nil
(project-local-registry-path)

(fn relevant-registry-override (-> (or null pathname)))
(defun relevant-registry-override ()
  "A path to an existing registry override to be applied to the current project."
  (let ((local  (project-local-registry-path))
        (global (global-registry-path)))
    (or (probe-file local)
        (probe-file global))))

#+nil
(relevant-registry-override)

(fn registry-overrides (-> pathname list))
(defun registry-overrides (path)
  "A plist of system/repo pairs to be prepended to the original `+sources+` list in the main registry."
  (t:transduce (t:comp (t:map #'t::string-split)
                       #'t:concatenate
                       (t:filter (lambda (s) (not (empty? s))))
                       (t:segment 2)
                       (t:map (lambda (pair) (cons (into-keyword (car pair))
                                                   (cadr pair))))
                       #'t:uncons)
               #'t:cons path))

#+nil
(registry-overrides (relevant-registry-override))

