;;; awc-workspace.el --- Project layouts in native tabs -*- lexical-binding: t; -*-

(require 'awc-project)
(require 'tab-bar)
(require 'dired)
(defvar projectile-known-projects)
(defvar awc-workspace-history nil)

(defun awc-workspace--source-root ()
  "Return the current source's marked project root, if it has one."
  (with-current-buffer (awc-project-source-buffer)
    (awc-project-find-root
     (if buffer-file-name (file-name-directory buffer-file-name) default-directory))))

(defun awc-workspace--root (directory)
  "Resolve an existing local DIRECTORY using the shared project boundaries."
  (when (or (file-remote-p directory) (not (file-directory-p directory)))
    (user-error "Choose an existing local project directory"))
  (awc-project-root directory))

(defun awc-workspace--index (root)
  "Return the one-based tab index for ROOT in the selected frame, or nil."
  (let ((index 0))
    (cl-loop for tab in (tab-bar-tabs)
             do (cl-incf index)
             when (equal root (alist-get 'awc-workspace-root tab))
             return index)))

(defun awc-workspace--claim (root)
  "Associate the current tab and its existing layout with ROOT."
  (let* ((tabs (tab-bar-tabs))
         (current (assq 'current-tab tabs))
         (name (file-name-nondirectory (directory-file-name root))))
    (when (string-empty-p name) (setq name root))
    (when (cl-some (lambda (tab)
                     (and (not (eq tab current))
                          (equal name (alist-get 'name tab)))) tabs)
      (setq name (format "%s (%s)" name
                         (abbreviate-file-name
                          (file-name-directory (directory-file-name root))))))
    (setf (alist-get 'awc-workspace-root (cdr current)) root)
    (tab-bar-rename-tab name)))

(defun awc-workspace--read-directory ()
  "Choose among open workspaces, known projects, or an existing directory."
  (let* ((source (awc-workspace--source-root))
         (roots (append (mapcar (lambda (tab) (alist-get 'awc-workspace-root tab))
                                (tab-bar-tabs))
                        (project-known-project-roots)
                        (and (boundp 'projectile-known-projects) projectile-known-projects)
                        (list source)))
         (choices
          (delete-dups
           (mapcar #'awc-workspace--root
                   (cl-remove-if-not
                    (lambda (root) (and (stringp root) (not (file-remote-p root))
                                        (file-directory-p root))) roots))))
         (browse "Choose another directory…")
         (choice (completing-read "Project workspace: " (append choices (list browse))
                                  nil t nil 'awc-workspace-history source)))
    (if (equal choice browse)
        (read-directory-name "Project directory: " nil nil t)
      choice)))

;;;###autoload
(defun awc-workspace-switch (directory)
  "Select or create the workspace for DIRECTORY in the current frame.
Each canonical project root owns a native tab, regardless of its tab name.
Capture an unassigned current project layout before leaving it.  New projects
start in Dired; returning projects restore their windows and selected buffer.
Switching layouts never starts, restarts or stops language sessions."
  (interactive (list (awc-workspace--read-directory)))
  (let* ((root (awc-workspace--root directory))
         (source (or (awc-workspace--source-root)
                     (with-current-buffer (awc-project-source-buffer)
                       (and (not (file-remote-p default-directory))
                            (equal root (awc-project-root)) root))))
         (current (assq 'current-tab (tab-bar-tabs))))
    ;; Establish the tab-bar height before native window configurations are
    ;; captured, including the outgoing project's first layout.
    (when (and tab-bar-show (not tab-bar-mode)) (tab-bar-mode 1))
    ;; Preserve the project being left on the first workspace switch.  Never
    ;; reassign an owned tab merely because it currently shows an external PDF.
    (when (and source (not (alist-get 'awc-workspace-root current))
               (not (awc-workspace--index source)))
      (awc-workspace--claim source))
    (if-let* ((index (awc-workspace--index root)))
        (tab-bar-select-tab index)
      (let* ((buffer (dired-noselect root))
             (tab-bar-new-tab-choice (lambda () buffer)))
        (tab-bar-new-tab)
        (awc-workspace--claim root)))
    (project-remember-project (cons 'awc-project root))))

;;;###autoload
(defun awc-workspace-current ()
  "Open the current source's project workspace, preserving its initial layout."
  (interactive)
  (awc-workspace-switch (awc-project-root)))

(provide 'awc-workspace)
;;; awc-workspace.el ends here
