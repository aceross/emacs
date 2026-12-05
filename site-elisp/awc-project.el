;;; awc-project.el --- Shared local project environments -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'project)
(require 'compile)
(require 'subr-x)
(declare-function vterm "vterm" (&optional arg))
(declare-function awc-doctor "awc-doctor" ())

(defgroup awc-project nil "Local research project workflows." :group 'tools)

(defcustom awc-project-tool-directories
  (list (expand-file-name "tools/pyright/node_modules/.bin" user-emacs-directory))
  "Optional configuration-local tool directories, ahead of the system PATH.
These tools are installed explicitly; opening a file never downloads them."
  :type '(repeat directory) :group 'awc-project)

;; Keep existing Quarto directory locals working, now for every consumer.
(defvaralias 'quarto-preview-python 'awc-project-python)
(defcustom awc-project-python nil
  "Project Python executable, or nil to find the nearest .venv or venv.
Relative paths start at the project root.  For Poetry, conda or another
externally managed environment, set its existing bin/python here using
.dir-locals.el.  Nothing is installed or activated globally."
  :type '(choice (const :tag "Detect" nil) file) :group 'awc-project)
(make-variable-buffer-local 'awc-project-python)

(defun awc-project-split-arguments (text)
  "Split TEXT using shell quoting, treating all expansions/operators literally.
Unlike `split-string-shell-command', retain arguments before a semicolon.
Reject unmatched quotes rather than silently discarding arguments."
  (let ((index 0) (length (length text)) quote started chars result)
    (while (< index length)
      (let ((char (aref text index)))
        (cond
         ((and (not quote) (memq char '(?\s ?\t ?\n)))
          (when started
            (push (apply #'string (nreverse chars)) result)
            (setq chars nil started nil)))
         ((and (not (eq quote ?\')) (eq char ?\\))
          (cl-incf index)
          (when (= index length) (user-error "Trailing backslash in arguments"))
          (let ((next (aref text index)))
            (when (and (eq quote ?\") (not (memq next '(?\" ?\\ ?$ ?` ?\n))))
              (push ?\\ chars))
            (unless (eq next ?\n) (push next chars)))
          (setq started t))
         ((and quote (eq char quote)) (setq quote nil))
         ((and (not quote) (memq char '(?\' ?\"))) (setq quote char started t))
         (t (push char chars) (setq started t))))
      (cl-incf index))
    (when quote (user-error "Unclosed quote in arguments"))
    (when started (push (apply #'string (nreverse chars)) result))
    (nreverse result)))

(defun awc-project-source-buffer ()
  "Return the file buffer underlying the current indirect buffer."
  (or (buffer-base-buffer) (current-buffer)))

(defun awc-project-find-root (directory)
  "Find a local project boundary above DIRECTORY, or nil.
Repository and language project markers precede nested Quarto projects.
Never search above a nested repository or language project."
  (unless (file-remote-p directory)
    (let ((root
           (or (locate-dominating-file
                directory
                (lambda (dir)
                  (or (cl-some (lambda (name) (file-exists-p (expand-file-name name dir)))
                               '(".git" ".hg" "pyproject.toml" ".projectile" "renv.lock"))
                      ;; New files can have parents that do not exist yet.
                      ;; Keep searching upward until an existing directory.
                      (and (file-directory-p dir)
                           (directory-files dir nil "\\.Rproj\\'" t)))))
               (locate-dominating-file
                directory
                (lambda (dir)
                  (cl-some (lambda (name) (file-exists-p (expand-file-name name dir)))
                           '("_quarto.yml" "_quarto.yaml" ".venv" "venv")))))))
      (when root (file-name-as-directory (file-truename root))))))

(defun awc-project-root (&optional directory)
  "Return the project root for DIRECTORY, falling back to DIRECTORY."
  (let ((directory (or directory
                       (with-current-buffer (awc-project-source-buffer)
                         (if buffer-file-name (file-name-directory buffer-file-name)
                           default-directory)))))
    (when (file-remote-p directory)
      (user-error "These project environment commands currently require local files"))
    (or (awc-project-find-root directory)
        (file-name-as-directory (file-truename directory)))))

(defun awc-project-try (directory)
  "Use the shared boundary with project.el's VC-aware file listing.
Nested language projects retain their own root and the enclosing VC
backend's ignore rules.  Non-VC projects support `project-vc-ignores'."
  (when-let* ((root (awc-project-find-root directory)))
    (let ((vc (project-try-vc directory)))
      (list 'vc (cadr vc) root))))

;; Retain this root-only representation for saved workspace identities.
(cl-defmethod project-root ((project (head awc-project))) (cdr project))
(add-hook 'project-find-functions #'awc-project-try)

;;;###autoload
(defun awc-project-import-projectile (file)
  "Import existing local roots from Projectile's saved FILE into project.el.
Read data only; do not load Projectile or evaluate directory locals.  Skip
missing/remote roots, merge canonical roots without duplicates, and retain
the source file.  Back up an existing native list before an atomic replace.
Repeated imports without new roots leave the native list untouched."
  (interactive
   (list (read-file-name "Projectile saved projects: "
                        (expand-file-name "var/projectile/" user-emacs-directory)
                        "known-projects.el" t)))
  (when (file-remote-p file) (user-error "Import a local saved-project file"))
  (require 'lisp-mode)
  (let ((saved (with-temp-buffer
                 (insert-file-contents file)
                 (set-syntax-table emacs-lisp-mode-syntax-table)
                 (let ((data (read (current-buffer))))
                   (forward-comment (point-max))
                   (unless (and (eobp) (proper-list-p data)
                                (cl-every (lambda (path)
                                            (and (stringp path)
                                                 (file-name-absolute-p path)))
                                          data))
                     (user-error "Expected one list of absolute project directory names"))
                   data)))
        roots updated-projects (skipped 0) backup staged result)
    (dolist (directory saved)
      (if (or (file-remote-p directory) (not (file-directory-p directory)))
          (cl-incf skipped)
        (cl-pushnew (awc-project-root directory) roots :test #'equal)))
    (project-known-project-roots) ; Initialize native state before binding it.
    (let* ((destination (expand-file-name project-list-file))
           (before project--list)
           (project--list (copy-tree before))
           (known (mapcar (lambda (root)
                            (if (file-remote-p root) root
                              (file-name-as-directory (file-truename root))))
                          (project-known-project-roots))))
      (dolist (root (reverse roots))
        (unless (member root known)
          (project-remember-project (cons 'awc-project root) t t)))
      (setq result (list :added (- (length project--list) (length before))
                         :skipped skipped))
      (unless (equal before project--list)
        (unwind-protect
            (progn
              (setq staged (make-temp-file (concat destination ".import-")))
              (let ((project-list-file staged)
                    ;; Importing must not prune unrelated native entries.
                    (project-prune-zombie-projects nil))
                (project--write-project-list))
              (when (file-exists-p destination)
                (setq backup (make-temp-file (concat destination ".before-projectile-")))
                (copy-file destination backup t t t))
              (rename-file staged destination t))
          (when (and staged (file-exists-p staged)) (delete-file staged))))
      (setq updated-projects project--list))
    (setq project--list updated-projects)
    (message "Imported %d projects; skipped %d missing/remote entries%s"
             (plist-get result :added) skipped
             (if backup (format "; backup: %s" backup) ""))
    (append result (list :backup backup))))

(defun awc-project-python (&optional directory optional)
  "Return the selected Python for DIRECTORY without resolving its symlink.
With OPTIONAL return nil when no environment exists; broken environments
and explicit invalid settings always signal an error."
  (when (file-remote-p (or directory default-directory))
    (user-error "These project environment commands currently require local files"))
  (let* ((directory (file-name-as-directory
                     (file-truename
                      (or directory
                          (with-current-buffer (awc-project-source-buffer)
                            (if buffer-file-name (file-name-directory buffer-file-name)
                              default-directory))))))
         (root (awc-project-root directory))
         (explicit (buffer-local-value 'awc-project-python (awc-project-source-buffer)))
         (python (and explicit (expand-file-name explicit root)))
         environment)
    (unless python
      (while directory
        (setq environment
              (cl-find-if (lambda (path) (or (file-exists-p path) (file-symlink-p path)))
                          (mapcar (lambda (name) (expand-file-name name directory))
                                  '(".venv" "venv"))))
        (if environment
            (setq python (expand-file-name "bin/python" environment) directory nil)
          (setq directory
                (unless (equal directory root)
                  (file-name-directory (directory-file-name directory)))))))
    (when (and (not python) (not optional))
      (user-error "No project Python; create .venv with your package manager or set awc-project-python"))
    (when (and python (or (file-remote-p python)
                          (not (file-regular-p python)) (not (file-executable-p python))))
      (user-error "Project Python is not executable: %s" python))
    python))

(defun awc-project-environment (python)
  "Return subprocess overrides for PYTHON, leaving Emacs unchanged.
Strip an inherited venv/conda bin directory before prepending the selected
one.  Nil PYTHON gives an unactivated environment for non-Python projects.
Keep project R settings (including renv startup) intact."
  (let* ((process-environment (append compilation-environment process-environment))
         (old-bins (delq nil
                         (mapcar (lambda (key)
                                   (when-let* ((prefix (getenv key)))
                                     (directory-file-name (expand-file-name "bin" prefix))))
                                 '("VIRTUAL_ENV" "CONDA_PREFIX"))))
         (paths (cl-remove-if
                 (lambda (path) (member (directory-file-name path) old-bins))
                 (split-string (or (getenv "PATH") "") path-separator t)))
         (paths (append (cl-remove-if-not #'file-directory-p awc-project-tool-directories) paths))
         (bin (and python (directory-file-name (file-name-directory python))))
         (prefix (and bin (file-name-directory bin))))
    (append
     (when python (list (concat "QUARTO_PYTHON=" python)
                        (concat "RETICULATE_PYTHON=" python)
                        "JUPYTER_PREFER_ENV_PATH=1"))
     (unless python '("QUARTO_PYTHON" "RETICULATE_PYTHON" "JUPYTER_PREFER_ENV_PATH"))
     (list (concat "PATH=" (mapconcat #'identity
                                     (delete-dups (if bin (cons bin paths) paths))
                                     path-separator))
           (if (and prefix (file-exists-p (expand-file-name "pyvenv.cfg" prefix)))
               (concat "VIRTUAL_ENV=" (directory-file-name prefix)) "VIRTUAL_ENV")
           "PYTHONHOME" "CONDA_PREFIX" "CONDA_DEFAULT_ENV" "CONDA_PROMPT_MODIFIER"))))

(defun awc-project-process-name (kind python)
  "Return a readable process name for KIND, project and PYTHON."
  (let ((root (awc-project-root)))
    (format "%s: %s:%s" kind (file-name-nondirectory (directory-file-name root))
            (substring (secure-hash 'sha256 (concat root "\0" python)) 0 12))))

(defun awc-project-inspect ()
  "Collect local project selections without launching or configuring anything.
Keep executable lookup in the source environment separate from child PATH."
  (let* ((root (awc-project-root))
         (resolution (condition-case err (list :python (awc-project-python nil t))
                       (error (list :error (error-message-string err)))))
         (python (plist-get resolution :python))
         (overrides (awc-project-environment python)))
    (list :root root :marked (awc-project-find-root default-directory)
          :python python :python-error (plist-get resolution :error)
          :exec-path (copy-sequence exec-path) :path (getenv "PATH")
          :environment (copy-sequence process-environment) :overrides overrides
          :tools (mapcar (lambda (tool) (cons tool (executable-find tool)))
                         (delete-dups (list "quarto" "pyright-langserver"
                                            (if (boundp 'inferior-ess-r-program)
                                                inferior-ess-r-program "R")
                                            "R" "rg" "git"))))))

(defun awc-project-info ()
  "Open the unified, passive environment report for this source."
  (interactive)
  (require 'awc-doctor)
  (awc-doctor))

(defun awc-project-compile (command &optional require-python)
  "Run shell COMMAND at the project root with its selected environment.
REQUIRE-PYTHON rejects missing Python environments.  This is an explicitly
invoked shell command, so the usual shell syntax is supported."
  (interactive (list (read-shell-command "Project command: " compile-command)))
  (let* ((python (awc-project-python nil (not require-python)))
         (name (format "*%s*" (awc-project-process-name "Project command" python)))
         (root (awc-project-root))
         (default-directory root)
         (compilation-environment (append (awc-project-environment python) compilation-environment)))
    (save-some-buffers nil (lambda () (and buffer-file-name
                                          (file-in-directory-p buffer-file-name root))))
    (compilation-start command 'compilation-mode (lambda (_) name))))

(defun awc-project-terminal ()
  "Open or reuse a vterm per project and selected environment."
  (interactive)
  (require 'vterm)
  (let* ((python (awc-project-python nil t))
         (name (format "*%s*" (awc-project-process-name "Terminal" python)))
         (default-directory (awc-project-root))
         (process-environment (append (awc-project-environment python) process-environment)))
    (if-let* ((buffer (get-buffer name))
              (_ (process-live-p (get-buffer-process buffer))))
        (pop-to-buffer buffer)
      (when-let* ((buffer (get-buffer name)))
        (with-current-buffer buffer (rename-buffer (generate-new-buffer-name (concat name " finished")))))
      (let ((buffer (vterm name)))
        (with-current-buffer buffer
          (setq-local awc-project-python python)
          (setq-local header-line-format (concat " Project: " default-directory " Python: " (or python "none"))))
        buffer))))

(provide 'awc-project)
;;; awc-project.el ends here
