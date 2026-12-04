;;; awc-doctor.el --- Passive environment report and explicit checks -*- lexical-binding: t; -*-
(require 'awc-project)
(require 'awc-diagnostics)
(require 'button)
(defvar inferior-ess-r-program)
(declare-function awc-r-environment-query "awc-r" (process callback))
(declare-function quarto-document-status "quarto-health" ())
(declare-function lsp-workspaces "lsp-mode" ())
(declare-function lsp--workspace-proc "lsp-mode" (workspace))
(declare-function lsp--workspace-status "lsp-mode" (workspace))
(declare-function lsp--workspace-metadata "lsp-mode" (workspace))

(defvar-local awc-doctor--report nil "Report owned by this source buffer.")
(defvar-local awc-doctor--origin nil "Source owning this report or check log.")
(defvar-local awc-doctor--snapshot nil)
(defvar-local awc-doctor--generation 0)
(defvar-local awc-doctor--results nil)
(defvar-local awc-doctor--jobs nil)
(defvar awc-doctor-check-timeout 10)
(defvar awc-doctor-package-timeout 60)
(defconst awc-doctor--output-limit (* 1024 1024))

(defun awc-doctor--value (symbol &optional buffer)
  "Read an optional SYMBOL in BUFFER without loading its package."
  (with-current-buffer (or buffer (current-buffer))
    (when (boundp symbol) (symbol-value symbol))))

(defun awc-doctor--source ()
  "Resolve existing ownership metadata, never infer ownership from log names."
  (when (and awc-doctor--snapshot (not (buffer-live-p awc-doctor--origin)))
    (user-error "The source buffer has closed"))
  (let ((owner (or awc-doctor--origin
                   (awc-doctor--value 'quarto-preview--source)
                   (awc-doctor--value 'quarto-document--owner))))
    (when (and owner (not (buffer-live-p owner))) (user-error "The source buffer has closed"))
    (or owner
        (when-let* ((proc (awc-doctor--value 'awc-r--owner))) (process-buffer proc))
        (awc-project-source-buffer))))

(defun awc-doctor--signature (source)
  (with-current-buffer source
    (list (buffer-chars-modified-tick) default-directory buffer-file-name
          awc-project-python (awc-doctor--value 'quarto-profile) (awc-doctor--value 'quarto-format)
          (copy-sequence exec-path) (copy-sequence process-environment)
          (awc-doctor--value 'inferior-ess-r-program))))

(defun awc-doctor--same-root-p (buffer root)
  (and (buffer-live-p buffer)
       (with-current-buffer buffer
         (and (not (file-remote-p default-directory))
              (condition-case nil (equal root (awc-project-root)) (error nil))))))

(defun awc-doctor--sessions (source context)
  "Read already recorded identities; no process lookup may configure a buffer."
  (let ((root (plist-get context :root)) (python (plist-get context :python)) sessions seen)
    (cl-labels ((add (kind proc selected recorded &optional detail)
                 (when (and (processp proc) (not (memq proc seen)))
                   (push proc seen)
                   (push (list :kind kind :process proc :buffer (process-buffer proc)
                               :state (cond ((not (process-live-p proc)) 'stopped)
                                            ((and recorded (not (equal recorded selected))) 'mismatch)
                                            (t 'running))
                               :recorded recorded :detail detail) sessions))))
      (dolist (proc (process-list))
        (let* ((buffer (process-buffer proc)) (selection (process-get proc 'awc-r-selection)))
          (cond
           ((and selection (equal root (nth 1 selection)))
            (add "R REPL" proc (list (plist-get context :r-program) python)
                 (list (nth 2 selection) (nth 3 selection))))
           ((and (awc-doctor--same-root-p buffer root)
                 (with-current-buffer buffer (derived-mode-p 'inferior-python-mode)))
            (add "Python REPL" proc python (awc-doctor--value 'awc-project-python buffer))))))
      (dolist (entry '(("Quarto preview" . quarto-preview--process)
                       ("Quarto render" . quarto-render--process)
                       ("Quarto runtime" . quarto-runtime--process)))
        (let ((proc (awc-doctor--value (cdr entry) source)))
          (when (processp proc)
            (add (car entry) proc python
                 (if (eq (cdr entry) 'quarto-runtime--process)
                     (plist-get (awc-doctor--value 'quarto-runtime--context source) :python)
                   (process-get proc 'quarto-python))
                 (when (eq (cdr entry) 'quarto-runtime--process)
                   (format "Runtime state: %s; recorded runtime: %S"
                           (awc-doctor--value 'quarto-runtime--state source)
                           (awc-doctor--value 'quarto-runtime--identity source))))
            (when (and (not (eq (cdr entry) 'quarto-runtime--process))
                       (process-live-p proc))
              (let* ((recorded (process-get proc 'quarto-context))
                     (program (process-get proc 'quarto-program))
                     (changed (or (and program (not (equal program (cdr (assoc "quarto" (plist-get context :tools))))))
                                  (and recorded
                                       (or (not (equal root (plist-get recorded :root)))
                                           (not (equal (awc-doctor--value 'quarto-profile source) (plist-get recorded :profile))))))))
                (when changed
                  (setf (plist-get (car sessions) :state) 'mismatch
                        (plist-get (car sessions) :detail)
                        (format "Retained Quarto executable/root/profile: %S / %S / %S"
                                program (plist-get recorded :root) (plist-get recorded :profile))))))
            (when (eq (cdr entry) 'quarto-runtime--process)
              (let* ((recorded (awc-doctor--value 'quarto-runtime--context source))
                     (cached (awc-doctor--value 'quarto-context--value source))
                     (current (append (list :root root :python python
                                            :profile (awc-doctor--value 'quarto-profile source)) cached))
                     (changed (cl-remove-if
                               (lambda (key) (equal (plist-get current key) (plist-get recorded key)))
                               '(:root :python :engine :kernel :directory :profile))))
                (when (and changed (process-live-p proc))
                  (setf (plist-get (car sessions) :state) 'mismatch
                        (plist-get (car sessions) :detail)
                        (format "%s\nRetained runtime differs on %S (document context is cached)."
                                (plist-get (car sessions) :detail) changed))))))))
      (when (and (featurep 'lsp-mode) (fboundp 'lsp-workspaces))
        (dolist (buffer (buffer-list))
          (when (and (awc-doctor--value 'lsp-mode buffer) (awc-doctor--same-root-p buffer root))
            (with-current-buffer buffer
              (dolist (workspace (lsp-workspaces))
                (let* ((metadata (lsp--workspace-metadata workspace))
                       (r (and (hash-table-p metadata) (gethash 'awc-r-selection metadata)))
                       (quarto (awc-doctor--value 'quarto-lsp--environment))
                       (recorded (or (and r (nth 2 r)) (nth 1 quarto)
                                     (awc-doctor--value 'awc-python-selected))))
                  (add "Language server" (lsp--workspace-proc workspace)
                       (cond (r (list (plist-get context :r-program) python))
                             (quarto (list root python (and (equal (awc-doctor--value 'quarto-lsp--language) "r")
                                                            (plist-get context :r-program))))
                             (t python))
                       (cond (r (list (nth 1 r) (nth 2 r))) (quarto quarto) (t recorded))
                       (format "State: %s; environment: %S"
                               (lsp--workspace-status workspace) (or r quarto recorded))))))))))
    (nreverse sessions)))

(defun awc-doctor--collect (source)
  (with-current-buffer source
    (let* ((remote (or (file-remote-p default-directory)
                       (and buffer-file-name (file-remote-p buffer-file-name))))
           (data (unless remote (awc-project-inspect)))
           (r (if (boundp 'inferior-ess-r-program) inferior-ess-r-program "R")))
      (setq data (plist-put data :r-program (unless remote (executable-find r))))
      (append (list :source source :remote remote :time (current-time-string)
                    :signature (awc-doctor--signature source)
                    :config user-emacs-directory
                    :shell (or (awc-doctor--value 'exec-path-from-shell-shell-name) shell-file-name (getenv "SHELL"))
                    :quarto (copy-tree (awc-doctor--value 'quarto-context--value))
                    :quarto-stale (when-let* ((cached (awc-doctor--value 'quarto-context--value)))
                                    (not (equal (plist-get cached :key)
                                                (list (buffer-chars-modified-tick)
                                                      (awc-doctor--value 'quarto-format)
                                                      (awc-doctor--value 'quarto-profile)
                                                      (plist-get data :root) (plist-get data :python)))))
                    :quarto-error (awc-doctor--value 'quarto-context-error)
                    :format (awc-doctor--value 'quarto-format) :profile (awc-doctor--value 'quarto-profile)
                    :logs (cl-remove-if-not
                           (lambda (buffer)
                             (or (eq source (awc-doctor--value 'quarto-document--owner buffer))
                                 (eq source (awc-doctor--value 'quarto-preview--source buffer))))
                           (buffer-list))
                    :sessions (unless remote (awc-doctor--sessions source data))) data))))

(defun awc-doctor--link (label target)
  "Insert a link to an existing TARGET buffer or file."
  (if (if (bufferp target) (buffer-live-p target) (and target (file-exists-p target)))
      (let ((owner (when (bufferp target)
                     (mapcar (lambda (name) (awc-doctor--value name target))
                             '(awc-doctor--origin quarto-document--owner quarto-preview--source awc-r--owner)))))
       (insert-text-button label 'follow-link t
                          'action (lambda (_)
                                    (if (bufferp target)
                                        (progn
                                          (unless (buffer-live-p target) (user-error "Log has closed"))
                                          (unless (equal owner (mapcar (lambda (name) (awc-doctor--value name target))
                                                                      '(awc-doctor--origin quarto-document--owner quarto-preview--source awc-r--owner)))
                                            (user-error "Log ownership changed; refresh the report"))
                                          (pop-to-buffer target))
                                      (find-file target)))))
    (insert label " — not created")))

(defun awc-doctor--button (label function)
  (let ((report (current-buffer)))
    (insert-text-button label 'follow-link t
                        'action (lambda (_) (when (buffer-live-p report)
                                              (with-current-buffer report (funcall function)))))))

(defun awc-doctor--result (kind)
  (let ((result (alist-get kind awc-doctor--results)))
    (insert (format "Check: %s%s\n" (or (plist-get result :state) 'not-checked)
                    (if result (format " · %s" (plist-get result :time)) "")))
    (when result
      (when (plist-get result :stale)
        (insert "Previous result; rerun to check the current selection.\n"))
      (insert (or (plist-get result :text) "") "\n")
      (when (plist-get result :log)
        (awc-doctor--link "Check output" (plist-get result :log)) (insert "\n")))))

(defun awc-doctor--render ()
  (let* ((inhibit-read-only t) (position (point)) (data awc-doctor--snapshot)
         (source awc-doctor--origin) (live (buffer-live-p source))
         (remote (plist-get data :remote)) (root (plist-get data :root))
         (context (plist-get data :quarto)))
    (erase-buffer)
    (insert "Environment health\n\n"
            (format "Source: %s%s\nProject: %s\nInspected: %s\nEmacs: %s\nExecutable: %s\n\n"
                    (if live (or (buffer-file-name source) (buffer-name source)) "closed") (if live "" " — checks unavailable")
                    (if remote "remote project — local checks unsupported"
                      (concat (or root "unavailable") (unless (plist-get data :marked) " (no project marker; current directory)")))
                    (plist-get data :time) emacs-version (expand-file-name invocation-name invocation-directory)))
    (insert "Environment\n-----------\n")
    (unless remote
      (insert (format "Source exec-path: %S\nSource PATH: %s\nProject subprocess overrides: %S\n"
                      (plist-get data :exec-path) (plist-get data :path) (plist-get data :overrides)))
      (insert "Executable lookup in source (found does not mean tested):\n")
      (dolist (tool (plist-get data :tools))
        (insert (format "  %s: %s%s\n" (car tool) (or (cdr tool) "missing")
                        (if (member (car tool) '("quarto" "R" "pyright-langserver")) " (capability-specific/optional)" ""))))
      (awc-doctor--button "Compare interactive shell" #'awc-doctor-check-shell) (insert "\n"))
    (awc-doctor--result 'shell)
    (insert "\nPython\n------\n")
    (insert (format "Selected: %s\n" (or (plist-get data :python-error) (plist-get data :python)
                                         "not selected — optional for R/prose")))
    (unless remote (awc-doctor--button "Check Python" #'awc-doctor-check-python) (insert "\n"))
    (awc-doctor--result 'python)
    (insert "\nR\n-\n" (format "Selected R executable: %s\n" (or (plist-get data :r-program) "missing / unavailable")))
    (unless remote (awc-doctor--button "Inspect running R" #'awc-doctor-check-r) (insert "\n"))
    (awc-doctor--result 'r)
    (insert "\nQuarto\n------\n"
            (format "Selected executable: %s\nCached context: %s\n"
                    (or (cdr (assoc "quarto" (plist-get data :tools))) "missing / unavailable")
                    (cond ((null context) "not checked") ((plist-get data :quarto-stale) "stale; use detailed readiness to resolve")
                          (t "matches recorded document settings")))
            (format "Cached context (not refreshed here): engine %s; format %s; profile %s\nExecution directory: %s\nKernel: %s\nLast context error: %s\n"
                    (or (plist-get context :engine) "not checked")
                    (or (plist-get data :format) (plist-get context :format) "default/unresolved")
                    (or (plist-get data :profile) "default") (or (plist-get context :directory) "not checked")
                    (or (plist-get context :kernel) "not resolved") (or (plist-get data :quarto-error) "none recorded")))
    (unless remote
      (awc-doctor--button "Check Quarto version" #'awc-doctor-check-quarto) (insert "  ")
      (when (and live (awc-doctor--value 'quarto-document--model source))
        (awc-doctor--button "Detailed readiness and recovery" #'awc-doctor-quarto-details))
      (insert "\n"))
    (awc-doctor--result 'quarto)
    (insert "\nExisting sessions\n-----------------\n")
    (if (plist-get data :sessions)
        (dolist (session (plist-get data :sessions))
          (insert (format "%s: %s · %s · recorded selection %S\n%s\n"
                          (plist-get session :kind) (plist-get session :state)
                          (process-name (plist-get session :process)) (plist-get session :recorded)
                          (or (plist-get session :detail) "")))
          (insert (format "Launch command: %S\n" (process-command (plist-get session :process))))
          (awc-doctor--link "Session / log" (plist-get session :buffer)) (insert "\n"))
      (insert "No owned sessions recorded. Nothing has been started.\n"))
    (insert "A mismatch describes retained session settings; restart explicitly if needed.\n")
    (insert "\nEmacs packages\n--------------\n")
    (awc-doctor--link "Straight snapshot" (expand-file-name "straight/versions/default.el" (plist-get data :config)))
    (insert "\n") (awc-doctor--button "Audit Emacs packages" #'awc-doctor-check-packages) (insert "\n")
    (awc-doctor--result 'packages)
    (insert "\nConfiguration and logs\n----------------------\n")
    (dolist (name '("init.el" "site-elisp/awc-project.el" "site-elisp/awc-doctor.el"))
      (awc-doctor--link name (expand-file-name name (plist-get data :config))) (insert "\n"))
    (unless remote
      (dolist (name '(".dir-locals.el" "_quarto.yml" "_quarto.yaml" "pyproject.toml" "renv.lock" ".Rprofile" ".Renviron"))
        (awc-doctor--link name (and root (expand-file-name name root))) (insert "\n"))
      (if (plist-get data :logs)
          (dolist (log (plist-get data :logs))
            (awc-doctor--link (or (buffer-name log) "Closed source log") log) (insert "\n"))
        (insert "Owned document logs — not created\n")))
    (awc-doctor--link "*Messages* (global)" (get-buffer "*Messages*")) (insert "\n")
    (awc-doctor--link "Quarto YAML helper log (global)" (get-buffer "*Quarto editor log*"))
    (insert "\n\ng: refresh passive information · q: dismiss. Checks never install or repair tools.\n")
    (goto-char (min position (point-max)))))

(defun awc-doctor--stop-job (process)
  (when-let* ((timer (process-get process 'awc-doctor-timer))) (cancel-timer timer))
  (when (process-live-p process)
    ;; Batch Emacs workers can give their shell/Git children separate process
    ;; groups.  Collect only descendants of this still-live owned job, then
    ;; verify their start times before signalling to avoid PID reuse.
    (when (eq system-type 'gnu/linux)
      (let* ((attributes (mapcar (lambda (pid) (cons pid (process-attributes pid)))
                                 (list-system-processes)))
             (parents (list (process-id process))) children next)
        (while parents
          (setq next nil)
          (dolist (entry attributes)
            (when (memq (alist-get 'ppid (cdr entry)) parents)
              (push entry children) (push (car entry) next)))
          (setq parents next))
        (dolist (entry children)
          (when (equal (alist-get 'start (cdr entry))
                       (alist-get 'start (process-attributes (car entry))))
            (ignore-errors (signal-process (car entry) 'SIGKILL))))))
    ;; PTY checks have their own process group, including worker children.
    (when (and (eq system-type 'gnu/linux) (process-id process))
      (ignore-errors (signal-process (- (process-id process)) 'SIGKILL)))
    (delete-process process)))

(defun awc-doctor--cancel ()
  (cl-incf awc-doctor--generation)
  (dolist (proc awc-doctor--jobs) (awc-doctor--stop-job proc))
  (setq awc-doctor--jobs nil)
  (dolist (entry awc-doctor--results)
    (when (eq (plist-get (cdr entry) :state) 'running)
      (setcdr entry (plist-put (cdr entry) :state 'cancelled))
      (setcdr entry (plist-put (cdr entry) :text "Report dismissed/refreshed; its one-shot checks were cancelled. Live-session queries may finish without updating this report.")))))

(defun awc-doctor--source-closed ()
  (when (buffer-live-p awc-doctor--report)
    (with-current-buffer awc-doctor--report
      (awc-doctor--cancel)
      (setq awc-doctor--origin nil)
      (awc-doctor--render))))

(defun awc-doctor-refresh ()
  "Refresh passive information; cancel only this report's one-shot jobs."
  (interactive)
  (unless (buffer-live-p awc-doctor--origin) (user-error "The source buffer has closed"))
  (awc-doctor--cancel)
  (setq awc-doctor--snapshot (awc-doctor--collect awc-doctor--origin))
  ;; Old results remain readable, but are not evidence about a new selection.
  (dolist (entry awc-doctor--results)
    (setcdr entry (plist-put (cdr entry) :state 'not-checked))
    (setcdr entry (plist-put (cdr entry) :stale t)))
  (awc-doctor--render))

(defun awc-doctor-quit ()
  "Dismiss the report and cancel its one-shot checks, retaining live sessions."
  (interactive)
  (awc-doctor--cancel)
  (awc-doctor--render)
  (quit-window))

(define-derived-mode awc-doctor-mode special-mode "Environment health"
  "Environment inspection with explicit, owned checks."
  (add-hook 'kill-buffer-hook #'awc-doctor--cancel nil t))
(define-key awc-doctor-mode-map (kbd "g") #'awc-doctor-refresh)
(define-key awc-doctor-mode-map (kbd "q") #'awc-doctor-quit)

;;;###autoload
(defun awc-doctor ()
  "Inspect this source's environment without launching any checks."
  (interactive)
  (let* ((source (awc-doctor--source))
         (report (with-current-buffer source
                   (unless (buffer-live-p awc-doctor--report)
                     (setq awc-doctor--report (generate-new-buffer (format "*Environment health: %s*" (buffer-name))))
                     (add-hook 'kill-buffer-hook #'awc-doctor--source-closed nil t))
                   awc-doctor--report)))
    (with-current-buffer report
      ;; Reports must not inherit a remote source directory: general mode
      ;; hooks (including ESS package detection) otherwise contact that host.
      (setq default-directory (file-name-as-directory user-emacs-directory))
      (unless (derived-mode-p 'awc-doctor-mode) (awc-doctor-mode))
      (setq awc-doctor--origin source)
      (awc-doctor-refresh))
    (pop-to-buffer report)
    report))

(defun awc-doctor--prepare (kind &optional local)
  "Start a new explicit check result, returning its identity token."
  (unless (buffer-live-p awc-doctor--origin) (user-error "The source buffer has closed"))
  (when (and local (plist-get awc-doctor--snapshot :remote)) (user-error "Remote project checks are unsupported"))
  (unless (equal (plist-get awc-doctor--snapshot :signature) (awc-doctor--signature awc-doctor--origin))
    (awc-doctor-refresh))
  (let ((token (gensym "check")))
    (setf (alist-get kind awc-doctor--results)
          (list :token token :state 'running :time (current-time-string) :text "Checking…"))
    (dolist (proc awc-doctor--jobs)
      (when (eq kind (process-get proc 'awc-doctor-kind)) (awc-doctor--stop-job proc)))
    (awc-doctor--render)
    token))

(defun awc-doctor--finish (report generation kind token state text &optional log)
  (when (buffer-live-p report)
    (with-current-buffer report
      (when (and (= generation awc-doctor--generation) (buffer-live-p awc-doctor--origin)
                 (eq token (plist-get (alist-get kind awc-doctor--results) :token)))
        (unless (equal (plist-get awc-doctor--snapshot :signature) (awc-doctor--signature awc-doctor--origin))
          (setq state 'not-checked text "Source settings/text changed during the check; refresh and rerun."))
        (setf (alist-get kind awc-doctor--results)
              (list :token token :state state :time (current-time-string) :text text :log log))
        (awc-doctor--render)))))

(defun awc-doctor--start (kind token command parser timeout environment directory)
  "Run an explicit COMMAND with owned lifetime and bounded output."
  (let* ((report (current-buffer)) (generation awc-doctor--generation)
         (log (get-buffer-create (format "*Environment check %s: %s*" kind (buffer-name report))))
         (default-directory directory) (process-environment environment) process)
    (with-current-buffer log
      (let ((inhibit-read-only t)) (erase-buffer))
      (special-mode) (setq-local awc-doctor--origin (buffer-local-value 'awc-doctor--origin report)))
    (setf (plist-get (alist-get kind awc-doctor--results) :log) log)
    (awc-doctor--render)
    (condition-case err
        (progn
          (setq process
                (make-process
                 :name (format "awc-doctor-%s" kind) :buffer log :command command
                 :connection-type 'pty :coding 'utf-8-unix :noquery t
                 :filter (lambda (proc text)
                           (when (buffer-live-p log)
                             (with-current-buffer log
                               (let ((inhibit-read-only t)) (goto-char (point-max)) (insert text))
                               (when (> (buffer-size) awc-doctor--output-limit)
                                 (process-put proc 'awc-doctor-failure "Check exceeded the output limit")
                                 (awc-doctor--stop-job proc)))))
                 :sentinel
                 (lambda (proc _event)
                   (when (memq (process-status proc) '(exit signal failed closed))
                     (when-let* ((timer (process-get proc 'awc-doctor-timer))) (cancel-timer timer))
                     (when (buffer-live-p report)
                       (with-current-buffer report (setq awc-doctor--jobs (delq proc awc-doctor--jobs))))
                     (let (result)
                       (condition-case err
                           (setq result
                                 (cond ((process-get proc 'awc-doctor-failure)
                                        (cons 'failed (process-get proc 'awc-doctor-failure)))
                                       ((not (zerop (process-exit-status proc)))
                                        (cons 'failed (format "Command exited %s; inspect check output" (process-exit-status proc))))
                                       ((not (buffer-live-p log)) (cons 'failed "Check output was closed"))
                                       (t (funcall parser (with-current-buffer log (buffer-string))))))
                         (error (setq result (cons 'failed (error-message-string err)))))
                       (awc-doctor--finish report generation kind token (car result) (cdr result) log))))))
          (process-put process 'awc-doctor-kind kind)
          (push process awc-doctor--jobs)
          (process-put process 'awc-doctor-timer
                       (run-at-time timeout nil
                                    (lambda ()
                                      (when (process-live-p process)
                                        (process-put process 'awc-doctor-failure (format "Timed out after %ss" timeout))
                                        (awc-doctor--stop-job process))))))
      (error (awc-doctor--finish report generation kind token 'failed (error-message-string err) log)))))

(defun awc-doctor--environment ()
  (append (plist-get awc-doctor--snapshot :overrides) (plist-get awc-doctor--snapshot :environment)))

(defun awc-doctor--python-result (text python kernel environment directory)
  (let* ((data (awc-diagnostics-json text)) (state 'checked)
         (summary (awc-diagnostics-python-text data))
         (spec (and kernel (alist-get (intern kernel) (alist-get 'kernels data))))
         (program (car (alist-get 'argv spec)))
         (default-directory directory)
         (process-environment environment)
         (kernel-path (alist-get 'PATH (alist-get 'env spec)))
         (exec-path (split-string (if kernel-path (substitute-env-vars kernel-path)
                                    (or (getenv "PATH") "")) path-separator t)))
    (unless (and (stringp (alist-get 'executable data)) (stringp (alist-get 'prefix data))
                 (alist-get 'modules data))
      (error "Incomplete Python diagnostic result; inspect check output"))
    (when (or (alist-get 'kernel_error data) (cl-some (lambda (entry) (not (cdr entry))) (alist-get 'modules data)))
      (setq state 'missing))
    (cond ((not kernel) (setq summary (concat summary "\nDocument kernel: not resolved; kernel selection was not checked.")))
          ((not spec) (setq state 'missing summary (concat summary "\nSelected kernel is missing: " kernel)))
          (t
           (let ((resolved (and program (if (file-name-directory program) (expand-file-name program)
                                         (executable-find program)))))
             ;; Do not file-truename the binary: two venv Python symlinks can
             ;; have the same target but different environments.
             (unless (equal resolved python)
               (setq state 'mismatch summary (concat summary (format "\nKernel %s argv[0] resolves to %s, selected Python is %s. A wrapper may select another interpreter." kernel resolved python)))))))
    (unless (equal (alist-get 'executable data) python)
      (setq state 'mismatch summary (concat summary "\nThe selected command reports a different Python executable; inspect wrapper/interpreter selection.")))
    (cons state summary)))

(defun awc-doctor-check-python ()
  (interactive)
  (let* ((token (awc-doctor--prepare 'python t)) (data awc-doctor--snapshot)
         (python (plist-get data :python)) (kernel (plist-get (plist-get data :quarto) :kernel))
         (environment (awc-doctor--environment)) (directory (plist-get data :root)))
    (if (not python)
        (awc-doctor--finish (current-buffer) awc-doctor--generation 'python token 'missing
                            (or (plist-get data :python-error) "No selected Python. Set awc-project-python or create the project environment explicitly."))
      (awc-doctor--start 'python token (awc-diagnostics-python-command python)
                         (lambda (text) (awc-doctor--python-result text python kernel environment directory))
                         awc-doctor-check-timeout environment directory))))

(defun awc-doctor-check-quarto ()
  (interactive)
  (let* ((token (awc-doctor--prepare 'quarto t))
         (program (cdr (assoc "quarto" (plist-get awc-doctor--snapshot :tools)))))
    (if (not program)
        (awc-doctor--finish (current-buffer) awc-doctor--generation 'quarto token 'missing "Quarto is missing from source exec-path.")
      (awc-doctor--start 'quarto token (list program "--version")
                         (lambda (text) (cons 'checked (concat "Version: " (string-trim text) "\nDocument readiness is checked separately.")))
                         awc-doctor-check-timeout (awc-doctor--environment) (plist-get awc-doctor--snapshot :root)))))

(defun awc-doctor--worker (kind &rest arguments)
  (append (list (expand-file-name invocation-name invocation-directory) "-Q" "--batch"
                "--load" (expand-file-name "awc-diagnostics.el" awc-diagnostics-directory)
                "--funcall" "awc-diagnostics-worker" (symbol-name kind)
                (plist-get awc-doctor--snapshot :config)) arguments))

(defun awc-doctor-check-packages ()
  (interactive)
  (let ((token (awc-doctor--prepare 'packages)))
    (awc-doctor--start
     'packages token (awc-doctor--worker 'packages)
     (lambda (text)
       (let* ((data (awc-diagnostics-json text)) (findings (alist-get 'findings data)))
         (cond ((alist-get 'error data) (cons 'failed (alist-get 'error data)))
               (findings (cons 'mismatch (mapconcat (lambda (item)
                                                     (format "%s: %s — %s" (alist-get 'package item)
                                                             (alist-get 'status item) (alist-get 'detail item))) findings "\n")))
               (t (cons 'checked (format "%s clean repositories match the snapshot." (alist-get 'count data)))))))
     awc-doctor-package-timeout (copy-sequence (default-value 'process-environment))
     (plist-get awc-doctor--snapshot :config))))

(defun awc-doctor--shell-result (text source-environment project-environment)
  (let* ((data (awc-diagnostics-json text)) (shell (alist-get 'environment data))
         (source (awc-diagnostics-environment source-environment))
         (project (awc-diagnostics-environment project-environment)) differences lines)
    (if (alist-get 'error data) (cons 'failed (alist-get 'error data))
      (dolist (name awc-diagnostics-environment-variables)
        (let ((a (cdr (assoc name source))) (b (cdr (assoc name project))) (c (alist-get (intern name) shell)))
          (unless (and (equal a c) (equal b c)) (setq differences t))
          (when (or a b c) (push (format "%s\n  Emacs source: %S\n  Project child: %S\n  Fresh shell: %S" name a b c) lines))))
      (cons (if differences 'mismatch 'checked)
            (concat "Fresh interactive shell (-i), inherited global Emacs environment; no settings imported.\n"
                    "Manual activation, aliases and functions in existing terminals are not inspected.\n"
                    (mapconcat #'identity (nreverse lines) "\n"))))))

(defun awc-doctor-check-shell ()
  (interactive)
  (let* ((token (awc-doctor--prepare 'shell t))
         (source-environment (plist-get awc-doctor--snapshot :environment))
         (project-environment (awc-doctor--environment))
         (shell (with-current-buffer awc-doctor--origin
                  (or (awc-doctor--value 'exec-path-from-shell-shell-name) shell-file-name (getenv "SHELL"))))
         (library (locate-library "exec-path-from-shell")))
    (if (not (and shell library))
        (awc-doctor--finish (current-buffer) awc-doctor--generation 'shell token 'missing "Configured shell or installed exec-path-from-shell reader is unavailable.")
      (awc-doctor--start 'shell token (awc-doctor--worker 'shell shell library)
                         (lambda (text) (awc-doctor--shell-result text source-environment project-environment))
                         awc-doctor-check-timeout (copy-sequence (default-value 'process-environment))
                         (plist-get awc-doctor--snapshot :root)))))

(defun awc-doctor-check-r ()
  (interactive)
  (let* ((token (awc-doctor--prepare 'r t)) (report (current-buffer))
         (generation awc-doctor--generation)
         (session (cl-find-if (lambda (item) (and (equal (plist-get item :kind) "R REPL")
                                                  (eq (plist-get item :state) 'running)))
                              (plist-get awc-doctor--snapshot :sessions)))
         (proc (plist-get session :process)))
    (condition-case err
        (if (not (and proc (process-live-p proc)))
            (awc-doctor--finish report generation 'r token 'not-checked "No matching live R session. Start it explicitly with the R REPL command if needed.")
          (require 'awc-r)
          (let ((log (get-buffer-create (format "*Environment check r: %s*" (buffer-name report))))
                (source awc-doctor--origin))
            (awc-r-environment-query
             proc (lambda (data failure output)
                    ;; A result from a superseded live query must not replace
                    ;; the log belonging to a newer query either.
                    (when (and (buffer-live-p report)
                               (= generation (buffer-local-value 'awc-doctor--generation report))
                               (eq token (plist-get (alist-get 'r (buffer-local-value 'awc-doctor--results report)) :token)))
                      (when (buffer-live-p log)
                        (with-current-buffer log
                          (let ((inhibit-read-only t)) (erase-buffer) (insert output))
                          (special-mode) (setq-local awc-doctor--origin source)))
                      (awc-doctor--finish report generation 'r token (if failure 'failed 'checked)
                                          (or failure (awc-diagnostics-r-text data)) log))))))
      (error (awc-doctor--finish report generation 'r token 'not-checked (error-message-string err))))))

(defun awc-doctor-quarto-details ()
  (interactive)
  (unless (buffer-live-p awc-doctor--origin) (user-error "The source buffer has closed"))
  (with-current-buffer awc-doctor--origin
    (require 'quarto-health)
    (quarto-document-status)))

(provide 'awc-doctor)
;;; awc-doctor.el ends here
