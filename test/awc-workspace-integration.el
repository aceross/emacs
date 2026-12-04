;;; awc-workspace-integration.el --- Real project sessions across tabs -*- lexical-binding: t; -*-
;; Run with -Q --batch, or load after ordinary startup in a disposable profile.
(unless (featurep 'quarto-test-setup)
  (load (expand-file-name "quarto-test-setup.el" (file-name-directory load-file-name)) nil t))
(require 'awc-workspace-test)
(require 'awc-python)
(require 'awc-r)
(require 'init-workflow)

(awc-workspace-test--fixture
  (let ((process-environment (copy-sequence process-environment))
        (awc-r--sessions (make-hash-table :test #'equal))
        records)
    (setenv "PYTHONSTARTUP" nil)
    (setenv "R_PROFILE_USER" nil)
    (setenv "R_ENVIRON_USER" (expand-file-name "empty.Renviron" root))
    (with-temp-file (getenv "R_ENVIRON_USER"))
    (dolist (directory (list alpha beta))
      (let ((python (or (executable-find "python3") (error "Python 3 is required"))))
        (should (zerop (call-process python nil " *workspace venv setup*" nil
                                    "-m" "venv" "--without-pip" (expand-file-name ".venv" directory)))))
      (with-temp-file (expand-file-name ".Rprofile" directory)
        (insert (format "options(awc.workspace = %S)\n" directory)))
      (awc-workspace-switch directory)
      (let* ((paper (awc-workspace-test--buffer directory "paper.qmd"))
             (py-source (awc-workspace-test--buffer directory "analysis.py"))
             (r-source (awc-workspace-test--buffer directory "analysis.R"))
             (reference (awc-workspace-test--buffer directory "reference.txt"))
             python-process r-process)
        (with-current-buffer py-source
          (delay-mode-hooks (python-mode))
          (setq python-process (awc-python-run))
          (set-process-query-on-exit-flag python-process nil)
          (should (equal (string-trim (python-shell-send-string-no-output
                                      "import sys; print(sys.prefix)" python-process))
                         (directory-file-name (expand-file-name ".venv" directory))))
          (python-shell-send-string-no-output "workspace_value = 42" python-process))
        (with-current-buffer r-source
          (delay-mode-hooks (ess-r-mode))
          (setq r-process (awc-r-run))
          (set-process-query-on-exit-flag r-process nil)
          (with-temp-buffer
            (ess-command "{assign('workspace_value', 84, envir = .GlobalEnv); cat(getOption('awc.workspace'), '\\n')}\n"
                         (current-buffer) nil nil nil r-process nil 10)
            (should (string-match-p (regexp-quote directory) (buffer-string)))))
        ;; Build a real source/reference/two-REPL layout and a project report.
        (switch-to-buffer paper)
        (let ((ignore-window-parameters t)) (delete-other-windows))
        (let* ((left (selected-window)) (right (split-window-right)))
          (set-window-buffer right reference)
          (set-window-buffer (split-window-below) (process-buffer python-process))
          (select-window right)
          (set-window-buffer (split-window-below) (process-buffer r-process))
          (select-window left))
        (insert "Unsaved manuscript text.\n")
        (display-buffer (get-buffer-create (format "*Paper: %s*" directory)))
        (push (list directory paper py-source r-source python-process r-process
                    (process-id python-process) (process-id r-process)
                    (awc-workspace-test--layout)
                    (mapcar #'window-edges (window-list))) records)))
    (dotimes (_ 4)
      (dolist (record (reverse records))
        (pcase-let ((`(,directory ,paper ,py-source ,r-source ,python-process ,r-process
                       ,python-pid ,r-pid ,layout ,edges) record))
          (awc-workspace-switch directory)
          (should (eq (current-buffer) paper))
          (should (buffer-modified-p paper))
          (should (equal (awc-workspace-test--layout) layout))
          ;; Native terminal runs also check exact window geometry.  Batch
          ;; pseudo-frames can change height when the tab bar first appears.
          (unless noninteractive (should (equal (mapcar #'window-edges (window-list)) edges)))
          (should (equal (process-id python-process) python-pid))
          (should (equal (process-id r-process) r-pid))
          (with-current-buffer py-source
            (should (equal (awc-project-python) (expand-file-name ".venv/bin/python" directory)))
            (should (equal (string-trim (python-shell-send-string-no-output
                                        "print(workspace_value)" python-process)) "42")))
          (with-current-buffer r-source
            (should (eq (awc-r-process) r-process))
            (with-temp-buffer
              (ess-command "cat(workspace_value, '\\n')\n" (current-buffer) nil nil nil r-process nil 10)
              (should (string-match-p "84" (buffer-string))))))))
    ;; Closing a tab leaves both projects' unsaved work and sessions alive.
    (tab-bar-close-tab)
    (dolist (record records)
      (should (buffer-modified-p (nth 1 record)))
      (should (process-live-p (nth 4 record)))
      (should (process-live-p (nth 5 record))))
    (princ "PASS: two projects, eight switches, source/reference/REPL/report layouts, stable Python/R processes and state, non-destructive tab close\n")))
