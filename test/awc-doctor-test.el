;;; awc-doctor-test.el --- Environment inspection contracts -*- lexical-binding: t; -*-
(require 'ert)
(require 'awc-doctor)
(require 'awc-packages-test)
(defvar native-comp-enable-subr-trampolines)
(defvar features)

(defmacro awc-doctor-test--fixture (&rest body)
  (declare (indent 0))
  `(let* ((root (make-temp-file "awc-doctor-test-" t))
          (alpha (file-name-as-directory (expand-file-name "alpha" root)))
          (beta (file-name-as-directory (expand-file-name "beta" root)))
          (user-emacs-directory (file-name-as-directory (expand-file-name "config" root))))
     (make-directory user-emacs-directory)
     (dolist (directory (list alpha beta))
       (make-directory directory)
       (with-temp-file (expand-file-name "pyproject.toml" directory)))
     (let ((buffers (buffer-list)) (processes (process-list))
           (enable-local-variables nil) (find-file-hook nil) (auto-mode-alist nil)
           (native-comp-enable-subr-trampolines nil))
       (unwind-protect (save-window-excursion ,@body)
         (dolist (buffer (cl-set-difference (buffer-list) buffers))
           (when (buffer-live-p buffer)
             (with-current-buffer buffer (set-buffer-modified-p nil))
             (kill-buffer buffer)))
         (dolist (process (cl-set-difference (process-list) processes)) (delete-process process))
         (delete-directory root t)))))

(defun awc-doctor-test--source (directory)
  (let ((buffer (generate-new-buffer "same.py")))
    (with-current-buffer buffer
      (setq default-directory directory buffer-file-name (expand-file-name "same.py" directory))
      (insert "Unsaved work\n"))
    buffer))

(defun awc-doctor-test--wait (predicate)
  (let ((deadline (+ (float-time) 5)))
    (while (and (not (funcall predicate)) (< (float-time) deadline)) (accept-process-output nil 0.02))
    (should (funcall predicate))))

(ert-deftest awc-doctor-passive-open-refresh-and-compatibility-have-no-execution ()
  (awc-doctor-test--fixture
    (let* ((source (awc-doctor-test--source alpha))
           (environment (copy-sequence (default-value 'process-environment)))
           (paths (copy-sequence (default-value 'exec-path)))
           (deny (lambda (&rest _) (ert-fail "Passive doctor executed or saved something")))
           report)
      (cl-letf (((symbol-function 'make-process) deny) ((symbol-function 'call-process) deny)
                ((symbol-function 'process-file) deny) ((symbol-function 'start-process) deny)
                ((symbol-function 'shell-command) deny) ((symbol-function 'save-buffer) deny)
                ((symbol-function 'hack-local-variables) deny))
        (with-current-buffer source (setq report (awc-project-info)))
        (with-current-buffer report
          (should (derived-mode-p 'awc-doctor-mode))
          (should buffer-read-only)
          (should (eq (key-binding "g") #'awc-doctor-refresh))
          (awc-doctor-refresh)
          (should (string-match-p "not-checked" (buffer-string)))
          (should (string-match-p (regexp-quote alpha) (buffer-string)))))
      (with-current-buffer source
        (should (buffer-modified-p)) (should (equal (buffer-string) "Unsaved work\n")))
      (should (equal environment (default-value 'process-environment)))
      (should (equal paths (default-value 'exec-path))))))

(ert-deftest awc-doctor-chunks-logs-and-duplicate-filenames-keep-ownership ()
  (awc-doctor-test--fixture
    (let* ((a (awc-doctor-test--source alpha)) (b (awc-doctor-test--source beta))
           (chunk (make-indirect-buffer a " *doctor chunk*"))
           (log (generate-new-buffer " *owned log*"))
           (unowned (get-buffer-create (format "*Quarto inspect: %s*" (buffer-name a))))
           ra rb)
      (with-current-buffer log (setq-local quarto-document--owner a))
      (with-current-buffer chunk (setq ra (awc-doctor)))
      (with-current-buffer b (setq rb (awc-doctor)))
      (should-not (eq ra rb))
      (with-current-buffer log (should (eq (awc-doctor) ra)))
      (with-current-buffer ra
        (should (eq awc-doctor--origin a))
        (should (memq log (plist-get awc-doctor--snapshot :logs)))
        (should-not (memq unowned (plist-get awc-doctor--snapshot :logs)))
        (should-not (string-match-p (regexp-quote beta) (buffer-string))))
      ;; A specialist may reuse its own log buffer for another source. An
      ;; already-rendered link must refuse that newly owned content.
      (with-current-buffer log (setq-local quarto-document--owner b))
      (with-current-buffer ra
        (goto-char (point-min)) (search-forward (buffer-name log))
        (should-error (button-activate (button-at (1- (point)))) :type 'user-error))
      (kill-buffer a)
      (with-current-buffer ra
        (should-error (awc-doctor-refresh) :type 'user-error)
        (should-error (awc-doctor) :type 'user-error)))))

(ert-deftest awc-doctor-remote-never-probes-remote-files ()
  (require 'tramp-sh)
  (awc-doctor-test--fixture
    (with-temp-buffer
      (setq default-directory "/ssh:nonexistent:/work/" buffer-file-name "/ssh:nonexistent:/work/a.py")
      (cl-letf (((symbol-function 'awc-project-inspect) (lambda () (ert-fail "Remote project inspected")))
                ((symbol-function 'tramp-maybe-open-connection) (lambda (&rest _) (ert-fail "Remote connection attempted"))))
        (let ((report (awc-doctor)))
          (with-current-buffer report
            (should (plist-get awc-doctor--snapshot :remote))
            (should-error (awc-doctor-check-python) :type 'user-error)
            (should-error (awc-doctor-check-shell) :type 'user-error)))))))

(ert-deftest awc-doctor-broken-python-and-missing-tools-still-render ()
  (awc-doctor-test--fixture
    (with-current-buffer (awc-doctor-test--source alpha)
      (setq-local awc-project-python "absent/python")
      (let ((exec-path nil))
        (with-current-buffer (awc-doctor)
          (should (plist-get awc-doctor--snapshot :python-error))
          (awc-doctor-check-python)
          (should (eq (plist-get (alist-get 'python awc-doctor--results) :state) 'missing))
          (awc-doctor-check-quarto)
          (should (eq (plist-get (alist-get 'quarto awc-doctor--results) :state) 'missing)))))))

(ert-deftest awc-doctor-recorded-r-environment-mismatch-does-not-query-or-stop ()
  (awc-doctor-test--fixture
    (let* ((source (awc-doctor-test--source alpha))
           (console (generate-new-buffer "*R fixture*"))
           (proc (make-pipe-process :name "doctor-R" :buffer console :noquery t)))
      (process-put proc 'awc-r-selection (list '("old") alpha "/old/R" "/old/python"))
      (with-current-buffer source
        (with-current-buffer (awc-doctor)
          (should (eq (plist-get (car (plist-get awc-doctor--snapshot :sessions)) :state) 'mismatch))
          (cl-letf (((symbol-function 'awc-r-environment-query) (lambda (&rest _) (ert-fail "Wrong R selected"))))
            (awc-doctor-check-r))
          (should (eq (plist-get (alist-get 'r awc-doctor--results) :state) 'not-checked))
          (kill-buffer)))
      (should (process-live-p proc)))))

(ert-deftest awc-doctor-explicit-job-failure-timeout-and-cancellation ()
  (awc-doctor-test--fixture
    (with-current-buffer (awc-doctor-test--source alpha)
      (with-current-buffer (awc-doctor)
        (let ((report (current-buffer)))
          (dolist (case '(("exit 7" 2 "exited 7") ("sleep 4" 0.1 "Timed out")))
            (let ((token (awc-doctor--prepare 'quarto t)))
              (awc-doctor--start 'quarto token (list "/bin/sh" "-c" (car case))
                                 (lambda (_) (cons 'checked "bad")) (cadr case) process-environment alpha))
            (awc-doctor-test--wait (lambda () (with-current-buffer report (null awc-doctor--jobs))))
            (should (eq (plist-get (alist-get 'quarto awc-doctor--results) :state) 'failed))
            (should (string-match-p (nth 2 case) (plist-get (alist-get 'quarto awc-doctor--results) :text))))
          (let ((token (awc-doctor--prepare 'quarto t)))
            (awc-doctor--start 'quarto token '("/bin/sh" "-c" "sleep 4") #'ignore 5 process-environment alpha))
          (let ((proc (car awc-doctor--jobs)))
            (awc-doctor-refresh)
            (should-not (process-live-p proc))
            (should-not awc-doctor--jobs)))))))

(ert-deftest awc-doctor-late-results-cannot-overwrite-newer-results ()
  (awc-doctor-test--fixture
    (with-current-buffer (awc-doctor-test--source alpha)
      (with-current-buffer (awc-doctor)
        (let ((old (awc-doctor--prepare 'r t)) (generation awc-doctor--generation))
          (awc-doctor-refresh)
          (let ((new (awc-doctor--prepare 'r t)))
            (awc-doctor--finish (current-buffer) awc-doctor--generation 'r new 'checked "new")
            (awc-doctor--finish (current-buffer) generation 'r old 'failed "stale")
            (should (equal (plist-get (alist-get 'r awc-doctor--results) :text) "new"))))))))

(ert-deftest awc-doctor-source-edit-invalidates-inflight-result ()
  (awc-doctor-test--fixture
    (let ((source (awc-doctor-test--source alpha)))
      (with-current-buffer source
        (with-current-buffer (awc-doctor)
          (let ((token (awc-doctor--prepare 'python t)))
            (with-current-buffer source (insert "changed"))
            (awc-doctor--finish (current-buffer) awc-doctor--generation 'python token 'checked "old success")
            (should (eq (plist-get (alist-get 'python awc-doctor--results) :state) 'not-checked))))))))

(ert-deftest awc-doctor-python-kernel-and-dependencies-are-separate-facts ()
  (let ((text "noise\nAWC_DIAGNOSTICS_JSON={\"executable\":\"/one/bin/python\",\"prefix\":\"/one\",\"modules\":{\"ipykernel\":true},\"kernels\":{\"custom\":{\"argv\":[\"/two/bin/python\"]}}}\n"))
    (should (eq (car (awc-doctor--python-result text "/one/bin/python" "custom" nil "/tmp/")) 'mismatch))
    (should (eq (car (awc-doctor--python-result text "/one/bin/python" "absent" nil "/tmp/")) 'missing))
    (should (eq (car (awc-doctor--python-result text "/one/bin/python" nil nil "/tmp/")) 'checked))
    (should (eq (car (awc-doctor--python-result text "/wrapper/python" nil nil "/tmp/")) 'mismatch))
    (should-error (awc-doctor--python-result "AWC_DIAGNOSTICS_JSON={}" "/python" nil nil "/tmp/"))
    (should-error (awc-diagnostics-json "broken output"))))

(ert-deftest awc-doctor-shell-comparison-is-allowlisted-and-does-not-import ()
  (let* ((process-environment '("PATH=/emacs" "SECRET=keep"))
         (before (copy-sequence process-environment))
         (result (awc-doctor--shell-result
                  "startup greeting\nAWC_DIAGNOSTICS_JSON={\"environment\":{\"PATH\":\"/shell\",\"SECRET\":\"do-not-show\"}}\n"
                  process-environment '("PATH=/project"))))
    (should (eq (car result) 'mismatch))
    (should (string-match-p "/shell" (cdr result)))
    (should-not (string-match-p "SECRET\\|do-not-show" (cdr result)))
    (should (equal process-environment before))))

(ert-deftest awc-doctor-kernel-path-overrides-are-respected ()
  (awc-doctor-test--fixture
    (let ((python (expand-file-name "python" beta)))
      (with-temp-file python (insert "#!/bin/sh\n"))
      (set-file-modes python #o700)
      (let* ((data `((executable . "/selected/python") (prefix . "/selected")
                     (modules . ((ipykernel . t)))
                     (kernels . ((named . ((argv . ["python"])
                                           (env . ((PATH . ,beta)))))))))
             (result (awc-doctor--python-result (concat "AWC_DIAGNOSTICS_JSON=" (json-encode data))
                                                "/selected/python" "named" '("PATH=/selected") alpha)))
        (should (eq (car result) 'mismatch))
        (should (string-match-p (regexp-quote python) (cdr result)))))))

(ert-deftest awc-doctor-unmarked-directory-and-repeated-refresh ()
  (awc-doctor-test--fixture
    (with-temp-buffer
      (setq default-directory user-emacs-directory)
      ;; /tmp may itself contain another task's project marker.
      (cl-letf (((symbol-function 'awc-project-find-root) (lambda (_) nil)))
       (with-current-buffer (awc-doctor)
        (should-not (plist-get awc-doctor--snapshot :marked))
        (should (equal user-emacs-directory (plist-get awc-doctor--snapshot :root)))
        (should (string-match-p "no project marker; current directory" (buffer-string)))
        (let ((token (awc-doctor--prepare 'r t)))
          (awc-doctor--finish (current-buffer) awc-doctor--generation 'r token 'checked "retained evidence"))
        (dotimes (_ 3) (awc-doctor-refresh))
        (should (equal (plist-get (alist-get 'r awc-doctor--results) :text) "retained evidence")))))))

(ert-deftest awc-doctor-close-cancels-only-owned-jobs-including-worker-children ()
  (skip-unless (eq system-type 'gnu/linux))
  (awc-doctor-test--fixture
    (let* ((a (awc-doctor-test--source alpha)) (b (awc-doctor-test--source beta))
           (ra (with-current-buffer a (awc-doctor)))
           (rb (with-current-buffer b (awc-doctor))) pa pb child)
      (with-current-buffer rb
        (let ((token (awc-doctor--prepare 'shell t)))
          (awc-doctor--start 'shell token '("/bin/sleep" "30") #'ignore 40 process-environment beta))
        (setq pb (car awc-doctor--jobs)))
      (with-current-buffer ra
        (let ((token (awc-doctor--prepare 'shell t)))
          ;; Simulate the shell reader's nested call-process, which creates a
          ;; new process group. Cancelling just the worker PID leaks the child.
          (awc-doctor--start 'shell token
                             (list (expand-file-name invocation-name invocation-directory) "-Q" "--batch" "--eval"
                                   "(call-process \"/bin/sh\" nil t nil \"-c\" \"echo $$; sleep 5\")")
                             #'ignore 10 process-environment alpha))
        (setq pa (car awc-doctor--jobs))
        (awc-doctor-test--wait
         (lambda ()
           (setq child (cl-find-if (lambda (pid) (eq (alist-get 'ppid (process-attributes pid)) (process-id pa)))
                                   (list-system-processes)))))
        (kill-buffer a)
        (should-not (process-live-p pa))
        (awc-doctor-test--wait
         (lambda () (let ((attributes (process-attributes child)))
                      (or (not attributes) (equal (alist-get 'state attributes) "Z"))))))
      (should (process-live-p pb))
      (with-current-buffer rb
        (pop-to-buffer rb)
        (should (eq (key-binding "q") #'awc-doctor-quit))
        (awc-doctor-quit))
      (should-not (process-live-p pb))
      (should (buffer-live-p b)))))

(ert-deftest awc-doctor-report-and-output-closure-and-output-limit ()
  (awc-doctor-test--fixture
    (let* ((source (awc-doctor-test--source alpha)) (report (with-current-buffer source (awc-doctor))) proc)
      (with-current-buffer report
        (let ((token (awc-doctor--prepare 'shell t)))
          (awc-doctor--start 'shell token '("/bin/sh" "-c" "sleep 0.1; echo done") #'ignore 2 process-environment alpha))
        (kill-buffer (plist-get (alist-get 'shell awc-doctor--results) :log))
        (awc-doctor-test--wait (lambda () (null awc-doctor--jobs)))
        (should (eq (plist-get (alist-get 'shell awc-doctor--results) :state) 'failed))
        (let ((awc-doctor--output-limit 10) (token (awc-doctor--prepare 'shell t)))
          (awc-doctor--start 'shell token '("/bin/sh" "-c" "echo more-than-ten-characters; sleep 4") #'ignore 2 process-environment alpha)
          (awc-doctor-test--wait (lambda () (null awc-doctor--jobs))))
        (should (string-match-p "output limit" (plist-get (alist-get 'shell awc-doctor--results) :text)))
        (let ((token (awc-doctor--prepare 'shell t)))
          (awc-doctor--start 'shell token '("/bin/sleep" "4") #'ignore 5 process-environment alpha))
        (setq proc (car awc-doctor--jobs))
        (kill-buffer report))
      (should-not (process-live-p proc)))))

(ert-deftest awc-doctor-package-worker-reports-malformed-snapshot ()
  (awc-doctor-test--fixture
    (make-directory (expand-file-name "straight/versions" user-emacs-directory) t)
    (with-temp-file (expand-file-name "straight/versions/default.el" user-emacs-directory) (insert "(broken)"))
    (with-current-buffer (awc-doctor-test--source alpha)
      (with-current-buffer (awc-doctor)
        (awc-doctor-check-packages)
        (awc-doctor-test--wait (lambda () (null awc-doctor--jobs)))
        (should (eq (plist-get (alist-get 'packages awc-doctor--results) :state) 'failed))
        (should (string-match-p "snapshot" (plist-get (alist-get 'packages awc-doctor--results) :text)))))))

(ert-deftest awc-doctor-recorded-language-server-identities-use-their-own-contracts ()
  (awc-doctor-test--fixture
    (let* ((source (awc-doctor-test--source alpha))
           (proc (make-pipe-process :name "doctor-LSP" :noquery t))
           (metadata (make-hash-table))
           (features (cons 'lsp-mode features)))
      (cl-letf (((symbol-function 'lsp-workspaces) (lambda () '(workspace)))
                ((symbol-function 'lsp--workspace-proc) (lambda (_) proc))
                ((symbol-function 'lsp--workspace-status) (lambda (_) 'initialized))
                ((symbol-function 'lsp--workspace-metadata) (lambda (_) metadata)))
        (with-current-buffer source
          (setq-local lsp-mode t)
          (puthash 'awc-r-selection (list alpha "/selected/R" "/selected/python") metadata)
          (let ((context (list :root alpha :r-program "/selected/R" :python "/selected/python")))
            (should (eq (plist-get (car (awc-doctor--sessions source context)) :state) 'running))
            (puthash 'awc-r-selection (list alpha "/old/R" "/old/python") metadata)
            (should (eq (plist-get (car (awc-doctor--sessions source context)) :state) 'mismatch))
            (clrhash metadata)
            (setq-local quarto-lsp--environment (list alpha "/selected/python" nil) quarto-lsp--language "python")
            (should (eq (plist-get (car (awc-doctor--sessions source context)) :state) 'running))))))))

(ert-deftest awc-doctor-cached-quarto-runtime-identity-can-be-stale ()
  (awc-doctor-test--fixture
    (let* ((source (awc-doctor-test--source alpha))
           (proc (make-pipe-process :name "doctor-runtime" :noquery t)))
      (with-current-buffer source
        (setq-local quarto-runtime--process proc
                    quarto-runtime--context (list :root alpha :engine "jupyter" :kernel "old")
                    quarto-context--value (list :root alpha :engine "jupyter" :kernel "new"))
        (let ((session (car (awc-doctor--sessions source (list :root alpha)))))
          (should (eq (plist-get session :state) 'mismatch))
          (should (string-match-p ":kernel" (plist-get session :detail))))))))

(ert-deftest awc-doctor-package-audit-aggregates-drift-without-repair ()
  (awc-packages-test--fixture
    (awc-packages-bootstrap)
    (awc-packages--git repo "fetch" "origin" second)
    (awc-packages--git repo "checkout" "--detach" "--quiet" second)
    (with-temp-file (expand-file-name "local.txt" repo) (insert "keep"))
    (make-symbolic-link remote (expand-file-name "straight/repos/extra" user-emacs-directory))
    (make-directory (expand-file-name "straight/repos/broken" user-emacs-directory))
    (awc-packages-test--snapshot user-emacs-directory (list (cons "straight.el" first) (cons "missing" first)))
    (let* ((data (awc-packages-audit-data))
           (states (mapcar (lambda (entry) (plist-get entry :status)) (plist-get data :findings))))
      (should (memq 'changed states)) (should (memq 'dirty states)) (should (memq 'missing states))
      (should (memq 'extra states)) (should (memq 'failed states))
      (should (equal (awc-packages--head repo) second))
      (should (file-exists-p (expand-file-name "local.txt" repo))))))

(provide 'awc-doctor-test)
