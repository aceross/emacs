;;; doctor-startup-check.el --- Configured native doctor acceptance -*- lexical-binding: t; -*-
;; Loaded after ordinary startup in the private configuration created by
;; run-doctor-checks.py. Never attaches to the user's Emacs server.
(setq debug-on-error t
      debugger (lambda (&rest details)
                 (with-temp-file (expand-file-name "backtrace.txt" (getenv "AWC_RELIABILITY_ROOT"))
                   (insert (format "%S\n" details) (backtrace-to-string)))
                 (with-temp-file (expand-file-name "result.txt" (getenv "AWC_RELIABILITY_ROOT"))
                   (insert (format "FAIL: %S (see backtrace.txt)\n" details)))
                 (kill-emacs 1)))
(condition-case-unless-debug err
    (progn
      (when init-file-had-error (error "Native startup reported an init error"))
      (when awc-reliability-warnings (error "Startup warnings: %S" awc-reliability-warnings))
      (unless (autoloadp (symbol-function 'awc-doctor)) (error "Doctor was not lazy-loaded"))
      (load (expand-file-name "test/awc-doctor-integration.el" awc-reliability-repo) nil t)
      (with-temp-file (expand-file-name "result.txt" (getenv "AWC_RELIABILITY_ROOT"))
        (insert "PASS: native startup; lazy doctor; two-project live Python/R; passive inspection; isolated reports; busy/stale R queries; noisy interactive shell; retained PIDs, variables and unsaved buffers\n"))
      (kill-emacs 0))
  (error
   (with-temp-file (expand-file-name "result.txt" (getenv "AWC_RELIABILITY_ROOT"))
     (insert (format "FAIL: %S\n" err)))
   (kill-emacs 1)))
