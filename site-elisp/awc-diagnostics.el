;;; awc-diagnostics.el --- Shared explicit diagnostic collectors -*- lexical-binding: t; -*-
(require 'cl-lib)
(require 'subr-x)
(require 'json)
(require 'url-util)
(defvar exec-path-from-shell-shell-name)
(defvar exec-path-from-shell-arguments)
(declare-function exec-path-from-shell-getenvs "exec-path-from-shell" (names))
(declare-function awc-packages-audit-data "awc-packages" ())

(defconst awc-diagnostics-directory (file-name-directory (or load-file-name buffer-file-name)))
(defconst awc-diagnostics-environment-variables
  '("PATH" "VIRTUAL_ENV" "CONDA_PREFIX" "CONDA_DEFAULT_ENV" "PYTHONHOME" "PYTHONPATH"
    "QUARTO_PYTHON" "RETICULATE_PYTHON"
    "R_HOME" "R_LIBS" "R_LIBS_USER" "R_LIBS_SITE" "R_PROFILE_USER" "R_ENVIRON_USER"))

(defun awc-diagnostics-environment (environment)
  "Return only diagnostic variables from ENVIRONMENT, never a full dump."
  (let ((process-environment environment))
    (mapcar (lambda (name) (cons name (getenv name))) awc-diagnostics-environment-variables)))

(defun awc-diagnostics-python-command (python)
  "Build the explicit probe for selected PYTHON."
  (list python (expand-file-name "awc-diagnostics.py" awc-diagnostics-directory)))

(defun awc-diagnostics-json (text)
  "Read the final marked JSON result, tolerating startup chatter in TEXT."
  (let ((offset 0) start)
    (while (string-match "^AWC_DIAGNOSTICS_JSON=" text offset)
      (setq start (match-beginning 0) offset (match-end 0)))
    (unless start (error "No structured diagnostic result; inspect the check log"))
    (json-parse-string (string-trim (substring text (+ start (length "AWC_DIAGNOSTICS_JSON="))))
                       :object-type 'alist :array-type 'list :null-object nil :false-object nil)))

(defun awc-diagnostics-python-text (data)
  "Format Python DATA for both the specialist report and doctor."
  (concat (format "Executable: %s\nPrefix: %s\n" (alist-get 'executable data) (alist-get 'prefix data))
          (mapconcat (lambda (entry) (format "%s: %s" (car entry) (if (cdr entry) "found" "missing")))
                     (alist-get 'modules data) "\n")
          "\nKernelspecs (argv[0] may override the selected interpreter):\n"
          (mapconcat (lambda (entry) (format "%s: %S; environment: %S" (car entry)
                                             (alist-get 'argv (cdr entry)) (alist-get 'env (cdr entry))))
                     (alist-get 'kernels data) "\n")
          (when-let* ((err (alist-get 'kernel_error data))) (concat "\nKernel inspection failed: " err))))

(defconst awc-diagnostics-r-code
  "local({ emit <- function(k, v) for (x in v) cat('AWC_R', k, utils::URLencode(as.character(x), reserved=TRUE), sep='\\t', fill=FALSE, '\\n'); emit('version', R.version.string); emit('executable', file.path(R.home('bin'), 'R')); emit('directory', getwd()); emit('library', .libPaths()); emit('python', Sys.getenv('RETICULATE_PYTHON')); for (p in c('httpgd', 'reticulate', 'languageserver')) emit(paste0('package.', p), requireNamespace(p, quietly=TRUE)) })\n"
  "R environment query shared by the doctor and the specialist command.")

(defun awc-diagnostics-r-data (text)
  "Parse the R environment query's marked records in TEXT."
  (let (data)
    (dolist (line (split-string text "\n"))
      (when (string-match "^AWC_R\t\\([^\t]+\\)\t\\(.*\\)" line)
        (push (cons (match-string 1 line)
                    (decode-coding-string (url-unhex-string (string-trim-right (match-string 2 line))) 'utf-8)) data)))
    (unless (assoc "version" data) (error "No R environment result; inspect the query output"))
    (nreverse data)))

(defun awc-diagnostics-r-text (data)
  "Format collected R DATA."
  (mapconcat (lambda (entry) (format "%s: %s" (car entry) (cdr entry))) data "\n"))

(defun awc-diagnostics-worker ()
  "Entry point for disposable -Q Emacs checks, with no user init loaded."
  (let* ((kind (pop command-line-args-left))
         (user-emacs-directory (pop command-line-args-left)) result)
    (condition-case err
        (setq result
              (pcase kind
                ("packages"
                 (add-to-list 'load-path awc-diagnostics-directory)
                 (require 'awc-packages)
                 (let ((data (awc-packages-audit-data)))
                   `((count . ,(plist-get data :count))
                     (findings . ,(vconcat
                                    (mapcar (lambda (item)
                                              `((package . ,(plist-get item :package))
                                                (status . ,(symbol-name (plist-get item :status)))
                                                (detail . ,(plist-get item :detail))))
                                            (plist-get data :findings)))))))
                ("shell"
                 (let ((shell (pop command-line-args-left))
                       (library (pop command-line-args-left)))
                   (load library nil t)
                   (let ((exec-path-from-shell-shell-name shell)
                         (exec-path-from-shell-arguments '("-i")))
                     `((environment . ,(exec-path-from-shell-getenvs awc-diagnostics-environment-variables))))))
                (_ (error "Unknown diagnostic worker: %s" kind))))
      (error (setq result `((error . ,(error-message-string err))))))
    (princ "AWC_DIAGNOSTICS_JSON=")
    (princ (json-encode result))
    (princ "\n")))

(provide 'awc-diagnostics)
;;; awc-diagnostics.el ends here
