;;; init-project.el --- Native project configuration -*- lexical-binding: t; -*-

;; Load before UI and language consumers so they share one project backend.
;; Discovery/import are explicit commands, never startup directory scans.
(require 'awc-project)

(provide 'init-project)
;;; init-project.el ends here
