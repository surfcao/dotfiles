;;; early-init.el --- Startup settings -*- lexical-binding: nil -*-

;; Package activation is handled explicitly in init.el.
(setq package-enable-at-startup nil)

;; Native compilation of third-party ELPA packages (if-let/when-let
;; obsolescence, positional define-minor-mode args, ...) produces warnings we
;; cannot fix in their code.  Log them in *Warnings* without popping it up.
(setq native-comp-async-report-warnings-errors 'silent)

;;; early-init.el ends here
