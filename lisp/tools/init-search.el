;;; init-search.el --- Search and navigation tools -*- lexical-binding: t -*-

;;; Commentary:
;;
;; Search uses `consult-ripgrep' (`M-s r') and `consult-line' (`C-s')
;; configured in `init-complete.el', standardized on ripgrep (`rg').
;; `wgrep' makes exported grep/ripgrep buffers editable in place:
;;   M-s r -> C-. E (embark-export) -> C-c C-p (wgrep) -> edit -> C-c C-c.
;;
;;; Code:

;; `wgrep' turns grep-mode buffers (including `embark-export' from
;; `consult-ripgrep') into live multi-file refactoring buffers.
(use-package wgrep
  :defer t
  :commands wgrep-change-to-wgrep-mode
  :bind (:map grep-mode-map
              ("C-c C-p" . wgrep-change-to-wgrep-mode))
  :custom
  ;; Save modified file buffers automatically on `C-c C-c' (`wgrep-finish-edit').
  (wgrep-auto-save-buffer t))

(provide 'init-search)
;;; init-search.el ends here
