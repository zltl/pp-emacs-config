;;; init-programming-misc.el --- Config, build, and data formats -*- lexical-binding: t; -*-

;;; Commentary:
;;
;; Configuration for common markup, config, build, and data formats:
;; - Jsonnet (with optional Eglot + Apheleia formatting)
;; - Markdown, YAML, CSV
;; - CMake, Bazel, Dockerfile, .env, Nginx, .gitignore templates
;;
;; Built-in Emacs 29+ tree-sitter modes handle many other languages on demand
;; once grammars are installed via `M-x ltl/setup-install-grammars'.
;;
;;; Code:

(declare-function ltl/eglot-ensure "init-programming-core")

;;; Jsonnet

;; `jsonnet-mode' covers Jsonnet programs and `.libsonnet' libraries.
;; Eval/format use the official `jsonnet` / `jsonnetfmt` CLIs from
;; libjsonnet (or go-jsonnet). Eglot starts only when a language server
;; is already on PATH, so opening a file does not error without one.
(defun ltl/jsonnet-eglot-maybe ()
  "Start Eglot for Jsonnet when a language server is available."
  (when (or (executable-find "jsonnet-language-server")
            (executable-find "jsonnet-lsp"))
    (ltl/eglot-ensure)))

(use-package jsonnet-mode
  :defer t
  :mode (("\\.jsonnet\\'" . jsonnet-mode)
         ("\\.libsonnet\\'" . jsonnet-mode))
  :hook (jsonnet-mode . ltl/jsonnet-eglot-maybe)
  :custom
  (jsonnet-indent-level 2)
  :config
  (with-eval-after-load 'apheleia
    (setf (alist-get 'jsonnetfmt apheleia-formatters)
          '("jsonnetfmt" "-"))
    (setf (alist-get 'jsonnet-mode apheleia-mode-alist)
          'jsonnetfmt)))

(with-eval-after-load 'eglot
  (add-to-list 'eglot-server-programs
               `(jsonnet-mode . ,(eglot-alternatives
                                  '("jsonnet-language-server"
                                    ("jsonnet-lsp" "lsp"))))))

;;; Markup and Data Formats

;; `markdown-mode' covers both generic Markdown and GitHub-flavored README
;; workflows. Spell check stays opt-in via `jinx-mode' (`C-c t $').
(use-package markdown-mode
  :defer t
  :mode (("\\.md\\'" . markdown-mode)
         ("README\\.md\\'" . gfm-mode)
         ("\\.markdown\\'" . markdown-mode))
  :hook (markdown-mode . visual-line-mode)
  :init
  (setq markdown-command "multimarkdown"))

;; `yaml-mode' provides indentation and syntax support when `yaml-ts-mode'
;; grammar is not installed.
(use-package yaml-mode
  :defer t
  :mode ("\\.ya?ml\\'" . yaml-mode))

;; `csv-mode' aligns tabular data columns for easier scanning and editing.
(use-package csv-mode
  :defer t
  :mode ("\\.[Cc][Ss][Vv]\\'" . csv-mode)
  :hook (csv-mode . csv-align-mode)
  :custom
  (csv-align-padding 2))

;;; Build Systems and Config Files

;; `cmake-mode' gives a decent editing experience for CMake build files.
;; MELPA's recipe clones all of kitware/cmake just for Auxiliary/*.el;
;; use the emacsmirror excerpt so first-install cannot stall on that repo.
(use-package cmake-mode
  :ensure (cmake-mode :host github :repo "emacsmirror/cmake-mode"
                      :depth 1 :inherit ignore)
  :defer t
  :mode (("CMakeLists\\.txt\\'" . cmake-mode)
         ("\\.cmake\\'" . cmake-mode)))

;; `bazel' handles BUILD/WORKSPACE/BZL files.
(use-package bazel
  :defer t
  :mode (("BUILD\\'" . bazel-mode)
         ("WORKSPACE\\'" . bazel-mode)
         ("\\.BUILD\\'" . bazel-mode)
         ("\\.bazel\\'" . bazel-mode)
         ("\\.bzl\\'" . bazel-mode)))

;; `dockerfile-mode' handles Dockerfiles when `dockerfile-ts-mode' is absent.
(use-package dockerfile-mode
  :defer t
  :mode "Dockerfile\\'")

;; `dotenv-mode' gives light structure to `.env.*' files.
(use-package dotenv-mode
  :defer t
  :mode "\\.env\\..*\\'")

;; `nginx-mode' provides syntax support for Nginx server configs.
(use-package nginx-mode
  :defer t)

;; `gitignore-templates' speeds up creating ignore files from known templates.
(use-package gitignore-templates
  :defer t
  :commands (gitignore-templates-insert
             gitignore-templates-new-file))

(provide 'init-programming-misc)
;;; init-programming-misc.el ends here
