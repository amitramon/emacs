;;; init.el --- user-init-file                    -*- lexical-binding: t -*-
;;; Commentary:
;;; Code:

;;; Early birds

;; Produce backtraces when errors occur: can be helpful to diagnose startup issues
(setq debug-on-error t)


(use-package python
  :defer t
  :custom (python-indent-guess-indent-offset-verbose nil))

(use-package pyvenv
  :ensure t
  :hook (python-mode . pyvenv-mode)
  :config
  (setq pyvenv-post-activate-hooks
        (list (lambda ()
                (setq python-shell-interpreter
                      (concat pyvenv-virtual-env
                              (if (eq system-type 'windows-nt)
                                  "scripts/python"
                                "bin/ipython")))))))

(use-package envrc
  :ensure t
  :when (executable-find "direnv")
  :bind-keymap ("C-c e" . envrc-command-map)
  :hook (after-init . envrc-global-mode))

;;; Amit
;; (use-package reformatter
;;   :config
;;   (reformatter-define black :program "black" :args '("-") :group 'reformatter)
;;   (reformatter-define blue :program "blue" :args '("-") :group 'reformatter)
;;   (reformatter-define js-beautify :program "js-beautify" :group 'reformatter)
;;   (reformatter-define html-beautify :program "html-beautify" :group 'reformatter)
;;   (reformatter-define css-beautify :program "css-beautify" :group 'reformatter)
;;   (reformatter-define hindent :program "hindent" :lighter " Hin" :group 'reformatter)
;;   (reformatter-define ormolu :program "ormolu" :lighter " Orm"
;;     :args `("--stdin-input-file" ,buffer-file-name) :group 'reformatter))

;;; Amit
;; (use-package apheleia
;;   :bind ("C-c f" . apheleia-format-buffer)
;;   :config
;;   (setf (alist-get 'python-ts-mode apheleia-mode-alist) '(isort black)))

;;; Tree-sitter support
;; https://git.savannah.gnu.org/cgit/emacs.git/tree/admin/notes/tree-sitter/starter-guide?h=emacs-29
(use-package treesit
  :when (and (fboundp 'treesit-available-p)
             (treesit-available-p))
  :custom (major-mode-remap-alist
           '((c-mode          . c-ts-mode)
             (c++-mode        . c++-ts-mode)
             (csharp-mode     . csharp-ts-mode)
             (conf-toml-mode  . toml-ts-mode)
             (css-mode        . css-ts-mode)
             (java-mode       . java-ts-mode)
             (javascript-mode . js-ts-mode)
             (js-json-mode    . json-ts-mode)
             (python-mode     . python-ts-mode)
             (ruby-mode       . ruby-ts-mode)
             (sh-mode         . bash-ts-mode)))
  :config
  (add-to-list 'auto-mode-alist
               '("\\(?:CMakeLists\\.txt\\|\\.cmake\\)\\'" .
                 cmake-ts-mode))
  (add-to-list 'auto-mode-alist '("\\.rs\\'" . rust-ts-mode))
  (add-to-list 'auto-mode-alist '("\\.ts\\'" . typescript-ts-mode))
  (add-to-list 'auto-mode-alist '("\\.tsx\\'" . tsx-ts-mode))
  (add-to-list 'auto-mode-alist '("\\.ya?ml\\'" . yaml-ts-mode)))

;;; Languages Server Protocol(LSP)

;;; <EGLOT> configuration, pick this or the LSP configuration but not both.
;; Using Eglot with Pyright, a language server for Python.
;; See: https://github.com/joaotavora/eglot.
;; (use-package eglot
;;   :ensure t
;;   :defer t
;;   :hook (python-mode . eglot-ensure))

(use-package eglot
  :defer t
  :bind (:map eglot-mode-map
              ("C-c e a" . eglot-code-actions)
              ("C-c e r" . eglot-rename)
              ("C-c e f" . eglot-format)
              ("C-c e d" . eldoc))
  :hook (python-ts-mode . eglot-ensure)
  :custom (eglot-report-progress nil)
  :config
  (setq read-process-output-max (* 1024 1024))
  (setq eglot-events-buffer-size 0)
  (setq-default eglot-workspace-configuration
                '((:pylsp . (:configurationSources ["flake8"]
                             :plugins (
                                       :pycodestyle (:enabled :json-false)
                                       :mccabe (:enabled :json-false)
                                       :pyflakes (:enabled :json-false)
                                       :flake8 (:enabled :json-false
                                                :maxLineLength 88)
                                       :ruff (:enabled :json-false
                                              :lineLength 88)
                                       :pydocstyle (:enabled t
                                                    :convention "numpy")
                                       :yapf (:enabled t)
                                       :autopep8 (:enabled :json-false)
                                       :black (:enabled :json-false
                                               :line_length 88
                                               :cache_config t)))))
                )
  )

(setq python-shell-interpreter "ipython3"
      python-shell-interpreter-args "-i --simple-prompt --InteractiveShell.display_page=True")

;;; Amit
;; (use-package breadcrumb
;;   :config (breadcrumb-mode))



;; Local Variables:
;; indent-tabs-mode: nil
;; no-byte-compile: nil
;; End:
;;; init.el ends here
