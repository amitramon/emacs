;;; setup-python --- Emacs init file

;;; Commentary:

;;; https://medium.com/analytics-vidhya/managing-a-python-development-environment-in-emacs-43897fd48c6a

;;; Code:

(use-package elpy
  :ensure t
  :init
  (elpy-enable)
  :config
  (setq elpy-modules (delq 'elpy-module-flymake elpy-modules))
  (setq python-shell-interpreter "ipython3"
	python-shell-interpreter-args "-i --simple-prompt")
  :hook ((elpy-mode . flycheck-mode)
	 (elpy-mode . (lambda () (add-hook 'before-save-hook 'elpy-black-fix-code nil t))))
)

;; (add-hook 'elpy-mode-hook (lambda ()
;;                             (add-hook 'before-save-hook
;;                                       'elpy-black-fix-code nil t)))


(defalias 'workon 'pyvenv-workon)


;; (when (load "flycheck" t t)
;;   (setq elpy-modules (delq 'elpy-module-flymake elpy-modules))
;;   (add-hook 'elpy-mode-hook 'flycheck-mode))


;; (require 'use-package)

;; (defun my/python-mode-hook ()
;;   "Foo."
;;   ;; (add-to-list 'company-backends 'company-jedi)
;;   (message "Hello")
;;   )

;; ;; (add-hook 'python-mode-hook 'my/python-mode-hook)

;; (use-package elpy
;;     ;; :straight t
;;     :bind
;;     ;; :hook ((elpy-mode . flycheck-mode))
;;     :init (elpy-enable)
;;     :config
;;     ;; (setq elpy-modules (delq 'elpy-module-flymake elpy-modules))
;;     ; fix for MacOS, see https://github.com/jorgenschaefer/elpy/issues/1550
;;     ;; (setq elpy-shell-echo-output nil)
;;     ;; (setq python-shell-interpreter "ipython3")
;;     ;; (setq python-shell-interpreter-args "-i --simple-prompt")
;;     (setq elpy-rpc-python-command "python3")
;;     (setq elpy-rpc-timeout 2)
;;     )

;; (use-package elpy
;;     ;; :straight t
;;     :bind
;;     (:map elpy-mode-map
;;           ("C-M-n" . elpy-nav-forward-block)
;;           ("C-M-p" . elpy-nav-backward-block))
;;     :hook ((elpy-mode . flycheck-mode)
;;            ;; (elpy-mode . (lambda ()
;;            ;;                (set (make-local-variable 'company-backends)
;;            ;;                     '((elpy-company-backend :with company-yasnippet)))))
;; 	   (python-mode . my/python-mode-hook)
;; 	   )
;;     :init
;;     (elpy-enable)
;;     :config
;;     (setq elpy-modules (delq 'elpy-module-flymake elpy-modules))
;;     ; fix for MacOS, see https://github.com/jorgenschaefer/elpy/issues/1550
;;     (setq elpy-shell-echo-output nil)
;;     (setq python-shell-interpreter "ipython3")
;;     (setq python-shell-interpreter-args "-i --simple-prompt")
;;     (setq elpy-rpc-python-command "python3")
;;     (setq elpy-rpc-timeout 2))


;; (use-package blacken
;;     ;; :straight t
;;     :hook (python-mode . blacken-mode)
;;     :config
;;     (setq blacken-line-length '79))

;; (use-package python-docstring
;;     ;; :straight t
;;     :hook (python-mode . python-docstring-mode))

;; (use-package company)


;;; old config below

;; (elpy-enable)				; python elpy

;; ;; use python3 for python shell
;; (setq python-shell-interpreter "ipython3"
;;       python-shell-interpreter-args "-i --simple-prompt")

;; use jupyter
;; (setq python-shell-interpreter "jupyter"
;;       python-shell-interpreter-args "console --simple-prompt" ; --kernel=python3
;;       python-shell-prompt-detect-failure-warning nil)

;; (add-to-list 'python-shell-completion-native-disabled-interpreters
;;              "jupyter")


;; use flycheck not flymake with elpy
;; (when (require 'flycheck nil t)
;;   (message "Using flycheck")
;;   (setq elpy-modules (delq 'elpy-module-flymake elpy-modules))
;;   (add-hook 'elpy-mode-hook 'flycheck-mode))

;;; enable blacken
;; (when (require 'blacken nil t)
;;   (add-hook 'python-mode-hook 'blacken-mode))

;;   (add-hook 'elpy-mode-hook 'blacken-mode))


;; flychek hely says:
;; (add-hook 'after-init-hook #'global-flycheck-mode)

;; enable autopep8 formatting on save
;; (require 'py-autopep8)
;; (add-hook 'elpy-mode-hook 'py-autopep8-enable-on-save)
;; (add-hook 'python-mode-hook 'py-autopep8-enable-on-save)

;; test to verify this is necessary
;; (setq elpy-rpc-backend "jedi")
