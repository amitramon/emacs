;;; init --- Emacs init file  -*- lexical-binding: t; -*-

;;; Commentary:

;; (defvar *my/emacs-dir* (file-name-directory user-init-file)
;;   "The directory containing Emacs' init file and other user files")


;;; Code:

;; Produce backtraces when errors occur: can be helpful to diagnose
;; startup issues
;;(setq debug-on-error t)


(defun load-user-host-file ()
  "Load a file specific to the machine."
  (let ((host-file (concat user-emacs-directory "system-config/" (system-name) ".el")))
    (when (file-exists-p host-file)
	  (load host-file))))

(defun load-user-host-safe-file ()
  "Load a file specific to the machine.

  As opposed to 'load-user-host-file', this function uses a directory
  which is not under the Emacs config directory, to lower the chance of
  accidentally pushing files in it into into git.
  "
  (let ((host-file (concat "~/.emacs-system-config/" (system-name) ".el")))
    (when (file-exists-p host-file)
	  (load host-file))))

(defun my/update-path (dir)
  "Add DIR to system path."
  (if (file-exists-p dir)
      (add-to-list 'exec-path dir)))


(defun my/rel-to-emacs-dir-path (relpath)
  "Create the full path of 'RELPATH' relative to the user's Emacs' directory."
  (concat user-emacs-directory
	  (convert-standard-filename relpath)))

(add-to-list 'load-path (my/rel-to-emacs-dir-path "elisp"))

;;; When running Emacs as a systemd user service it doesn't pick the
;;; user's path, so we update it here
(my/update-path "~/scripts")
(my/update-path "~/bin")
(my/update-path "~/.local/bin")
(my/update-path "/usr/local/bin") ;; for mac

;;; Set SSH sock file: my ssh config runs a script on any login which
;;; symlinks the SSH socket file to a fixed-name file, to enable to
;;; easily find the socket file. Let Emacs use it.
(setenv "SSH_AUTH_SOCK" (concat (getenv "HOME") "/.ssh/ssh_auth_sock"))
;;; Old method was to use keychain, but it seems that SHH keys are
;;; handled without a need for ssh-agent
;; (load "keychain-environment")
;; (keychain-refresh-environment)


;; hack to allow connecting to elpa (bug in emacs)
(setq gnutls-algorithm-priority "NORMAL:-VERS-TLS1.3")

;; (setq confirm-kill-emacs 'yes-or-no-p)

;------------------------------------------------------------
; Load some libraries
;------------------------------------------------------------

;;; Trimming whitspace on save
(require 'ws-butler)
(add-hook 'prog-mode-hook #'ws-butler-mode)

;; Added by Package.el.  This must come before configurations of
;; installed packages.  Don't delete this line.  If you don't want it,
;; just comment it out by adding a semicolon to the start of the line.
;; You may delete these explanatory comments.
;; (package-initialize)
(load "my-packages") ; ELPA management, calls (package-initialize)

;;; TMPFIX: call this after package-initialize to add load subdirs
;;; before elpa in order to load fixed version of dictionary.el
;;; (add-to-list 'load-path "~/src/dictionary-el")

;;;(load "dictionary")



;;------------------------------------------------------------
;; ido
;;------------------------------------------------------------
;; thanks to "Mastering Emacs" for some tips
;; https://masteringemacs.org/article/introduction-to-ido-mode
(setq ido-enable-flex-matching t)
(setq ido-everywhere t)
(setq ido-file-extensions-order '(".org" ".txt" ".py"
				  ".el" ".clj" ".cljs"
				  ".xml" ".el" ".ini"
				  ".cfg" ".cnf"))
(setq ido-create-new-buffer 'always)
(ido-mode 1)

;------------------------------------------------------------
; keyboard & input methods
;------------------------------------------------------------
;;;>>> (load "quail-custom-keyboard-layouts") ; Custom layouts not installed with Emacs
;;;>>> (quail-set-keyboard-layout "us-dvorak")
(load "quail-dvorak")

(setq default-input-method "hebrew")
(setq-default bidi-display-reordering t)

;------------------------------------------------------------
; Load my libraries
;------------------------------------------------------------
(load "my-utils")    ; general utilities
(load "my-keys")     ; key bindings & functions
(load "my-calendar") ; calendar customizations
(load "my-modes")    ; customizations to modes & hooks
(load "my-rst")	     ; reStructures text customizations
(load "my-dict")     ; dictionary customizations
(load "my-abbreviations")
;>> (load "my-server")
(load "my-org")	     ; org-mode settings
(load "my-desktop")  ; desktop-mode settings

;;(load "setup-python.el")
;;(load "setup-elpy-python.el")
;;(load "set-python-new.el")
(load "treesit-python-setup.el")


;; Clojure for the brave and true - below
;; For editing lisps
;;;;; (load "elisp-editing.el")
;; Langauage-specific
;;;;; (load "setup-clojure.el")

;; (load "setup-R.el")
;;;;; (load "setup-ess.el")
;; (load "lclzmodules-helper.el")

;; (load "setup-js.el")
(load "my-comint.el")
;; (load "my-db-config.el")

;;; amit-vm
;; (load "set-ligature.el")

;;; specific settings for host
(load-user-host-file)
(load-user-host-safe-file)

;------------------------------------------------------------
; Coding utilities
;------------------------------------------------------------

;; https://olddeuteronomy.github.io/post/python-programming-in-emacs/

(require 'flymake)
(require 'eglot)

(defun my/flymake-toggle-diagnostics-buffer ()
  (interactive)
  ;; Check if we are in the diagnostics buffer.
  (if (string-search "*Flymake diagnostics" (buffer-name))
      (delete-window)
    (progn
      ;; Activate the Flymake diagnostics buffer.
      ;; and switch to it
      (flymake-show-buffer-diagnostics)
      (let ((name (flymake--diagnostics-buffer-name)))
        (if (get-buffer name)
            (switch-to-buffer-other-window name)
          (error "No Flymake diagnostics buffer found")
          )))))

(global-set-key (kbd "C-c x b") #'my/flymake-toggle-diagnostics-buffer)

;; Additional bindings.
;; (global-set-key (kbd "C-c f b") #'flymake-show-buffer-diagnostics)
;; (global-set-key (kbd "C-c f p") #'flymake-show-project-diagnostics)

;;;; `COMPANY'
(use-package company
  :ensure t
  :config
  (setq company-idle-delay 0)
  (setq company-minimum-prefix-length 2)
  (setq company-show-numbers t)
  ;; To prevent default down-casing.
  ;; https://emacs.stackexchange.com/questions/10837/how-to-make-company-mode-be-case-sensitive-on-plain-text
  (setq company-dabbrev-downcase nil)
  ;; 2023-01-13 From a Reddit post on mixed case issue.
  (setq company-dabbrev-ignore-case nil)
  (setq company-dabbrev-code-ignore-case nil))

;; Use `company' everywhere.
(add-hook 'after-init-hook 'global-company-mode)

;; (add-hook 'python-mode-hook 'eglot-ensure)
;; (add-hook 'python-ts-mode-hook 'eglot-ensure)
;; (add-to-list 'major-mode-remap-alist '(python-mode . python-ts-mode))


;------------------------------------------------------------
; UI & Fonts
;------------------------------------------------------------
(blink-cursor-mode -1)			; -1 non-blinking, 1 blinks
(setq x-stretch-cursor t)

; Also set in .Xresources - here for terminals.
(if (fboundp 'scroll-bar-mode) (scroll-bar-mode -1))
(if (fboundp 'tool-bar-mode) (tool-bar-mode -1))
(if (fboundp 'menu-bar-mode) (menu-bar-mode -1))

(global-font-lock-mode t)
(setq transient-mark-mode t)
(show-paren-mode t)

;; (set-face-foreground 'highlight "white")
;; (set-face-background 'highlight "blue")
;;; Not sure this is needed:
;; (set-face-attribute 'default nil :height 140)
;;; Set in .Xresources, but the size there seems to have no
;;; effect (maybe due to the line above?)
;; (set-frame-font "Fira Code Retina 11" nil t)

;; settings for new frames, e.g. those open by emacsclient --- the
;; font setting override the height setting above. not sure I need it.
;; (add-to-list 'default-frame-alist '(font . "Lucida Sans
;; Typewriter-10"))

;;; Set fonts for Hebrew
;; setting the size make it fixed, and it doesn't change with `text-scale-adjust`
;; (set-fontset-font "fontset-default" 'hebrew (font-spec :family "FreeMono" :size 17))

;; amit-vm
;; (set-fontset-font "fontset-default" 'hebrew (font-spec :family "FreeMono"))

(message "loading solarized-dark...")
(load-theme 'solarized-dark t)
;; (load-theme 'wombat t)
;; (load-theme 'solarized-light t)

;;; display line number in all buffers
;;; use display-line-numbers-mode to toggle for specific buffer
(global-display-line-numbers-mode)

;------------------------------------------------------------
; Tools
;------------------------------------------------------------

(defalias 'list-buffers 'ibuffer) ; make ibuffer default

(setq compile-command "make -k ")



;------------------------------------------------------------
; Misc settings
;------------------------------------------------------------

(setq help-window-select t)		; move to help window

(setq vc-follow-symlinks t)		; automatically follow symbolic links to files

(windmove-default-keybindings)

;; recentf stuff
(require 'recentf)
(setq recentf-auto-cleanup 'never) ;; disable before we start recentf!
(recentf-mode 1)			; remember recent files
(setq recentf-max-menu-items 25)

; set unicode data file location. (used by what-cursor-position)
; UnicodeData.txt is provided by Debian's package unicode-data
(let ((x "/usr/share/unicode/UnicodeData.txt"))
  (when (file-exists-p x)
    (setq describe-char-unicodedata-file x)))

(setq-default ispell-program-name "aspell")

(setq select-enable-clipboard t) ; enable pasting from the X clipboard
(setq x-select-enable-clipboard-manager nil) ; when t causes emacs to
					     ; hang on killing a frame

;;(setq scroll-step 4)
(setq colon-double-space t)
(put 'narrow-to-region 'disabled nil)
(put 'upcase-region 'disabled nil)

; return a backup file path of a give file path
; with full  directory mirroring from a root dir
; non-existant dir will be created
(defun my/backup-file-name (fpath)
  "Return a new file path of a given file path FPATH.
If the new path's directories does not exist, create them."
  (let (backup-root bpath)
    ;; (setq backup-root "~/var/backup/emacs/files-backup")
    (setq backup-root (my/rel-to-emacs-dir-path ".backup"))
    (setq bpath (concat backup-root fpath "~"))
    (make-directory (file-name-directory bpath) bpath)
    bpath
    ))

;; Enable backups (default is t, but explicit is better)
(setq make-backup-files t)

;; Versioned backups with auto-cleanup
(setq version-control 't
      kept-old-versions 2
      kept-new-versions 2
      delete-old-versions t)

;; Fix hard links and copy safely
(setq backup-by-copying-when-linked t
      backup-by-copying t)  ; Optional but recommended

(setq make-backup-file-name-function 'my/backup-file-name)

(setq auto-save-list-file-prefix (my/rel-to-emacs-dir-path ".auto-save-list/saves-"))

(setq woman-use-own-frame nil)

(setq custom-file (my/rel-to-emacs-dir-path "custom-settings.el"))
(load custom-file)

(put 'dired-find-alternate-file 'disabled nil)

;; allow dired to be able to delete or copy a whole dir.
(setq dired-recursive-copies (quote always)) ; "always" means no asking
(setq dired-recursive-deletes (quote top)) ; "top" means ask once
;; default target other dired buffer
(setq dired-dwim-target t)

(require 'find-dired)
(setq find-ls-option '("-print0 | xargs -0 ls -ld" . "-ld"))
(put 'erase-buffer 'disabled nil)
(put 'downcase-region 'disabled nil)
;;; init.el ends here

;; Local Variables:
;; byte-compile-warnings: (not free-vars)
;; End:
(put 'narrow-to-page 'disabled nil)
