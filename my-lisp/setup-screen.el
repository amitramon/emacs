;;; setup-screen --- set up key bindings and stuff for using screen.

;;; Commentary:

;; used to send screen keybindings to shell in Emacs

;;; Code:

(define-key shell-mode-map (kbd "C-l")
  (lambda (seq) (interactive "k") (process-send-string nil seq)))

(define-key inferior-ess-mode-map (kbd "C-l")
  (lambda (seq) (interactive "k") (process-send-string nil seq)))

;;; setup-screen.el ends here

;; Local Variables:
;; byte-compile-warnings: (not free-vars)
;; End:
