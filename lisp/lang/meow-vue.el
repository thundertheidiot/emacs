;;; -*- lexical-binding: t; -*-
(require 'web-mode)
(require 'lsp-mode)
(require 'lsp-tailwindcss)

(define-derived-mode vue-mode web-mode "vue")

;; slop fix but it works i haven't read this
;; lsp-volar forwards `tsserver/request' to (lsp-find-workspace 'ts-ls nil),
;; which returns the *first* ts-ls workspace in the session, not the one for
;; this project.  With two projects open, project B's vue server talks to
;; project A's tsserver, which answers "No Project" forever.  Make it pick the
;; ts-ls workspace registered for the vue server's own root folder.
(defun meow/lsp-volar-tsserver-request-handler (orig volar-workspace params)
  "Run ORIG with `lsp-find-workspace' scoped to VOLAR-WORKSPACE's root."
  (let ((root (lsp--workspace-root volar-workspace))
        (find (symbol-function 'lsp-find-workspace)))
    (cl-letf (((symbol-function 'lsp-find-workspace)
               (lambda (server-id &optional file-name)
                 (if file-name
                     (funcall find server-id file-name)
                   (--first (eq (lsp--client-server-id (lsp--workspace-client it))
                                server-id)
                            (gethash root (lsp-session-folder->servers
                                           (lsp-session))))))))
      (funcall orig volar-workspace params))))

(with-eval-after-load 'lsp-volar
  (advice-add 'lsp-volar--tsserver-request-handler
              :around #'meow/lsp-volar-tsserver-request-handler))

(defun meow/vue-mode-setup ()
  "Setup for vue mode, run as a hook."
  (interactive)
  (when-let* ((server (executable-find "tailwindcss-language-server")))
    (setq-local lsp-tailwindcss-server-path server))
  (setf (lsp--client-priority (gethash 'ts-ls lsp-clients)) 1)
  (setf (lsp--client-priority (gethash 'vue-semantic-server lsp-clients)) 1)

  (mapc #'lsp-ensure-server '(ts-ls vue-semantic-server eslint))

  (setq-local electric-pair-pairs
			  (append electric-pair-pairs '((?' . ?')))
			  tab-width 2
			  emmet-indentation 2
			  indent-tabs-mode nil
			  web-mode-script-padding 0
			  web-mode-style-padding 0
			  web-mode-indent-style 1
			  web-mode-code-indent-offset 2
			  web-mode-css-indent-offset 2
			  web-mode-markup-indent-offset 2)
  
  (lsp-deferred))

(setq auto-mode-alist
	  (append  '((".*\\.vue\\'" . vue-mode))
			   auto-mode-alist))

(add-hook 'vue-mode-hook #'meow/vue-mode-setup)

(add-to-list 'apheleia-mode-alist '(vue-mode . eslint))
(add-to-list 'cape-keyword-list '(vue-mode javascript-mode) t)
(evilmi-load-plugin-rules '(vue-mode) '(simple html))

(provide 'lang/meow-vue)
;;; meow-vue.el ends here
