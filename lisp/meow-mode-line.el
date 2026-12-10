;; -*- lexical-binding: t; -*-
(require 'flycheck)
(require 'solaire-mode)
(require 'tramp)
(require 'org)
(require 'org-clock)

(use-package nyan-mode
  :demand t
  :custom
  (nyan-animate-nyancat t)
  (nyan-wavy-trail t))

(defface meow/mode-line-okay-face '((t (:inherit mode-line-active)))
  "Modeline okay face.")
(defface meow/mode-line-error-face '((t (:inherit mode-line-active)))
  "Modeline error face.")
(defface meow/mode-line-warning-face '((t (:inherit mode-line-active)))
  "Modeline warning face.")
(defface meow/mode-line-emphasize-face '((t (:inherit mode-line-active)))
  "Modeline emphasize face.")

(defun meow/mode-line-update-faces ()
  "Update mode line faces (run on theme change)."
  (face-spec-set 'meow/mode-line-okay-face `((t
											  :foreground ,(face-attribute 'magit-process-ok :foreground)
											  :inherit mode-line-active)))
  (face-spec-set 'meow/mode-line-error-face `((t
											   :foreground ,(face-attribute 'error :foreground)
											   :inherit mode-line-active)))
  (face-spec-set 'meow/mode-line-warning-face `((t
												 :foreground ,(face-attribute 'warning :foreground)
												 :inherit mode-line-active)))
  (face-spec-set 'meow/mode-line-emphasize-face `((t
												   :foreground ,(face-attribute 'font-lock-keyword-face :foreground)
												   :inherit mode-line-active))))

(defvar-local meow/cached-git-info nil)
(defun meow/invalidate-git-cache (&rest _)
  "Invalidate git cache."
  (setq meow/cached-git-info nil))

(defvar-local meow/mode-line-flycheck nil)
(defun meow/mode-line-flycheck-update (&optional status)
  "Update flycheck text with STATUS."
  (setq meow/mode-line-flycheck
        (pcase status
          ('finished
           (if flycheck-current-errors
               (let* ((errors (flycheck-count-errors flycheck-current-errors))
                      (c-error (alist-get 'error errors))
                      (c-warning (alist-get 'warning errors)))
                 (concat
                  (when c-error
                    (propertize (format " %s   " c-error) 'face 'meow/mode-line-error-face))
                  (when c-warning
                    (propertize (format " %s   " c-warning) 'face 'meow/mode-line-warning-face))))
             (propertize "   " 'face 'meow/mode-line-okay-face)))
          (_ nil))))

(defvar-local meow/mode-line-nyan-cat t)
;; ultra scroll hide functions
(defun meow/mode-line-nyan-cat-scroll (num)
  "Hide nyan cat during scrolling for snappier movement.
NUM is passed from the ultra scroll hook."
  (if (eq num -1)
      (setq-local meow/mode-line-nyan-cat nil)
    (setq-local meow/mode-line-nyan-cat t)))

(defvar meow/mode-line-org-agenda nil)
(put 'meow/mode-line-org-agenda 'risky-local-variable t) ;; so modeline applies properties

(defun date-within-days (time n)
  (when time
	(let ((due (time-add (current-time) (* 86400 n))))
	  (time-less-p time due))))

(defun meow/mode-line-get-agenda-format ()
  "Org agenda string for modeline."
  (let ((today 0)
		(three-days 0)
		(week 0)
		(no-date 0))
	(mapc (lambda (file)
			(with-current-buffer (find-file-noselect file)
			  (save-excursion
				(save-restriction
				  (widen)
				  (org-map-entries
				   (lambda ()
					 (unless (org-entry-is-done-p)
					   (let ((scheduled (org-get-scheduled-time (point)))
							 (deadline (org-get-deadline-time (point))))
						 (cond
						  ((and (not scheduled) (not deadline) (org-entry-is-todo-p))
						   (setq no-date (1+ no-date)))
						  ((or (date-within-days scheduled 1) (date-within-days deadline 1))
						   (setq today (1+ today)))
						  ((or (date-within-days scheduled 3) (date-within-days deadline 3))
						   (setq three-days (1+ three-days)))
						  ((or (date-within-days scheduled 7) (date-within-days deadline 7))
						   (setq week (1+ week))))))))))))
		  (delete-dups (mapcar #'expand-file-name org-agenda-files)))
	(concat "  "
			(when (> today 0)
			  (propertize (format "%d  " today) 'face
						  'meow/mode-line-error-face))
			(when (> three-days 0)
			  (propertize (format "%d  " three-days) 'face
						  'meow/mode-line-warning-face))
			(when (> week 0)
			  (propertize (format "%d  " week) 'face
						  'meow/mode-line-okay-face))
			(when (> no-date 0)
			  (format "%d 󱡦 " no-date)))))

(defun meow/mode-line-update-agenda (&rest _)
  "Update the agenda string."
  (interactive)
  (setq meow/mode-line-org-agenda (meow/mode-line-get-agenda-format)))

(defun meow/mode-line-tramp-format ()
  "Tramp string for mode line."
  (when (file-remote-p default-directory)
    (let* ((vec (tramp-dissect-file-name default-directory))
		   (user (or (tramp-file-name-user vec) ""))
		   (host (tramp-file-name-host vec)))
      (propertize (format "%s@%s   " user host) 'face 'meow/mode-line-emphasize-face))))

(defun meow/mode-line-org-clock ()
  "Org clock mode line string."
  (when (org-clocking-p)
	(let* ((time (floor (org-time-convert-to-integer
						 (time-since org-clock-start-time))
						60))
		   (h (floor time 60))
		   (m (% time 60)))
	  (format " %d:%02d  " h m))))

(defun meow/mode-line ()
  "Set up custom mode line, this is called on `enable-theme-functions'."
  ;; disable solair mode recoloring for the mode line
  (dolist (face '(mode-line mode-line-active mode-line-inactive))
    (setf (alist-get face solaire-mode-remap-alist) nil))

  (set-face-attribute 'mode-line-active nil :inherit 'mode-line-inactive :foreground (face-attribute 'default :foreground))

  ;; box to make mode line look nicer
  (mapc (lambda (face)
		  (set-face-attribute face nil
							  :background (face-background 'solaire-default-face nil t))
		  (set-face-attribute face nil
							  :box `(:line-width (1 . 10) :color ,(face-background face nil t) :style nil)
							  :overline (face-attribute 'shadow :foreground nil t)
							  :height 110))
		'(mode-line-active mode-line-inactive))

  ;; update faces
  (meow/mode-line-update-faces)

  (setq mode-line-format nil)
  (kill-local-variable 'mode-line-format)
  (force-mode-line-update)

  (let ((envrc-none (propertize "" 'face 'mode-line-active))
		(envrc-on (propertize "" 'face 'meow/mode-line-okay-face))
		(envrc-error (propertize "" 'face 'meow/mode-line-error-face)))
    (setq-default mode-line-format
				  `("   "
					(:eval
					 (propertize "%b" 'face 'bold))
					"   L%l   " ;; line number

					(:eval
					 (meow/mode-line-tramp-format))

					(:eval
					 (pcase envrc--status
					   ('none ,envrc-none)
					   ('on ,envrc-on)
					   (_ ,envrc-error)))

					"   "

					;; (:eval
					;;  (unless (file-remote-p default-directory)
					;;    (propertize (format "  %s   " (or meow/cached-git-info
					;; 					  (when-let* ((branch (magit-get-current-branch)))
					;; 					    (setq meow/cached-git-info branch))))
					;; 		   'face ',emphasize-face)))

					;; lsp status gets given to flycheck anyway
					(meow/mode-line-flycheck (:eval meow/mode-line-flycheck))

					(:eval
					 (meow/mode-line-org-clock))

					;; TODO nyan cat disabled: its XPM image cells crash the pwayl build now
					;; (meow/mode-line-nyan-cat
					;;  (:eval (when (mode-line-window-selected-p)
					;; 		  (nyan-create))))
					meow/mode-line-org-agenda))))

;; load on a new theme
(remove-hook 'enable-theme-functions
			 (lambda (_theme) (meow/mode-line)))
(add-hook 'enable-theme-functions
		  (lambda (_theme) (meow/mode-line)) 95)

;; (advice-add 'magit-checkout :after #'meow/invalidate-git-cache)
;; (add-hook 'find-file-hook #'meow/invalidate-git-cache)

(add-hook 'flycheck-status-changed-functions #'meow/mode-line-flycheck-update)
(add-hook 'flycheck-mode-hook #'meow/mode-line-flycheck-update)
(add-hook 'ultra-scroll-hide-functions #'meow/mode-line-nyan-cat-scroll)

(advice-add 'org-todo :after #'meow/mode-line-update-agenda)
(advice-add 'meow/org-add-todo :after #'meow/mode-line-update-agenda)
(advice-add 'meow/org-mark-todo-as-done :after #'meow/mode-line-update-agenda)
(advice-add 'meow/org-update-agenda-files :after #'meow/mode-line-update-agenda)

(run-with-idle-timer 10 t #'meow/mode-line-update-agenda)

;; (run-with-idle-timer 2 t
;; 		     (lambda ()
;; 		       (when (and buffer-file-name (not (file-remote-p default-directory)))
;; 			 (meow/invalidate-git-cache))))

(provide 'meow-mode-line)
;;; meow-mode-line.el ends here
