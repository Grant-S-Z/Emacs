;;; init-tex.el --- LaTeX setup  -*- lexical-binding: t; -*-
;;; Commentary:
;;; Code:
;;; TeX settings
;; AUCTeX: edit, compile, and preview LaTeX.
(use-package tex
  :ensure auctex
  :config
  (setq TeX-auto-save t)
  (setq TeX-parse-self t)
  (setq-default TeX-master t) ; make emacs aware of multi-file projects
  (add-hook 'LaTeX-mode-hook (lambda ()
			       (setq TeX-command-default "LatexMk")
			       (setq TeX-show-compilation nil)
			       (turn-on-cdlatex)
			       (turn-on-reftex)
			       (auctex-latexmk-setup)
			       (outline-minor-mode)
			       (outline-hide-body) ; show title only
			       )))

;; PDF preview
(setq TeX-PDF-mode t)
(setq TeX-source-correlate-mode t) ; forward/inverse search after compiling
(setq TeX-source-correlate-method 'syntax)
(setq TeX-source-correlate-start-server t)

;; AUCTeX View uses pdf-tools on both macOS and WSL.
(setq TeX-view-program-selection '((output-pdf "PDF Tools")))
(add-hook 'TeX-after-compilation-finished-functions #'TeX-revert-document-buffer) ; refresh pdf after compiling

;; Render previews with dvisvgm, like Org's native LaTeX preview.
(with-eval-after-load 'preview
  (setq preview-image-type 'dvi*
        preview-dvi*-command #'preview-dvisvgm-command
        preview-dvi*-image-type 'svg))

;;; Org preview in LaTeX buffers
;; `org-latex-preview' itself is Org-only, but its engine
;; `org-latex-preview-place' works on any buffer region.
;; C-c C-p o previews at point or region; C-c C-p l clears.
(defvar org-latex-preview-process-default)

(defun grant/latex-preamble ()
  "Return the current TeX document's preamble."
  (save-excursion
    (goto-char (point-min))
    (let ((end (if (re-search-forward "^[ \t]*\\\\begin{document}" nil t)
                   (match-beginning 0)
                 (point-max))))
      (buffer-substring-no-properties (point-min) end))))

(defun grant/latex-math-region ()
  "Return (BEG . END) of the LaTeX math at point, or nil."
  (when (texmathp)
    (let* ((match (car texmathp-why))
           (beg (cdr texmathp-why))
           end)
      (save-excursion
        (goto-char beg)
        (cond
         ((equal match "\\[")
          (when (search-forward "\\]" nil t)
            (setq end (match-end 0))))
         ((equal match "\\(")
          (when (search-forward "\\)" nil t)
            (setq end (match-end 0))))
         ((equal match "$$")
          (goto-char (+ beg 2))
          (when (search-forward "$$" nil t)
            (setq end (match-end 0))))
         ((equal match "$")
          (goto-char (1+ beg))
          (catch 'found
            (while (search-forward "$" nil t)
              (unless (eq (char-before (1- (point))) ?\\)
                (setq end (point))
                (throw 'found nil)))))
         ((stringp match)
          (when (search-forward (format "\\end{%s}" match) nil t)
            (setq end (match-end 0))))))
      (when (and end (> end beg))
        (cons beg end)))))

(defun grant/org-latex-preview--place (beg end)
  "Preview LaTeX between BEG and END with Org's preview engine."
  (require 'org-latex-preview)
  (org-latex-preview-place
   org-latex-preview-process-default
   (list (list beg end (buffer-substring-no-properties beg end)))
   nil (grant/latex-preamble)))

(defun grant/org-latex-preview ()
  "Preview LaTeX math at point or in the active region using Org's engine."
  (interactive)
  (let ((region (if (use-region-p)
                    (cons (region-beginning) (region-end))
                  (grant/latex-math-region))))
    (unless region
      (user-error "No LaTeX math at point"))
    (grant/org-latex-preview--place (car region) (cdr region))))

(defun grant/org-latex-preview-clear ()
  "Clear Org-style LaTeX previews in the current buffer."
  (interactive)
  (require 'org-latex-preview)
  (org-latex-preview-clear-overlays))

;;; Auto preview mode
;; Org's own `org-latex-preview-mode' parses Org syntax; never leave it on
;; in a TeX buffer.
(defun grant/latex-preview-disable-org-mode ()
  "Turn off Org's preview mode in TeX buffers."
  (when (bound-and-true-p org-latex-preview-mode)
    (org-latex-preview-mode -1)))

(add-hook 'LaTeX-mode-hook #'grant/latex-preview-disable-org-mode)

(defvar grant/latex-preview-mode)
(defvar-local grant/latex-preview--timer nil)
(defvar-local grant/latex-preview--last-point nil)
(defconst grant/latex-preview--fragment-regexp
  (rx (or "$$" "$" "\\[" "\\("
          (seq "\\begin{"
               (group (or "equation" "equation*" "align" "align*"
                          "gather" "gather*" "multline" "multline*"
                          "eqnarray" "eqnarray*" "displaymath" "math"
                          "flalign" "flalign*" "alignat" "alignat*"))
               "}"))))

(defun grant/latex-preview--fragments (&optional beg end)
  "Return (BEG END VALUE) entries for LaTeX math between BEG and END."
  (let ((limit (or end (point-max)))
        entries)
    (save-excursion
      (goto-char (or beg (point-min)))
      (while (re-search-forward grant/latex-preview--fragment-regexp limit t)
        (let* ((start (match-beginning 0))
               (token (match-string 0))
               (env (match-string 1)))
          (unless (or (nth 4 (syntax-ppss start))
                      (and (eq (char-before start) ?\\) (eq (aref token 0) ?$)))
            (let ((frag-end
                   (save-excursion
                     (goto-char start)
                     (cond
                      ((equal token "$$")
                       (when (search-forward "$$" limit t) (match-end 0)))
                      ((equal token "$")
                       (goto-char (1+ start))
                       (catch 'found
                         (while (search-forward "$" limit t)
                           (unless (eq (char-before (1- (point))) ?\\)
                             (throw 'found (point))))))
                      ((equal token "\\[")
                       (when (search-forward "\\]" limit t) (match-end 0)))
                      ((equal token "\\(")
                       (when (search-forward "\\)" limit t) (match-end 0)))
                      (env
                       (when (search-forward (format "\\end{%s}" env) limit t)
                         (match-end 0)))))))
              (when frag-end
                (push (list start frag-end
                            (buffer-substring-no-properties start frag-end))
                      entries)
                (goto-char frag-end)))))))
    (nreverse entries)))

(defun grant/latex-preview--refresh ()
  "Preview Org-style LaTeX math in the visible region."
  (when (and grant/latex-preview-mode (derived-mode-p 'LaTeX-mode))
    (require 'org-latex-preview)
    (let* ((window (get-buffer-window (current-buffer)))
           (beg (max (point-min) (- (if window (window-start window) (point-min)) 2000)))
           (end (min (point-max) (+ (if window (window-end window t) (point-max)) 2000))))
      (org-latex-preview-clear-overlays beg end)
      (let ((entries (seq-remove
                      (lambda (entry)
                        (and (>= (point) (nth 0 entry))
                             (<= (point) (nth 1 entry))))
                      (grant/latex-preview--fragments beg end))))
        (when entries
          (org-latex-preview-place
           org-latex-preview-process-default
           entries nil (grant/latex-preamble)))))))

(defun grant/latex-preview--schedule (&rest _)
  "Schedule a preview refresh after a short idle delay."
  (when grant/latex-preview-mode
    (when (timerp grant/latex-preview--timer)
      (cancel-timer grant/latex-preview--timer))
    (let ((buffer (current-buffer)))
      (setq grant/latex-preview--timer
            (run-with-idle-timer
             0.5 nil
             (lambda ()
               (when (buffer-live-p buffer)
                 (with-current-buffer buffer
                   (when grant/latex-preview-mode
                     (grant/latex-preview--refresh))))))))))

(defun grant/latex-preview--post-command ()
  "Reveal the source at point and schedule a refresh when point moves."
  (when grant/latex-preview-mode
    (dolist (ov (overlays-at (point)))
      (when (eq (overlay-get ov 'org-overlay-type) 'org-latex-overlay)
        (delete-overlay ov)))
    (unless (eq (point) grant/latex-preview--last-point)
      (setq grant/latex-preview--last-point (point))
      (grant/latex-preview--schedule))))

(define-minor-mode grant/latex-preview-mode
  "Automatically preview LaTeX math using Org's preview engine."
  :lighter " OrgPV"
  (if grant/latex-preview-mode
      (progn
        (unless (derived-mode-p 'LaTeX-mode)
          (setq grant/latex-preview-mode nil)
          (user-error "Only available in LaTeX buffers"))
        (grant/latex-preview-disable-org-mode)
        (setq grant/latex-preview--last-point (point))
        (add-hook 'after-change-functions #'grant/latex-preview--schedule nil t)
        (add-hook 'window-scroll-functions #'grant/latex-preview--schedule nil t)
        (add-hook 'post-command-hook #'grant/latex-preview--post-command nil t)
        (grant/latex-preview--refresh))
    (remove-hook 'after-change-functions #'grant/latex-preview--schedule t)
    (remove-hook 'window-scroll-functions #'grant/latex-preview--schedule t)
    (remove-hook 'post-command-hook #'grant/latex-preview--post-command t)
    (when (timerp grant/latex-preview--timer)
      (cancel-timer grant/latex-preview--timer)
      (setq grant/latex-preview--timer nil))
    (when (fboundp 'org-latex-preview-clear-overlays)
      (org-latex-preview-clear-overlays))))

(with-eval-after-load 'preview
  (define-key preview-map (kbd "o") #'grant/org-latex-preview)
  (define-key preview-map (kbd "l") #'grant/org-latex-preview-clear)
  (define-key preview-map (kbd "m") #'grant/latex-preview-mode))

;;; Overleaf
;; Project-level Git sync: edit locally, then push/pull whole snapshots.
(defvar git-overleaf--current-cookies)

(defun grant/git-overleaf-use-cookie-header (cookie)
  "Use COOKIE header for the current Overleaf session.
Paste the full Cookie request header copied from the browser's
developer tools."
  (interactive "sOverleaf Cookie header: ")
  (require 'git-overleaf)
  (setq git-overleaf-cookies cookie
        git-overleaf--current-cookies nil)
  (message "Overleaf cookies set for this Emacs session"))

(use-package git-overleaf
  ;; Use the local checkout, not the package installed under elpa/.
  :ensure nil
  :load-path "~/.emacs.d/site-lisp/git-overleaf.el"
  :bind-keymap ("C-c O" . git-overleaf-command-map)
  :init
  ;; macOS 27 breaks Firefox launched by geckodriver; import cookies instead.
  (setq git-overleaf-auth-backend 'firefox-cookies)
  :custom
  (git-overleaf-enable-async t)
  (git-overleaf-socket-timeout 60)
  :config
  (define-key git-overleaf-command-map (kbd "C")
    #'grant/git-overleaf-use-cookie-header))

(with-eval-after-load 'magit
  (when (require 'git-overleaf-magit nil t)
    (git-overleaf-magit-setup)))

;; Use latexmk as the AUCTeX build command.
(use-package auctex-latexmk
  :after tex
  :config
  (setq auctex-latexmk-inherit-TeX-PDF-mode t))

;; Fast LaTeX math entry.
(use-package cdlatex
  :hook ((org-mode . org-cdlatex-mode)
	 (tex-mode . cdlatex-mode))
  :config
  (add-to-list 'cdlatex-command-alist
	       '(("qt" "Insert \\qty{}{}" "\\qty{?}{}" cdlatex-position-cursor nil t nil))))

;;; PDF Tools (default PDF viewer on both macOS and WSL)
(setq pdf-view-continuous t)
(add-hook 'pdf-view-mode-hook #'pdf-view-fit-width-to-window)
(add-hook 'pdf-view-mode-hook #'pdf-view-roll-minor-mode) ; continuous scroll

;; View and annotate PDFs inside Emacs.
(use-package pdf-tools
  :mode ("\\.pdf\\'" . pdf-view-mode)
  :config (pdf-tools-install))

;; Use multi-line/screenful scrolling instead of pdf-roll's one-line steps.
(defvar grant/pdf-scroll-lines 3
  "Lines to scroll per pdf-view line command.")
(defvar grant/pdf-hscroll-columns 5
  "Columns to scroll per pdf-view horizontal command.")

(defun grant/pdf-scroll-down (&optional arg)
  "Scroll the PDF down ARG times `grant/pdf-scroll-lines'."
  (interactive "p")
  (let ((n (* (or arg 1) grant/pdf-scroll-lines)))
    (if (bound-and-true-p pdf-view-roll-minor-mode)
        (pdf-roll-scroll-forward n)
      (pdf-view-next-line-or-next-page n))))

(defun grant/pdf-scroll-up (&optional arg)
  "Scroll the PDF up ARG times `grant/pdf-scroll-lines'."
  (interactive "p")
  (let ((n (* (or arg 1) grant/pdf-scroll-lines)))
    (if (bound-and-true-p pdf-view-roll-minor-mode)
        (pdf-roll-scroll-backward n)
      (pdf-view-previous-line-or-previous-page n))))

(defun grant/pdf-scroll-screen-down (&optional arg)
  "Scroll the PDF down ARG screens."
  (interactive "p")
  (if (bound-and-true-p pdf-view-roll-minor-mode)
      (pdf-roll-scroll-screen-forward (or arg 1))
    (pdf-view-scroll-up-or-next-page)))

(defun grant/pdf-scroll-screen-up (&optional arg)
  "Scroll the PDF up ARG screens."
  (interactive "p")
  (if (bound-and-true-p pdf-view-roll-minor-mode)
      (pdf-roll-scroll-screen-backward (or arg 1))
    (pdf-view-scroll-down-or-previous-page)))

(defun grant/pdf-hscroll-left (&optional arg)
  "Scroll the PDF left ARG times `grant/pdf-hscroll-columns'."
  (interactive "p")
  (image-forward-hscroll (- (* (or arg 1) grant/pdf-hscroll-columns))))

(defun grant/pdf-hscroll-right (&optional arg)
  "Scroll the PDF right ARG times `grant/pdf-hscroll-columns'."
  (interactive "p")
  (image-forward-hscroll (* (or arg 1) grant/pdf-hscroll-columns)))

(with-eval-after-load 'pdf-view
  (define-key pdf-view-mode-map (kbd "SPC") #'grant/pdf-scroll-screen-down)
  (define-key pdf-view-mode-map (kbd "S-SPC") #'grant/pdf-scroll-screen-up)
  (define-key pdf-view-mode-map (kbd "DEL") #'grant/pdf-scroll-screen-up)
  (define-key pdf-view-mode-map (kbd "C-n") #'grant/pdf-scroll-down)
  (define-key pdf-view-mode-map (kbd "C-p") #'grant/pdf-scroll-up)
  (define-key pdf-view-mode-map (kbd "<down>") #'grant/pdf-scroll-down)
  (define-key pdf-view-mode-map (kbd "<up>") #'grant/pdf-scroll-up)
  (define-key pdf-view-mode-map (kbd "C-b") #'grant/pdf-hscroll-left)
  (define-key pdf-view-mode-map (kbd "C-f") #'grant/pdf-hscroll-right)
  (define-key pdf-view-mode-map (kbd "<left>") #'grant/pdf-hscroll-left)
  (define-key pdf-view-mode-map (kbd "<right>") #'grant/pdf-hscroll-right))

;; Full-screen PDF presentation: P toggles, q quits, m inverts.
(defvar-local grant-pdf-present--saved nil
  "State saved before entering `grant-pdf-present-mode'.")

(defvar grant-pdf-present-mode nil
  "Non-nil when `grant-pdf-present-mode' is active (forward declaration).")

(defun grant-pdf-present--refit ()
  "Refit current page to window after page changes."
  (when (and (derived-mode-p 'pdf-view-mode) grant-pdf-present-mode)
    (pdf-view-fit-page-to-window)))

(define-minor-mode grant-pdf-present-mode
  "Present the current PDF full-screen via pdf-tools."
  :lighter " Present"
  :keymap (let ((map (make-sparse-keymap)))
            (define-key map (kbd "q") #'grant-pdf-present-mode)
            (define-key map (kbd "m") #'pdf-view-midnight-minor-mode)
            map)
  (if grant-pdf-present-mode
      (progn
        (unless (derived-mode-p 'pdf-view-mode)
          (setq grant-pdf-present-mode nil)
          (user-error "Only available in pdf-view buffers"))
        (setq grant-pdf-present--saved
              (list :fullscreen (frame-parameter nil 'fullscreen)
                    :mode-line mode-line-format
                    :header-line header-line-format
                    :cursor cursor-type
                    :tab-bar (bound-and-true-p tab-bar-mode)
                    :line-numbers (bound-and-true-p display-line-numbers-mode)))
        (unless (frame-parameter nil 'fullscreen)
          (toggle-frame-fullscreen))
        (when (bound-and-true-p tab-bar-mode)
          (tab-bar-mode -1))
        (setq-local mode-line-format nil
                    header-line-format nil
                    cursor-type nil)
        (display-line-numbers-mode -1)
        (pdf-view-fit-page-to-window)
        (add-hook 'pdf-view-after-change-page-hook
                  #'grant-pdf-present--refit nil t)
        (message "Presentation: n/p next/previous, m invert, q quit"))
    (remove-hook 'pdf-view-after-change-page-hook
                 #'grant-pdf-present--refit t)
    (when-let* ((state grant-pdf-present--saved))
      (unless (eq (frame-parameter nil 'fullscreen)
                  (plist-get state :fullscreen))
        (toggle-frame-fullscreen))
      (when (plist-get state :tab-bar)
        (tab-bar-mode 1))
      (setq-local mode-line-format (plist-get state :mode-line)
                  header-line-format (plist-get state :header-line)
                  cursor-type (plist-get state :cursor))
      (when (plist-get state :line-numbers)
        (display-line-numbers-mode 1)))
    (setq grant-pdf-present--saved nil)))

(with-eval-after-load 'pdf-view
  (define-key pdf-view-mode-map (kbd "C-s") #'isearch-forward)
  (define-key pdf-view-mode-map (kbd "P") #'grant-pdf-present-mode))

;; Single-key PDF annotations; upper-case keys keep the displaced commands.
(with-eval-after-load 'pdf-annot
  (let ((slice-map (lookup-key pdf-view-mode-map (kbd "s"))))
    (when (keymapp slice-map)
      (define-key pdf-view-mode-map (kbd "S") slice-map)))
  (let ((register (lookup-key pdf-view-mode-map (kbd "m"))))
    (define-key pdf-view-mode-map (kbd "M") register))
  (define-key pdf-view-mode-map (kbd "h")
    #'pdf-annot-add-highlight-markup-annotation)
  (define-key pdf-view-mode-map (kbd "s")
    #'pdf-annot-add-squiggly-markup-annotation)
  (define-key pdf-view-mode-map (kbd "u")
    #'pdf-annot-add-underline-markup-annotation)
  (define-key pdf-view-mode-map (kbd "o")
    #'pdf-annot-add-strikeout-markup-annotation)
  (define-key pdf-view-mode-map (kbd "t")
    #'pdf-annot-add-text-annotation)
  (define-key pdf-view-mode-map (kbd "m")
    #'pdf-annot-add-markup-annotation)
  (define-key pdf-view-mode-map (kbd "d") #'pdf-annot-delete)
  (define-key pdf-view-mode-map (kbd "e") #'pdf-annot-edit)
  (define-key pdf-view-mode-map (kbd "l") #'pdf-annot-list-annotations))

(with-eval-after-load 'pdf-outline
  (define-key pdf-outline-minor-mode-map (kbd "O") #'pdf-outline)
  (define-key pdf-outline-minor-mode-map (kbd "o")
    #'pdf-annot-add-strikeout-markup-annotation))

(with-eval-after-load 'pdf-history
  (define-key pdf-history-minor-mode-map (kbd "l")
    #'pdf-annot-list-annotations))

(provide 'init-tex)
;;; init-tex.el ends here
