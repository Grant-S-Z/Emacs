;;; init-org-latex.el --- Org LaTeX preview, Babel and export  -*- lexical-binding: t; -*-
;;; Commentary:
;;; Code:

;;; LaTeX templates
(defconst grant/org-latex-template-directory
  (expand-file-name "tex" user-emacs-directory))

(defun grant/org-latex-read-template (filename)
  "Read Org LaTeX template FILENAME as a string."
  (with-temp-buffer
    (insert-file-contents
     (expand-file-name filename grant/org-latex-template-directory))
    (buffer-string)))

(defconst grant/org-latex-math-macros
  (grant/org-latex-read-template "org-math-macros.tex"))

(defun grant/org-latex-template (filename)
  "Read template FILENAME and expand the shared mathematics macros.
On WSL, use the WSL-specific beamer templates."
  (let ((filename
         (if *is-wsl*
             (pcase filename
               ("org-beamer.tex" "org-beamer-wsl.tex")
               ("org-beamer-en.tex" "org-beamer-en-wsl.tex")
               (_ filename))
           filename)))
    (replace-regexp-in-string
     "%%ORG-MATH-MACROS%%" grant/org-latex-math-macros
     (grant/org-latex-read-template filename) t t)))

(defconst grant/org-latex-section-structure
  '(("\\section{%s}" . "\\section*{%s}")
    ("\\subsection{%s}" . "\\subsection*{%s}")
    ("\\subsubsection{%s}" . "\\subsubsection*{%s}")
    ("\\paragraph{%s}" . "\\paragraph*{%s}")
    ("\\subparagraph{%s}" . "\\subparagraph*{%s}")))

;;; Org LaTeX and Babel settings
(with-eval-after-load 'org-mode
  (require 'org)
  (setq org-startup-with-latex-preview t)
  (setq org-latex-default-class "ctexart")
  (setq org-latex-compiler "lualatex")

  ;; Babel LaTeX output
  (require 'ob-latex)
  (setq org-babel-latex-preamble
	(lambda (_) "\\documentclass[tikz]{standalone}\n\\usetikzlibrary{arrows.meta,patterns}"))
  (setq org-babel-latex-pdf-svg-process
	"dvisvgm %f --pdf --no-fonts --exact-bbox -o %O")
  (setq org-babel-latex-process-alist
	'((png :programs ("xelatex" "convert")
               :description "pdf > png"
               :message "you need to install the programs: xelatex and imagemagick."
               :image-input-type "pdf"
               :image-output-type "png"
               :image-size-adjust (1.0 . 1.0)
               :latex-compiler ("xelatex -interaction nonstopmode -output-directory %o %f")
               :image-converter ("convert -density %D -trim -antialias %f -quality 100 %O"))))

  ;; Export and hyperref
  (setq org-latex-hyperref-template "
\\hypersetup{
pdfauthor={%a},
pdftitle={%t},
pdfkeywords={%k},
pdfsubject={%d},
pdfcreator={%c},
pdflang={%L},
colorlinks=true,
linkcolor=black
}
")
  (setq org-latex-prefer-user-labels t)
  (setq org-beamer-theme (if *is-wsl* "THU" "metropolis"))
  ;; Open PDF links in Emacs, reverting an existing pdf-view buffer.
  (defun grant/open-pdf-in-emacs (file _link)
    "Open FILE in Emacs, reverting it when already visited."
    (let ((buffer (find-buffer-visiting file)))
      (if buffer
          (with-current-buffer buffer
            (when (derived-mode-p 'pdf-view-mode)
              (revert-buffer nil t t))
            (pop-to-buffer buffer))
        (pop-to-buffer (find-file-noselect file)))))
  (add-to-list 'org-file-apps
               '("\\.pdf\\'" . grant/open-pdf-in-emacs))
  (setq org-latex-pdf-process
	'("latexmk --lualatex -shell-escape -interaction=nonstopmode -output-directory=%o %f"))

  ;; `add-to-list' prepends, so add classes in reverse of the desired order.
  (setq org-latex-classes nil)
  (dolist (class '("article" "ctexart" "beamer" "beamer-en"))
    (add-to-list 'org-latex-classes
                 (append
                  (list class
                        (grant/org-latex-template (format "org-%s.tex" class)))
                  grant/org-latex-section-structure))))

;;; Org LaTeX preview (native async implementation in Org main)
(use-package org-latex-preview
  :ensure nil ; provided by Org main, not a separate ELPA package
  :after org-mode
  :hook (org-mode . org-latex-preview-mode)
  :custom
  (org-latex-preview-process-default 'dvisvgm)
  (org-latex-preview-mode-display-live t)
  (org-latex-preview-mode-track-inserts t)
  (org-latex-preview-mode-update-delay 0.1)
  ;; LuaLaTeX/XeLaTeX cannot precompile the preview header.
  (org-latex-preview-process-precompile nil)
  (org-latex-preview-appearance-options
   '(:foreground auto :background "Transparent"
     :scale 1.6 :zoom 1.05 :page-width 0.6))
  (org-latex-preview-preamble
   (grant/org-latex-template "org-preview-preamble.tex"))
  :config
  ;; Homebrew Ghostscript has no shared library; use the conda-forge one.
  (let ((libgs (expand-file-name "~/miniconda3/envs/hep/lib/libgs.dylib")))
    (when (file-exists-p libgs)
      (let* ((process (assq 'dvisvgm org-latex-preview-process-alist))
             (commands (plist-get (cdr process) :image-converter)))
        (setcar commands
                (replace-regexp-in-string
                 "\\`dvisvgm "
                 (concat "dvisvgm --libgs=" (shell-quote-argument libgs) " ")
                 (car commands) t))))))

;;; Center display math without changing inline math
(defun grant/org-latex-preview-display-math-p (overlay)
  "Return non-nil when OVERLAY contains display math."
  (when-let* ((buffer (overlay-buffer overlay))
              (start (overlay-start overlay)))
    (with-current-buffer buffer
      (save-excursion
        (goto-char start)
        (let* ((element (org-element-context))
               (type (org-element-type element))
               (value (org-element-property :value element)))
          (or (eq type 'latex-environment)
              (and (eq type 'latex-fragment)
                   (stringp value)
                   (or (string-prefix-p "\\[" value)
                       (string-prefix-p "$$" value)))))))))

(defun grant/org-latex-preview-remove-centering (overlay)
  "Remove our centering whitespace from OVERLAY."
  (let ((before (overlay-get overlay 'before-string)))
    (when (and (stringp before)
               (> (length before) 0)
               (get-text-property 0 'grant/org-latex-preview-center before))
      (overlay-put overlay 'before-string nil))))

(defun grant/org-latex-preview-center (overlay)
  "Center display math in OVERLAY when it fits its window."
  (grant/org-latex-preview-remove-centering overlay)
  (when (and (not (overlay-get overlay 'org-view-text))
             (grant/org-latex-preview-display-math-p overlay))
    (when-let* ((image (overlay-get overlay 'org-preview-image))
                (buffer (overlay-buffer overlay))
                (window (get-buffer-window buffer t))
                (size (ignore-errors (image-size image t)))
                ((<= (car size) (window-body-width window t))))
      (overlay-put
       overlay 'before-string
       (propertize " "
                   'grant/org-latex-preview-center t
                   'face 'default
                   'display `(space :align-to (- center (0.5 . ,image))))))))

(defun grant/org-latex-preview-recenter (frame)
  "Recenter visible LaTeX previews after FRAME changes size."
  (dolist (window (window-list frame t))
    (when (derived-mode-p 'org-mode (window-buffer window))
      (dolist (overlay (overlays-in (window-start window)
                                   (window-end window nil t)))
        (when (eq (overlay-get overlay 'org-overlay-type) 'org-latex-overlay)
          (grant/org-latex-preview-center overlay))))))

(defun grant/org-latex-preview-register-centering ()
  "Register preview centering hooks for the current Org buffer."
  (add-hook 'org-latex-preview-overlay-update-functions
            #'grant/org-latex-preview-center nil t)
  (add-hook 'org-latex-preview-overlay-open-functions
            #'grant/org-latex-preview-remove-centering nil t)
  (add-hook 'org-latex-preview-overlay-close-functions
            #'grant/org-latex-preview-center nil t))

(add-hook 'org-mode-hook #'grant/org-latex-preview-register-centering 90)
(add-hook 'window-size-change-functions #'grant/org-latex-preview-recenter)

(provide 'init-org-latex)
;;; init-org-latex.el ends here
