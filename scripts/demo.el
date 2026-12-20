;;; demo.el --- Record the README demo GIFs for list-manager -*- lexical-binding: t; -*-

;; Run inside a graphical Emacs (under Xvfb) after loading list-manager.el.
;; Each demo drives the real key bindings with `execute-kbd-macro' and
;; saves one PNG per step; make-gifs.sh joins the PNGs into GIFs.

(require 'org)

(defvar demo-out-dir (expand-file-name "frames/" (file-name-directory load-file-name)))
(defvar demo-frame-number 0)
(defvar demo-name nil)

(defface demo-caption
  '((t :inherit variable-pitch :height 1.15 :weight bold
       :foreground "white" :background "#3a5f8a"))
  "Face of the caption line.")

(defun demo-shot (caption seconds)
  "Show CAPTION in the header line and save a screenshot shown for SECONDS."
  (setq header-line-format
        (propertize (concat "  " caption) 'face 'demo-caption))
  (set-face-attribute 'header-line nil :background "#3a5f8a" :box nil :height 1.15)
  (let ((inhibit-message nil)) (message nil))
  (force-mode-line-update t)
  (redisplay t)
  (sit-for 0.3)
  (redisplay t)
  (let ((file (format "%s%s-%02d-%04d.png" demo-out-dir demo-name
                      demo-frame-number (round (* 100 seconds)))))
    (call-process "import" nil nil nil "-window" "root"
                  "-crop" (format "%dx%d+0+0" (frame-pixel-width) (frame-pixel-height))
                  "+repage" file))
  (setq demo-frame-number (1+ demo-frame-number)))

(defun demo-buffer (name mode text)
  "Show a fresh buffer NAME in MODE holding TEXT."
  (when (get-buffer name) (kill-buffer name))
  (switch-to-buffer (get-buffer-create name))
  (delete-other-windows)
  (funcall mode)
  (setq-local mode-line-format (list "  " name "    (" mode-name ")"))
  (insert text)
  (goto-char (point-min))
  (setq demo-frame-number 0))

(defun demo-select-all ()
  "Select the text of the buffer, leaving out the trailing newline."
  (goto-char (point-min))
  (push-mark (point) t t)
  (goto-char (point-max))
  (skip-chars-backward "\n")
  (activate-mark))

(defun demo-keys (keys)
  "Run KEYS through the real key bindings with the region active."
  (let ((transient-mark-mode t))
    (execute-kbd-macro (kbd keys)))
  (deactivate-mark))

(defun demo-todo-headlines ()
  (setq demo-name "lines-to-todo-headlines")
  (demo-buffer "plan.org" #'org-mode
               "Draft the methods section\n- Rerun the refinement\n- [X] Upload the data to the PDB\n3. Email the coauthors\n")
  (demo-shot "A mixed list in an org file" 2.0)
  (demo-select-all)
  (demo-shot "Select the lines" 1.5)
  (demo-keys "C-c x T 2")
  (goto-char (point-max))
  (demo-shot "C-c x T 2   lines to second-order TODO headlines" 4.0))

(defun demo-checklist ()
  (setq demo-name "lines-to-org-checklist")
  (demo-buffer "plan.org" #'org-mode
               "Draft the methods section\n- Rerun the refinement\n** DONE Upload the data to the PDB\n3. Email the coauthors\n")
  (demo-shot "Plain lines, a dash item, a DONE headline, a numbered item" 2.0)
  (demo-select-all)
  (demo-shot "Select the lines" 1.5)
  (demo-keys "C-c x M + RET")
  (goto-char (point-max))
  (demo-shot "C-c x M  then  +   lines to a checklist with the + marker" 4.0))

(defun demo-unchecked ()
  (setq demo-name "extract-unchecked-items")
  (demo-buffer "week.org" #'org-mode
               "- [ ] Buy groceries\n- [X] Call doctor\n- [ ] Write report\n- [X] Back up the diffraction images\n- [ ] Review the manuscript\n")
  (demo-shot "A checklist with finished and unfinished items" 2.0)
  (demo-select-all)
  (demo-shot "Select the checklist" 1.5)
  (let ((pop-up-windows t)
        (split-height-threshold 0)
        (split-width-threshold nil))
    (demo-keys "C-c x u"))
  (with-current-buffer "*Unchecked Items*"
    (setq-local mode-line-format (list "  *Unchecked Items*    (" mode-name ")"))
    (set-window-start (get-buffer-window) (point-min)))
  ;; Caption the original window and give the new buffer the spare lines.
  (select-window (get-buffer-window "week.org"))
  (fit-window-to-buffer)
  (demo-shot "C-c x u   the unchecked items open in their own buffer" 4.5)
  (delete-other-windows))

(defun demo-restore ()
  (setq demo-name "restore-latex-formatting")
  (demo-buffer "chapter.tex" #'latex-mode
               "section{Data collection} begin{itemize} item Mount the crystal. item Collect 360 degrees of data. item Process the images. end{itemize}")
  (visual-line-mode 1)
  (demo-shot "LaTeX after 750words stripped the backslashes and newlines" 2.5)
  (demo-select-all)
  (demo-shot "Select the damaged text" 1.5)
  (demo-keys "C-c x R")
  (goto-char (point-max))
  (demo-shot "C-c x R   backslashes and newlines restored" 4.5))

(defun demo-run ()
  (condition-case err
      (progn
        (make-directory demo-out-dir t)
        (set-frame-position (selected-frame) 0 0)
        (blink-cursor-mode -1)
        (setq-default cursor-type 'bar)
        (setq org-startup-folded nil
              message-log-max nil
              inhibit-message t)
        (demo-todo-headlines)
        (demo-checklist)
        (demo-unchecked)
        (demo-restore))
    (error (with-temp-file (concat demo-out-dir "ERROR.txt")
             (insert (format "%S" err)))))
  (kill-emacs 0))

(run-at-time 1.5 nil #'demo-run)
;;; demo.el ends here
