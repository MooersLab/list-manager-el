;;; demo.el --- Record the README demo GIFs for list-manager -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Blaine Mooers
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Run inside a graphical Emacs (under Xvfb) after loading list-manager.el.
;; Each demo drives the real key bindings with `execute-kbd-macro' and
;; saves one PNG per step; make-gifs.sh joins the PNGs into GIFs.
;;
;; Set the environment variable LIST_MANAGER_DEMOS to a space-separated
;; list of GIF names to record only those demos.

;;; Code:

(require 'org)

(defvar demo-out-dir
  (expand-file-name "frames/" (file-name-directory load-file-name))
  "Directory that receives the PNG frames.")

(defvar demo-frame-number 0
  "Number of the next frame of the current demo.")

(defvar demo-name nil
  "Name of the current demo, which is also the name of its GIF.")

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
  "Record the conversion of a mixed list to second-order TODO headlines."
  (demo-buffer "plan.org" #'org-mode
               "Draft the methods section\n- Rerun the refinement\n- [X] Upload the data to the PDB\n3. Email the coauthors\n")
  (demo-shot "A mixed list in an org file" 2.0)
  (demo-select-all)
  (demo-shot "Select the lines" 1.5)
  (demo-keys "C-c x T 2")
  (goto-char (point-max))
  (demo-shot "C-c x T 2   lines to second-order TODO headlines" 4.0))

(defun demo-checklist ()
  "Record the conversion of lines to a checklist with the plus marker."
  (demo-buffer "plan.org" #'org-mode
               "Draft the methods section\n- Rerun the refinement\n** DONE Upload the data to the PDB\n3. Email the coauthors\n")
  (demo-shot "Plain lines, a dash item, a DONE headline, a numbered item" 2.0)
  (demo-select-all)
  (demo-shot "Select the lines" 1.5)
  (demo-keys "C-c x M + RET")
  (goto-char (point-max))
  (demo-shot "C-c x M  then  +   lines to a checklist with the + marker" 4.0))

(defun demo-unchecked ()
  "Record the extraction of the unchecked items of a checklist."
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
  "Record the repair of LaTeX that 750words flattened."
  (demo-buffer "chapter.tex" #'latex-mode
               "section{Data collection} begin{itemize} item Mount the crystal. item Collect 360 degrees of data. item Process the images. end{itemize}")
  (visual-line-mode 1)
  (demo-shot "LaTeX after 750words stripped the backslashes and newlines" 2.5)
  (demo-select-all)
  (demo-shot "Select the damaged text" 1.5)
  (demo-keys "C-c x R")
  (goto-char (point-max))
  (demo-shot "C-c x R   backslashes and newlines restored" 4.5))

(defun demo-redundant ()
  "Record the deletion of the redundant items of a mixed list."
  (demo-buffer "plan.org" #'org-mode
               (concat "- Collect the diffraction data\n"
                       "- [X] Index the images\n"
                       "+ collect the diffraction data\n"
                       "1. Index the images\n"
                       "- Refine the structure\n"
                       "  * [ ] Refine the structure\n"
                       "- Deposit the coordinates\n"))
  (demo-shot "A list with repeated items in several notations" 2.5)
  (demo-select-all)
  (demo-shot "Select the list" 1.5)
  (demo-keys "C-c x =")
  (goto-char (point-max))
  (demo-shot "C-c x =   repeats deleted, whatever their list markup" 3.5)
  (demo-select-all)
  (demo-shot "Select the list again" 1.5)
  (demo-keys "C-u C-c x =")
  (goto-char (point-max))
  (demo-shot "C-u C-c x =   letter case is ignored too" 4.0))

(defconst demo-functions
  '(("lines-to-todo-headlines" . demo-todo-headlines)
    ("lines-to-org-checklist" . demo-checklist)
    ("extract-unchecked-items" . demo-unchecked)
    ("restore-latex-formatting" . demo-restore)
    ("delete-redundant-items" . demo-redundant))
  "The demos in recording order.
Each entry is (NAME . FUNCTION), where NAME is the name of the GIF.")

(defun demo-wanted-p (name)
  "Return non-nil when the demo that records the GIF NAME should run.
Every demo runs unless LIST_MANAGER_DEMOS names a subset."
  (let ((wanted (split-string (or (getenv "LIST_MANAGER_DEMOS") ""))))
    (or (null wanted) (member name wanted))))

(defun demo-run ()
  "Record the wanted demos and exit Emacs."
  (condition-case err
      (progn
        (make-directory demo-out-dir t)
        (set-frame-position (selected-frame) 0 0)
        (blink-cursor-mode -1)
        (setq-default cursor-type 'bar)
        (setq org-startup-folded nil
              message-log-max nil
              inhibit-message t)
        (pcase-dolist (`(,name . ,demo) demo-functions)
          (when (demo-wanted-p name)
            (setq demo-name name)
            (funcall demo))))
    (error (with-temp-file (concat demo-out-dir "ERROR.txt")
             (insert (format "%S" err)))))
  (kill-emacs 0))

(run-at-time 1.5 nil #'demo-run)
;;; demo.el ends here
