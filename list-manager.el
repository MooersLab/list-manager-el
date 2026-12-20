;;; list-manager.el --- Manage lists in org-mode and LaTeX -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Blaine Mooers

;; Author: Blaine Mooers <blaine-mooers@ou.edu>
;; Maintainer: Blaine Mooers <blaine-mooers@ou.edu>
;; Version: 1.4.0
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Package-Requires: ((emacs "27.1"))
;; Keywords: convenience, tools, tex, wp
;; URL: https://github.com/MooersLab/list-manager-el

;; This file is not part of GNU Emacs.

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; List Manager provides interactive commands to create and convert lists
;; across the formats used in org-mode and LaTeX writing workflows:
;;
;; - org-mode dash, plus, and asterisk lists
;; - org-mode checklists (- [ ] / - [X])
;; - org-mode TODO/DONE headlines at levels one through four
;; - numbered lists
;; - LaTeX \item lists and complete itemize/enumerate environments
;; - plain lines and comma-separated values
;;
;; It also extracts, cuts, and carries forward unchecked checklist items,
;; and repairs LaTeX list formatting stripped by external tools such as
;; 750words.
;;
;; Version 1.3.0 merged five smaller packages into this one.  Their
;; commands compare two lists, sort a checklist by priority codes, align
;; the indentation of LaTeX \item lines, mark items as checked, and
;; consolidate the lists of a set of dated LaTeX files.  The old names of
;; their commands and options still work as obsolete aliases.  Version
;; 1.4.0 merged a sixth package, move-lines, which moves the current line
;; or the lines of the region up or down.
;;
;; Most commands operate on the active region.  The commands are gathered
;; under the prefix key C-c x via the `list-manager-map' keymap.  See the
;; accompanying README and Info manual for a full command reference.
;;
;; The sections of this file follow the command tables in the README:
;;
;; - Shared helpers
;; - Unchecked item operations
;; - Checklist conversions
;; - Org-mode list operations
;; - Lines and dash lists to LaTeX
;; - LaTeX to org conversions
;; - TODO headline conversions
;; - LaTeX environment operations
;; - 750words recovery
;; - Text manipulation
;; - Comparing lists
;; - Sorting checklists by priority code
;; - Aligning LaTeX items
;; - Marking items as checked
;; - Consolidating lists across LaTeX files
;; - Moving lines
;; - Key bindings
;; - Obsolete names from the merged packages

;;; Code:

(require 'org)
(require 'org-list)
(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'time-date)

(defgroup list-manager nil
  "Manage lists in Org and LaTeX."
  :group 'convenience
  :prefix "list-manager-")

;; The options of the packages that were merged in version 1.3.0 keep
;; their old names as obsolete aliases.  The aliases come before the
;; options so that a value set under an old name is carried over.
(define-obsolete-variable-alias 'org-sort-checklist-done-first
  'list-manager-sort-checklist-done-first "1.3.0")
(define-obsolete-variable-alias 'align-latex-items-indent
  'list-manager-align-latex-items-indent "1.3.0")
(define-obsolete-variable-alias 'list-extract-default-directory
  'list-manager-list-extract-default-directory "1.3.0")
(define-obsolete-variable-alias 'list-extract-root-directory
  'list-manager-list-extract-root-directory "1.3.0")
(define-obsolete-variable-alias 'list-extract-default-days
  'list-manager-list-extract-default-days "1.3.0")
(define-obsolete-variable-alias 'list-extract-file-glob
  'list-manager-list-extract-file-glob "1.3.0")
(define-obsolete-variable-alias 'list-extract-date-regexp
  'list-manager-list-extract-date-regexp "1.3.0")
(define-obsolete-variable-alias 'list-extract-date-named-regexp
  'list-manager-list-extract-date-named-regexp "1.3.0")
(define-obsolete-variable-alias 'list-extract-environments
  'list-manager-list-extract-environments "1.3.0")
(define-obsolete-variable-alias 'list-extract-todo-only
  'list-manager-list-extract-todo-only "1.3.0")
(define-obsolete-variable-alias 'list-extract-dedup
  'list-manager-list-extract-dedup "1.3.0")
(define-obsolete-variable-alias 'list-extract-group-by-day
  'list-manager-list-extract-group-by-day "1.3.0")
(define-obsolete-variable-alias 'list-extract-output-environment
  'list-manager-list-extract-output-environment "1.3.0")
(define-obsolete-variable-alias 'list-extract-output-label
  'list-manager-list-extract-output-label "1.3.0")
(define-obsolete-variable-alias 'list-extract-result-buffer
  'list-manager-list-extract-result-buffer "1.3.0")
(define-obsolete-variable-alias 'list-extract-result-major-mode
  'list-manager-list-extract-result-major-mode "1.3.0")
(define-obsolete-variable-alias 'list-extract-org-file
  'list-manager-list-extract-org-file "1.3.0")
(define-obsolete-variable-alias 'list-extract-sort-files
  'list-manager-list-extract-sort-files "1.3.0")


;;;; Shared helpers

(defconst list-manager--dash-item-regexp "^\\s-*- \\(.*\\)$"
  "Regexp matching an org dash list item.
Group 1 is the item text.")

(defconst list-manager--latex-item-regexp "^\\(\\s-*\\)\\\\item\\s-+\\(.*\\)$"
  "Regexp matching a LaTeX \\item line.
Group 1 is the indentation and group 2 is the item text.")

(defconst list-manager--list-line-regexp
  (concat "^[ \t]*\\("
          "[-*]\\(?: \\[[ X-]\\]\\)?"         ; org bullet, optional checkbox
          "\\|[0-9]+[.)]"                     ; numbered item
          "\\|\\\\item\\(?: \\[[ X-]\\]\\)?"  ; LaTeX item, optional checkbox
          "\\)")
  "Regexp matching the start of a line that belongs to a list.
Covers org bullets, org checklists, numbered items, and LaTeX
\\item lines with or without a checkbox.")

(defconst list-manager--open-todo-keywords '("TODO" "WAITING" "NEXT" "SOMEDAY")
  "TODO keywords that mark a headline as still open.")

(defconst list-manager--closed-todo-keywords '("DONE" "CANCELLED")
  "TODO keywords that mark a headline as finished.")

(defconst list-manager--todo-keywords
  (append list-manager--open-todo-keywords list-manager--closed-todo-keywords)
  "Every TODO keyword that the package recognizes, open or finished.")

(defun list-manager--todo-headline-regexp (keywords)
  "Return a regexp matching a headline that carries one of KEYWORDS.
Group 1 is the keyword and group 2 is the headline text."
  (concat "^\\*+\\s-+\\("
          (mapconcat #'identity keywords "\\|")
          "\\)\\s-+\\(.*\\)$"))

(defmacro list-manager--in-region (beg end &rest body)
  "Run BODY with the buffer narrowed to BEG..END.
Point and the previous narrowing are restored afterwards."
  (declare (indent 2) (debug t))
  `(save-excursion
     (save-restriction
       (narrow-to-region ,beg ,end)
       ,@body)))

(defun list-manager--replace-all (regexp replacement &optional fixedcase literal)
  "Replace every match of REGEXP in the accessible buffer with REPLACEMENT.
FIXEDCASE and LITERAL are passed to `replace-match'."
  (goto-char (point-min))
  (while (re-search-forward regexp nil t)
    (replace-match replacement fixedcase literal)))

(defun list-manager--region-or-buffer ()
  "Return the active region as (BEG END), else the whole buffer."
  (if (use-region-p)
      (list (region-beginning) (region-end))
    (list (point-min) (point-max))))

(defun list-manager--region-or-line ()
  "Return the active region as (BEG END), else the current line."
  (if (use-region-p)
      (list (region-beginning) (region-end))
    (list (line-beginning-position) (line-end-position))))

(defun list-manager--parse-list-line (line)
  "Split LINE into its indentation, completion state, and text.
Return a list (INDENT DONE CONTENT).  INDENT is the leading
whitespace.  DONE is non-nil when LINE carries a checked box
\(- [X]) or a DONE headline keyword.  CONTENT is the text with any
leading list marker, headline stars, TODO/DONE keyword, and
checkbox removed.  The recognized list markers are -, +, *, and
numbers followed by a period or a closing parenthesis."
  (let ((indent "")
        (done nil)
        (content line))
    (when (string-match "\\`[ \t]*" content)
      (setq indent (match-string 0 content)
            content (substring content (match-end 0))))
    (cond
     ;; Org headline: stars at column 0 with an optional TODO/DONE keyword.
     ((and (string-empty-p indent)
           (string-match "\\`\\*+[ \t]+\\(?:\\(TODO\\|DONE\\)\\(?:[ \t]+\\|\\'\\)\\)?"
                         content))
      (setq done (equal (match-string 1 content) "DONE")
            content (substring content (match-end 0))))
     ;; Plain list marker.
     ((string-match "\\`\\(?:[-+*]\\|[0-9]+[.)]\\)[ \t]+" content)
      (setq content (substring content (match-end 0)))))
    ;; Checkbox.
    (when (string-match "\\`\\[\\([ xX-]\\)\\][ \t]*" content)
      (setq done (or done (member (match-string 1 content) '("x" "X")))
            content (substring content (match-end 0))))
    (list indent (and done t) (string-trim-right content))))

(defun list-manager--map-region-lines (beg end fn)
  "Replace each line between BEG and END with the result of FN.
FN receives the line text and returns its replacement.  Blank
lines are passed through unchanged.  A region that ends at the
start of a line does not touch that line.  Return the number of
non-blank lines that FN converted."
  (let* ((text (buffer-substring-no-properties beg end))
         (lines (split-string text "\n"))
         (count 0)
         (result
          (mapcar (lambda (line)
                    (if (string-match-p "\\`[ \t]*\\'" line)
                        line
                      (setq count (1+ count))
                      (funcall fn line)))
                  lines)))
    (save-excursion
      (goto-char beg)
      (delete-region beg end)
      (insert (string-join result "\n")))
    count))


;;;; Unchecked item operations

(defconst list-manager--unchecked-item-regexps
  '(;; Org checklist: "- [ ] text", also with a + or * bullet.
    "^[ \t]*[-*+][ \t]+\\[[ ]\\][ \t]+\\(.+\\)$"
    ;; LaTeX with an explicit empty box: "\item [ ] text".
    "^[ \t]*\\\\item[ \t]+\\[[ ]\\][ \t]+\\(.+\\)$"
    ;; LaTeX with the \checked/\unchecked labels: a plain "\item text".
    "^[ \t]*\\\\item[ \t]+\\([^[\n].+\\)$")
  "Regexps that recognize an unchecked checklist item.
Group 1 of each regexp is the item text.")

(defconst list-manager--latex-checked-regexp "\\\\item\\[\\\\checked\\]"
  "Regexp matching a LaTeX item that is marked \\item[\\checked].")

(defun list-manager--unchecked-item-texts (line)
  "Return the texts of the unchecked items that LINE matches.
The result is nil for most lines and a one-element list for an
unchecked item.  A LaTeX item with two or more spaces before its
empty box matches two patterns and so yields two texts."
  (unless (string-match list-manager--latex-checked-regexp line)
    (delq nil
          (mapcar (lambda (regexp)
                    (and (string-match regexp line)
                         (match-string 1 line)))
                  list-manager--unchecked-item-regexps))))

(defun list-manager--unchecked-items-in-region (start end)
  "Return the texts of the unchecked items between START and END."
  (mapcan #'list-manager--unchecked-item-texts
          (split-string (buffer-substring-no-properties start end) "\n")))

(defun list-manager--delete-unchecked-items (start end)
  "Delete the unchecked item lines between START and END.
Return the texts of the deleted items in buffer order."
  (let ((items '())
        (line-bounds '()))
    (save-excursion
      (goto-char start)
      (while (< (point) end)
        (let ((texts (list-manager--unchecked-item-texts
                      (buffer-substring-no-properties
                       (line-beginning-position) (line-end-position)))))
          (when texts
            ;; When a line matches two patterns, the last match wins.
            (push (car (last texts)) items)
            (push (cons (line-beginning-position)
                        (min (1+ (line-end-position)) (point-max)))
                  line-bounds)))
        (forward-line 1)))
    ;; LINE-BOUNDS runs from the last line to the first, so each deletion
    ;; leaves the positions of the remaining lines valid.
    (dolist (bounds line-bounds)
      (delete-region (car bounds) (cdr bounds)))
    (nreverse items)))

(defun list-manager--show-unchecked-items (items)
  "Display ITEMS as an org checklist in the *Unchecked Items* buffer."
  (let ((output-buffer (get-buffer-create "*Unchecked Items*")))
    (with-current-buffer output-buffer
      (erase-buffer)
      (insert "#+TITLE: Unchecked Items\n"
              "#+LaTeX_HEADER: \\usepackage[margin=0.5in]{geometry}\n\n"
              "* Unchecked Items\n\n")
      (dolist (item items)
        (insert (format "- [ ] %s\n" item)))
      (org-mode))
    (pop-to-buffer output-buffer)))

(defun list-manager-extract-unchecked-items (start end)
  "Extract unchecked checklist items from region between START and END.
Supports:
- Org-mode style: - [ ] item (unchecked) vs - [X] item (checked)
- LaTeX style 1: \\item [ ] item (unchecked) vs \\item [X] item (checked)
- LaTeX style 2: \\item item (unchecked) vs \\item[\\checked] item (checked)
Results are displayed in a new buffer named *Unchecked Items*."
  (interactive "r")
  (let ((items (list-manager--unchecked-items-in-region start end)))
    (if (null items)
        (message "No unchecked items found in region")
      (list-manager--show-unchecked-items items)
      (message "Found %d unchecked item(s)" (length items)))))

(defun list-manager-extract-unchecked-items-to-kill-ring (start end)
  "Copy unchecked checklist items between START and END to the kill ring.
Supports:
- Org-mode style: - [ ] item (unchecked) vs - [X] item (checked)
- LaTeX style 1: \\item [ ] item (unchecked) vs \\item [X] item (checked)
- LaTeX style 2: \\item item (unchecked) vs \\item[\\checked] item (checked)
Results are copied to the kill ring as an org checklist."
  (interactive "r")
  (let ((items (list-manager--unchecked-items-in-region start end)))
    (if (null items)
        (message "No unchecked items found in region")
      (kill-new (mapconcat (lambda (item) (format "- [ ] %s" item))
                           items "\n"))
      (message "Copied %d unchecked item(s) to kill ring" (length items)))))

(defun list-manager-cut-unchecked-items (start end)
  "Cut unchecked checklist items from region between START and END.
Supports:
- Org-mode style: - [ ] item (unchecked) vs - [X] item (checked)
- LaTeX style 1: \\item [ ] item (unchecked) vs \\item [X] item (checked)
- LaTeX style 2: \\item item (unchecked) vs \\item[\\checked] item (checked)
Unchecked items are removed from the original buffer and displayed
in a new buffer named *Unchecked Items*."
  (interactive "r")
  (let ((items (list-manager--delete-unchecked-items start end)))
    (if (null items)
        (message "No unchecked items found in region")
      (list-manager--show-unchecked-items items)
      (message "Cut %d unchecked item(s)" (length items)))))

(defun list-manager-cut-unchecked-items-to-kill-ring (start end)
  "Cut unchecked checklist items between START and END to the kill ring.
Supports:
- Org-mode style: - [ ] item (unchecked) vs - [X] item (checked)
- LaTeX style 1: \\item [ ] item (unchecked) vs \\item [X] item (checked)
- LaTeX style 2: \\item item (unchecked) vs \\item[\\checked] item (checked)
Unchecked items are removed from the original buffer and placed
in the kill ring as LaTeX \\item entries for pasting elsewhere."
  (interactive "r")
  (let ((items (list-manager--delete-unchecked-items start end)))
    (if (null items)
        (message "No unchecked items found in region")
      (kill-new (mapconcat (lambda (item) (format "\\item %s" item))
                           items "\n"))
      (message "Cut %d unchecked item(s) to kill ring as LaTeX items"
               (length items)))))


;;;; Checklist conversions

(defun list-manager-convert-org-checklist-to-dash-list (begin end)
  "Convert org checklist items to simple dash list items.
Operates on the selected region.  BEGIN and END define the boundaries
of the region."
  (interactive "r")
  (list-manager--in-region begin end
    (list-manager--replace-all "^\\(\\s-*\\)- \\[[ X]\\] " "\\1- " t)))

(defun list-manager-convert-org-checklist-to-latex-items (begin end)
  "Convert org checklist items to LaTeX \\item entries in the selected region.
BEGIN and END define the boundaries of the region.
Handles both checked (- [X]) and unchecked (- [ ]) items.
The checkbox notation is removed and the item text is preserved.

Example input:
  - [ ] First unchecked item
  - [X] Second checked item
  - [ ] Third unchecked item

Example output:
  \\item First unchecked item
  \\item Second checked item
  \\item Third unchecked item"
  (interactive "r")
  (list-manager--in-region begin end
    (list-manager--replace-all "^\\(\\s-*\\)- \\[[ Xx]\\] \\(.*\\)$"
                               "\\1\\\\item \\2" t)))

(defun list-manager-org-convert-list-in-region-to-checkboxes (start end)
  "Convert a dash/hyphen bullet list to org checkboxes.
Operates on the region from START to END."
  (interactive "r")
  (list-manager--in-region start end
    (list-manager--replace-all "^\\s-*-\\s-+" "- [ ] " t)))

(defun list-manager-org-convert-checkboxes-in-region-to-list (start end)
  "Convert org checkboxes to a regular dash/hyphen bullet list.
Operates on the region from START to END."
  (interactive "r")
  (list-manager--in-region start end
    (list-manager--replace-all "^\\(\\s-*\\)- \\[[xX ]\\]\\s-+" "\\1- " t)))

(defun list-manager--line-to-checklist-item (line)
  "Return LINE as an org checklist item that ends in a newline.
Blank lines and lines that already carry a checkbox are returned
unchanged.  Indentation is kept."
  (cond
   ((string-match-p "^\\s-*$" line)
    (concat line "\n"))
   ((string-match-p "^\\(\\s-*\\)-\\s-*\\[[ xX-]\\]\\s-+" line)
    (concat line "\n"))
   ;; A dash item without a checkbox.
   ((string-match "^\\(\\s-*\\)-\\s-+\\(.*\\)$" line)
    (concat (match-string 1 line) "- [ ] " (match-string 2 line) "\n"))
   ;; A plain line.  This pattern matches every remaining line.
   ((string-match "^\\(\\s-*\\)\\(.*\\)$" line)
    (concat (match-string 1 line) "- [ ] " (match-string 2 line) "\n"))))

(defun list-manager-org-convert-lines-to-org-checklist (beg end)
  "Convert the lines between BEG and END to org checklist items.
Preserves existing checkboxes, indentation, and empty lines.
If no region is active, operate on the current buffer."
  (interactive (list-manager--region-or-buffer))
  (let ((lines (split-string (buffer-substring-no-properties beg end) "\n")))
    (delete-region beg end)
    (insert (mapconcat #'list-manager--line-to-checklist-item lines ""))))

(defun list-manager-string-to-org-checklist (text)
  "Convert string TEXT to org checklist format.
Preserves existing checkboxes, indentation, and empty lines."
  (with-temp-buffer
    (insert text)
    (list-manager-org-convert-lines-to-org-checklist (point-min) (point-max))
    (buffer-string)))

(defun list-manager-org-checklist-from-kill-ring ()
  "Convert the latest kill ring entry to org checklist format.
The converted text is placed back on the kill ring."
  (interactive)
  (when kill-ring
    (kill-new (list-manager-string-to-org-checklist (car kill-ring)))
    (message "Converted text to org checklist and placed in kill ring")))


;;;; Org-mode list operations

(defun list-manager-lines-in-region-to-org-list (marker)
  "Convert lines in region to an org list with specified MARKER (-, +, *)."
  (interactive "sMarker (e.g. -, +, *): ")
  (if (not (region-active-p))
      (message "No region selected")
    (let ((end (region-end))
          (marker (concat marker " ")))
      (save-excursion
        (goto-char (region-beginning))
        (beginning-of-line)
        (while (and (<= (point) end)
                    (not (eobp)))
          (insert marker)
          ;; The region grows by one marker per line.
          (setq end (+ end (length marker)))
          (forward-line 1))))))

(defun list-manager-lines-to-org-checklist (beg end marker)
  "Convert each line between BEG and END to a checklist item using MARKER.
MARKER is one of the strings \"-\", \"+\", or \"*\".  Blank lines
and indentation are kept.  Existing list markers, numbers, headline
stars, and TODO/DONE keywords are replaced.  An existing checked box
or DONE keyword yields a checked item; all other lines get an
unchecked box.

Org reads a line that starts with \"* \" at column 0 as a headline,
so with MARKER \"*\" an unindented item is given one leading space.

Example input with MARKER \"+\":
  Buy groceries
  - [X] Write report

Example output:
  + [ ] Buy groceries
  + [X] Write report

Called interactively, prompt for MARKER and use the region if
active, otherwise the current line."
  (interactive
   (append (list-manager--region-or-line)
           (list (completing-read "Marker (-, +, *): "
                                  '("-" "+" "*") nil t nil nil "-"))))
  (unless (member marker '("-" "+" "*"))
    (user-error "MARKER must be \"-\", \"+\", or \"*\", not %S" marker))
  (let ((count
         (list-manager--map-region-lines
          beg end
          (lambda (line)
            (pcase-let ((`(,indent ,done ,content)
                         (list-manager--parse-list-line line)))
              (when (and (equal marker "*") (string-empty-p indent))
                (setq indent " "))
              (if (string-empty-p content)
                  ""
                (format "%s%s [%s] %s" indent marker (if done "X" " ")
                        content)))))))
    (when (called-interactively-p 'interactive)
      (message "Converted %d line(s) to checklist items" count))
    count))

(defun list-manager-org-region-to-itemized-list ()
  "Convert the lines in a selected region into an itemized org list."
  (interactive)
  (let ((start (region-beginning))
        (end (region-end))
        (lines '()))
    (save-excursion
      (goto-char start)
      (while (< (point) end)
        (push (buffer-substring-no-properties
               (line-beginning-position) (line-end-position))
              lines)
        (forward-line 1)))
    (delete-region start end)
    (goto-char start)
    (insert (mapconcat (lambda (line) (format "- %s\n" line))
                       (nreverse lines) ""))))

(defun list-manager-org-convert-unordered-to-ordered-list (start end)
  "Convert the unnumbered list items between START and END to numbered items."
  (interactive "r")
  (list-manager--in-region start end
    (goto-char (point-min))
    (let ((counter 1))
      (while (re-search-forward
              "^\\([ \t]*\\)\\(-\\|+\\|\\*\\)\\([ \t]+\\)" nil t)
        (replace-match (format "\\1%d.\\3" counter) t)
        (setq counter (1+ counter))))))

(defun list-manager-org-add-periods-to-list-items (begin end)
  "Add a period to each item in the selected org list if missing.
It operates only in the selected region between BEGIN and END.
Preserves both checked and unchecked checkboxes and the initial dash.
Suitable for preparing bullet lists for slides."
  (interactive "r")
  (list-manager--in-region begin end
    (list-manager--replace-all
     (concat "^\\([ \t]*-[ \t]+\\(?:\\[[ X]\\][ \t]+\\)?\\)" ; dash and checkbox
             "\\([^.\n]+\\)"                                  ; item text
             "\\([^.]\n\\|$\\)")
     "\\1\\2.")))

(defun list-manager-beginning-of-list ()
  "Move to the beginning of the current list.
Handles org lists, checklists, and LaTeX lists.  Point is left on
the first list line, even when the list starts at the beginning of
the buffer."
  (beginning-of-line)
  (while (and (not (bobp))
              (save-excursion
                (forward-line -1)
                (looking-at-p list-manager--list-line-regexp)))
    (forward-line -1)))

(defun list-manager-end-of-list ()
  "Move to end of the current list.
Handles org lists, checklists, and LaTeX lists."
  (while (and (not (eobp))
              (save-excursion
                (beginning-of-line)
                (looking-at-p list-manager--list-line-regexp)))
    (forward-line 1)))

(defun list-manager-org-or-latex-add-periods-to-list ()
  "Add a period to the end of each line in the current list if missing.
Designed to work in both org and latex files.
This is a massive problem with lists in slideshows.
The absence of periods will upset some audience members.
Works with:
- org lists (-, *, numbers)
- org checklists (- [ ], * [ ])
- LaTeX \\item lists
- LaTeX \\item checklists (\\item [ ])

Usage: place cursor anywhere in the list.  Then run
`list-manager-org-or-latex-add-periods-to-list'.
Developed with the help of Claude 3.5 Sonnet."
  (interactive)
  (save-excursion
    (let ((list-end (save-excursion
                      (list-manager-end-of-list)
                      (point))))
      (list-manager-beginning-of-list)
      (while (< (point) list-end)
        (end-of-line)
        (when (and (not (looking-back "[.!?]\\|[.!?]\"\\|[.!?]''"
                                      (line-beginning-position)))
                   (not (looking-at-p "^\\s-*$"))
                   (save-excursion
                     (beginning-of-line)
                     (looking-at-p list-manager--list-line-regexp)))
          (insert "."))
        (forward-line)))))

(defconst list-manager--not-carried-todo-keywords
  '("DONE" "CANCELLED" "CANCELED" "SOMEDAY")
  "TODO keywords that `list-manager-carry-forward-todos' leaves in place.
A headline with one of these keywords is not copied to Next Week
and is not marked DONE.")

(defconst list-manager--unchecked-box-regexp
  "^\\([ \t]*[-+] \\|[ \t]+\\* \\)\\[ \\]"
  "Regexp matching an unchecked org checkbox item.
Group 1 is the indentation and the bullet.  A star at column 0
starts a headline, so a star bullet must be indented.")

(defun list-manager--carried-line-p ()
  "Return non-nil when the line at point should be carried forward.
That is an open TODO headline or an unchecked checkbox item."
  (let ((case-fold-search nil))
    (if (looking-at org-complex-heading-regexp)
        (let ((todo-state (match-string 2)))
          (and todo-state
               (not (member todo-state org-done-keywords))
               (not (member todo-state
                            list-manager--not-carried-todo-keywords))))
      (looking-at-p list-manager--unchecked-box-regexp))))

(defun list-manager--unfinished-lines (subtree-end)
  "Return the lines to carry forward from the subtree of the heading at point.
SUBTREE-END is the end of that subtree.  The lines are copied as
they are, in buffer order, and each ends in a newline."
  (let ((lines '()))
    (save-excursion
      (forward-line 1)
      (while (< (point) subtree-end)
        (when (list-manager--carried-line-p)
          (push (concat (buffer-substring-no-properties
                         (line-beginning-position) (line-end-position))
                        "\n")
                lines))
        (forward-line 1)))
    (nreverse lines)))

(defun list-manager--goto-next-week (level)
  "Move to the Next Week heading at LEVEL.
Create the heading at the end of the buffer when it is missing."
  (goto-char (point-min))
  (if (re-search-forward (format "^\\*\\{%d\\} Next Week" level) nil t)
      (beginning-of-line)
    (goto-char (point-max))
    (unless (bolp) (insert "\n"))
    (insert "\n" (make-string level ?*) " Next Week\n")
    (forward-line -1)))

(defun list-manager--append-to-subtree (text)
  "Insert TEXT on its own lines after the subtree of the heading at point.
TEXT must end in a newline.  Point is left after TEXT."
  (org-end-of-subtree t)
  (if (eobp)
      (unless (bolp) (insert "\n"))
    (forward-line 1))
  (insert text))

(defun list-manager--goto-next-week-category (category week-level)
  "Move to the heading of CATEGORY under Next Week.
WEEK-LEVEL is the level of the Next Week heading.  Create the
category heading at the end of Next Week when it is missing."
  (list-manager--goto-next-week week-level)
  (let ((next-week-start (point))
        (next-week-end (save-excursion (org-end-of-subtree t) (point)))
        (category-regexp (format "^\\*\\{%d\\} %s\\(?:[ \t]\\|$\\)"
                                 (1+ week-level) (regexp-quote category))))
    (if (re-search-forward category-regexp next-week-end t)
        (beginning-of-line)
      (goto-char next-week-start)
      (list-manager--append-to-subtree
       (concat (make-string (1+ week-level) ?*) " " category "\n"))
      (forward-line -1))))

;; Planning by the day or week in org means moving the unfinished items
;; forward.  Cutting and pasting them by hand for five categories takes a
;; long time, and org-agenda gives less control over where they land.
(defun list-manager-carry-forward-todos ()
  "Carry forward undone TODOs and unchecked items to Next Week.
Call it with point on the heading of the current week.  The
headings one level below are the categories.  Each open TODO
headline and each unchecked checkbox item inside a category is
copied, unchanged and in its original order, to the same category
under the Next Week heading.  The originals are then marked DONE
or checked.  Missing Next Week and category headings are created.

Headlines marked DONE, CANCELLED, CANCELED, or SOMEDAY stay as
they are and are not carried forward."
  (interactive)
  (save-excursion
    (let* ((week-start (copy-marker (point)))
           (week-level (org-outline-level))
           (category-level (1+ week-level))
           ;; Pairs of (CATEGORY . TEXT), in buffer order once collected.
           (carried '()))

      ;; Collect the unfinished lines of each category.
      (org-map-entries
       (lambda ()
         (when (= (org-outline-level) category-level)
           (let ((lines (list-manager--unfinished-lines
                         (save-excursion (org-end-of-subtree t) (point)))))
             (when lines
               (push (cons (org-get-heading t t t t) (string-join lines))
                     carried)))))
       t 'tree)

      ;; Append them to their categories under Next Week.
      (dolist (entry (nreverse carried))
        (list-manager--goto-next-week-category (car entry) week-level)
        (list-manager--append-to-subtree (cdr entry)))

      ;; Mark the carried TODO headlines as done.
      (goto-char week-start)
      (org-map-entries
       (lambda ()
         (when (and (> (org-outline-level) category-level)
                    (org-entry-is-todo-p)
                    (not (member (org-get-todo-state)
                                 list-manager--not-carried-todo-keywords)))
           (org-todo "DONE")))
       t 'tree)

      ;; Check the carried checkboxes.
      (goto-char week-start)
      (org-map-entries
       (lambda ()
         (when (>= (org-outline-level) category-level)
           (save-excursion
             (while (re-search-forward
                     list-manager--unchecked-box-regexp
                     (save-excursion (outline-next-heading) (point))
                     t)
               (replace-match "\\1[X]" t)))))
       t 'tree)
      (set-marker week-start nil))))

(defun list-manager-org-list-package-functions ()
  "Show a dashed org list of all functions in a package.
Prompts the user for a package name in the minibuffer."
  (interactive)
  (let* ((package-name (completing-read "Package name: "
                                        (mapcar #'symbol-name features)))
         (function-names
          (sort (mapcar #'symbol-name
                        (apropos-internal (concat "^" package-name "-")
                                          'fboundp))
                #'string<)))
    (switch-to-buffer (get-buffer-create
                       (format "*%s-functions*" package-name)))
    (erase-buffer)
    (org-mode)
    (insert (format "* Functions in package: %s\n\n" package-name))
    (if function-names
        (dolist (name function-names)
          (insert (format "- %s\n" name)))
      (insert "- No functions found in this package\n"))
    (goto-char (point-min))
    (message "Created org-mode list of %d functions in package %s"
             (length function-names) package-name)))


;;;; Lines and dash lists to LaTeX

(defun list-manager--lines-to-latex-items (start end itemize-opening noun)
  "Replace each line between START and END with a LaTeX \\item.
Empty lines are skipped.  When ITEMIZE-OPENING is non-nil, it is the
\\begin line of an itemize environment that wraps the items.  NOUN
names the result in the message shown to the user."
  (let* ((lines (split-string (buffer-substring-no-properties start end)
                              "\n" t "[ \t]+"))
         (items-text (mapconcat (lambda (line) (format "  \\item %s" line))
                                lines "\n")))
    (when itemize-opening
      (setq items-text
            (concat itemize-opening "\n" items-text "\n\\end{itemize}")))
    (delete-region start end)
    (insert items-text)
    (message "Converted %d line(s) to %s entries" (length lines) noun)))

(defun list-manager-lines-to-latex-items (start end &optional arg)
  "Convert each line in region between START and END to a LaTeX \\item.
Empty lines are skipped by default.
With prefix ARG, wrap the items in an itemize environment."
  (interactive "r\nP")
  (list-manager--lines-to-latex-items
   start end (and arg "\\begin{itemize}") "\\item"))

(defun list-manager-lines-to-latex-items-unchecked (start end &optional arg)
  "Convert each line between START and END to an unchecked LaTeX \\item.
Uses the format: \\item text (for use with \\checked/\\unchecked system).
Empty lines are skipped.
With prefix ARG, wrap in itemize environment with label=\\unchecked."
  (interactive "r\nP")
  (list-manager--lines-to-latex-items
   start end (and arg "\\begin{itemize}[label=\\unchecked]")
   "unchecked \\item"))

(defun list-manager--markers-to-latex-items (marker-regexp)
  "Replace each list marker matching MARKER-REGEXP in the region with \\item."
  (list-manager--in-region (region-beginning) (region-end)
    (list-manager--replace-all marker-regexp "\\\\item " t)))

(defun list-manager-numbered-list-to-latex-items ()
  "Convert a numbered list to LaTeX \\item statements."
  (interactive)
  (list-manager--markers-to-latex-items "^\\s-*[0-9]+\\.\\s-+"))

(defun list-manager-dash-list-to-latex-items ()
  "Convert a dash list to LaTeX \\item statements."
  (interactive)
  (list-manager--markers-to-latex-items "^\\s-*[-*+]\\s-+"))

(defun list-manager-org-dash-list-to-latex-items ()
  "Convert the org dash list in the region or buffer to LaTeX \\item format."
  (interactive)
  (pcase-let ((`(,start ,end) (list-manager--region-or-buffer)))
    (list-manager--in-region start end
      (list-manager--replace-all list-manager--dash-item-regexp
                                 "    \\\\item \\1" t))))

(defun list-manager-org-dash-list-to-latex-items-enhanced (item-format)
  "Convert an org dash list to LaTeX items with custom formatting.
ITEM-FORMAT should be a string like \"\\\\item\" or
\"\\\\item \\\\textbf{%s}\".  A literal %s in ITEM-FORMAT is replaced by
the item content; when absent, the content is appended after a space."
  (interactive "sItem format (use %s for content): ")
  (pcase-let ((`(,start ,end) (list-manager--region-or-buffer))
              (format-string (if (string-match-p "%s" item-format)
                                 item-format
                               (concat item-format " %s"))))
    (list-manager--in-region start end
      (goto-char (point-min))
      (while (re-search-forward list-manager--dash-item-regexp nil t)
        ;; Insert literally so the backslashes in the format (e.g. \item)
        ;; are not interpreted by `replace-match'.
        (replace-match (concat "    " (format format-string (match-string 1)))
                       t t)))))

(defun list-manager--dash-list-to-export-block (opening closing)
  "Replace the dash list in the region or buffer with a LaTeX export block.
The items are written as \\item lines between the strings OPENING and
CLOSING, inside an org \"#+BEGIN_EXPORT latex\" block.  Nothing
changes when the region or buffer holds no dash items."
  (pcase-let ((`(,start ,end) (list-manager--region-or-buffer))
              (items '()))
    (save-excursion
      (goto-char start)
      (while (re-search-forward list-manager--dash-item-regexp end t)
        (push (match-string 1) items)))
    (when items
      (delete-region start end)
      (goto-char start)
      (insert "#+BEGIN_EXPORT latex\n" opening)
      (dolist (item (nreverse items))
        (insert (format "    \\item %s\n" item)))
      (insert closing "#+END_EXPORT\n"))))

(defun list-manager-org-dash-list-to-latex-itemize ()
  "Convert an org dash list to a complete LaTeX itemize environment."
  (interactive)
  (list-manager--dash-list-to-export-block
   "\\begin{itemize}\n"
   "\\end{itemize}\n"))

(defun list-manager-org-dash-list-to-custom-latex ()
  "Convert an org dash list to a custom LaTeX itemize.
The bullet formatting is styled for Beamer slideshows."
  (interactive)
  (list-manager--dash-list-to-export-block
   "\\Large{\n\\begin{itemize}[font=$\\bullet$\\scshape\\bfseries]\n"
   "\\end{itemize}\n}\n"))


;;;; LaTeX to org conversions

(defun list-manager-convert-latex-items-to-dash-list (begin end)
  "Convert LaTeX \\item entries to org dash list items in the selected region.
BEGIN and END define the boundaries of the region.

Example input:
  \\item First item
  \\item Second item
  \\item Third item

Example output:
  - First item
  - Second item
  - Third item"
  (interactive "r")
  (list-manager--in-region begin end
    (list-manager--replace-all list-manager--latex-item-regexp "\\1- \\2" t)))

(defun list-manager-convert-latex-items-to-org-checklist (begin end)
  "Convert LaTeX \\item entries to org checklist items in the selected region.
BEGIN and END define the boundaries of the region.
All items are converted to unchecked checkboxes.

Example input:
  \\item First item
  \\item Second item
  \\item Third item

Example output:
  - [ ] First item
  - [ ] Second item
  - [ ] Third item"
  (interactive "r")
  (list-manager--in-region begin end
    (list-manager--replace-all list-manager--latex-item-regexp
                               "\\1- [ ] \\2" t)))

(defun list-manager-convert-latex-items-to-todo-headlines (begin end)
  "Convert LaTeX \\item entries to org TODO headlines in the selected region.
BEGIN and END define the boundaries of the region.
All items become level-1 TODO headlines.

Example input:
  \\item First item
  \\item Second item
  \\item Third item

Example output:
  * TODO First item
  * TODO Second item
  * TODO Third item"
  (interactive "r")
  (list-manager--in-region begin end
    (list-manager--replace-all list-manager--latex-item-regexp "* TODO \\2" t)))


;;;; TODO headline conversions

(defun list-manager-convert-todo-headlines-to-dash-list (begin end)
  "Convert org TODO headlines to dash list items in the selected region.
BEGIN and END define the boundaries of the region.
Removes the TODO/DONE keywords and headline stars.

Example input:
  * TODO First item
  * DONE Second item
  * TODO Third item

Example output:
  - First item
  - Second item
  - Third item"
  (interactive "r")
  (list-manager--in-region begin end
    (list-manager--replace-all
     (list-manager--todo-headline-regexp list-manager--todo-keywords)
     "- \\2" t)))

(defun list-manager-convert-todo-headlines-to-checklist (begin end)
  "Convert org TODO headlines to checklist items in the selected region.
BEGIN and END define the boundaries of the region.
TODO/WAITING/NEXT/SOMEDAY headlines become unchecked items.
DONE/CANCELLED headlines become checked items.

Example input:
  * TODO First item
  * DONE Second item
  * TODO Third item

Example output:
  - [ ] First item
  - [X] Second item
  - [ ] Third item"
  (interactive "r")
  (list-manager--in-region begin end
    (list-manager--replace-all
     (list-manager--todo-headline-regexp list-manager--closed-todo-keywords)
     "- [X] \\2" t)
    (list-manager--replace-all
     (list-manager--todo-headline-regexp list-manager--open-todo-keywords)
     "- [ ] \\2" t)))

(defun list-manager-convert-todo-headlines-to-latex-items (begin end)
  "Convert org TODO headlines to LaTeX \\item entries in the selected region.
BEGIN and END define the boundaries of the region.
Removes the TODO/DONE keywords and headline stars.

Example input:
  * TODO First item
  * DONE Second item
  * TODO Third item

Example output:
  \\item First item
  \\item Second item
  \\item Third item"
  (interactive "r")
  (list-manager--in-region begin end
    (list-manager--replace-all
     (list-manager--todo-headline-regexp list-manager--todo-keywords)
     "\\\\item \\2" t)))

(defun list-manager-convert-dash-list-to-todo-headlines (begin end)
  "Convert org dash list items to TODO headlines in the selected region.
BEGIN and END define the boundaries of the region.
Each dash item becomes a level-1 TODO headline.

Example input:
  - First item
  - Second item
  - Third item

Example output:
  * TODO First item
  * TODO Second item
  * TODO Third item"
  (interactive "r")
  (list-manager--in-region begin end
    (list-manager--replace-all "^\\s-*-\\s-+\\(.*\\)$" "* TODO \\1" t)))

(defun list-manager-convert-checklist-to-todo-headlines (begin end)
  "Convert org checklist items to TODO headlines in the selected region.
BEGIN and END define the boundaries of the region.
Unchecked items (- [ ]) become TODO headlines.
Checked items (- [X]) become DONE headlines.

Example input:
  - [ ] First unchecked item
  - [X] Second checked item
  - [ ] Third unchecked item

Example output:
  * TODO First unchecked item
  * DONE Second checked item
  * TODO Third unchecked item"
  (interactive "r")
  (list-manager--in-region begin end
    (list-manager--replace-all "^\\s-*-\\s-+\\[[Xx]\\]\\s-+\\(.*\\)$"
                               "* DONE \\1" t)
    (list-manager--replace-all "^\\s-*-\\s-+\\[ \\]\\s-+\\(.*\\)$"
                               "* TODO \\1" t)))

(defun list-manager-lines-to-todos (beg end level)
  "Convert each line between BEG and END to a TODO headline at LEVEL.
LEVEL is the number of leading stars.  Blank lines are kept.
Existing list markers, numbers, checkboxes, headline stars, and
TODO/DONE keywords are removed first, so a mixed list converts
cleanly and existing headlines are moved to the new level.
Checked items and DONE headlines become DONE headlines.

Called interactively, the region is used if active, otherwise the
current line.  A numeric prefix argument sets LEVEL; the default
is 1."
  (interactive (append (list-manager--region-or-line)
                       (list (prefix-numeric-value current-prefix-arg))))
  (unless (and (integerp level) (> level 0))
    (user-error "LEVEL must be a positive integer, not %S" level))
  (let* ((stars (make-string level ?*))
         (count
          (list-manager--map-region-lines
           beg end
           (lambda (line)
             (pcase-let ((`(,_indent ,done ,content)
                          (list-manager--parse-list-line line)))
               (if (string-empty-p content)
                   ""
                 (format "%s %s %s" stars (if done "DONE" "TODO") content)))))))
    (when (called-interactively-p 'interactive)
      (message "Converted %d line(s) to level-%d TODO headlines" count level))
    count))

(defun list-manager-lines-to-first-order-todos (beg end)
  "Convert each line between BEG and END to a first-order TODO headline.

Example input:
  Buy groceries
  - Call the doctor
  - [X] Write report

Example output:
  * TODO Buy groceries
  * TODO Call the doctor
  * DONE Write report

The region is used if active, otherwise the current line."
  (interactive (list-manager--region-or-line))
  (list-manager-lines-to-todos beg end 1))

(defun list-manager-lines-to-second-order-todos (beg end)
  "Convert each line between BEG and END to a second-order TODO headline.
Each non-blank line becomes \"** TODO line\".  See
`list-manager-lines-to-todos' for how markers are handled.
The region is used if active, otherwise the current line."
  (interactive (list-manager--region-or-line))
  (list-manager-lines-to-todos beg end 2))

(defun list-manager-lines-to-third-order-todos (beg end)
  "Convert each line between BEG and END to a third-order TODO headline.
Each non-blank line becomes \"*** TODO line\".  See
`list-manager-lines-to-todos' for how markers are handled.
The region is used if active, otherwise the current line."
  (interactive (list-manager--region-or-line))
  (list-manager-lines-to-todos beg end 3))

(defun list-manager-lines-to-fourth-order-todos (beg end)
  "Convert each line between BEG and END to a fourth-order TODO headline.
Each non-blank line becomes \"**** TODO line\".  See
`list-manager-lines-to-todos' for how markers are handled.
The region is used if active, otherwise the current line."
  (interactive (list-manager--region-or-line))
  (list-manager-lines-to-todos beg end 4))


;;;; LaTeX environment operations

(defun list-manager-latex-region-to-itemized-list (start end)
  "Convert the region between START and END to a LaTeX itemized list."
  (interactive "r")
  (let ((lines (split-string (buffer-substring-no-properties start end) "\n")))
    (delete-region start end)
    (goto-char start)
    (insert "\\begin{itemize}\n"
            (mapconcat (lambda (line)
                         (let ((item (string-trim line)))
                           (if (string-empty-p item)
                               "\\item\n"
                             (concat "\\item " item "\n"))))
                       lines "")
            "\\end{itemize}\n")))

(defun list-manager-latex-convert-csv-to-itemized-list (start end)
  "Convert the comma-separated list between START and END to a LaTeX itemize."
  (interactive "r")
  (let ((csv-text (buffer-substring-no-properties start end)))
    (delete-region start end)
    (insert "\\begin{itemize}\n")
    (dolist (item (split-string csv-text ","))
      (insert (format "  \\item %s\n" (string-trim item))))
    (insert "\\end{itemize}\n")))


;;;; 750words recovery

(defconst list-manager--stripped-latex-keywords
  '("chapter" "section" "subsection" "subsubsection"
    "include" "begin" "end" "index" "label" "item")
  "LaTeX keywords whose leading backslash 750words removes.")

(defun list-manager-add-backslashes (&optional start end)
  "Add backslashes in front of LaTeX keywords that 750words strips.

When called with an active region, operate only on the region
between START and END.  Otherwise, operate on the entire buffer.

Keywords restored: chapter, section, subsection, subsubsection,
include, begin, end, index, label, and item."
  (interactive (list-manager--region-or-buffer))
  (let ((count 0)
        ;; LaTeX keywords are lower case; "Index" and "END" are prose.
        (case-fold-search nil))
    (save-excursion
      (dolist (keyword list-manager--stripped-latex-keywords)
        ;; A whole word that is not already preceded by a backslash.
        (let ((pattern (concat "\\(?:^\\|[^\\\\]\\)\\<\\(" keyword "\\)\\>")))
          (goto-char start)
          (while (re-search-forward pattern end t)
            (let ((match-start (match-beginning 1)))
              (goto-char match-start)
              (when (or (= match-start (point-min))
                        (not (eq (char-before) ?\\)))
                (insert "\\")
                ;; The region grew by the inserted backslash.
                (setq end (1+ end))
                (setq count (1+ count))))))))
    (message "Added %d backslashes to LaTeX keywords." count)))

(defun list-manager-restore-newlines (&optional start end)
  "Restore newlines before LaTeX list keywords that 750words strips.

When called with an active region, operate only on the region
between START and END.  Otherwise, operate on the entire buffer.

Inserts a newline before: \\item, \\begin, and \\end when they
are not already at the beginning of a line."
  (interactive (list-manager--region-or-buffer))
  (let ((count 0))
    (save-excursion
      (dolist (keyword '("\\\\item" "\\\\begin" "\\\\end"))
        (goto-char start)
        (while (re-search-forward keyword end t)
          (goto-char (match-beginning 0))
          (unless (save-excursion
                    (skip-chars-backward " \t")
                    (bolp))
            (insert "\n")
            ;; The region grew by the inserted newline.
            (setq end (1+ end))
            (setq count (1+ count)))
          ;; Step past the backslash so the same keyword is not found again.
          (goto-char (1+ (point))))))
    (message "Restored %d newlines before LaTeX list keywords." count)))

(defun list-manager-restore-latex-formatting (&optional start end)
  "Restore both backslashes and newlines stripped by 750words.

Runs `list-manager-add-backslashes' followed by
`list-manager-restore-newlines' on the active region between START
and END, or on the buffer."
  (interactive (list-manager--region-or-buffer))
  (list-manager-add-backslashes start end)
  ;; The added backslashes moved the end of the text.
  (let ((new-end (if (use-region-p) (region-end) (point-max))))
    (list-manager-restore-newlines start new-end))
  (message "Restored LaTeX formatting (backslashes and newlines)."))

(defun list-manager-repair-stripped-item-list (beg end)
  "Rebuild a LaTeX \\item list in the region BEG..END that was flattened.

Some pipelines strip a group of list items of their leading backslashes
and of the newlines between them, collapsing

    \\item Do this.
    \\item Do that.

into a single run-together line in which every marker survives only as
the bare word \"item\":

    item Do this. item Do that.

This command restores each marker to \\item and puts every item on its own
line, adding the newline at the end of each item.  A bare \"item\" counts
as a marker only when it stands as a whole word at the start of the text
or after whitespace, so an \"item\" that already carries its backslash is
left untouched (the command is safe to run twice) and words such as
\"itemize\" or \"systems\" are never split.

With an active region, operate on it; otherwise operate on the current
paragraph."
  (interactive
   (if (use-region-p)
       (list (region-beginning) (region-end))
     (list (save-excursion (start-of-paragraph-text) (point))
           (save-excursion (end-of-paragraph-text) (point)))))
  (let* ((text (buffer-substring-no-properties beg end))
         (repaired
          (with-temp-buffer
            (insert text)
            (goto-char (point-min))
            ;; Only a lower-case "item" is a stripped marker.
            (let ((case-fold-search nil))
              (while (re-search-forward
                      "\\(?:\\`\\|[ \t\n]+\\)item\\b[ \t]*" nil t)
                (replace-match "\n\\item " t t)))
            (string-trim (buffer-string)))))
    (delete-region beg end)
    (insert repaired)))


;;;; Text manipulation

;; Useful for transcripts from whisper, which arrive as one long line.
(defun list-manager-split-line-by-sentences (start end)
  "Move each sentence between START and END to its own line.
Common titles and abbreviations (Dr., Mrs., Ph.D.) are ignored so
they do not trigger a spurious line break."
  (interactive "r")
  (save-excursion
    (let ((case-fold-search nil))
      ;; Hide the periods of abbreviations behind a placeholder.
      (goto-char start)
      (while (re-search-forward
              "\\(Dr\\|Drs\\|Mr\\|Mrs\\|Ph\\.D\\|M\\.S\\)\\." end t)
        (replace-match "\\1¶"))
      ;; Break after each remaining sentence ending.
      (goto-char start)
      (while (re-search-forward "\\([.!?]\\)\\s-+" end t)
        (replace-match "\\1\n"))
      ;; Put the periods of the abbreviations back.
      (goto-char start)
      (while (re-search-forward "¶" end t)
        (replace-match ".")))))

(defun list-manager-unwrap-to-one-sentence-per-line (&optional beg end)
  "Reflow the text between BEG and END to one sentence per line.
Called interactively, use the region, or the current paragraph.
First joins the wrapped lines of the paragraph, then inserts a newline
after each sentence so that every sentence sits on its own line.

`sentence-end-double-space' is bound to nil here so that sentences
separated by a single space are still detected; abbreviations such as
\"Fig.\" or \"e.g.\" may cause an occasional unwanted break."
  (interactive
   (if (use-region-p)
       (list (region-beginning) (region-end))
     (let ((bounds (bounds-of-thing-at-point 'paragraph)))
       (unless bounds (user-error "No paragraph at point"))
       (list (car bounds) (cdr bounds)))))
  (let ((sentence-end-double-space nil))
    (list-manager--in-region beg end
      ;; Join the wrapped lines, then collapse the runs of spaces left behind.
      (list-manager--replace-all "[ \t]*\n[ \t]*" " ")
      (list-manager--replace-all "[ \t]\\{2,\\}" " ")
      ;; One newline after each sentence.
      (goto-char (point-min))
      (while (< (point) (point-max))
        (forward-sentence)
        (when (< (point) (point-max))
          (delete-horizontal-space)
          (unless (eolp) (insert "\n")))))))

(defun list-manager-remove-blank-lines-in-region (start end)
  "Remove all blank lines in region between START and END.
Blank lines include empty lines and lines containing only whitespace."
  (interactive "r")
  (let* ((lines (split-string (buffer-substring-no-properties start end) "\n"))
         (non-blank-lines
          (cl-remove-if (lambda (line) (string-match-p "^[ \t]*$" line))
                        lines)))
    (delete-region start end)
    (insert (string-join non-blank-lines "\n"))
    (message "Removed %d blank line(s)"
             (- (length lines) (length non-blank-lines)))))

(defun list-manager-delete-blank-lines-in-region (beg end)
  "Delete blank lines (empty or whitespace-only) in the region BEG..END."
  (interactive "r")
  (flush-lines "^[[:space:]]*$" beg end))

(define-obsolete-function-alias 'list-manager/delete-blank-lines-in-region
  #'list-manager-delete-blank-lines-in-region "1.2.1")

(defconst list-manager--latex-checkbox-labels
  '("" "X" "x" "-" "\\checked" "\\unchecked" "\\done"
    "$\\square$" "$\\boxtimes$" "$\\checkmark$" "\\checkmark")
  "Labels of a LaTeX \\item that mark a checklist state.
The labels are compared after the surrounding whitespace is
trimmed, so \\item [ ] has the empty label.  Any other label is
the term of a description item.")

(defconst list-manager--latex-item-start-regexp
  "[ \t]*\\\\item\\(?:[ \t]*\\[\\|[^[:alpha:]@]\\|$\\)"
  "Regexp matching the start of a line that opens a LaTeX \\item.
It is meant for `looking-at' at the beginning of a line.  It does
not match macros such as \\itemsep.")

(defconst list-manager--latex-environment-line-regexp
  "[ \t]*\\\\\\(?:begin\\|end\\)[ \t]*{"
  "Regexp matching the start of a LaTeX \\begin or \\end line.
It is meant for `looking-at' at the beginning of a line.")

(defun list-manager--item-end (limit)
  "Return the end position of the list item beginning on the current line.
A LaTeX item runs from its \\item line up to the next \\item
line, the next \\begin or \\end line, or LIMIT, whichever comes
first.  Trailing blank lines are not part of the item.  Any other
item is the current line alone."
  (save-excursion
    (beginning-of-line)
    (let ((item-end (line-end-position)))
      (when (looking-at list-manager--latex-item-start-regexp)
        (forward-line 1)
        (while (and (< (point) limit)
                    (not (eobp))
                    (not (looking-at list-manager--latex-item-start-regexp))
                    (not (looking-at
                          list-manager--latex-environment-line-regexp)))
          (unless (looking-at "[ \t]*$")
            (setq item-end (line-end-position)))
          (forward-line 1)))
      item-end)))

(defun list-manager--strip-prefix (regexp text)
  "Return TEXT without the match of REGEXP at its start.
REGEXP must be anchored with \\\\`.  Return TEXT unchanged when
REGEXP does not match."
  (if (string-match regexp text)
      (substring text (match-end 0))
    text))

(defun list-manager--latex-item-key (line)
  "Return the text of the LaTeX item at the start of LINE.
Return nil when LINE does not start with \\item.  A checklist
label such as [ ], [X], [\\checked], or [\\unchecked] is removed.
Any other label is the term of a description item and is kept as
part of the text."
  (when (and (string-match
              "\\`[ \t]*\\\\item\\(?:[ \t]*\\[\\([^]]*\\)\\]\\)?" line)
             ;; A letter right after \item belongs to another macro,
             ;; such as \itemsep.
             (or (match-beginning 1)
                 (not (string-match-p "\\`[[:alpha:]@]"
                                      (substring line (match-end 0))))))
    (let ((label (and (match-beginning 1)
                      (string-trim (match-string 1 line))))
          (text (string-trim (substring line (match-end 0)))))
      (if (or (null label)
              (member label list-manager--latex-checkbox-labels))
          text
        (string-trim (format "[%s] %s" label text))))))

(defun list-manager--headline-key (line)
  "Return the text of the org headline on LINE.
Return nil when LINE is not a headline.  The stars, a TODO
keyword, a priority cookie, and trailing tags are removed.  The
TODO keywords are those of the package and of the current org
buffer."
  (when (string-match "\\`\\*+[ \t]+" line)
    (let* ((keywords (append list-manager--todo-keywords
                             (bound-and-true-p org-todo-keywords-1)))
           (text (substring line (match-end 0))))
      (setq text (list-manager--strip-prefix
                  (concat "\\`" (regexp-opt keywords) "\\(?:[ \t]+\\|\\'\\)")
                  text))
      (setq text (list-manager--strip-prefix "\\`\\[#[A-Z0-9]\\][ \t]*" text))
      (if (string-match "[ \t]+:[[:alnum:]_@#%:]+:[ \t]*\\'" text)
          (substring text 0 (match-beginning 0))
        text))))

(defun list-manager--plain-item-key (line)
  "Return the text of the plain list item on LINE.
Return nil when LINE has no list marker.  The marker is -, +, *,
or a number followed by a period or a closing parenthesis.  A
checkbox ([ ], [X], or [-]) after the marker is removed too."
  (when (string-match "\\`[ \t]*\\(?:[-+*]\\|[0-9]+[.)]\\)[ \t]+" line)
    (list-manager--strip-prefix "\\`\\[[ xX-]\\]\\(?:[ \t]+\\|\\'\\)"
                                (substring line (match-end 0)))))

(defun list-manager--item-key (line &optional ignore-case)
  "Return the text of the list item on LINE without its list markup.
Two items are redundant when their keys are equal.  LINE can hold
a LaTeX item, an org headline, a plain list item, or a line of
text.  See `list-manager--latex-item-key',
`list-manager--headline-key', and `list-manager--plain-item-key'
for the markup that is removed.

A \\begin or \\end line returns the empty string, which callers
treat as a line without an item.

With IGNORE-CASE non-nil, return the text in lower case."
  (let* ((case-fold-search nil)
         (key (string-trim
               (cond
                ((string-match-p
                  (concat "\\`" list-manager--latex-environment-line-regexp)
                  line)
                 "")
                ((list-manager--latex-item-key line))
                ((list-manager--headline-key line))
                ((list-manager--plain-item-key line))
                (t line)))))
    (if ignore-case (downcase key) key)))

(defun list-manager-delete-redundant-items-in-region
    (beg end &optional ignore-case)
  "Delete the redundant list items in the region between BEG and END.
The list can be a simple list of lines, a dash list that uses any
of the bullets -, +, or *, a numbered list, a checklist, or a
list of TODO headlines.  It can also be a LaTeX list of \\item
lines from an itemize, enumerate, or description environment, or
a LaTeX checklist in the form \\item [ ] or \\item[\\checked].

Two items are redundant when their text is identical after the
list markup is removed, so \"- [ ] buy milk\" and \"+ [X] buy
milk\" count as the same item.  The term of a LaTeX description
item is part of its text.  The first occurrence is kept and the
later ones are deleted.  Blank lines, items without text, and
\\begin and \\end lines are left in place.

With a prefix argument, IGNORE-CASE is non-nil and the comparison
ignores letter case.

A LaTeX item is everything from its \\item line up to the next
\\item line or the next \\begin or \\end line, so an item that is
wrapped over several lines is compared and deleted as a whole.
Line breaks and runs of spaces inside a LaTeX item are ignored in
the comparison.  Every other line is treated as one item.

A region that ends at the start of a line does not touch that
line.  Return the number of items deleted."
  (interactive "*r\nP")
  (let ((seen (make-hash-table :test #'equal))
        (end-marker (copy-marker end))
        (count 0))
    (save-excursion
      (goto-char beg)
      (beginning-of-line)
      (while (< (point) end-marker)
        (let* ((item-beg (point))
               (item-end (list-manager--item-end end-marker))
               (text (buffer-substring-no-properties item-beg item-end))
               (key (list-manager--item-key
                     ;; Only a LaTeX item can span lines.
                     (if (string-match-p "\n" text)
                         (replace-regexp-in-string "[ \t\n]+" " " text)
                       text)
                     ignore-case)))
          (cond
           ((string-empty-p key)
            (goto-char item-end)
            (forward-line 1))
           ((gethash key seen)
            (delete-region item-beg (min (point-max) (1+ item-end)))
            (setq count (1+ count)))
           (t
            (puthash key t seen)
            (goto-char item-end)
            (forward-line 1))))))
    (set-marker end-marker nil)
    (message "Deleted %d redundant item(s)" count)
    count))


;;;; Comparing lists

;; This section is derived from org-lists-compare, which carries the
;; following notice.
;;
;; Copyright (C) 2025 Blaine Mooers and the University of Oklahoma Board
;; of Regents
;;
;; Permission is hereby granted, free of charge, to any person obtaining a copy
;; of this software and associated documentation files (the "Software"), to deal
;; in the Software without restriction, including without limitation the rights
;; to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
;; copies of the Software, and to permit persons to whom the Software is
;; furnished to do so, subject to the following conditions:
;;
;; The above copyright notice and this permission notice shall be included in
;; all copies or substantial portions of the Software.
;;
;; THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
;; IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
;; FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT.  IN NO EVENT SHALL THE
;; AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
;; LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
;; OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
;; SOFTWARE.

(defun list-manager-compare-read-file (filename)
  "Read items from a text file into a list.
Argument FILENAME is the path to the input file containing items.
Returns a list of items with whitespace and newlines stripped."
  (with-temp-buffer
    (insert-file-contents filename)
    (split-string (buffer-string) "\n" t "[ \t\n\r]+")))

(defun list-manager-compare-get-list (headline)
  "Extract a list of items under an org HEADLINE in the current buffer.
Argument HEADLINE is the name of the org headline to search for.
Returns a list of items (without the leading dash)."
  (save-excursion
    (goto-char (point-min))
    (let ((items '()))
      (when (re-search-forward (format "^\\*+ %s$" headline) nil t)
        (forward-line)
        (while (and (not (looking-at "^\\*")) (not (eobp)))
          (when (looking-at "^[ \t]*- \\(.+\\)$")
            (push (match-string-no-properties 1) items))
          (forward-line)))
      (nreverse items))))

(defun list-manager-compare-show-diff (list1 list2 source1 source2)
  "Compare two lists and display their differences.
Arguments LIST1 and LIST2 are the lists to compare.
SOURCE1 and SOURCE2 are descriptions of where the lists came from."
  (let* ((set1 (seq-uniq list1))
         (set2 (seq-uniq list2))
         (only-in-first (seq-difference set1 set2))
         (only-in-second (seq-difference set2 set1)))

    (with-current-buffer (get-buffer-create "*Org Lists Comparison*")
      (erase-buffer)
      (org-mode)
      (insert "#+TITLE: List Comparison Results\n\n")

      (insert (format "Comparing lists from %s and %s:\n\n" source1 source2))

      (insert "* Items unique to " source1 "\n")
      (dolist (item (sort only-in-first #'string<))
        (insert (format "- %s\n" item)))

      (insert "\n* Items unique to " source2 "\n")
      (dolist (item (sort only-in-second #'string<))
        (insert (format "- %s\n" item)))

      (insert "\n* Summary\n")
      (insert (format "- Total items in %s: %d\n" source1 (length list1)))
      (insert (format "- Total items in %s: %d\n" source2 (length list2)))
      (insert (format "- Items unique to %s: %d\n" source1 (length only-in-first)))
      (insert (format "- Items unique to %s: %d\n" source2 (length only-in-second)))

      (display-buffer (current-buffer)))))

;;;###autoload
(defun list-manager-compare-lists ()
  "Compare two lists and show the items unique to each.
Prompt for the source of the lists, which is either two external
files or two headlines of the current Org buffer.  Then show the
comparison in the *Org Lists Comparison* buffer."
  (interactive)
  (let ((source-type (completing-read "Compare from: "
                                      '("External Files" "Org Headlines")
                                      nil t)))
    (cond
     ((string= source-type "External Files")
      (let ((file1 (read-file-name "Enter first file name: "))
            (file2 (read-file-name "Enter second file name: ")))
        (list-manager-compare-show-diff
         (list-manager-compare-read-file file1)
         (list-manager-compare-read-file file2)
         file1 file2)))

     ((string= source-type "Org Headlines")
      (let ((headline1 (read-string "Enter first headline: "))
            (headline2 (read-string "Enter second headline: ")))
        (if (derived-mode-p 'org-mode)
            (list-manager-compare-show-diff
             (list-manager-compare-get-list headline1)
             (list-manager-compare-get-list headline2)
             headline1 headline2)
          (user-error "Please run this command in an org-mode buffer")))))))


;;;; Sorting checklists by priority code

;; A priority code is one letter followed by an integer, such as A1, B12,
;; or C10.  Letters are compared first and numbers are compared as
;; integers, so A2 sorts before A10.  Characters after the code, such as
;; the asterisk in B1*, are ignored.  Items without a code move to the
;; bottom, items with equal codes keep their order, and nested sub-items
;; travel with their parent item.

(defcustom list-manager-sort-checklist-done-first t
  "When non-nil, completed items with the checkbox [X] sort to the top.
When nil, completed items sort together with open items by code."
  :type 'boolean
  :group 'list-manager)

(defconst list-manager--sort-checklist-item-regexp
  (concat "[ \t]*"
          "\\(?:[-+*]\\|[0-9]+[.)]\\)"          ; bullet or counter
          "[ \t]+"
          "\\(?:\\[\\([ X-]\\)\\][ \t]+\\)?"       ; optional checkbox
          "\\(?:\\([A-Za-z]\\)\\([0-9]+\\)\\)?")     ; optional priority code
  "Regexp that matches the start of a list item.
Group 1 holds the checkbox state, group 2 the letter of the priority
code, and group 3 its number.  Groups are nil when absent.")

(defconst list-manager--sort-checklist-no-code
  (list most-positive-fixnum most-positive-fixnum)
  "Code part of the sort key for items that have no priority code.")

(defun list-manager-sort-checklist-parse-code (code)
  "Return CODE as a sort key of the form (LETTER NUMBER).
CODE is a string such as \"A1\" or \"b12*\".  LETTER is the uppercase
character code and NUMBER is an integer.  Return nil when CODE does
not start with a priority code."
  (when (and (stringp code)
             (string-match "\\`\\([A-Za-z]\\)\\([0-9]+\\)" code))
    (list (upcase (string-to-char (match-string 1 code)))
          (string-to-number (match-string 2 code)))))

(defun list-manager--sort-checklist-key ()
  "Return the sort key of the list item at point as (RANK LETTER NUMBER).
RANK is 0 for a completed item when `list-manager-sort-checklist-done-first'
is non-nil and 1 otherwise.  Items without a priority code get
`list-manager--sort-checklist-no-code' for LETTER and NUMBER, which sorts them
to the bottom of their group."
  (let ((done nil)
        (code list-manager--sort-checklist-no-code))
    (when (looking-at list-manager--sort-checklist-item-regexp)
      (setq done (equal (match-string 1) "X"))
      (when (match-string 2)
        (setq code (list (upcase (string-to-char (match-string 2)))
                         (string-to-number (match-string 3))))))
    (cons (if (and done list-manager-sort-checklist-done-first) 0 1) code)))

(defun list-manager-sort-checklist-key-less-p (a b)
  "Return non-nil when sort key A belongs before sort key B.
Keys are lists of integers compared element by element, so the
first element that differs decides the order."
  (catch 'decided
    (while (and a b)
      (cond ((< (car a) (car b)) (throw 'decided t))
            ((> (car a) (car b)) (throw 'decided nil)))
      (setq a (cdr a)
            b (cdr b)))
    nil))

;;;###autoload
(defun list-manager-sort-checklist ()
  "Sort the org list at point by alphanumeric priority codes.
Completed items come first when `list-manager-sort-checklist-done-first' is
non-nil.  Within each group A1 goes to the top, then A2, ... A10,
B1, and so on.  Point may be on any item of the list."
  (interactive)
  (unless (derived-mode-p 'org-mode)
    (user-error "Not in an org-mode buffer"))
  (unless (org-at-item-p)
    (user-error "Point is not on a list item"))
  (org-sort-list nil ?f
                 #'list-manager--sort-checklist-key
                 #'list-manager-sort-checklist-key-less-p))


;;;; Aligning LaTeX items

(defcustom list-manager-align-latex-items-indent 2
  "Number of spaces to indent \\item entries.
This is the indentation applied to all \\item commands when
`list-manager-align-latex-items' is called."
  :type 'integer
  :group 'list-manager)

;;;###autoload
(defun list-manager-align-latex-items (beg end)
  "Align LaTeX \\item indentation in the region from BEG to END.

This function normalizes the leading whitespace before \\item
commands so that all \\item entries have consistent indentation.
The indentation level is controlled by `list-manager-align-latex-items-indent'
\(default: 2 spaces).

When called interactively, operates on the active region."
  (interactive "r")
  (save-excursion
    (save-restriction
      (narrow-to-region beg end)
      (goto-char (point-min))
      (let ((indent-string (make-string list-manager-align-latex-items-indent ?\s))
            (item-regexp "^[ \t]*\\(\\\\item\\)"))
        (while (re-search-forward item-regexp nil t)
          (replace-match (concat indent-string "\\1") t))))))

;;;###autoload
(defun list-manager-align-latex-items-in-environment ()
  "Align \\item indentation in the current LaTeX list environment.

Automatically detects the boundaries of the enclosing itemize,
enumerate, or description environment and aligns all \\item
entries within it to `list-manager-align-latex-items-indent' spaces."
  (interactive)
  (save-excursion
    ;; Find the beginning of the environment
    (unless (re-search-backward
             "\\\\begin{\\(itemize\\|enumerate\\|description\\)}" nil t)
      (user-error "Not inside a list environment"))
    (let ((env-begin (match-end 0))
          (env-name (match-string 1)))
      ;; Find the end of the environment
      (unless (re-search-forward (format "\\\\end{%s}" env-name) nil t)
        (user-error "Cannot find end of %s environment" env-name))
      (let ((env-end (match-beginning 0)))
        (list-manager-align-latex-items env-begin env-end)
        (message "Aligned \\item entries in %s environment to %d spaces"
                 env-name list-manager-align-latex-items-indent)))))

;;;###autoload
(defun list-manager-align-latex-items-with-indent (beg end indent)
  "Align LaTeX \\item indentation in region from BEG to END using INDENT spaces.

This function is like `list-manager-align-latex-items' but prompts for the
indentation level rather than using `list-manager-align-latex-items-indent'.

When called interactively, prompts for the number of spaces."
  (interactive "r\nnIndent spaces: ")
  (let ((list-manager-align-latex-items-indent indent))
    (list-manager-align-latex-items beg end)))


;;;; Marking items as checked

(defun list-manager-insert-checked-after-item ()
  "Insert [\\checked] after \\item or - on the current line.

When the current line contains \\item, insert [\\checked] immediately
after \\item with no intervening space.

When the current line contains a dash list marker (- ), insert
[\\checked] after the dash with a space before it.

If neither pattern is found, display a message."
  (interactive)
  (save-excursion
    (beginning-of-line)
    (cond
     ;; Case 1: LaTeX \item
     ((re-search-forward "\\\\item" (line-end-position) t)
      (insert "[\\checked]"))
     ;; Case 2: Org-mode or Markdown dash list item
     ((re-search-forward "^\\([ \t]*\\)- " (line-end-position) t)
      (insert "[\\checked] "))
     ;; No match found
     (t
      (message "No \\item or - found on current line")))))

(defun list-manager-insert-checked-after-item-and-advance ()
  "Insert [\\checked] after item marker and move to next line.

Calls `list-manager-insert-checked-after-item' and then moves point to the
beginning of the next line for convenient repeated use."
  (interactive)
  (list-manager-insert-checked-after-item)
  (forward-line 1))


;;;; Consolidating lists across LaTeX files

;; These commands gather the itemized lists out of a set of LaTeX files and
;; copy their items into one consolidated list.  They expect one file per
;; day, in monthly subfolders, with a date in each file name: an ISO date
;; such as 2026-09-26 or a day-month-name-year date such as
;; 26September2026.  The motivating use is a daily log in which each file
;; ends with a block of to-do items.

(defcustom list-manager-list-extract-default-directory nil
  "Directory where the file prompts start.
Nil means start in `default-directory'.  For a monthly log you might set this
to, for example, \"~/2026words/Content/\"."
  :type '(choice (const :tag "Current directory" nil) directory))

(defcustom list-manager-list-extract-root-directory nil
  "Root folder the date commands search recursively for dated files.
Nil falls back to `list-manager-list-extract-default-directory',
and failing that you are prompted once.  Set it to the folder
that holds your monthly subfolders so
`list-manager-list-extract-last-days' never has to ask."
  :type '(choice (const :tag "Fall back / prompt" nil) directory))

(defcustom list-manager-list-extract-default-days 7
  "Default number of days for `list-manager-list-extract-last-days'."
  :type 'integer)

(defcustom list-manager-list-extract-file-glob "*.tex"
  "Shell wildcard used when adding a whole directory of files."
  :type 'string)

(defcustom list-manager-list-extract-date-regexp
  "\\([0-9]\\{4\\}\\)-\\([0-9]\\{1,2\\}\\)-\\([0-9]\\{1,2\\}\\)"
  "Regexp matching an ISO YYYY-MM-DD date in a file name.
Groups 1, 2 and 3 are the year, month and day."
  :type 'regexp)

(defcustom list-manager-list-extract-date-named-regexp
  (concat "\\([0-9]\\{1,2\\}\\)"
          "\\(January\\|February\\|March\\|April\\|May\\|June\\|July"
          "\\|August\\|September\\|October\\|November\\|December"
          "\\|Jan\\|Feb\\|Mar\\|Apr\\|Jun\\|Jul\\|Aug\\|Sept\\|Sep"
          "\\|Oct\\|Nov\\|Dec\\)"
          "\\([0-9]\\{4\\}\\)")
  "Regexp matching a DayMonthNameYear date in a file name.
For example it matches the 26September2026 in \"26September2026.tex\".
Group 1 is the day, group 2 the month name, and group 3 the year.
Matching ignores case (see `list-manager--list-extract-file-date')."
  :type 'regexp)

(defconst list-manager--list-extract-month-names
  '(("january" . 1) ("february" . 2) ("march" . 3) ("april" . 4)
    ("may" . 5) ("june" . 6) ("july" . 7) ("august" . 8)
    ("september" . 9) ("october" . 10) ("november" . 11) ("december" . 12)
    ("jan" . 1) ("feb" . 2) ("mar" . 3) ("apr" . 4) ("jun" . 6)
    ("jul" . 7) ("aug" . 8) ("sep" . 9) ("sept" . 9) ("oct" . 10)
    ("nov" . 11) ("dec" . 12))
  "Alist mapping lower-case English month names and abbreviations to numbers.")

(defcustom list-manager-list-extract-environments '("itemize" "enumerate")
  "List environment names whose items are gathered.
A member is a LaTeX environment name such as \"itemize\" or \"enumerate\".
Add \"description\" to include description lists.  Only top-level environments
are matched; a list nested inside an item is kept inline in that item."
  :type '(repeat string))

(defcustom list-manager-list-extract-todo-only nil
  "If non-nil, gather only to-do lists.
A to-do list is an `itemize' whose \\begin carries an option containing
\"unchecked\" (as in \\begin{itemize}[label=\\unchecked]) or one immediately
preceded by a \"% TODO\" comment line."
  :type 'boolean)

(defcustom list-manager-list-extract-dedup t
  "If non-nil, drop duplicate item text, keeping the first occurrence.
Comparison ignores case and collapses surrounding whitespace, so a task
carried from one day to the next appears once in the consolidated list."
  :type 'boolean)

(defcustom list-manager-list-extract-group-by-day t
  "If non-nil, group the consolidated items under a per-day comment line.
The comment names the source file and its date.  With it nil the items form
one flat list with no separators."
  :type 'boolean)

(defcustom list-manager-list-extract-output-environment "itemize"
  "Environment used for the consolidated list."
  :type 'string)

(defcustom list-manager-list-extract-output-label nil
  "Optional label for the consolidated environment, or nil for a plain list.
When non-nil it is the control sequence used as the item label, without the
option brackets.  For example the string \"\\\\unchecked\" produces
\\begin{itemize}[label=\\unchecked], which needs the enumitem package.  Nil
produces a plain \\begin{itemize} with the standard bullets."
  :type '(choice (const :tag "Plain list" nil) string))

(defcustom list-manager-list-extract-result-buffer "*list-extract*"
  "Name of the buffer that collects the consolidated list."
  :type 'string)

(defcustom list-manager-list-extract-result-major-mode #'latex-mode
  "Major mode for the results buffer, or nil for no special mode.
The mode is turned on with its mode hooks suppressed, so a heavy
`latex-mode-hook', for example one that starts an LSP server, does not run in
this scratch buffer.  Set this to nil if you would rather the results buffer
stay in Fundamental mode."
  :type '(choice (const :tag "None" nil) function))

(defcustom list-manager-list-extract-org-file nil
  "Default org file for the org-output commands.  Nil means always prompt."
  :type '(choice (const :tag "Always prompt" nil) file))

(defcustom list-manager-list-extract-sort-files t
  "If non-nil, scan files in sorted (alphabetical) order.
Date-stamped file names then come out in chronological order."
  :type 'boolean)

(defvar list-manager--list-extract-last-files nil
  "File list used by the most recent extraction.")

(defvar list-manager--list-extract-last-results nil
  "Item plists produced by the most recent extraction.")

;;;;; Dates in file names

(defun list-manager--list-extract-encode (year month day)
  "Return a Lisp time value for midnight on YEAR, MONTH, and DAY."
  (encode-time (list 0 0 0 day month year nil -1 nil)))

(defun list-manager--list-extract-month-number (name)
  "Return the month number 1 to 12 for NAME, or nil if NAME is not a month."
  (cdr (assoc (downcase name) list-manager--list-extract-month-names)))

(defun list-manager--list-extract-file-date (file)
  "Return the date encoded in FILE's name as a Lisp time value, or nil.
Two filename styles are recognised: an ISO date such as
2026-09-26 (see `list-manager-list-extract-date-regexp') and a
day-month-name-year date such as 26September2026 (see
`list-manager-list-extract-date-named-regexp').  The month name
is matched without regard to case."
  (let ((name (file-name-nondirectory file))
        (case-fold-search t))
    (cond
     ((string-match list-manager-list-extract-date-regexp name)
      (list-manager--list-extract-encode (string-to-number (match-string 1 name))
                                         (string-to-number (match-string 2 name))
                                         (string-to-number (match-string 3 name))))
     ((string-match list-manager-list-extract-date-named-regexp name)
      (let ((month (list-manager--list-extract-month-number (match-string 2 name))))
        (when month
          (list-manager--list-extract-encode (string-to-number (match-string 3 name))
                                             month
                                             (string-to-number (match-string 1 name)))))))))

(defun list-manager--list-extract-today-midnight ()
  "Return a Lisp time value for midnight today."
  (let ((n (decode-time)))
    (list-manager--list-extract-encode (nth 5 n) (nth 4 n) (nth 3 n))))

(defun list-manager--list-extract-resolve-root ()
  "Return the log root folder for the date commands."
  (or list-manager-list-extract-root-directory
      list-manager-list-extract-default-directory
      (read-directory-name "Log root folder (searched recursively): "
                           default-directory)))

;;;;; File selection

(defun list-manager--list-extract-files-in-directory (dir recursive)
  "Return the files in DIR matching `list-manager-list-extract-file-glob'.
If RECURSIVE is non-nil, descend into subdirectories."
  (let ((dir (file-name-as-directory (expand-file-name dir)))
        (re (wildcard-to-regexp list-manager-list-extract-file-glob)))
    (if recursive
        (directory-files-recursively dir re)
      (directory-files dir t re))))

(defun list-manager-list-extract-read-files ()
  "Interactively build and return the list of .tex files to scan.
You can add whole directories (one per monthly subfolder) and single files, so
a week that spans two or more months is easy to cover."
  (let ((files '())
        (start (or list-manager-list-extract-default-directory default-directory))
        (done nil))
    (while (not done)
      (let ((choice
             (car (read-multiple-choice
                   (format "Add to scan list (%d file(s) so far): " (length files))
                   '((?d "directory" "Add every matching file in a folder")
                     (?f "file"      "Add a single file")
                     (?l "list"      "Show the files chosen so far")
                     (?x "done"      "Finish and start scanning"))))))
        (pcase choice
          (?d (let* ((dir (read-directory-name "Folder to scan: " start))
                     (rec (y-or-n-p "Include its subfolders too? "))
                     (new (list-manager--list-extract-files-in-directory dir rec)))
                (setq start dir)
                (if new
                    (progn (setq files (append files new))
                           (message "Added %d file(s) from %s" (length new) dir))
                  (message "No %s files in %s" list-manager-list-extract-file-glob dir))))
          (?f (let ((f (read-file-name "File to add: " start nil t)))
                (when (and f (file-readable-p f))
                  (push (expand-file-name f) files)
                  (message "Added %s" f))))
          (?l (message "%s"
                       (if files
                           (mapconcat #'identity (reverse files) "\n")
                         "(none chosen yet)")))
          (?x (setq done t)))))
    (setq files (delete-dups (mapcar #'expand-file-name files)))
    (when list-manager-list-extract-sort-files
      (setq files (sort files #'string<)))
    (unless files (user-error "No files selected"))
    files))

(defun list-manager-list-extract-files-in-range (start end &optional root)
  "Return dated .tex files under ROOT whose filename date is in [START, END].
START and END are Lisp time values and the range is inclusive.  ROOT defaults
to the log root (see `list-manager--list-extract-resolve-root') and is searched
recursively, so files from any monthly subfolder are considered."
  (let* ((root (file-name-as-directory
                (expand-file-name (or root (list-manager--list-extract-resolve-root)))))
         (cands (directory-files-recursively
                 root (wildcard-to-regexp list-manager-list-extract-file-glob)))
         (hits '()))
    (dolist (f cands)
      (let ((d (list-manager--list-extract-file-date f)))
        (when (and d
                   (not (time-less-p d start))
                   (not (time-less-p end d)))
          (push f hits))))
    (setq hits (delete-dups hits))
    (when list-manager-list-extract-sort-files (setq hits (sort hits #'string<)))
    hits))

(defun list-manager-list-extract-files-last-days (days &optional root)
  "Return dated files under ROOT from the last DAYS days, ending today.
DAYS counts today and the DAYS-1 days before it."
  (let* ((end (list-manager--list-extract-today-midnight))
         (start (time-subtract end (days-to-time (1- (max 1 days))))))
    (list-manager-list-extract-files-in-range start end root)))

;;;;; Scanning for lists and items

(defconst list-manager--list-extract-env-token-regexp
  "\\\\\\(?:begin\\|end\\){[A-Za-z*]+}\\|\\\\item\\b"
  "Regexp matching a \\begin{...}, \\end{...}, or \\item token.")

(defun list-manager--list-extract-target-env-p (env)
  "Return non-nil if ENV is one of `list-manager-list-extract-environments'."
  (member env list-manager-list-extract-environments))

(defun list-manager--list-extract-skip-env-option ()
  "Skip an optional [..] after \\begin{env} at point and return it, or nil."
  (when (looking-at "[ \t]*\\(\\[[^][]*\\]\\)")
    (goto-char (match-end 0))
    (match-string 1)))

(defun list-manager--list-extract-skip-item-option ()
  "Skip whitespace then an optional [..] after \\item at point."
  (skip-chars-forward " \t")
  (when (looking-at "\\[[^][]*\\]")
    (goto-char (match-end 0))))

(defun list-manager--list-extract-matching-end ()
  "Return the position of the \\end that closes the environment at point.
Point must be just inside the environment body.  Return the buffer position of
the backslash of the closing \\end, or nil if the environment is unbalanced."
  (let ((depth 1))
    (catch 'done
      (while (re-search-forward "\\\\\\(begin\\|end\\){[A-Za-z*]+}" nil t)
        (if (string= (match-string 1) "begin")
            (setq depth (1+ depth))
          (setq depth (1- depth))
          (when (= depth 0)
            (throw 'done (match-beginning 0)))))
      nil)))

(defun list-manager--list-extract-clean-item (s)
  "Collapse whitespace in item text S to single spaces and trim it."
  (string-trim (replace-regexp-in-string "[ \t\n\r]+" " " (or s ""))))

(defun list-manager--list-extract-todo-list-p (env option begin-pos)
  "Return non-nil if the list starting at BEGIN-POS is a to-do list.
ENV is the environment name and OPTION its bracket option, or nil.  A to-do
list is an itemize whose OPTION contains \"unchecked\", or one immediately
preceded by a \"% TODO\" comment line."
  (and (string= env "itemize")
       (or (and option (string-match-p "unchecked" option))
           (save-excursion
             (goto-char begin-pos)
             (forward-line -1)
             (looking-at-p "[ \t]*% *TODO")))))

(defun list-manager--list-extract-items-in-region (start end env file)
  "Return item plists for the top-level \\item entries in START..END.
ENV and FILE are recorded in each plist along with the item line and text."
  (let ((items '())
        (depth 0)
        (text-start nil)
        (item-line nil))
    (save-excursion
      (goto-char start)
      (while (re-search-forward list-manager--list-extract-env-token-regexp end t)
        (let ((tok (match-string 0)))
          (cond
           ((string-prefix-p "\\begin" tok) (setq depth (1+ depth)))
           ((string-prefix-p "\\end" tok) (setq depth (1- depth)))
           (t                                   ; \item
            (when (= depth 0)
              (when text-start
                (push (list :file file :line item-line :env env
                            :text (list-manager--list-extract-clean-item
                                   (buffer-substring-no-properties
                                    text-start (match-beginning 0))))
                      items))
              (setq item-line (line-number-at-pos (match-beginning 0)))
              (goto-char (match-end 0))
              (list-manager--list-extract-skip-item-option)
              (setq text-start (point)))))))
      (when text-start
        (push (list :file file :line item-line :env env
                    :text (list-manager--list-extract-clean-item
                           (buffer-substring-no-properties text-start end)))
              items)))
    (nreverse items)))

(defun list-manager--list-extract-scan-file (file)
  "Return the item plists for every top-level target list in FILE.
Each plist has :file :line :env :text, in document order.  A target list
nested inside an item of another list is left inline and not matched again."
  (let ((items '()))
    (with-temp-buffer
      (insert-file-contents file)
      (goto-char (point-min))
      (while (re-search-forward "\\\\begin{\\([A-Za-z*]+\\)}" nil t)
        (let ((env (match-string 1))
              (begin-pos (match-beginning 0)))
          (when (list-manager--list-extract-target-env-p env)
            (let* ((option (list-manager--list-extract-skip-env-option))  ; advances past [..]
                   (body-start (point))
                   (body-end (save-excursion
                               (goto-char body-start)
                               (list-manager--list-extract-matching-end))))
              (when body-end
                (when (or (not list-manager-list-extract-todo-only)
                          (list-manager--list-extract-todo-list-p env option begin-pos))
                  (setq items (append items
                                      (list-manager--list-extract-items-in-region
                                       body-start body-end env file))))
                (goto-char body-end))))))
      items)))

(defun list-manager--list-extract-gather (files)
  "Scan FILES and return the item plists, in file order, deduped if set."
  (let ((ordered (if list-manager-list-extract-sort-files
                     (sort (copy-sequence files) #'string<)
                   files))
        (all '())
        (seen (make-hash-table :test 'equal)))
    (dolist (f ordered)
      (when (file-readable-p f)
        (dolist (it (list-manager--list-extract-scan-file f))
          (let ((key (downcase (plist-get it :text))))
            (unless (and list-manager-list-extract-dedup (gethash key seen))
              (when list-manager-list-extract-dedup (puthash key t seen))
              (push it all))))))
    (nreverse all)))

;;;;; Results buffer (LaTeX)

(defun list-manager--list-extract-env-begin ()
  "Return the \\begin line for the consolidated environment."
  (if list-manager-list-extract-output-label
      (format "\\begin{%s}[label=%s]"
              list-manager-list-extract-output-environment list-manager-list-extract-output-label)
    (format "\\begin{%s}" list-manager-list-extract-output-environment)))

(defun list-manager--list-extract-env-end ()
  "Return the \\end line for the consolidated environment."
  (format "\\end{%s}" list-manager-list-extract-output-environment))

(defun list-manager--list-extract-format (items)
  "Insert the consolidated list for ITEMS at point."
  (insert (list-manager--list-extract-env-begin) "\n")
  (let ((last-file nil))
    (dolist (pl items)
      (let ((file (plist-get pl :file))
            (text (plist-get pl :text)))
        (when (and list-manager-list-extract-group-by-day
                   (not (equal file last-file)))
          (let ((date (list-manager--list-extract-file-date file)))
            (insert (format "%%%% ---- %s%s ----\n"
                            (file-name-nondirectory file)
                            (if date
                                (format " : %s"
                                        (format-time-string "%Y-%m-%d" date))
                              ""))))
          (setq last-file file))
        (insert (format "\\item %s\n" text)))))
  (insert (list-manager--list-extract-env-end) "\n"))

(defun list-manager--list-extract-enable-result-mode ()
  "Turn on `list-manager-list-extract-result-major-mode' in the current buffer.
The mode hooks are suppressed, so a heavy `latex-mode-hook', for example one
that starts an LSP server, does not run in this scratch results buffer.  If
the mode cannot be enabled, fall back to `fundamental-mode' and report the
problem rather than aborting the extraction."
  (when list-manager-list-extract-result-major-mode
    (condition-case err
        ;; Bind `delayed-mode-hooks' so the hooks suppressed here are discarded
        ;; on exit and never flushed into a later buffer.
        (let ((delayed-mode-hooks nil))
          (delay-mode-hooks (funcall list-manager-list-extract-result-major-mode)))
      (error
       (ignore-errors (fundamental-mode))
       (message "list-extract: could not enable %s (%s); using fundamental-mode"
                list-manager-list-extract-result-major-mode
                (error-message-string err))))))

(defun list-manager--list-extract-run (files)
  "Gather lists from FILES into `list-manager-list-extract-result-buffer'.
Return the list of item plists."
  (setq list-manager--list-extract-last-files files)
  (let* ((items (list-manager--list-extract-gather files))
         (nfiles (length (seq-filter #'file-readable-p files)))
         (buf (get-buffer-create list-manager-list-extract-result-buffer)))
    (setq list-manager--list-extract-last-results items)
    (with-current-buffer buf
      (erase-buffer)
      (list-manager--list-extract-enable-result-mode)
      (list-manager-list-extract-result-mode 1)
      (insert (format "%%%% list-extract: %d item(s) from %d file(s)\n"
                      (length items) nfiles))
      (insert (format "%%%% generated %s\n\n" (format-time-string "%Y-%m-%d %H:%M")))
      (list-manager--list-extract-format items)
      (goto-char (point-min)))
    (display-buffer buf)
    (message "list-extract: %d item(s) from %d file(s)" (length items) nfiles)
    items))

(defvar list-manager-list-extract-result-mode-map
  (let ((m (make-sparse-keymap)))
    (define-key m (kbd "C-c C-s") #'list-manager-list-extract-save-results)
    (define-key m (kbd "C-c C-w") #'list-manager-list-extract-copy-list)
    (define-key m (kbd "C-c C-o") #'list-manager-list-extract-results-to-org)
    (define-key m (kbd "C-c C-f") #'list-manager-list-extract-again-files)
    m)
  "Keymap for `list-manager-list-extract-result-mode'.")

(define-minor-mode list-manager-list-extract-result-mode
  "Minor mode for the `list-manager-list-extract' results buffer."
  :lighter " LstX")

(defun list-manager-list-extract-copy-list ()
  "Copy the consolidated list environment to the kill ring."
  (interactive)
  (let (b e)
    (save-excursion
      (goto-char (point-min))
      (when (re-search-forward "^\\\\begin{" nil t)
        (setq b (line-beginning-position)))
      (goto-char (point-max))
      (when (re-search-backward "^\\\\end{" nil t)
        (setq e (line-end-position))))
    (if (and b e (< b e))
        (progn (kill-new (buffer-substring-no-properties b e))
               (message "Copied the consolidated list to the kill ring"))
      (message "No list found in the buffer"))))

(defun list-manager-list-extract-save-results (file)
  "Write the results buffer to FILE."
  (interactive
   (list (read-file-name "Save consolidated list to: "
                         (or list-manager-list-extract-default-directory default-directory))))
  (write-region (point-min) (point-max) file)
  (message "Saved to %s" file))

;;;;; Org output

(defun list-manager--list-extract-read-org-file ()
  "Read the target org file for the org-output commands."
  (read-file-name
   "Org file to append to: "
   (and list-manager-list-extract-org-file (file-name-directory list-manager-list-extract-org-file))
   list-manager-list-extract-org-file nil
   (and list-manager-list-extract-org-file (file-name-nondirectory list-manager-list-extract-org-file))))

(defun list-manager--list-extract-org-clean (s)
  "Make S safe for an org headline: single line, no leading stars."
  (setq s (replace-regexp-in-string "[\n\r]+" " " (or s "")))
  (setq s (replace-regexp-in-string "\\`\\*+" "" s))
  (string-trim s))

(defun list-manager--list-extract-write-org (items files org-file top-heading)
  "Append ITEMS to ORG-FILE as one org subtree under TOP-HEADING.
FILES is used only for the top heading's properties.  When
`list-manager-list-extract-group-by-day' is non-nil the items are
grouped under a child heading per day; otherwise they form one
org list under the top heading.  Return nil."
  (with-current-buffer (find-file-noselect org-file)
    (goto-char (point-max))
    (unless (bolp) (insert "\n"))
    (insert "\n")
    (let ((top-start (point))
          (stamp (format-time-string "[%Y-%m-%d %a %H:%M]")))
      (insert (format "* %s\n" (list-manager--list-extract-org-clean top-heading)))
      (insert ":PROPERTIES:\n")
      (insert (format ":FILES: %d\n" (length (seq-filter #'file-readable-p files))))
      (insert (format ":ITEMS: %d\n" (length items)))
      (insert (format ":GENERATED: %s\n" stamp))
      (insert ":END:\n")
      (if list-manager-list-extract-group-by-day
          (let ((last-file nil))
            (dolist (pl items)
              (let* ((file (plist-get pl :file))
                     (date (list-manager--list-extract-file-date file))
                     (datestr (and date (format-time-string "%Y-%m-%d" date))))
                (unless (equal file last-file)
                  (insert (format "** %s\n"
                                  (list-manager--list-extract-org-clean
                                   (if datestr
                                       (format "%s  (%s)"
                                               (file-name-nondirectory file) datestr)
                                     (file-name-nondirectory file)))))
                  (insert ":PROPERTIES:\n")
                  (insert (format ":SOURCE: %s\n" (file-name-nondirectory file)))
                  (when datestr (insert (format ":DATE: %s\n" datestr)))
                  (insert ":END:\n")
                  (setq last-file file))
                (insert (format "- %s\n" (list-manager--list-extract-org-clean
                                          (plist-get pl :text)))))))
        (dolist (pl items)
          (insert (format "- %s\n" (list-manager--list-extract-org-clean (plist-get pl :text))))))
      (save-buffer)
      (goto-char top-start)
      (when (and (fboundp 'org-mode) (not (derived-mode-p 'org-mode)))
        (org-mode))
      (when (derived-mode-p 'org-mode) (ignore-errors (org-reveal))))
    (pop-to-buffer (current-buffer)))
  nil)

;;;;; Main entry points

;;;###autoload
(defun list-manager-list-extract (files)
  "Consolidate the itemized lists found in FILES into a buffer.
Interactively, prompt for the files to scan (you may add several monthly
subfolders and individual files).  The items are collected into
`list-manager-list-extract-result-buffer' in file order."
  (interactive (list (list-manager-list-extract-read-files)))
  (list-manager--list-extract-run files))

;;;###autoload
(defun list-manager-list-extract-last-days (days &optional to-org)
  "Consolidate the lists from files dated within the last DAYS days.
The log root (`list-manager-list-extract-root-directory') is
searched recursively and files whose name holds a date in range
are kept, so you need not pick folders and a week spanning two
months just works.  The ISO and day-month-name-year filename
styles are both recognised.  With a prefix argument (non-nil
TO-ORG), write the result to an org file instead of the buffer."
  (interactive
   (let* ((days (read-number "Number of days back (including today): "
                             list-manager-list-extract-default-days))
          (files (list-manager-list-extract-files-last-days days)))
     (unless files (user-error "No dated files in the last %d day(s)" days))
     (list days current-prefix-arg)))
  (let ((files (list-manager-list-extract-files-last-days days)))
    (unless files (user-error "No dated files in the last %d day(s)" days))
    (if to-org
        (list-manager-list-extract-to-org files (list-manager--list-extract-read-org-file)
                                          (format "Last %d days: consolidated list" days))
      (list-manager--list-extract-run files))))

;;;###autoload
(defun list-manager-list-extract-range (start end &optional to-org)
  "Consolidate the lists from files whose date is in [START, END].
START and END are Lisp time values (read interactively).  The log root is
searched recursively.  With a prefix argument (non-nil TO-ORG), write to an
org file."
  (interactive
   (let* ((start (list-manager--list-extract-read-date "Start date"))
          (end (list-manager--list-extract-read-date "End date"))
          (files (list-manager-list-extract-files-in-range start end)))
     (unless files (user-error "No dated files in that range"))
     (list start end current-prefix-arg)))
  (let ((files (list-manager-list-extract-files-in-range start end)))
    (unless files (user-error "No dated files in that range"))
    (if to-org
        (list-manager-list-extract-to-org files (list-manager--list-extract-read-org-file)
                                          (format "%s to %s: consolidated list"
                                                  (format-time-string "%Y-%m-%d" start)
                                                  (format-time-string "%Y-%m-%d" end)))
      (list-manager--list-extract-run files))))

;;;###autoload
(defun list-manager-list-extract-to-org (files org-file &optional top-heading)
  "Consolidate the lists from FILES and append them to ORG-FILE.
The items form one org subtree: a top-level heading (TOP-HEADING) with the
items as an org list, grouped under a child heading per day when
`list-manager-list-extract-group-by-day' is non-nil."
  (interactive
   (let* ((files (list-manager-list-extract-read-files))
          (org-file (list-manager--list-extract-read-org-file)))
     (list files org-file nil)))
  (setq list-manager--list-extract-last-files files)
  (let ((items (list-manager--list-extract-gather files)))
    (setq list-manager--list-extract-last-results items)
    (list-manager--list-extract-write-org
     items files org-file
     (or top-heading "List extract: consolidated list"))
    (message "list-extract: wrote %d item(s) to %s" (length items) org-file)
    items))

;;;###autoload
(defun list-manager-list-extract-results-to-org (org-file)
  "Append the most recent consolidated list to ORG-FILE as an org subtree."
  (interactive (list (list-manager--list-extract-read-org-file)))
  (unless list-manager--list-extract-last-results
    (user-error "No extraction results yet; run list-extract first"))
  (list-manager--list-extract-write-org
   list-manager--list-extract-last-results list-manager--list-extract-last-files org-file
   "List extract: consolidated list")
  (message "list-extract: wrote %d item(s) to %s"
           (length list-manager--list-extract-last-results) org-file))

(defun list-manager--list-extract-read-date (prompt)
  "Read a date with PROMPT and return it as a Lisp time value.
Uses `org-read-date' if available, otherwise reads a YYYY-MM-DD string."
  (if (fboundp 'org-read-date)
      (org-read-date nil t nil prompt)
    (let ((s (read-string (concat prompt " (YYYY-MM-DD): "))))
      (if (string-match list-manager-list-extract-date-regexp s)
          (list-manager--list-extract-encode (string-to-number (match-string 1 s))
                                             (string-to-number (match-string 2 s))
                                             (string-to-number (match-string 3 s)))
        (user-error "Could not parse date: %s" s)))))

;;;###autoload
(defun list-manager-list-extract-again-files ()
  "Run `list-manager-list-extract' again with a new file selection."
  (interactive)
  (list-manager--list-extract-run (list-manager-list-extract-read-files)))


;;;; Moving lines

;; These commands reorder the items of a list one line at a time.  They
;; come from the former move-lines package.

(defun list-manager-move-line-up ()
  "Move the current line up by one line."
  (interactive)
  (transpose-lines 1)
  (forward-line -2)
  (indent-according-to-mode))

(defun list-manager-move-line-down ()
  "Move the current line down by one line."
  (interactive)
  (forward-line 1)
  (transpose-lines 1)
  (forward-line -1)
  (indent-according-to-mode))

(defun list-manager-move-line-or-region-up ()
  "Move the current line or region up by one line."
  (interactive)
  (if (use-region-p)
      (let ((start (region-beginning))
            (end (region-end)))
        (goto-char start)
        (beginning-of-line)
        (let ((beg (point)))
          (goto-char end)
          (end-of-line)
          (let ((text (delete-and-extract-region beg (1+ (point)))))
            (forward-line -1)
            (insert text)
            (forward-line -1)
            (set-mark (+ (point) (- end start)))
            (setq deactivate-mark nil))))
    (list-manager-move-line-up)))

(defun list-manager-move-line-or-region-down ()
  "Move the current line or region down by one line."
  (interactive)
  (if (use-region-p)
      (let ((start (region-beginning))
            (end (region-end)))
        (goto-char start)
        (beginning-of-line)
        (let ((beg (point)))
          (goto-char end)
          (end-of-line)
          (let ((text (delete-and-extract-region beg (1+ (point)))))
            (forward-line 1)
            (insert text)
            (forward-line (- (count-lines beg (+ beg (length text)))))
            (set-mark (+ (point) (- end start)))
            (setq deactivate-mark nil))))
    (list-manager-move-line-down)))


;;;; Key bindings

(defconst list-manager--key-bindings
  '(;; Unchecked item operations
    ("u" . list-manager-extract-unchecked-items)
    ("k" . list-manager-extract-unchecked-items-to-kill-ring)
    ("c" . list-manager-cut-unchecked-items)
    ("x" . list-manager-cut-unchecked-items-to-kill-ring)
    ;; Checklist conversions
    ("-" . list-manager-convert-org-checklist-to-dash-list)
    ("\\" . list-manager-convert-org-checklist-to-latex-items)
    ("[" . list-manager-org-convert-list-in-region-to-checkboxes)
    ("]" . list-manager-org-convert-checkboxes-in-region-to-list)
    ;; Org-mode list operations
    ("m" . list-manager-lines-in-region-to-org-list)
    ("M" . list-manager-lines-to-org-checklist)
    ("o" . list-manager-org-region-to-itemized-list)
    ("#" . list-manager-org-convert-unordered-to-ordered-list)
    ("p" . list-manager-org-or-latex-add-periods-to-list)
    ("f" . list-manager-carry-forward-todos)
    ("P" . list-manager-org-list-package-functions)
    ;; Lines and dash lists to LaTeX
    ("l" . list-manager-lines-to-latex-items)
    ("U" . list-manager-lines-to-latex-items-unchecked)
    ("N" . list-manager-numbered-list-to-latex-items)
    ("d" . list-manager-dash-list-to-latex-items)
    ("D" . list-manager-org-dash-list-to-latex-items)
    ("e" . list-manager-org-dash-list-to-latex-items-enhanced)
    ("i" . list-manager-org-dash-list-to-latex-itemize)
    ("C" . list-manager-org-dash-list-to-custom-latex)
    ;; LaTeX to org conversions
    ("L -" . list-manager-convert-latex-items-to-dash-list)
    ("L [" . list-manager-convert-latex-items-to-org-checklist)
    ("L t" . list-manager-convert-latex-items-to-todo-headlines)
    ;; TODO headline conversions
    ("t -" . list-manager-convert-todo-headlines-to-dash-list)
    ("t [" . list-manager-convert-todo-headlines-to-checklist)
    ("t l" . list-manager-convert-todo-headlines-to-latex-items)
    ("T -" . list-manager-convert-dash-list-to-todo-headlines)
    ("T [" . list-manager-convert-checklist-to-todo-headlines)
    ("T 1" . list-manager-lines-to-first-order-todos)
    ("T 2" . list-manager-lines-to-second-order-todos)
    ("T 3" . list-manager-lines-to-third-order-todos)
    ("T 4" . list-manager-lines-to-fourth-order-todos)
    ;; LaTeX environment operations
    ("I" . list-manager-latex-region-to-itemized-list)
    ("," . list-manager-latex-convert-csv-to-itemized-list)
    ;; 750words recovery
    ("B" . list-manager-add-backslashes)
    ("n" . list-manager-restore-newlines)
    ("R" . list-manager-restore-latex-formatting)
    ("r" . list-manager-repair-stripped-item-list)
    ;; Text manipulation
    ("s" . list-manager-split-line-by-sentences)
    ("b" . list-manager-remove-blank-lines-in-region)
    ("=" . list-manager-delete-redundant-items-in-region)
    ("w" . list-manager-unwrap-to-one-sentence-per-line)
    ;; Comparing and sorting
    ("v" . list-manager-compare-lists)
    ("S" . list-manager-sort-checklist)
    ;; Aligning LaTeX items
    ("a" . list-manager-align-latex-items)
    ("A" . list-manager-align-latex-items-in-environment)
    ;; Marking items as checked
    ("h" . list-manager-insert-checked-after-item)
    ("H" . list-manager-insert-checked-after-item-and-advance)
    ;; Consolidating lists across LaTeX files
    ("E e" . list-manager-list-extract)
    ("E d" . list-manager-list-extract-last-days)
    ("E r" . list-manager-list-extract-range)
    ("E o" . list-manager-list-extract-to-org)
    ;; Moving lines
    ("<up>" . list-manager-move-line-or-region-up)
    ("<down>" . list-manager-move-line-or-region-down))
  "Keys of `list-manager-map' and the commands that they run.
Each entry is (KEY . COMMAND), where KEY is in the notation of `kbd'.")

(defvar list-manager-map
  (let ((map (make-sparse-keymap)))
    (pcase-dolist (`(,key . ,command) list-manager--key-bindings)
      (define-key map (kbd key) command))
    map)
  "Keymap for List Manager commands.
Bound to the `C-c x' prefix by default.")

;; Make the keymap usable as a prefix command.  The autoloads file can then
;; bind the prefix key before this library is loaded.  An autoload cookie on
;; a `global-set-key' that uses the value of `list-manager-map' would fail,
;; because that value is void until the library is loaded.
(fset 'list-manager-map list-manager-map)

;;;###autoload (autoload 'list-manager-map "list-manager" nil t 'keymap)
;;;###autoload (global-set-key (kbd "C-c x") 'list-manager-map)
(global-set-key (kbd "C-c x") 'list-manager-map)

(global-set-key (kbd "C-c C-x n")
                #'list-manager-org-convert-unordered-to-ordered-list)

;; The two keys of the former insert-checked package.
(global-set-key (kbd "C-s-d") #'list-manager-insert-checked-after-item)
(global-set-key (kbd "C-s-S-d")
                #'list-manager-insert-checked-after-item-and-advance)

;; The two keys of the former move-lines package.
(global-set-key (kbd "C-S-<up>") #'list-manager-move-line-or-region-up)
(global-set-key (kbd "C-S-<down>") #'list-manager-move-line-or-region-down)


;;;; Obsolete names from the merged packages

;; Remove this section to drop the names of the packages that were merged
;; in versions 1.3.0 and 1.4.0.  The obsolete option names are near the top of the
;; file.

(define-obsolete-function-alias 'org-lists-compare-read-file
  #'list-manager-compare-read-file "1.3.0")
(define-obsolete-function-alias 'org-lists-compare-get-list
  #'list-manager-compare-get-list "1.3.0")
(define-obsolete-function-alias 'org-lists-compare-show-diff
  #'list-manager-compare-show-diff "1.3.0")
(define-obsolete-function-alias 'org-lists-compare
  #'list-manager-compare-lists "1.3.0")
(define-obsolete-function-alias 'org-sort-checklist-parse-code
  #'list-manager-sort-checklist-parse-code "1.3.0")
(define-obsolete-function-alias 'org-sort-checklist-key-less-p
  #'list-manager-sort-checklist-key-less-p "1.3.0")
(define-obsolete-function-alias 'org-sort-checklist
  #'list-manager-sort-checklist "1.3.0")
(define-obsolete-function-alias 'align-latex-items
  #'list-manager-align-latex-items "1.3.0")
(define-obsolete-function-alias 'align-latex-items-in-environment
  #'list-manager-align-latex-items-in-environment "1.3.0")
(define-obsolete-function-alias 'align-latex-items-with-indent
  #'list-manager-align-latex-items-with-indent "1.3.0")
(define-obsolete-function-alias 'insert-checked-after-item
  #'list-manager-insert-checked-after-item "1.3.0")
(define-obsolete-function-alias 'insert-checked-after-item-and-advance
  #'list-manager-insert-checked-after-item-and-advance "1.3.0")
(define-obsolete-function-alias 'list-extract-read-files
  #'list-manager-list-extract-read-files "1.3.0")
(define-obsolete-function-alias 'list-extract-files-in-range
  #'list-manager-list-extract-files-in-range "1.3.0")
(define-obsolete-function-alias 'list-extract-files-last-days
  #'list-manager-list-extract-files-last-days "1.3.0")
(define-obsolete-function-alias 'list-extract-result-mode
  #'list-manager-list-extract-result-mode "1.3.0")
(define-obsolete-function-alias 'list-extract-copy-list
  #'list-manager-list-extract-copy-list "1.3.0")
(define-obsolete-function-alias 'list-extract-save-results
  #'list-manager-list-extract-save-results "1.3.0")
(define-obsolete-function-alias 'list-extract
  #'list-manager-list-extract "1.3.0")
(define-obsolete-function-alias 'list-extract-last-days
  #'list-manager-list-extract-last-days "1.3.0")
(define-obsolete-function-alias 'list-extract-range
  #'list-manager-list-extract-range "1.3.0")
(define-obsolete-function-alias 'list-extract-to-org
  #'list-manager-list-extract-to-org "1.3.0")
(define-obsolete-function-alias 'list-extract-results-to-org
  #'list-manager-list-extract-results-to-org "1.3.0")
(define-obsolete-function-alias 'list-extract-again-files
  #'list-manager-list-extract-again-files "1.3.0")
(define-obsolete-function-alias 'move-line-up
  #'list-manager-move-line-up "1.4.0")
(define-obsolete-function-alias 'move-line-down
  #'list-manager-move-line-down "1.4.0")
(define-obsolete-function-alias 'move-line-or-region-up
  #'list-manager-move-line-or-region-up "1.4.0")
(define-obsolete-function-alias 'move-line-or-region-down
  #'list-manager-move-line-or-region-down "1.4.0")

(provide 'list-manager)

;;; list-manager.el ends here
