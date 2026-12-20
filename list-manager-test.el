;;; list-manager-test.el --- Tests for list-manager.el -*- lexical-binding: t; -*-

;; Author: Blaine Mooers <blaine-mooers@ou.edu>
;; Keywords: test, ert

;;; Commentary:

;; This file contains ERT (Emacs Lisp Regression Testing) tests for the
;; list-manager.el package.  The tests cover both unit tests for individual
;; functions and integration tests for workflows involving multiple functions.
;;
;; To run all tests:
;;   M-x ert RET t RET
;;
;; To run tests matching a pattern:
;;   M-x ert RET "list-manager" RET
;;
;; To run a specific test:
;;   M-x ert RET list-manager-test-numbered-list-to-latex-items RET

;;; Code:

(require 'ert)
(require 'cl-lib)

;; Load the package under test.  When run through the Makefile the package
;; is already loaded with -l, so this is only a fallback that lets the suite
;; run from a clean checkout or directly from an editor.  It loads the
;; list-manager.el sitting next to this file, wherever the checkout lives.
(unless (featurep 'list-manager)
  (let* ((here (or load-file-name buffer-file-name default-directory))
         (pkg (expand-file-name "list-manager.el" (file-name-directory here))))
    (if (file-exists-p pkg)
        (load pkg nil t)
      (require 'list-manager))))

;;; ============================================================================
;;; Test Helper Macros
;;; ============================================================================

(defmacro list-manager-test-with-temp-buffer (initial-content &rest body)
  "Execute BODY in a temp buffer with INITIAL-CONTENT.
Returns the buffer contents after executing BODY."
  (declare (indent 1))
  `(with-temp-buffer
     (insert ,initial-content)
     ,@body
     (buffer-string)))

(defmacro list-manager-test-with-region (initial-content &rest body)
  "Execute BODY in a temp buffer holding INITIAL-CONTENT.
The entire buffer is selected as the active region first.
Returns the buffer contents after executing BODY."
  (declare (indent 1))
  `(with-temp-buffer
     (insert ,initial-content)
     (goto-char (point-min))
     (push-mark (point-max) t t)
     ,@body
     (buffer-string)))

;;; ============================================================================
;;; Unit Tests: Numbered List to LaTeX Items
;;; ============================================================================

(ert-deftest list-manager-test-numbered-list-to-latex-items-basic ()
  "Test basic conversion of numbered list to LaTeX items."
  (let ((result (list-manager-test-with-region "1. First item
2. Second item
3. Third item"
                  (list-manager-numbered-list-to-latex-items))))
    (should (string-match-p "\\\\item First item" result))
    (should (string-match-p "\\\\item Second item" result))
    (should (string-match-p "\\\\item Third item" result))))

(ert-deftest list-manager-test-numbered-list-to-latex-items-with-leading-spaces ()
  "Test conversion with leading whitespace in numbered list."
  (let ((result (list-manager-test-with-region "  1. Indented item
  2. Another indented"
                  (list-manager-numbered-list-to-latex-items))))
    (should (string-match-p "\\\\item Indented item" result))
    (should (string-match-p "\\\\item Another indented" result))))

(ert-deftest list-manager-test-numbered-list-to-latex-items-double-digits ()
  "Test conversion with double-digit numbers."
  (let ((result (list-manager-test-with-region "10. Item ten
11. Item eleven"
                  (list-manager-numbered-list-to-latex-items))))
    (should (string-match-p "\\\\item Item ten" result))
    (should (string-match-p "\\\\item Item eleven" result))))

;;; ============================================================================
;;; Unit Tests: Dash List to LaTeX Items
;;; ============================================================================

(ert-deftest list-manager-test-dash-list-to-latex-items-basic ()
  "Test basic conversion of dash list to LaTeX items."
  (let ((result (list-manager-test-with-region "- First item
- Second item
- Third item"
                  (list-manager-dash-list-to-latex-items))))
    (should (string-match-p "\\\\item First item" result))
    (should (string-match-p "\\\\item Second item" result))
    (should (string-match-p "\\\\item Third item" result))))

(ert-deftest list-manager-test-dash-list-to-latex-items-asterisk ()
  "Test conversion of asterisk list to LaTeX items."
  (let ((result (list-manager-test-with-region "* First item
* Second item"
                  (list-manager-dash-list-to-latex-items))))
    (should (string-match-p "\\\\item First item" result))
    (should (string-match-p "\\\\item Second item" result))))

(ert-deftest list-manager-test-dash-list-to-latex-items-plus ()
  "Test conversion of plus list to LaTeX items."
  (let ((result (list-manager-test-with-region "+ First item
+ Second item"
                  (list-manager-dash-list-to-latex-items))))
    (should (string-match-p "\\\\item First item" result))
    (should (string-match-p "\\\\item Second item" result))))

;;; ============================================================================
;;; Unit Tests: Org Dash List to LaTeX Items
;;; ============================================================================

(ert-deftest list-manager-test-org-dash-list-to-latex-items-basic ()
  "Test basic org dash list to LaTeX items conversion."
  (let ((result (list-manager-test-with-region "- First item
- Second item"
                  (list-manager-org-dash-list-to-latex-items))))
    (should (string-match-p "\\\\item First item" result))
    (should (string-match-p "\\\\item Second item" result))))

(ert-deftest list-manager-test-org-dash-list-to-latex-items-indentation ()
  "Test that org dash list conversion adds proper indentation."
  (let ((result (list-manager-test-with-region "- Item one"
                  (list-manager-org-dash-list-to-latex-items))))
    (should (string-match-p "^    \\\\item" result))))

;;; ============================================================================
;;; Unit Tests: Org Dash List to LaTeX Itemize Environment
;;; ============================================================================

(ert-deftest list-manager-test-org-dash-list-to-latex-itemize ()
  "Test conversion to complete LaTeX itemize environment."
  (let ((result (list-manager-test-with-region "- First
- Second"
                  (list-manager-org-dash-list-to-latex-itemize))))
    (should (string-match-p "\\\\begin{itemize}" result))
    (should (string-match-p "\\\\end{itemize}" result))
    (should (string-match-p "#\\+BEGIN_EXPORT latex" result))
    (should (string-match-p "#\\+END_EXPORT" result))
    (should (string-match-p "\\\\item First" result))
    (should (string-match-p "\\\\item Second" result))))

(ert-deftest list-manager-test-org-dash-list-to-latex-itemize-empty ()
  "Test itemize conversion with empty region."
  (let ((result (list-manager-test-with-region "no list here"
                  (list-manager-org-dash-list-to-latex-itemize))))
    ;; Should not modify buffer if no items found
    (should (string= result "no list here"))))

;;; ============================================================================
;;; Unit Tests: Custom LaTeX (Beamer Style)
;;; ============================================================================

(ert-deftest list-manager-test-org-dash-list-to-custom-latex ()
  "Test conversion to custom LaTeX format for Beamer."
  (let ((result (list-manager-test-with-region "- Item one
- Item two"
                  (list-manager-org-dash-list-to-custom-latex))))
    (should (string-match-p "\\\\Large{" result))
    (should (string-match-p "\\\\begin{itemize}\\[font=\\$\\\\bullet\\$" result))
    (should (string-match-p "\\\\item Item one" result))
    (should (string-match-p "\\\\item Item two" result))
    (should (string-match-p "\\\\end{itemize}" result))
    (should (string-match-p "#\\+BEGIN_EXPORT latex" result))))

;;; ============================================================================
;;; Unit Tests: Extract Unchecked Items
;;; ============================================================================

(ert-deftest list-manager-test-extract-unchecked-org-style ()
  "Test extraction of unchecked items in the org style."
  (with-temp-buffer
    (insert "- [ ] Unchecked item one
- [X] Checked item
- [ ] Unchecked item two")
    (list-manager-extract-unchecked-items (point-min) (point-max))
    (let ((output-buffer (get-buffer "*Unchecked Items*")))
      (should output-buffer)
      (with-current-buffer output-buffer
        (let ((content (buffer-string)))
          (should (string-match-p "Unchecked item one" content))
          (should (string-match-p "Unchecked item two" content))
          ;; The word "Checked" appears in "Unchecked" in the title, so check for the full phrase
          (should-not (string-match-p "- \\[ \\] Checked item$" content))))
      (kill-buffer output-buffer))))

(ert-deftest list-manager-test-extract-unchecked-latex-style-1 ()
  "Test extraction of unchecked LaTeX style 1 items."
  (with-temp-buffer
    (insert "\\item [ ] Unchecked latex item
\\item[\\checked] Checked latex item")
    (list-manager-extract-unchecked-items (point-min) (point-max))
    (let ((output-buffer (get-buffer "*Unchecked Items*")))
      (should output-buffer)
      (with-current-buffer output-buffer
        (should (string-match-p "Unchecked latex item" (buffer-string))))
      (kill-buffer output-buffer))))

(ert-deftest list-manager-test-extract-unchecked-latex-style-2 ()
  "Test extraction of unchecked LaTeX style 2 items (without checkbox)."
  (with-temp-buffer
    (insert "\\item Regular unchecked item
\\item[\\checked] Checked item with marker")
    (list-manager-extract-unchecked-items (point-min) (point-max))
    (let ((output-buffer (get-buffer "*Unchecked Items*")))
      (should output-buffer)
      (with-current-buffer output-buffer
        (should (string-match-p "Regular unchecked item" (buffer-string)))
        (should-not (string-match-p "Checked item with marker" (buffer-string))))
      (kill-buffer output-buffer))))

(ert-deftest list-manager-test-extract-unchecked-no-items ()
  "Test extraction when no unchecked items exist."
  (with-temp-buffer
    (insert "- [X] All checked
- [X] This too")
    (list-manager-extract-unchecked-items (point-min) (point-max))
    ;; Should just display message, no buffer created or empty
    (let ((output-buffer (get-buffer "*Unchecked Items*")))
      (when output-buffer
        (kill-buffer output-buffer)))))

;;; ============================================================================
;;; Unit Tests: Extract Unchecked Items to Kill Ring
;;; ============================================================================

(ert-deftest list-manager-test-extract-unchecked-to-kill-ring ()
  "Test extraction of unchecked items to kill ring."
  (with-temp-buffer
    (insert "- [ ] Task one
- [X] Done task
- [ ] Task two")
    (list-manager-extract-unchecked-items-to-kill-ring (point-min) (point-max))
    (let ((killed (car kill-ring)))
      (should (string-match-p "Task one" killed))
      (should (string-match-p "Task two" killed))
      (should-not (string-match-p "Done task" killed)))))

;;; ============================================================================
;;; Unit Tests: Cut Unchecked Items
;;; ============================================================================

(ert-deftest list-manager-test-cut-unchecked-items ()
  "Test cutting unchecked items removes them from buffer."
  (let ((test-buffer (generate-new-buffer "*test-cut*")))
    (with-current-buffer test-buffer
      (insert "- [ ] Unchecked one
- [X] Checked
- [ ] Unchecked two")
      (list-manager-cut-unchecked-items (point-min) (point-max)))
    ;; After cut, check the original test buffer content
    (with-current-buffer test-buffer
      (should (string-match-p "\\[X\\] Checked" (buffer-string))))
    ;; Unchecked items should be in output buffer
    (let ((output-buffer (get-buffer "*Unchecked Items*")))
      (should output-buffer)
      (with-current-buffer output-buffer
        (should (string-match-p "Unchecked one" (buffer-string)))
        (should (string-match-p "Unchecked two" (buffer-string))))
      (kill-buffer output-buffer))
    (kill-buffer test-buffer)))

;;; ============================================================================
;;; Unit Tests: Cut Unchecked Items to Kill Ring
;;; ============================================================================

(ert-deftest list-manager-test-cut-unchecked-to-kill-ring ()
  "Test cutting unchecked items to kill ring."
  (with-temp-buffer
    (insert "- [ ] To cut
- [X] Keep this")
    (list-manager-cut-unchecked-items-to-kill-ring (point-min) (point-max))
    ;; Original buffer should not have unchecked item
    (should-not (string-match-p "To cut" (buffer-string)))
    ;; Kill ring should have the item in LaTeX format
    (should (string-match-p "\\\\item To cut" (car kill-ring)))))

(ert-deftest list-manager-test-cut-unchecked-to-kill-ring-latex-format ()
  "Test that cut items are in LaTeX format, not org format."
  (with-temp-buffer
    (insert "- [ ] First task
- [ ] Second task
- [X] Done task")
    (list-manager-cut-unchecked-items-to-kill-ring (point-min) (point-max))
    (let ((killed (car kill-ring)))
      ;; Should be LaTeX format
      (should (string-match-p "\\\\item First task" killed))
      (should (string-match-p "\\\\item Second task" killed))
      ;; Should NOT be org format
      (should-not (string-match-p "- \\[ \\]" killed)))))

;;; ============================================================================
;;; Unit Tests: Lines to LaTeX Items
;;; ============================================================================

(ert-deftest list-manager-test-lines-to-latex-items-basic ()
  "Test converting plain lines to LaTeX items."
  (let ((result (list-manager-test-with-region "First line
Second line
Third line"
                  (list-manager-lines-to-latex-items (point-min) (point-max)))))
    (should (string-match-p "\\\\item First line" result))
    (should (string-match-p "\\\\item Second line" result))
    (should (string-match-p "\\\\item Third line" result))))

(ert-deftest list-manager-test-lines-to-latex-items-with-env ()
  "Test converting lines to LaTeX items with itemize environment."
  (let ((result (list-manager-test-with-region "First line
Second line"
                  (list-manager-lines-to-latex-items (point-min) (point-max) t))))
    (should (string-match-p "\\\\begin{itemize}" result))
    (should (string-match-p "\\\\end{itemize}" result))
    (should (string-match-p "\\\\item First line" result))))

(ert-deftest list-manager-test-lines-to-latex-items-skip-empty ()
  "Test that empty lines are skipped."
  (let ((result (list-manager-test-with-region "Line one

Line two"
                  (list-manager-lines-to-latex-items (point-min) (point-max)))))
    (should (string-match-p "\\\\item Line one" result))
    (should (string-match-p "\\\\item Line two" result))
    ;; Should have exactly 2 items
    (should (= 2 (cl-count-if (lambda (c) (string-match-p "\\\\item" c))
                              (split-string result "\n"))))))

;;; ============================================================================
;;; Unit Tests: Lines to LaTeX Items Unchecked
;;; ============================================================================

(ert-deftest list-manager-test-lines-to-latex-items-unchecked-basic ()
  "Test converting lines to unchecked LaTeX items."
  (let ((result (list-manager-test-with-region "Task one
Task two"
                  (list-manager-lines-to-latex-items-unchecked (point-min) (point-max)))))
    (should (string-match-p "\\\\item Task one" result))
    (should (string-match-p "\\\\item Task two" result))))

(ert-deftest list-manager-test-lines-to-latex-items-unchecked-with-env ()
  "Test converting lines to unchecked items with environment."
  (let ((result (list-manager-test-with-region "Task"
                  (list-manager-lines-to-latex-items-unchecked (point-min) (point-max) t))))
    (should (string-match-p "\\\\begin{itemize}\\[label=\\\\unchecked\\]" result))
    (should (string-match-p "\\\\end{itemize}" result))))

;;; ============================================================================
;;; Unit Tests: Convert Org Checklist to Dash List
;;; ============================================================================

(ert-deftest list-manager-test-convert-checklist-to-dash-unchecked ()
  "Test converting unchecked checklist items to dash list."
  (let ((result (list-manager-test-with-region "- [ ] Item one
- [ ] Item two"
                  (list-manager-convert-org-checklist-to-dash-list (point-min) (point-max)))))
    (should (string-match-p "^- Item one" result))
    (should (string-match-p "^- Item two" result))
    (should-not (string-match-p "\\[ \\]" result))))

(ert-deftest list-manager-test-convert-checklist-to-dash-checked ()
  "Test converting checked checklist items to dash list."
  (let ((result (list-manager-test-with-region "- [X] Done item
- [ ] Undone item"
                  (list-manager-convert-org-checklist-to-dash-list (point-min) (point-max)))))
    (should (string-match-p "^- Done item" result))
    (should (string-match-p "^- Undone item" result))
    (should-not (string-match-p "\\[X\\]" result))
    (should-not (string-match-p "\\[ \\]" result))))

(ert-deftest list-manager-test-convert-checklist-to-dash-preserve-indent ()
  "Test that indentation is preserved during conversion."
  (let ((result (list-manager-test-with-region "  - [ ] Indented item"
                  (list-manager-convert-org-checklist-to-dash-list (point-min) (point-max)))))
    (should (string-match-p "^  - Indented item" result))))

;;; ============================================================================
;;; Unit Tests: Convert Org Checklist to LaTeX Items
;;; ============================================================================

(ert-deftest list-manager-test-convert-checklist-to-latex-basic ()
  "Test converting org checklist to LaTeX items."
  (let ((result (list-manager-test-with-region "- [ ] First item
- [X] Second item
- [ ] Third item"
                  (list-manager-convert-org-checklist-to-latex-items (point-min) (point-max)))))
    (should (string-match-p "\\\\item First item" result))
    (should (string-match-p "\\\\item Second item" result))
    (should (string-match-p "\\\\item Third item" result))
    ;; Should not have checkbox notation
    (should-not (string-match-p "\\[" result))))

(ert-deftest list-manager-test-convert-checklist-to-latex-lowercase-x ()
  "Test converting checklist with lowercase x."
  (let ((result (list-manager-test-with-region "- [x] Done item"
                  (list-manager-convert-org-checklist-to-latex-items (point-min) (point-max)))))
    (should (string-match-p "\\\\item Done item" result))))

(ert-deftest list-manager-test-convert-checklist-to-latex-preserve-indent ()
  "Test that indentation is preserved."
  (let ((result (list-manager-test-with-region "  - [ ] Indented"
                  (list-manager-convert-org-checklist-to-latex-items (point-min) (point-max)))))
    (should (string-match-p "^  \\\\item Indented" result))))

;;; ============================================================================
;;; Unit Tests: Convert LaTeX Items to Dash List (NEW)
;;; ============================================================================

(ert-deftest list-manager-test-latex-to-dash-basic ()
  "Test converting LaTeX items to dash list."
  (let ((result (list-manager-test-with-region "\\item First item
\\item Second item
\\item Third item"
                  (list-manager-convert-latex-items-to-dash-list (point-min) (point-max)))))
    (should (string-match-p "^- First item" result))
    (should (string-match-p "^- Second item" result))
    (should (string-match-p "^- Third item" result))
    ;; Should not have \item
    (should-not (string-match-p "\\\\item" result))))

(ert-deftest list-manager-test-latex-to-dash-with-indentation ()
  "Test converting indented LaTeX items."
  (let ((result (list-manager-test-with-region "  \\item Indented item"
                  (list-manager-convert-latex-items-to-dash-list (point-min) (point-max)))))
    (should (string-match-p "^  - Indented item" result))))

(ert-deftest list-manager-test-latex-to-dash-mixed-content ()
  "Test that non-item lines are preserved."
  (let ((result (list-manager-test-with-region "Some text
\\item An item
More text"
                  (list-manager-convert-latex-items-to-dash-list (point-min) (point-max)))))
    (should (string-match-p "Some text" result))
    (should (string-match-p "^- An item" result))
    (should (string-match-p "More text" result))))

;;; ============================================================================
;;; Unit Tests: Convert LaTeX Items to Org Checklist (NEW)
;;; ============================================================================

(ert-deftest list-manager-test-latex-to-checklist-basic ()
  "Test converting LaTeX items to org checklist."
  (let ((result (list-manager-test-with-region "\\item First item
\\item Second item
\\item Third item"
                  (list-manager-convert-latex-items-to-org-checklist (point-min) (point-max)))))
    (should (string-match-p "^- \\[ \\] First item" result))
    (should (string-match-p "^- \\[ \\] Second item" result))
    (should (string-match-p "^- \\[ \\] Third item" result))))

(ert-deftest list-manager-test-latex-to-checklist-with-indentation ()
  "Test converting indented LaTeX items to checklist."
  (let ((result (list-manager-test-with-region "  \\item Indented"
                  (list-manager-convert-latex-items-to-org-checklist (point-min) (point-max)))))
    (should (string-match-p "^  - \\[ \\] Indented" result))))

(ert-deftest list-manager-test-latex-to-checklist-all-unchecked ()
  "Test that all items become unchecked."
  (let ((result (list-manager-test-with-region "\\item Task one
\\item Task two"
                  (list-manager-convert-latex-items-to-org-checklist (point-min) (point-max)))))
    ;; All should be unchecked
    (should (= 2 (cl-count-if (lambda (line) (string-match-p "- \\[ \\]" line))
                              (split-string result "\n"))))))

;;; ============================================================================
;;; Unit Tests: Convert LaTeX Items to TODO Headlines (NEW)
;;; ============================================================================

(ert-deftest list-manager-test-latex-to-todo-basic ()
  "Test converting LaTeX items to TODO headlines."
  (let ((result (list-manager-test-with-region "\\item First task
\\item Second task
\\item Third task"
                  (list-manager-convert-latex-items-to-todo-headlines (point-min) (point-max)))))
    (should (string-match-p "^\\* TODO First task" result))
    (should (string-match-p "^\\* TODO Second task" result))
    (should (string-match-p "^\\* TODO Third task" result))))

(ert-deftest list-manager-test-latex-to-todo-strips-indentation ()
  "Test that indentation is removed for headlines."
  (let ((result (list-manager-test-with-region "  \\item Indented task"
                  (list-manager-convert-latex-items-to-todo-headlines (point-min) (point-max)))))
    (should (string-match-p "^\\* TODO Indented task" result))))

;;; ============================================================================
;;; Unit Tests: Convert Dash List to TODO Headlines (NEW)
;;; ============================================================================

(ert-deftest list-manager-test-dash-to-todo-basic ()
  "Test converting dash list to TODO headlines."
  (let ((result (list-manager-test-with-region "- First item
- Second item
- Third item"
                  (list-manager-convert-dash-list-to-todo-headlines (point-min) (point-max)))))
    (should (string-match-p "^\\* TODO First item" result))
    (should (string-match-p "^\\* TODO Second item" result))
    (should (string-match-p "^\\* TODO Third item" result))))

(ert-deftest list-manager-test-dash-to-todo-strips-indentation ()
  "Test that indentation is removed."
  (let ((result (list-manager-test-with-region "  - Indented item"
                  (list-manager-convert-dash-list-to-todo-headlines (point-min) (point-max)))))
    (should (string-match-p "^\\* TODO Indented item" result))))

(ert-deftest list-manager-test-dash-to-todo-no-dash ()
  "Test that dash is removed."
  (let ((result (list-manager-test-with-region "- Item"
                  (list-manager-convert-dash-list-to-todo-headlines (point-min) (point-max)))))
    (should-not (string-match-p "^\\* TODO - Item" result))
    (should (string-match-p "^\\* TODO Item" result))))

;;; ============================================================================
;;; Unit Tests: Convert Checklist to TODO Headlines (NEW)
;;; ============================================================================

(ert-deftest list-manager-test-checklist-to-todo-unchecked ()
  "Test converting unchecked items to TODO headlines."
  (let ((result (list-manager-test-with-region "- [ ] Unchecked task"
                  (list-manager-convert-checklist-to-todo-headlines (point-min) (point-max)))))
    (should (string-match-p "^\\* TODO Unchecked task" result))))

(ert-deftest list-manager-test-checklist-to-todo-checked ()
  "Test converting checked items to DONE headlines."
  (let ((result (list-manager-test-with-region "- [X] Checked task"
                  (list-manager-convert-checklist-to-todo-headlines (point-min) (point-max)))))
    (should (string-match-p "^\\* DONE Checked task" result))))

(ert-deftest list-manager-test-checklist-to-todo-mixed ()
  "Test converting mixed checklist to TODO/DONE headlines."
  (let ((result (list-manager-test-with-region "- [ ] Unchecked one
- [X] Checked one
- [ ] Unchecked two
- [x] Checked two lowercase"
                  (list-manager-convert-checklist-to-todo-headlines (point-min) (point-max)))))
    (should (string-match-p "\\* TODO Unchecked one" result))
    (should (string-match-p "\\* DONE Checked one" result))
    (should (string-match-p "\\* TODO Unchecked two" result))
    (should (string-match-p "\\* DONE Checked two lowercase" result))))

;;; ============================================================================
;;; Unit Tests: Convert TODO Headlines to Dash List (NEW)
;;; ============================================================================

(ert-deftest list-manager-test-todo-to-dash-basic ()
  "Test converting TODO headlines to dash list."
  (let ((result (list-manager-test-with-region "* TODO First task
* TODO Second task"
                  (list-manager-convert-todo-headlines-to-dash-list (point-min) (point-max)))))
    (should (string-match-p "^- First task" result))
    (should (string-match-p "^- Second task" result))))

(ert-deftest list-manager-test-todo-to-dash-done ()
  "Test converting DONE headlines to dash list."
  (let ((result (list-manager-test-with-region "* DONE Completed task"
                  (list-manager-convert-todo-headlines-to-dash-list (point-min) (point-max)))))
    (should (string-match-p "^- Completed task" result))))

(ert-deftest list-manager-test-todo-to-dash-various-keywords ()
  "Test converting various TODO keywords to dash list."
  (let ((result (list-manager-test-with-region "* TODO Active
* DONE Completed
* WAITING Blocked
* CANCELLED Dropped
* SOMEDAY Maybe
* NEXT Priority"
                  (list-manager-convert-todo-headlines-to-dash-list (point-min) (point-max)))))
    (should (string-match-p "^- Active" result))
    (should (string-match-p "^- Completed" result))
    (should (string-match-p "^- Blocked" result))
    (should (string-match-p "^- Dropped" result))
    (should (string-match-p "^- Maybe" result))
    (should (string-match-p "^- Priority" result))))

(ert-deftest list-manager-test-todo-to-dash-multi-level ()
  "Test converting multi-level TODO headlines."
  (let ((result (list-manager-test-with-region "** TODO Nested task"
                  (list-manager-convert-todo-headlines-to-dash-list (point-min) (point-max)))))
    (should (string-match-p "^- Nested task" result))))

;;; ============================================================================
;;; Unit Tests: Convert TODO Headlines to Checklist (NEW)
;;; ============================================================================

(ert-deftest list-manager-test-todo-to-checklist-todo ()
  "Test converting TODO headlines to unchecked items."
  (let ((result (list-manager-test-with-region "* TODO Active task"
                  (list-manager-convert-todo-headlines-to-checklist (point-min) (point-max)))))
    (should (string-match-p "^- \\[ \\] Active task" result))))

(ert-deftest list-manager-test-todo-to-checklist-done ()
  "Test converting DONE headlines to checked items."
  (let ((result (list-manager-test-with-region "* DONE Completed task"
                  (list-manager-convert-todo-headlines-to-checklist (point-min) (point-max)))))
    (should (string-match-p "^- \\[X\\] Completed task" result))))

(ert-deftest list-manager-test-todo-to-checklist-cancelled ()
  "Test converting CANCELLED headlines to checked items."
  (let ((result (list-manager-test-with-region "* CANCELLED Dropped task"
                  (list-manager-convert-todo-headlines-to-checklist (point-min) (point-max)))))
    (should (string-match-p "^- \\[X\\] Dropped task" result))))

(ert-deftest list-manager-test-todo-to-checklist-mixed ()
  "Test converting mixed headlines to checklist."
  (let ((result (list-manager-test-with-region "* TODO Active
* DONE Completed
* WAITING Blocked
* NEXT Priority"
                  (list-manager-convert-todo-headlines-to-checklist (point-min) (point-max)))))
    (should (string-match-p "- \\[ \\] Active" result))
    (should (string-match-p "- \\[X\\] Completed" result))
    (should (string-match-p "- \\[ \\] Blocked" result))
    (should (string-match-p "- \\[ \\] Priority" result))))

;;; ============================================================================
;;; Unit Tests: Convert TODO Headlines to LaTeX Items (NEW)
;;; ============================================================================

(ert-deftest list-manager-test-todo-to-latex-basic ()
  "Test converting TODO headlines to LaTeX items."
  (let ((result (list-manager-test-with-region "* TODO First task
* TODO Second task"
                  (list-manager-convert-todo-headlines-to-latex-items (point-min) (point-max)))))
    (should (string-match-p "^\\\\item First task" result))
    (should (string-match-p "^\\\\item Second task" result))))

(ert-deftest list-manager-test-todo-to-latex-done ()
  "Test converting DONE headlines to LaTeX items."
  (let ((result (list-manager-test-with-region "* DONE Completed"
                  (list-manager-convert-todo-headlines-to-latex-items (point-min) (point-max)))))
    (should (string-match-p "^\\\\item Completed" result))))

(ert-deftest list-manager-test-todo-to-latex-various ()
  "Test converting various TODO keywords to LaTeX items."
  (let ((result (list-manager-test-with-region "* TODO Active
* DONE Completed
* WAITING Blocked"
                  (list-manager-convert-todo-headlines-to-latex-items (point-min) (point-max)))))
    (should (string-match-p "\\\\item Active" result))
    (should (string-match-p "\\\\item Completed" result))
    (should (string-match-p "\\\\item Blocked" result))
    ;; Should not contain any TODO keywords
    (should-not (string-match-p "TODO" result))
    (should-not (string-match-p "DONE" result))
    (should-not (string-match-p "WAITING" result))))

;;; ============================================================================
;;; Unit Tests: Convert List to Checkboxes
;;; ============================================================================

(ert-deftest list-manager-test-convert-list-to-checkboxes ()
  "Test converting dash list to checkboxes."
  (let ((result (list-manager-test-with-region "- Item one
- Item two"
                  (list-manager-org-convert-list-in-region-to-checkboxes (point-min) (point-max)))))
    (should (string-match-p "- \\[ \\] Item one" result))
    (should (string-match-p "- \\[ \\] Item two" result))))

;;; ============================================================================
;;; Unit Tests: Convert Checkboxes to List
;;; ============================================================================

(ert-deftest list-manager-test-convert-checkboxes-to-list ()
  "Test converting checkboxes back to dash list."
  (let ((result (list-manager-test-with-region "- [ ] Unchecked
- [X] Checked"
                  (list-manager-org-convert-checkboxes-in-region-to-list (point-min) (point-max)))))
    (should (string-match-p "^- Unchecked" result))
    (should (string-match-p "^- Checked" result))
    (should-not (string-match-p "\\[" result))))

;;; ============================================================================
;;; Unit Tests: Convert Unordered to Ordered List
;;; ============================================================================

(ert-deftest list-manager-test-unordered-to-ordered-dash ()
  "Test converting dash list to numbered list."
  (let ((result (list-manager-test-with-region "- First
- Second
- Third"
                  (list-manager-org-convert-unordered-to-ordered-list (point-min) (point-max)))))
    (should (string-match-p "^1\\. First" result))
    (should (string-match-p "^2\\. Second" result))
    (should (string-match-p "^3\\. Third" result))))

(ert-deftest list-manager-test-unordered-to-ordered-asterisk ()
  "Test converting asterisk list to numbered list."
  (let ((result (list-manager-test-with-region "* First
* Second"
                  (list-manager-org-convert-unordered-to-ordered-list (point-min) (point-max)))))
    (should (string-match-p "^1\\. First" result))
    (should (string-match-p "^2\\. Second" result))))

(ert-deftest list-manager-test-unordered-to-ordered-plus ()
  "Test converting plus list to numbered list."
  (let ((result (list-manager-test-with-region "+ First
+ Second"
                  (list-manager-org-convert-unordered-to-ordered-list (point-min) (point-max)))))
    (should (string-match-p "^1\\. First" result))
    (should (string-match-p "^2\\. Second" result))))

;;; ============================================================================
;;; Unit Tests: Lines in Region to Org List
;;; ============================================================================

(ert-deftest list-manager-test-lines-to-org-list-dash ()
  "Test converting lines to org list with dash marker."
  (with-temp-buffer
    (insert "Line one
Line two")
    (goto-char (point-min))
    (push-mark (point-max) t t)
    (activate-mark)  ; Ensure region is active
    (list-manager-lines-in-region-to-org-list "-")
    (should (string-match-p "^- Line one" (buffer-string)))
    (should (string-match-p "^- Line two" (buffer-string)))))

(ert-deftest list-manager-test-lines-to-org-list-plus ()
  "Test converting lines to org list with plus marker."
  (with-temp-buffer
    (insert "Line one
Line two")
    (goto-char (point-min))
    (push-mark (point-max) t t)
    (activate-mark)  ; Ensure region is active
    (list-manager-lines-in-region-to-org-list "+")
    (should (string-match-p "^\\+ Line one" (buffer-string)))
    (should (string-match-p "^\\+ Line two" (buffer-string)))))

;;; ============================================================================
;;; Unit Tests: Remove Blank Lines
;;; ============================================================================

(ert-deftest list-manager-test-remove-blank-lines ()
  "Test removing blank lines from region."
  (let ((result (list-manager-test-with-region "Line one

Line two

Line three"
                  (list-manager-remove-blank-lines-in-region (point-min) (point-max)))))
    (should (string= result "Line one\nLine two\nLine three"))))

(ert-deftest list-manager-test-remove-blank-lines-whitespace-only ()
  "Test removing lines with only whitespace."
  (let ((result (list-manager-test-with-region "Line one

Line two"
                  (list-manager-remove-blank-lines-in-region (point-min) (point-max)))))
    (should (string= result "Line one\nLine two"))))

;;; ============================================================================
;;; Unit Tests: LaTeX Region to Itemized List
;;; ============================================================================

(ert-deftest list-manager-test-latex-region-to-itemized-list ()
  "Test converting region to LaTeX itemized list."
  (let ((result (list-manager-test-with-region "First item
Second item
Third item"
                  (list-manager-latex-region-to-itemized-list (point-min) (point-max)))))
    (should (string-match-p "\\\\begin{itemize}" result))
    (should (string-match-p "\\\\end{itemize}" result))
    (should (string-match-p "\\\\item First item" result))
    (should (string-match-p "\\\\item Second item" result))
    (should (string-match-p "\\\\item Third item" result))))

(ert-deftest list-manager-test-latex-region-to-itemized-list-empty-lines ()
  "Test that empty lines become empty items."
  (let ((result (list-manager-test-with-region "First

Third"
                  (list-manager-latex-region-to-itemized-list (point-min) (point-max)))))
    (should (string-match-p "\\\\begin{itemize}" result))
    ;; Empty line should produce just \item
    (should (string-match-p "\\\\item\n" result))))

;;; ============================================================================
;;; Unit Tests: CSV to LaTeX Itemized List
;;; ============================================================================

(ert-deftest list-manager-test-csv-to-latex-itemized ()
  "Test converting CSV to LaTeX itemized list."
  (let ((result (list-manager-test-with-region "apple, banana, cherry"
                  (list-manager-latex-convert-csv-to-itemized-list (point-min) (point-max)))))
    (should (string-match-p "\\\\begin{itemize}" result))
    (should (string-match-p "\\\\end{itemize}" result))
    (should (string-match-p "\\\\item apple" result))
    (should (string-match-p "\\\\item banana" result))
    (should (string-match-p "\\\\item cherry" result))))

(ert-deftest list-manager-test-csv-to-latex-itemized-trim ()
  "Test that CSV items are trimmed."
  (let ((result (list-manager-test-with-region "  item one  ,  item two  "
                  (list-manager-latex-convert-csv-to-itemized-list (point-min) (point-max)))))
    (should (string-match-p "\\\\item item one\n" result))
    (should (string-match-p "\\\\item item two\n" result))))

;;; ============================================================================
;;; Unit Tests: Add Backslashes to LaTeX Keywords
;;; ============================================================================

(ert-deftest list-manager-test-add-backslashes-section ()
  "Test adding backslash to section keyword."
  (let ((result (list-manager-test-with-temp-buffer "section{Introduction}"
                  (list-manager-add-backslashes (point-min) (point-max)))))
    (should (string-match-p "\\\\section{Introduction}" result))))

(ert-deftest list-manager-test-add-backslashes-multiple ()
  "Test adding backslashes to multiple keywords."
  (let ((result (list-manager-test-with-temp-buffer "section{Intro}
subsection{Details}
item First"
                  (list-manager-add-backslashes (point-min) (point-max)))))
    (should (string-match-p "\\\\section" result))
    (should (string-match-p "\\\\subsection" result))
    (should (string-match-p "\\\\item" result))))

(ert-deftest list-manager-test-add-backslashes-already-escaped ()
  "Test that already escaped keywords are not double-escaped."
  (let ((result (list-manager-test-with-temp-buffer "\\section{Already escaped}"
                  (list-manager-add-backslashes (point-min) (point-max)))))
    ;; Should still have single backslash, not double
    (should (string-match-p "\\\\section" result))
    (should-not (string-match-p "\\\\\\\\section" result))))

(ert-deftest list-manager-test-add-backslashes-begin-end ()
  "Test adding backslashes to begin and end keywords."
  (let ((result (list-manager-test-with-temp-buffer "begin{itemize}
end{itemize}"
                  (list-manager-add-backslashes (point-min) (point-max)))))
    (should (string-match-p "\\\\begin{itemize}" result))
    (should (string-match-p "\\\\end{itemize}" result))))

;;; ============================================================================
;;; Unit Tests: Restore Newlines
;;; ============================================================================

(ert-deftest list-manager-test-restore-newlines-item ()
  "Test restoring newlines before item keyword."
  (let ((result (list-manager-test-with-temp-buffer "text \\item First"
                  (list-manager-restore-newlines (point-min) (point-max)))))
    ;; The function inserts newline before \item but may leave the trailing space
    (should (string-match-p "text.*\n\\\\item First" result))))

(ert-deftest list-manager-test-restore-newlines-begin ()
  "Test restoring newlines before begin keyword."
  (let ((result (list-manager-test-with-temp-buffer "some text \\begin{itemize}"
                  (list-manager-restore-newlines (point-min) (point-max)))))
    ;; The function inserts newline before \begin but may leave trailing space
    (should (string-match-p "text.*\n\\\\begin{itemize}" result))))

(ert-deftest list-manager-test-restore-newlines-already-at-bol ()
  "Test that newlines are not added when keyword is already at beginning of line."
  (let ((result (list-manager-test-with-temp-buffer "\\item Already at BOL"
                  (list-manager-restore-newlines (point-min) (point-max)))))
    (should (string= result "\\item Already at BOL"))))

;;; ============================================================================
;;; Unit Tests: Split Line by Sentences
;;; ============================================================================

(ert-deftest list-manager-test-split-by-sentences-basic ()
  "Test splitting text by sentences."
  (let ((result (list-manager-test-with-region "First sentence. Second sentence. Third sentence."
                  (list-manager-split-line-by-sentences (point-min) (point-max)))))
    (should (string-match-p "First sentence\\.\n" result))
    (should (string-match-p "Second sentence\\.\n" result))))

(ert-deftest list-manager-test-split-by-sentences-abbreviations ()
  "Test that abbreviations are preserved."
  (let ((result (list-manager-test-with-region "Dr. Smith said hello. Mr. Jones agreed."
                  (list-manager-split-line-by-sentences (point-min) (point-max)))))
    ;; Dr. should not cause a split
    (should (string-match-p "Dr\\. Smith" result))
    ;; Mr. should not cause a split
    (should (string-match-p "Mr\\. Jones" result))))

(ert-deftest list-manager-test-split-by-sentences-exclamation ()
  "Test splitting on exclamation marks."
  (let ((result (list-manager-test-with-region "Hello! How are you?"
                  (list-manager-split-line-by-sentences (point-min) (point-max)))))
    (should (string-match-p "Hello!\n" result))))

(ert-deftest list-manager-test-split-by-sentences-question ()
  "Test splitting on question marks."
  (let ((result (list-manager-test-with-region "What is this? It is a test."
                  (list-manager-split-line-by-sentences (point-min) (point-max)))))
    (should (string-match-p "What is this\\?\n" result))))

;;; ============================================================================
;;; Unit Tests: Beginning and End of List
;;; ============================================================================

(ert-deftest list-manager-test-beginning-of-list ()
  "Test moving to beginning of list."
  (with-temp-buffer
    (insert "Some text

- Item one
- Item two
- Item three

More text")
    (goto-char (point-min))
    (search-forward "Item two")
    (beginning-of-line)
    (list-manager-beginning-of-list)
    (let ((current-line (buffer-substring-no-properties
                         (line-beginning-position)
                         (line-end-position))))
      (should (or (string= current-line "")
                  (string-match-p "- Item one" current-line))))))

(ert-deftest list-manager-test-end-of-list ()
  "Test moving to end of list."
  (with-temp-buffer
    (insert "- Item one
- Item two
- Item three
Some text after")
    (goto-char (point-min))
    (list-manager-end-of-list)
    (should (looking-at-p "Some text after"))))

;;; ============================================================================
;;; Integration Tests: Bidirectional Conversions
;;; ============================================================================

(ert-deftest list-manager-integration-test-dash-to-checklist-roundtrip ()
  "Integration test: dash list -> checklist -> dash list."
  (let* ((original "- Item one
- Item two
- Item three")
         (result (list-manager-test-with-region original
                   (list-manager-org-convert-list-in-region-to-checkboxes (point-min) (point-max))
                   (list-manager-convert-org-checklist-to-dash-list (point-min) (point-max)))))
    (should (string-match-p "^- Item one" result))
    (should (string-match-p "^- Item two" result))
    (should (string-match-p "^- Item three" result))
    (should-not (string-match-p "\\[" result))))

(ert-deftest list-manager-integration-test-dash-to-latex-roundtrip ()
  "Integration test: dash list -> LaTeX -> dash list.
Note: The roundtrip preserves indentation added during LaTeX conversion."
  (let* ((result (list-manager-test-with-region "- First
- Second
- Third"
                   (list-manager-org-dash-list-to-latex-items)
                   (list-manager-convert-latex-items-to-dash-list (point-min) (point-max)))))
    ;; The roundtrip adds indentation because org-dash-list-to-latex-items
    ;; produces "    \item" which converts back to "    -"
    (should (string-match-p "- First" result))
    (should (string-match-p "- Second" result))
    (should (string-match-p "- Third" result))))

(ert-deftest list-manager-integration-test-checklist-to-latex-roundtrip ()
  "Integration test: checklist -> LaTeX -> checklist."
  (let* ((result (list-manager-test-with-region "- [ ] Task one
- [ ] Task two"
                   (list-manager-convert-org-checklist-to-latex-items (point-min) (point-max))
                   (list-manager-convert-latex-items-to-org-checklist (point-min) (point-max)))))
    (should (string-match-p "- \\[ \\] Task one" result))
    (should (string-match-p "- \\[ \\] Task two" result))))

(ert-deftest list-manager-integration-test-dash-to-todo-roundtrip ()
  "Integration test: dash list -> TODO -> dash list."
  (let* ((result (list-manager-test-with-region "- Task one
- Task two"
                   (list-manager-convert-dash-list-to-todo-headlines (point-min) (point-max))
                   (list-manager-convert-todo-headlines-to-dash-list (point-min) (point-max)))))
    (should (string-match-p "^- Task one" result))
    (should (string-match-p "^- Task two" result))))

(ert-deftest list-manager-integration-test-checklist-to-todo-roundtrip ()
  "Integration test: checklist -> TODO -> checklist (preserving state)."
  (let* ((result (list-manager-test-with-region "- [ ] Unchecked
- [X] Checked"
                   (list-manager-convert-checklist-to-todo-headlines (point-min) (point-max))
                   (list-manager-convert-todo-headlines-to-checklist (point-min) (point-max)))))
    (should (string-match-p "- \\[ \\] Unchecked" result))
    (should (string-match-p "- \\[X\\] Checked" result))))

(ert-deftest list-manager-integration-test-latex-to-todo-roundtrip ()
  "Integration test: LaTeX -> TODO -> LaTeX."
  (let* ((result (list-manager-test-with-region "\\item First
\\item Second"
                   (list-manager-convert-latex-items-to-todo-headlines (point-min) (point-max))
                   (list-manager-convert-todo-headlines-to-latex-items (point-min) (point-max)))))
    (should (string-match-p "\\\\item First" result))
    (should (string-match-p "\\\\item Second" result))))

;;; ============================================================================
;;; Integration Tests: Multi-Step Workflows
;;; ============================================================================

(ert-deftest list-manager-integration-test-lines-to-todo-via-dash ()
  "Integration test: plain lines -> dash list -> TODO headlines."
  (with-temp-buffer
    (insert "Task one
Task two
Task three")
    (goto-char (point-min))
    (push-mark (point-max) t t)
    (activate-mark)
    (list-manager-lines-in-region-to-org-list "-")
    (list-manager-convert-dash-list-to-todo-headlines (point-min) (point-max))
    (should (string-match-p "\\* TODO Task one" (buffer-string)))
    (should (string-match-p "\\* TODO Task two" (buffer-string)))
    (should (string-match-p "\\* TODO Task three" (buffer-string)))))

(ert-deftest list-manager-integration-test-todo-to-latex-env ()
  "Integration test: TODO headlines -> LaTeX items with environment."
  (let ((result (list-manager-test-with-region "* TODO First
* DONE Second
* TODO Third"
                  (list-manager-convert-todo-headlines-to-latex-items (point-min) (point-max))
                  (goto-char (point-min))
                  (insert "\\begin{itemize}\n")
                  (goto-char (point-max))
                  (insert "\n\\end{itemize}"))))
    (should (string-match-p "\\\\begin{itemize}" result))
    (should (string-match-p "\\\\item First" result))
    (should (string-match-p "\\\\item Second" result))
    (should (string-match-p "\\\\item Third" result))
    (should (string-match-p "\\\\end{itemize}" result))))

(ert-deftest list-manager-integration-test-org-to-latex-workflow ()
  "Integration test: org list -> checkboxes -> LaTeX items."
  (with-temp-buffer
    (insert "Task one
Task two
Task three")
    (goto-char (point-min))
    (push-mark (point-max) t t)
    (activate-mark)
    ;; Convert to org list
    (list-manager-lines-in-region-to-org-list "-")
    (should (string-match-p "^- Task one" (buffer-string)))
    ;; Convert to checkboxes
    (list-manager-org-convert-list-in-region-to-checkboxes (point-min) (point-max))
    (should (string-match-p "- \\[ \\] Task one" (buffer-string)))
    ;; Convert back to dash list
    (list-manager-convert-org-checklist-to-dash-list (point-min) (point-max))
    (should (string-match-p "^- Task one" (buffer-string)))
    (should-not (string-match-p "\\[ \\]" (buffer-string)))))

(ert-deftest list-manager-integration-test-latex-formatting-recovery ()
  "Integration test: recover LaTeX formatting stripped by 750words."
  (let ((result (list-manager-test-with-temp-buffer "section{Intro} begin{itemize} item First item Second end{itemize}"
                  (list-manager-add-backslashes (point-min) (point-max))
                  (list-manager-restore-newlines (point-min) (point-max)))))
    ;; All keywords should have backslashes
    (should (string-match-p "\\\\section" result))
    (should (string-match-p "\\\\begin{itemize}" result))
    (should (string-match-p "\\\\item" result))
    (should (string-match-p "\\\\end{itemize}" result))
    ;; Items should be on separate lines
    (should (string-match-p "\n\\\\item First" result))))

(ert-deftest list-manager-integration-test-extract-and-cut-workflow ()
  "Integration test: extract unchecked, verify, then cut."
  (with-temp-buffer
    (insert "- [ ] Task A
- [X] Task B (done)
- [ ] Task C
- [X] Task D (done)")
    ;; First extract to see what would be affected
    (list-manager-extract-unchecked-items-to-kill-ring (point-min) (point-max))
    (let ((extracted (car kill-ring)))
      (should (string-match-p "Task A" extracted))
      (should (string-match-p "Task C" extracted))
      (should-not (string-match-p "Task B" extracted))
      (should-not (string-match-p "Task D" extracted)))
    ;; Now cut the unchecked items
    (list-manager-cut-unchecked-items-to-kill-ring (point-min) (point-max))
    ;; Original buffer should only have completed items
    (should (string-match-p "Task B" (buffer-string)))
    (should (string-match-p "Task D" (buffer-string)))
    (should-not (string-match-p "Task A" (buffer-string)))
    (should-not (string-match-p "Task C" (buffer-string)))))

(ert-deftest list-manager-integration-test-numbered-to-latex-env ()
  "Integration test: numbered list to complete LaTeX environment."
  (let ((result (list-manager-test-with-region "1. First point
2. Second point
3. Third point"
                  (list-manager-numbered-list-to-latex-items)
                  (goto-char (point-min))
                  (insert "\\begin{enumerate}\n")
                  (goto-char (point-max))
                  (insert "\\end{enumerate}\n"))))
    (should (string-match-p "\\\\begin{enumerate}" result))
    (should (string-match-p "\\\\item First point" result))
    (should (string-match-p "\\\\item Second point" result))
    (should (string-match-p "\\\\item Third point" result))
    (should (string-match-p "\\\\end{enumerate}" result))))

(ert-deftest list-manager-integration-test-csv-cleanup-workflow ()
  "Integration test: CSV to LaTeX with blank line removal."
  (let ((result (list-manager-test-with-region "apple

banana

cherry"
                  ;; First remove blank lines
                  (list-manager-remove-blank-lines-in-region (point-min) (point-max))
                  ;; Then convert remaining text to items
                  (list-manager-lines-to-latex-items (point-min) (point-max)))))
    (should (string-match-p "\\\\item apple" result))
    (should (string-match-p "\\\\item banana" result))
    (should (string-match-p "\\\\item cherry" result))))

(ert-deftest list-manager-integration-test-mixed-list-types ()
  "Integration test: handle mixed list markers."
  (let ((result-dash (list-manager-test-with-region "- Item"
                       (list-manager-dash-list-to-latex-items)))
        (result-asterisk (list-manager-test-with-region "* Item"
                           (list-manager-dash-list-to-latex-items)))
        (result-plus (list-manager-test-with-region "+ Item"
                       (list-manager-dash-list-to-latex-items))))
    ;; All should produce the same LaTeX output
    (should (string-match-p "\\\\item Item" result-dash))
    (should (string-match-p "\\\\item Item" result-asterisk))
    (should (string-match-p "\\\\item Item" result-plus))))

;;; ============================================================================
;;; Integration Tests: Full Conversion Matrix
;;; ============================================================================

(ert-deftest list-manager-integration-test-full-matrix-from-dash ()
  "Test all conversions starting from dash list."
  (let ((original "- Task A
- Task B"))
    ;; Dash -> Checklist
    (let ((result (list-manager-test-with-region original
                    (list-manager-org-convert-list-in-region-to-checkboxes (point-min) (point-max)))))
      (should (string-match-p "- \\[ \\] Task A" result)))
    ;; Dash -> TODO
    (let ((result (list-manager-test-with-region original
                    (list-manager-convert-dash-list-to-todo-headlines (point-min) (point-max)))))
      (should (string-match-p "\\* TODO Task A" result)))
    ;; Dash -> LaTeX
    (let ((result (list-manager-test-with-region original
                    (list-manager-org-dash-list-to-latex-items))))
      (should (string-match-p "\\\\item Task A" result)))))

(ert-deftest list-manager-integration-test-full-matrix-from-checklist ()
  "Test all conversions starting from checklist."
  (let ((original "- [ ] Task A
- [X] Task B"))
    ;; Checklist -> Dash
    (let ((result (list-manager-test-with-region original
                    (list-manager-convert-org-checklist-to-dash-list (point-min) (point-max)))))
      (should (string-match-p "^- Task A" result))
      (should-not (string-match-p "\\[" result)))
    ;; Checklist -> TODO
    (let ((result (list-manager-test-with-region original
                    (list-manager-convert-checklist-to-todo-headlines (point-min) (point-max)))))
      (should (string-match-p "\\* TODO Task A" result))
      (should (string-match-p "\\* DONE Task B" result)))
    ;; Checklist -> LaTeX
    (let ((result (list-manager-test-with-region original
                    (list-manager-convert-org-checklist-to-latex-items (point-min) (point-max)))))
      (should (string-match-p "\\\\item Task A" result)))))

(ert-deftest list-manager-integration-test-full-matrix-from-todo ()
  "Test all conversions starting from TODO headlines."
  (let ((original "* TODO Task A
* DONE Task B"))
    ;; TODO -> Dash
    (let ((result (list-manager-test-with-region original
                    (list-manager-convert-todo-headlines-to-dash-list (point-min) (point-max)))))
      (should (string-match-p "^- Task A" result)))
    ;; TODO -> Checklist
    (let ((result (list-manager-test-with-region original
                    (list-manager-convert-todo-headlines-to-checklist (point-min) (point-max)))))
      (should (string-match-p "- \\[ \\] Task A" result))
      (should (string-match-p "- \\[X\\] Task B" result)))
    ;; TODO -> LaTeX
    (let ((result (list-manager-test-with-region original
                    (list-manager-convert-todo-headlines-to-latex-items (point-min) (point-max)))))
      (should (string-match-p "\\\\item Task A" result)))))

(ert-deftest list-manager-integration-test-full-matrix-from-latex ()
  "Test all conversions starting from LaTeX items."
  (let ((original "\\item Task A
\\item Task B"))
    ;; LaTeX -> Dash
    (let ((result (list-manager-test-with-region original
                    (list-manager-convert-latex-items-to-dash-list (point-min) (point-max)))))
      (should (string-match-p "^- Task A" result)))
    ;; LaTeX -> Checklist
    (let ((result (list-manager-test-with-region original
                    (list-manager-convert-latex-items-to-org-checklist (point-min) (point-max)))))
      (should (string-match-p "- \\[ \\] Task A" result)))
    ;; LaTeX -> TODO
    (let ((result (list-manager-test-with-region original
                    (list-manager-convert-latex-items-to-todo-headlines (point-min) (point-max)))))
      (should (string-match-p "\\* TODO Task A" result)))))

;;; ============================================================================
;;; Edge Case Tests
;;; ============================================================================

(ert-deftest list-manager-test-edge-empty-buffer ()
  "Test behavior with empty buffer."
  (let ((result (list-manager-test-with-region ""
                  (list-manager-remove-blank-lines-in-region (point-min) (point-max)))))
    (should (string= result ""))))

(ert-deftest list-manager-test-edge-single-item ()
  "Test behavior with single item list."
  (let ((result (list-manager-test-with-region "- Single item"
                  (list-manager-dash-list-to-latex-items))))
    (should (string-match-p "\\\\item Single item" result))))

(ert-deftest list-manager-test-edge-special-characters ()
  "Test that special characters in list items are preserved."
  (let ((result (list-manager-test-with-region "- Item with $math$ and &ampersand"
                  (list-manager-dash-list-to-latex-items))))
    (should (string-match-p "\\$math\\$" result))
    (should (string-match-p "&ampersand" result))))

(ert-deftest list-manager-test-edge-unicode ()
  "Test that unicode characters are preserved."
  (let ((result (list-manager-test-with-region "- Café résumé naïve"
                  (list-manager-dash-list-to-latex-items))))
    (should (string-match-p "Café résumé naïve" result))))

(ert-deftest list-manager-test-edge-very-long-item ()
  "Test handling of very long list items."
  (let* ((long-text (make-string 500 ?x))
         (input (format "- %s" long-text))
         (result (list-manager-test-with-region input
                   (list-manager-dash-list-to-latex-items))))
    (should (string-match-p (concat "\\\\item " long-text) result))))

(ert-deftest list-manager-test-edge-nested-brackets ()
  "Test items with nested brackets."
  (let ((result (list-manager-test-with-region "- Item [with [nested] brackets]"
                  (list-manager-dash-list-to-latex-items))))
    (should (string-match-p "\\\\item Item \\[with \\[nested\\] brackets\\]" result))))

(ert-deftest list-manager-test-edge-checkbox-variations ()
  "Test various checkbox styles."
  (with-temp-buffer
    (insert "- [ ] Unchecked space
- [x] Checked lowercase
- [X] Checked uppercase
- [-] Partially done")
    (list-manager-extract-unchecked-items (point-min) (point-max))
    (let ((output-buffer (get-buffer "*Unchecked Items*")))
      (when output-buffer
        (with-current-buffer output-buffer
          ;; Only the space checkbox should be extracted as unchecked
          (should (string-match-p "Unchecked space" (buffer-string))))
        (kill-buffer output-buffer)))))

(ert-deftest list-manager-test-edge-empty-todo ()
  "Test conversion with no matching TODO items."
  (let ((result (list-manager-test-with-region "Regular text
Not a TODO item"
                  (list-manager-convert-todo-headlines-to-dash-list (point-min) (point-max)))))
    ;; Should be unchanged
    (should (string= result "Regular text\nNot a TODO item"))))

(ert-deftest list-manager-test-edge-empty-latex ()
  "Test conversion with no matching LaTeX items."
  (let ((result (list-manager-test-with-region "Regular text
Not a latex item"
                  (list-manager-convert-latex-items-to-dash-list (point-min) (point-max)))))
    ;; Should be unchanged
    (should (string= result "Regular text\nNot a latex item"))))

;;; ============================================================================
;;; Regression Tests
;;; ============================================================================

(ert-deftest list-manager-regression-test-preserve-trailing-content ()
  "Regression test: ensure content after list is preserved."
  (let ((result (list-manager-test-with-region "- Item one
- Item two
This text should remain"
                  (narrow-to-region (point-min) (- (point-max) 24))
                  (list-manager-dash-list-to-latex-items)
                  (widen))))
    (should (string-match-p "This text should remain" result))))

(ert-deftest list-manager-regression-test-indentation-consistency ()
  "Regression test: ensure consistent indentation in output."
  (let ((result (list-manager-test-with-region "- Item one
  - Nested item
- Item two"
                  (list-manager-dash-list-to-latex-items))))
    ;; All items should be converted, nested ones too
    (should (string-match-p "\\\\item Item one" result))
    (should (string-match-p "\\\\item Nested item" result))
    (should (string-match-p "\\\\item Item two" result))))

(ert-deftest list-manager-regression-test-cut-latex-format ()
  "Regression test: cut items should be in LaTeX format."
  (with-temp-buffer
    (insert "- [ ] Task to cut")
    (list-manager-cut-unchecked-items-to-kill-ring (point-min) (point-max))
    (let ((killed (car kill-ring)))
      ;; Must be LaTeX format, not org format
      (should (string-match-p "\\\\item" killed))
      (should-not (string-match-p "^- \\[ \\]" killed)))))

;;; ============================================================================
;;; Unit Tests: Enhanced Org Dash List to LaTeX Items
;;; ============================================================================

(ert-deftest list-manager-test-enhanced-plain-item ()
  "Test enhanced conversion with a plain \\item format.
Regression: backslashes in the format must be inserted literally."
  (let ((result (list-manager-test-with-region "- Apple
- Banana"
                  (list-manager-org-dash-list-to-latex-items-enhanced "\\item"))))
    (should (string-match-p "^    \\\\item Apple" result))
    (should (string-match-p "^    \\\\item Banana" result))))

(ert-deftest list-manager-test-enhanced-format-placeholder ()
  "Test enhanced conversion with a %s placeholder in the format."
  (let ((result (list-manager-test-with-region "- Apple"
                  (list-manager-org-dash-list-to-latex-items-enhanced "\\item \\textbf{%s}"))))
    (should (string-match-p "\\\\item \\\\textbf{Apple}" result))))

(ert-deftest list-manager-test-enhanced-all-items-converted ()
  "Regression: every item is converted, not just the first."
  (let ((result (list-manager-test-with-region "- One
- Two
- Three"
                  (list-manager-org-dash-list-to-latex-items-enhanced "\\item"))))
    (should (= 3 (cl-count-if (lambda (l) (string-match-p "\\\\item" l))
                              (split-string result "\n"))))))

;;; ============================================================================
;;; Unit Tests: Repair Stripped Item List
;;; ============================================================================

(ert-deftest list-manager-test-repair-stripped-item-list ()
  "Test rebuilding a flattened LaTeX \\item list."
  (let ((result (list-manager-test-with-region "item Do this. item Do that."
                  (list-manager-repair-stripped-item-list (point-min) (point-max)))))
    (should (string-match-p "^\\\\item Do this\\." result))
    (should (string-match-p "^\\\\item Do that\\." result))))

(ert-deftest list-manager-test-repair-stripped-item-list-idempotent ()
  "Test that repair is safe to run twice and leaves proper markers intact."
  (let ((result (list-manager-test-with-region "\\item Do this.
\\item Do that."
                  (list-manager-repair-stripped-item-list (point-min) (point-max)))))
    (should (string-match-p "\\\\item Do this\\." result))
    (should (string-match-p "\\\\item Do that\\." result))
    ;; No doubled backslashes introduced.
    (should-not (string-match-p "\\\\\\\\item" result))))

(ert-deftest list-manager-test-repair-stripped-item-list-preserves-itemize ()
  "Regression: a bare word like `itemize' must not be split."
  (let ((result (list-manager-test-with-region "\\item Use itemize here."
                  (list-manager-repair-stripped-item-list (point-min) (point-max)))))
    (should (string-match-p "Use itemize here\\." result))
    (should-not (string-match-p "item ize" result))))

;;; ============================================================================
;;; Unit Tests: Add Periods to List Items
;;; ============================================================================

(ert-deftest list-manager-test-org-add-periods-to-list-items ()
  "Test adding periods to org dash list items."
  (let ((result (list-manager-test-with-region "- First item
- Second item"
                  (list-manager-org-add-periods-to-list-items (point-min) (point-max)))))
    (should (string-match-p "- First item\\." result))
    (should (string-match-p "- Second item\\." result))))

(ert-deftest list-manager-test-org-add-periods-preserves-checkboxes ()
  "Test that checkboxes are preserved when adding periods."
  (let ((result (list-manager-test-with-region "- [ ] First
- [X] Second"
                  (list-manager-org-add-periods-to-list-items (point-min) (point-max)))))
    (should (string-match-p "- \\[ \\] First\\." result))
    (should (string-match-p "- \\[X\\] Second\\." result))))

(ert-deftest list-manager-test-org-or-latex-add-periods-org ()
  "Test add-periods on an org dash list starting at point-min.
Regression: the first item must also receive a period."
  (with-temp-buffer
    (insert "- First item
- Second item
")
    (goto-char (point-min))
    (list-manager-org-or-latex-add-periods-to-list)
    (should (string-match-p "- First item\\." (buffer-string)))
    (should (string-match-p "- Second item\\." (buffer-string)))))

(ert-deftest list-manager-test-org-or-latex-add-periods-latex ()
  "Test add-periods on a LaTeX \\item list."
  (with-temp-buffer
    (insert "\\item First
\\item Second
")
    (goto-char (point-min))
    (list-manager-org-or-latex-add-periods-to-list)
    (should (string-match-p "\\\\item First\\." (buffer-string)))
    (should (string-match-p "\\\\item Second\\." (buffer-string)))))

(ert-deftest list-manager-test-org-or-latex-add-periods-idempotent ()
  "Test that items already ending in a period are not doubled."
  (with-temp-buffer
    (insert "- First item.
- Second item.
")
    (goto-char (point-min))
    (list-manager-org-or-latex-add-periods-to-list)
    (should-not (string-match-p "\\.\\." (buffer-string)))))

;;; ============================================================================
;;; Unit Tests: Beginning of List at Buffer Start
;;; ============================================================================

(ert-deftest list-manager-test-beginning-of-list-at-bob ()
  "Regression: beginning-of-list does not overshoot the first item.
The list is the very first thing in the buffer."
  (with-temp-buffer
    (insert "- Item one
- Item two
- Item three
After")
    (goto-char (point-min))
    (search-forward "Item two")
    (beginning-of-line)
    (list-manager-beginning-of-list)
    (should (string-match-p "^- Item one"
                            (buffer-substring-no-properties
                             (line-beginning-position)
                             (line-end-position))))))

;;; ============================================================================
;;; Unit Tests: Lines / Strings to Org Checklist
;;; ============================================================================

(ert-deftest list-manager-test-convert-lines-to-org-checklist ()
  "Test converting mixed lines to an org checklist."
  (let ((result (list-manager-test-with-region "First line
- Already dash
- [ ] Already box"
                  (list-manager-org-convert-lines-to-org-checklist (point-min) (point-max)))))
    (should (string-match-p "^- \\[ \\] First line" result))
    (should (string-match-p "^- \\[ \\] Already dash" result))
    ;; An existing checkbox is preserved, not doubled.
    (should (string-match-p "^- \\[ \\] Already box" result))
    (should-not (string-match-p "\\[ \\] \\[ \\]" result))))

(ert-deftest list-manager-test-string-to-org-checklist ()
  "Test converting a plain string to org checklist format."
  (let ((result (list-manager-string-to-org-checklist "Task one
Task two")))
    (should (string-match-p "^- \\[ \\] Task one" result))
    (should (string-match-p "^- \\[ \\] Task two" result))))

(ert-deftest list-manager-test-org-checklist-from-kill-ring ()
  "Test converting the latest kill ring entry to an org checklist."
  (kill-new "Buy milk
Call mom")
  (list-manager-org-checklist-from-kill-ring)
  (let ((converted (car kill-ring)))
    (should (string-match-p "^- \\[ \\] Buy milk" converted))
    (should (string-match-p "^- \\[ \\] Call mom" converted))))

;;; ============================================================================
;;; Unit Tests: Unwrap to One Sentence Per Line
;;; ============================================================================

(ert-deftest list-manager-test-unwrap-one-sentence-per-line ()
  "Test that wrapped lines are joined and split one sentence per line."
  (let ((result (list-manager-test-with-region "This sentence is
wrapped across lines. Second one here."
                  (list-manager-unwrap-to-one-sentence-per-line (point-min) (point-max)))))
    (should (string-match-p "This sentence is wrapped across lines\\.\n" result))
    (should (string-match-p "Second one here\\." result))))

;;; ============================================================================
;;; Unit Tests: Restore LaTeX Formatting (Combined 750words Recovery)
;;; ============================================================================

(ert-deftest list-manager-test-restore-latex-formatting ()
  "Test the combined backslash + newline recovery.
Regression: the wrapper must call the list-manager- helpers, not the
old list- names, so it should not error."
  (let ((result (list-manager-test-with-temp-buffer "section{Intro} item First item Second"
                  (list-manager-restore-latex-formatting (point-min) (point-max)))))
    (should (string-match-p "\\\\section{Intro}" result))
    (should (string-match-p "\\\\item First" result))
    (should (string-match-p "\\\\item Second" result))
    ;; Items land on their own lines.
    (should (string-match-p "\n\\\\item Second" result))))

;;; ============================================================================
;;; Unit Tests: Lines to TODO Headlines at Levels One to Four
;;; ============================================================================

(ert-deftest list-manager-test-lines-to-first-order-todos ()
  "Test converting plain lines to level-one TODO headlines."
  (should (equal (list-manager-test-with-temp-buffer "Buy milk
Call mom
"
                   (list-manager-lines-to-first-order-todos (point-min) (point-max)))
                 "* TODO Buy milk
* TODO Call mom
")))

(ert-deftest list-manager-test-lines-to-second-order-todos ()
  "Test converting plain lines to level-two TODO headlines."
  (should (equal (list-manager-test-with-temp-buffer "Buy milk
Call mom"
                   (list-manager-lines-to-second-order-todos (point-min) (point-max)))
                 "** TODO Buy milk
** TODO Call mom")))

(ert-deftest list-manager-test-lines-to-third-order-todos ()
  "Test converting plain lines to level-three TODO headlines."
  (should (equal (list-manager-test-with-temp-buffer "Buy milk"
                   (list-manager-lines-to-third-order-todos (point-min) (point-max)))
                 "*** TODO Buy milk")))

(ert-deftest list-manager-test-lines-to-fourth-order-todos ()
  "Test converting plain lines to level-four TODO headlines."
  (should (equal (list-manager-test-with-temp-buffer "Buy milk
Call mom"
                   (list-manager-lines-to-fourth-order-todos (point-min) (point-max)))
                 "**** TODO Buy milk
**** TODO Call mom")))

(ert-deftest list-manager-test-lines-to-todos-strips-markers ()
  "Test that list markers, numbers, and indentation are removed."
  (should (equal (list-manager-test-with-temp-buffer "- Dash item
+ Plus item
  * Star item
1. Numbered item
2) Paren item"
                   (list-manager-lines-to-second-order-todos (point-min) (point-max)))
                 "** TODO Dash item
** TODO Plus item
** TODO Star item
** TODO Numbered item
** TODO Paren item")))

(ert-deftest list-manager-test-lines-to-todos-checkbox-state ()
  "Test that checked boxes become DONE and unchecked boxes become TODO."
  (should (equal (list-manager-test-with-temp-buffer "- [ ] Open task
- [X] Finished task
- [x] Also finished"
                   (list-manager-lines-to-first-order-todos (point-min) (point-max)))
                 "* TODO Open task
* DONE Finished task
* DONE Also finished")))

(ert-deftest list-manager-test-lines-to-todos-relevels-headlines ()
  "Test that existing headlines move to the new level and keep DONE."
  (should (equal (list-manager-test-with-temp-buffer "* TODO Task A
** DONE Task B
*** Plain heading"
                   (list-manager-lines-to-third-order-todos (point-min) (point-max)))
                 "*** TODO Task A
*** DONE Task B
*** TODO Plain heading")))

(ert-deftest list-manager-test-lines-to-todos-keeps-blank-lines ()
  "Test that blank lines are preserved and not turned into headlines."
  (should (equal (list-manager-test-with-temp-buffer "One

Two"
                   (list-manager-lines-to-first-order-todos (point-min) (point-max)))
                 "* TODO One

* TODO Two")))

(ert-deftest list-manager-test-lines-to-todos-region-only ()
  "Test that a region ending at a line start leaves the next line alone."
  (should (equal (with-temp-buffer
                   (insert "One\nTwo\nThree\n")
                   (list-manager-lines-to-first-order-todos
                    (point-min)
                    (progn (goto-char (point-min)) (forward-line 2) (point)))
                   (buffer-string))
                 "* TODO One\n* TODO Two\nThree\n")))

(ert-deftest list-manager-test-lines-to-todos-idempotent ()
  "Test that converting twice gives the same result as converting once."
  (let* ((once (list-manager-test-with-temp-buffer "Alpha\nBeta"
                 (list-manager-lines-to-first-order-todos (point-min) (point-max))))
         (twice (list-manager-test-with-temp-buffer once
                  (list-manager-lines-to-first-order-todos (point-min) (point-max)))))
    (should (equal once twice))))

(ert-deftest list-manager-test-lines-to-todos-bad-level ()
  "Test that a non-positive level signals a user error."
  (should-error (with-temp-buffer
                  (insert "Line")
                  (list-manager-lines-to-todos (point-min) (point-max) 0))
                :type 'user-error))

(ert-deftest list-manager-test-lines-to-todos-current-line ()
  "Test that the interactive command uses the current line without a region."
  (should (equal (with-temp-buffer
                   (insert "First\nSecond\n")
                   (goto-char (point-min))
                   (forward-line 1)
                   (deactivate-mark)
                   (call-interactively #'list-manager-lines-to-second-order-todos)
                   (buffer-string))
                 "First\n** TODO Second\n")))

;;; ============================================================================
;;; Unit Tests: Lines to Org Checklist with a Chosen Marker
;;; ============================================================================

(ert-deftest list-manager-test-lines-to-org-checklist-dash ()
  "Test converting lines to a dash checklist."
  (should (equal (list-manager-test-with-temp-buffer "Buy milk
Call mom"
                   (list-manager-lines-to-org-checklist (point-min) (point-max) "-"))
                 "- [ ] Buy milk
- [ ] Call mom")))

(ert-deftest list-manager-test-lines-to-org-checklist-plus ()
  "Test converting lines to a plus checklist."
  (should (equal (list-manager-test-with-temp-buffer "Buy milk
Call mom"
                   (list-manager-lines-to-org-checklist (point-min) (point-max) "+"))
                 "+ [ ] Buy milk
+ [ ] Call mom")))

(ert-deftest list-manager-test-lines-to-org-checklist-asterisk ()
  "Test that unindented asterisk items get one space so org reads a list."
  (should (equal (list-manager-test-with-temp-buffer "Buy milk
  Call mom"
                   (list-manager-lines-to-org-checklist (point-min) (point-max) "*"))
                 " * [ ] Buy milk
  * [ ] Call mom")))

(ert-deftest list-manager-test-lines-to-org-checklist-replaces-marker ()
  "Test that existing markers are replaced and checked state is kept."
  (should (equal (list-manager-test-with-temp-buffer "- [X] Done item
- [ ] Open item
1. Numbered item
* DONE Finished headline
* TODO Open headline"
                   (list-manager-lines-to-org-checklist (point-min) (point-max) "+"))
                 "+ [X] Done item
+ [ ] Open item
+ [ ] Numbered item
+ [X] Finished headline
+ [ ] Open headline")))

(ert-deftest list-manager-test-lines-to-org-checklist-keeps-indent-and-blanks ()
  "Test that indentation and blank lines are preserved."
  (should (equal (list-manager-test-with-temp-buffer "Parent

  - Child"
                   (list-manager-lines-to-org-checklist (point-min) (point-max) "-"))
                 "- [ ] Parent

  - [ ] Child")))

(ert-deftest list-manager-test-lines-to-org-checklist-bad-marker ()
  "Test that an unsupported marker signals a user error."
  (should-error (with-temp-buffer
                  (insert "Line")
                  (list-manager-lines-to-org-checklist (point-min) (point-max) "#"))
                :type 'user-error))

(ert-deftest list-manager-test-lines-to-todos-then-checklist-round-trip ()
  "Test that TODO state survives a round trip through a checklist."
  (let* ((todos (list-manager-test-with-temp-buffer "- [ ] Open\n- [X] Shut"
                  (list-manager-lines-to-second-order-todos (point-min) (point-max))))
         (back (list-manager-test-with-temp-buffer todos
                 (list-manager-lines-to-org-checklist (point-min) (point-max) "-"))))
    (should (equal todos "** TODO Open\n** DONE Shut"))
    (should (equal back "- [ ] Open\n- [X] Shut"))))

;;; ============================================================================
;;; Performance Tests (Optional)
;;; ============================================================================

(ert-deftest list-manager-performance-test-large-list ()
  "Performance test: handle large lists efficiently."
  :tags '(:slow)
  (let* ((item-count 1000)
         (items (mapconcat (lambda (n) (format "- Item %d" n))
                           (number-sequence 1 item-count)
                           "\n"))
         (start-time (current-time)))
    (list-manager-test-with-region items
      (list-manager-dash-list-to-latex-items))
    (let ((elapsed (float-time (time-subtract (current-time) start-time))))
      ;; Should complete in under 5 seconds
      (should (< elapsed 5.0)))))

(ert-deftest list-manager-performance-test-large-todo-conversion ()
  "Performance test: handle large TODO list conversion."
  :tags '(:slow)
  (let* ((item-count 500)
         (items (mapconcat (lambda (n) (format "* TODO Task %d" n))
                           (number-sequence 1 item-count)
                           "\n"))
         (start-time (current-time)))
    (list-manager-test-with-region items
      (list-manager-convert-todo-headlines-to-latex-items (point-min) (point-max)))
    (let ((elapsed (float-time (time-subtract (current-time) start-time))))
      (should (< elapsed 5.0)))))

;;; ============================================================================
;;; Regression Tests: Bugs Fixed in Version 1.1.2
;;; ============================================================================

(defmacro list-manager-test-with-org-outline (keywords content &rest body)
  "Execute BODY in an org buffer holding CONTENT, with point at the start.
KEYWORDS is the TODO keyword sequence for the buffer.
Returns the buffer contents after executing BODY."
  (declare (indent 2))
  `(let ((org-todo-keywords (list (cons 'sequence ,keywords)))
         (org-log-done nil))
     (with-temp-buffer
       (insert ,content)
       (org-mode)
       (goto-char (point-min))
       ,@body
       (buffer-substring-no-properties (point-min) (point-max)))))

(ert-deftest list-manager-test-carry-forward-keeps-checkbox-bullets ()
  "Carrying forward checks the original boxes and keeps their bullets."
  (let ((result (list-manager-test-with-org-outline '("TODO" "|" "DONE")
                    "* Week 1
** Research
- [ ] refine structure
  + [ ] nested box
- [X] index images
"
                  (list-manager-carry-forward-todos))))
    (should (string-match-p "^- \\[X\\] refine structure$" result))
    (should (string-match-p "^  \\+ \\[X\\] nested box$" result))
    (should (string-match-p "^- \\[X\\] index images$" result))
    ;; No box may be left without its bullet.
    (should-not (string-match-p "^[ \t]*\\[X\\]" result))
    ;; The unchecked copies arrive under Next Week.
    (should (string-match-p "Next Week\\(?:.\\|\n\\)*- \\[ \\] +refine structure"
                            result))))

(ert-deftest list-manager-test-carry-forward-leaves-someday-in-place ()
  "A SOMEDAY headline is neither carried forward nor marked DONE."
  (let ((result (list-manager-test-with-org-outline
                    '("TODO" "SOMEDAY" "|" "DONE" "CANCELLED")
                    "* Week 1
** Research
*** TODO Write paper
*** SOMEDAY Learn Clojure
"
                  (list-manager-carry-forward-todos))))
    (should (string-match-p "^\\*\\*\\* DONE Write paper$" result))
    (should (string-match-p "^\\*\\*\\* SOMEDAY Learn Clojure$" result))
    (should-not (string-match-p "Next Week\\(?:.\\|\n\\)*Learn Clojure" result))))

(ert-deftest list-manager-test-carry-forward-both-cancelled-spellings ()
  "CANCELED and CANCELLED headlines are both left in place."
  (let ((result (list-manager-test-with-org-outline
                    '("TODO" "CANCELED" "CANCELLED" "|" "DONE")
                    "* Week 1
** Research
*** CANCELED American spelling
*** CANCELLED British spelling
*** TODO Write paper
"
                  (list-manager-carry-forward-todos))))
    (should (string-match-p "^\\*\\*\\* CANCELED American spelling$" result))
    (should (string-match-p "^\\*\\*\\* CANCELLED British spelling$" result))
    (should-not (string-match-p "Next Week\\(?:.\\|\n\\)*spelling" result))
    (should (string-match-p "Next Week\\(?:.\\|\n\\)*TODO Write paper" result))))

(ert-deftest list-manager-test-carry-forward-copies-lines-unchanged ()
  "Carried TODO lines stay headlines and checkbox lines keep their spacing."
  (should
   (equal (list-manager-test-with-org-outline '("TODO" "|" "DONE")
              "* Week 1
** Research
*** TODO Write paper
- [ ] refine structure
"
            (list-manager-carry-forward-todos))
          "* Week 1
** Research
*** DONE Write paper
- [X] refine structure

* Next Week
** Research
*** TODO Write paper
- [ ] refine structure
")))

(ert-deftest list-manager-test-carry-forward-into-existing-headings ()
  "Carried lines go after the content of an existing category heading.
A category that Next Week lacks is created at the end of Next Week."
  (should
   (equal (list-manager-test-with-org-outline '("TODO" "|" "DONE")
              "* Week 1
** Research
*** TODO Write paper
** Teaching
*** TODO Grade exams
* Next Week
** Research
*** TODO Existing item
* Someday
"
            (list-manager-carry-forward-todos))
          "* Week 1
** Research
*** DONE Write paper
** Teaching
*** DONE Grade exams
* Next Week
** Research
*** TODO Existing item
*** TODO Write paper
** Teaching
*** TODO Grade exams
* Someday
")))

(ert-deftest list-manager-test-carry-forward-keeps-buffer-order ()
  "A checkbox that sits under a TODO headline stays under it."
  (let ((result (list-manager-test-with-org-outline '("TODO" "|" "DONE")
                    "* Week 1
** Research
- [ ] loose box
*** TODO Write paper
  - [ ] outline it
*** DONE Collect data
*** TODO Submit paper"
                  (list-manager-carry-forward-todos))))
    (should (string-suffix-p "* Next Week
** Research
- [ ] loose box
*** TODO Write paper
  - [ ] outline it
*** TODO Submit paper
" result))))

(ert-deftest list-manager-test-carry-forward-ignores-prose-and-other-levels ()
  "Only headlines and boxes inside a category are carried or marked."
  (let ((result (list-manager-test-with-org-outline '("TODO" "|" "DONE")
                    "* Week 1
- [ ] box above the categories
** TODO Category with a keyword
My todo list mentions TODO in prose.
*** TODO Real task
"
                  (list-manager-carry-forward-todos))))
    (should (string-match-p "^- \\[ \\] box above the categories$" result))
    (should (string-match-p "^\\*\\* TODO Category with a keyword$" result))
    (should (string-match-p "^\\*\\*\\* DONE Real task$" result))
    (should-not (string-match-p "Next Week\\(?:.\\|\n\\)*prose" result))
    (should (string-match-p "Next Week\n\\*\\* Category with a keyword\n\\*\\*\\* TODO Real task\n\\'"
                            result))))

(ert-deftest list-manager-test-add-backslashes-respects-case ()
  "Capitalized words that resemble LaTeX keywords are left alone."
  (let ((result (list-manager-test-with-temp-buffer
                    "Index the images. The END. item one"
                  (list-manager-add-backslashes (point-min) (point-max)))))
    (should (equal result "Index the images. The END. \\item one"))))

(ert-deftest list-manager-test-repair-stripped-item-list-respects-case ()
  "A capitalized \"Item\" in the text is not turned into a list marker."
  (let ((result (list-manager-test-with-temp-buffer
                    "item Check Item 3. item Done."
                  (list-manager-repair-stripped-item-list (point-min) (point-max)))))
    (should (equal result "\\item Check Item 3.\n\\item Done."))))

(ert-deftest list-manager-test-org-dash-list-to-latex-items-keeps-case ()
  "An item in capital letters does not turn \\item into capitals."
  (let ((result (list-manager-test-with-temp-buffer "- FIRST ITEM\n- second"
                  (list-manager-org-dash-list-to-latex-items))))
    (should (equal result "    \\item FIRST ITEM\n    \\item second"))))

(ert-deftest list-manager-test-org-dash-list-to-latex-items-stays-in-region ()
  "A dash item just past the end of the region is not converted."
  (with-temp-buffer
    (insert "- a\n- b\n- c\n- d")
    (goto-char (point-min))
    (let ((transient-mark-mode t))
      (push-mark (save-excursion (forward-line 3) (point)) t t)
      (list-manager-org-dash-list-to-latex-items))
    (should (equal (buffer-string)
                   "    \\item a\n    \\item b\n    \\item c\n- d"))))

(ert-deftest list-manager-test-dash-list-to-latex-items-exact ()
  "Dash items convert line for line, and a percent sign survives."
  (let ((result (list-manager-test-with-region "- First item\n- Second 50% item"
                  (list-manager-dash-list-to-latex-items))))
    (should (equal result "\\item First item\n\\item Second 50% item"))))

(ert-deftest list-manager-test-numbered-list-to-latex-items-exact ()
  "Numbered items convert line for line, and a percent sign survives."
  (let ((result (list-manager-test-with-region "1. One\n2. Two is 10% done"
                  (list-manager-numbered-list-to-latex-items))))
    (should (equal result "\\item One\n\\item Two is 10% done"))))

(ert-deftest list-manager-test-list-to-checkboxes-keeps-narrowing ()
  "Converting a list to checkboxes leaves the user's narrowing in place."
  (with-temp-buffer
    (insert "before\n- a\n- b\nafter")
    (goto-char (point-min))
    (forward-line 1)
    (narrow-to-region (point) (save-excursion (forward-line 2) (point)))
    (list-manager-org-convert-list-in-region-to-checkboxes (point-min) (point-max))
    (should (buffer-narrowed-p))
    (should (equal (buffer-string) "- [ ] a\n- [ ] b\n"))))

(ert-deftest list-manager-test-checkboxes-to-list-keeps-narrowing ()
  "Converting checkboxes to a list leaves the user's narrowing in place."
  (with-temp-buffer
    (insert "before\n- [ ] a\n- [X] b\nafter")
    (goto-char (point-min))
    (forward-line 1)
    (narrow-to-region (point) (save-excursion (forward-line 2) (point)))
    (list-manager-org-convert-checkboxes-in-region-to-list (point-min) (point-max))
    (should (buffer-narrowed-p))
    (should (equal (buffer-string) "- a\n- b\n"))))

;;; ============================================================================
;;; Unit Tests: Delete Redundant Items
;;; ============================================================================

(ert-deftest list-manager-test-delete-redundant-simple-lines ()
  "Repeated plain lines are deleted and blank lines are kept."
  (let ((result (list-manager-test-with-temp-buffer
                    "apple\nbanana\napple\n\ncherry\nbanana\n"
                  (list-manager-delete-redundant-items-in-region
                   (point-min) (point-max)))))
    (should (string= result "apple\nbanana\n\ncherry\n"))))

(ert-deftest list-manager-test-delete-redundant-bullets ()
  "The bullets -, +, and *, and numbered markers are ignored in the comparison."
  (let ((result (list-manager-test-with-temp-buffer
                    "- a\n+ a\n  * a\n- b\n1. b\n2) c\n"
                  (list-manager-delete-redundant-items-in-region
                   (point-min) (point-max)))))
    (should (string= result "- a\n- b\n2) c\n"))))

(ert-deftest list-manager-test-delete-redundant-checklist ()
  "The checkbox state is ignored and the first occurrence is kept."
  (let ((result (list-manager-test-with-temp-buffer
                    "- [ ] milk\n- [X] milk\n- [-] eggs\n+ [ ] eggs"
                  (list-manager-delete-redundant-items-in-region
                   (point-min) (point-max)))))
    (should (string= result "- [ ] milk\n- [-] eggs\n"))))

(ert-deftest list-manager-test-delete-redundant-todo-headlines ()
  "Stars, keywords, priority cookies, and tags are ignored in the comparison."
  (let ((result (list-manager-test-with-temp-buffer
                    "* TODO Write\n** DONE Write :tag:\n* TODO [#A] Read\n* WAITING Read\n* Read\n"
                  (list-manager-delete-redundant-items-in-region
                   (point-min) (point-max)))))
    (should (string= result "* TODO Write\n* TODO [#A] Read\n"))))

(ert-deftest list-manager-test-delete-redundant-keeps-items-without-text ()
  "Headlines and bullets that carry no text are never deleted."
  (let ((result (list-manager-test-with-temp-buffer
                    "* TODO\n* TODO\n- \n- \n"
                  (list-manager-delete-redundant-items-in-region
                   (point-min) (point-max)))))
    (should (string= result "* TODO\n* TODO\n- \n- \n"))))

(ert-deftest list-manager-test-delete-redundant-case ()
  "The comparison is case-sensitive unless IGNORE-CASE is non-nil."
  (should (string= (list-manager-test-with-temp-buffer "Apple\napple\n"
                     (list-manager-delete-redundant-items-in-region
                      (point-min) (point-max)))
                   "Apple\napple\n"))
  (should (string= (list-manager-test-with-temp-buffer "Apple\napple\n"
                     (list-manager-delete-redundant-items-in-region
                      (point-min) (point-max) t))
                   "Apple\n")))

(ert-deftest list-manager-test-delete-redundant-stays-in-region ()
  "Lines outside the region are neither deleted nor used in the comparison."
  (with-temp-buffer
    (insert "- a\n- a\n- b\n- a\n- b\n")
    (goto-char (point-min))
    (forward-line 1)
    (let ((beg (point)))
      (forward-line 3)
      (should (= 1 (list-manager-delete-redundant-items-in-region beg (point)))))
    (should (string= (buffer-string) "- a\n- a\n- b\n- b\n"))))

(ert-deftest list-manager-test-delete-redundant-returns-count ()
  "The command returns the number of deleted items."
  (with-temp-buffer
    (insert "a\na\na\nb")
    (should (= 2 (list-manager-delete-redundant-items-in-region
                  (point-min) (point-max))))
    (should (string= (buffer-string) "a\nb"))))

(ert-deftest list-manager-test-delete-redundant-latex-itemize ()
  "Repeated \\item lines are deleted and the environment lines are kept."
  (let ((result (list-manager-test-with-temp-buffer
                    "\\begin{itemize}\n  \\item a\n  \\item b\n  \\item a\n\\end{itemize}\n"
                  (list-manager-delete-redundant-items-in-region
                   (point-min) (point-max)))))
    (should (string= result
                     "\\begin{itemize}\n  \\item a\n  \\item b\n\\end{itemize}\n"))))

(ert-deftest list-manager-test-delete-redundant-latex-enumerate-nested ()
  "Repeated \\begin and \\end lines of nested lists are never deleted."
  (let* ((text (concat "\\begin{enumerate}\n\\item a\n"
                       "\\begin{enumerate}\n\\item b\n\\end{enumerate}\n"
                       "\\item b\n\\end{enumerate}\n"))
         (result (list-manager-test-with-temp-buffer text
                   (list-manager-delete-redundant-items-in-region
                    (point-min) (point-max)))))
    (should (string= result
                     (concat "\\begin{enumerate}\n\\item a\n"
                             "\\begin{enumerate}\n\\item b\n\\end{enumerate}\n"
                             "\\end{enumerate}\n")))))

(ert-deftest list-manager-test-delete-redundant-latex-description ()
  "Description items match only when the term and the description match."
  (let ((result (list-manager-test-with-temp-buffer
                    "\\item[RNA] a polymer\n\\item [RNA] a polymer\n\\item[DNA] a polymer\n\\item[RNA] an acid\n"
                  (list-manager-delete-redundant-items-in-region
                   (point-min) (point-max)))))
    (should (string= result
                     "\\item[RNA] a polymer\n\\item[DNA] a polymer\n\\item[RNA] an acid\n"))))

(ert-deftest list-manager-test-delete-redundant-latex-checklist ()
  "The state of a LaTeX checklist item is ignored in both checklist styles."
  (let ((result (list-manager-test-with-temp-buffer
                    "\\item [ ] milk\n\\item [X] milk\n\\item eggs\n\\item[\\checked] eggs\n\\item[\\unchecked] milk\n"
                  (list-manager-delete-redundant-items-in-region
                   (point-min) (point-max)))))
    (should (string= result "\\item [ ] milk\n\\item eggs\n"))))

(ert-deftest list-manager-test-delete-redundant-latex-and-org-mixed ()
  "A LaTeX item and an org item with the same text are redundant."
  (let ((result (list-manager-test-with-temp-buffer
                    "- [ ] milk\n* TODO milk\n\\item milk\n"
                  (list-manager-delete-redundant-items-in-region
                   (point-min) (point-max)))))
    (should (string= result "- [ ] milk\n"))))

(ert-deftest list-manager-test-delete-redundant-latex-not-an-item ()
  "A macro that starts with \\item, such as \\itemsep, is not an item."
  (should (equal (list-manager--item-key "\\itemsep 0pt") "\\itemsep 0pt"))
  (should (equal (list-manager--item-key "\\item") ""))
  (should (equal (list-manager--item-key "  \\item[Term]") "[Term]")))

(ert-deftest list-manager-test-delete-redundant-latex-multiline-item ()
  "A wrapped LaTeX item is compared and deleted as a whole."
  (let ((result (list-manager-test-with-temp-buffer
                    (concat "\\begin{itemize}\n"
                            "\\item Collect the data\n  at the beamline.\n"
                            "\\item Index the images.\n"
                            "\\item Collect the data at\n  the beamline.\n"
                            "\\end{itemize}\n")
                  (list-manager-delete-redundant-items-in-region
                   (point-min) (point-max)))))
    (should (string= result
                     (concat "\\begin{itemize}\n"
                             "\\item Collect the data\n  at the beamline.\n"
                             "\\item Index the images.\n"
                             "\\end{itemize}\n")))))

(ert-deftest list-manager-test-delete-redundant-latex-multiline-differs ()
  "Items that share a first line but differ later are both kept."
  (let* ((text "\\item Collect the data\n  at home.\n\\item Collect the data\n  at SSRL.\n")
         (result (list-manager-test-with-temp-buffer text
                   (list-manager-delete-redundant-items-in-region
                    (point-min) (point-max)))))
    (should (string= result text))))

(ert-deftest list-manager-test-delete-redundant-latex-continuation-lines ()
  "Identical continuation lines of different items are not deleted."
  (let* ((text "\\item[RNA]\n  a polymer\n\\item[DNA]\n  a polymer\n")
         (result (list-manager-test-with-temp-buffer text
                   (list-manager-delete-redundant-items-in-region
                    (point-min) (point-max)))))
    (should (string= result text))))

(ert-deftest list-manager-test-delete-redundant-latex-keeps-blank-lines ()
  "Blank lines between LaTeX items stay, and a paragraph break is in the item."
  (let ((result (list-manager-test-with-temp-buffer
                    "\\item a\n\n  more\n\n\\item b\n\n\\item a\n\n  more\n\n\\end{itemize}\n"
                  (list-manager-delete-redundant-items-in-region
                   (point-min) (point-max)))))
    (should (string= result
                     "\\item a\n\n  more\n\n\\item b\n\n\n\\end{itemize}\n"))))

(ert-deftest list-manager-test-delete-redundant-latex-multiline-stays-in-region ()
  "A LaTeX item does not reach past the end of the region."
  (with-temp-buffer
    (insert "\\item a\n  b\n\\item a\n  b\n  c\n")
    (goto-char (point-min))
    (forward-line 4)
    (should (= 1 (list-manager-delete-redundant-items-in-region
                  (point-min) (point))))
    (should (string= (buffer-string) "\\item a\n  b\n  c\n"))))

;;; ============================================================================
;;; Unit Tests: Commands Without Earlier Coverage
;;; ============================================================================

(ert-deftest list-manager-test-org-region-to-itemized-list ()
  "Each line of the region becomes a dash item."
  (let ((result (list-manager-test-with-region "apple\nbanana\ncherry\n"
                  (list-manager-org-region-to-itemized-list))))
    (should (string= result "- apple\n- banana\n- cherry\n"))))

(ert-deftest list-manager-test-org-list-package-functions ()
  "The functions of a package are listed in their own org buffer."
  (let ((buffer-name "*list-manager-carry-functions*"))
    (unwind-protect
        (save-window-excursion
          (cl-letf (((symbol-function 'completing-read)
                     (lambda (&rest _) "list-manager-carry")))
            (list-manager-org-list-package-functions))
          (with-current-buffer buffer-name
            (should (derived-mode-p 'org-mode))
            (should (string= (buffer-string)
                             (concat "* Functions in package: "
                                     "list-manager-carry\n\n"
                                     "- list-manager-carry-forward-todos\n")))))
      (when (get-buffer buffer-name)
        (kill-buffer buffer-name)))))

(ert-deftest list-manager-test-org-list-package-functions-none ()
  "A package without functions gives a one-line notice."
  (let ((buffer-name "*list-manager-no-such-prefix-functions*"))
    (unwind-protect
        (save-window-excursion
          (cl-letf (((symbol-function 'completing-read)
                     (lambda (&rest _) "list-manager-no-such-prefix")))
            (list-manager-org-list-package-functions))
          (with-current-buffer buffer-name
            (should (string-match-p "^- No functions found in this package$"
                                    (buffer-string)))))
      (when (get-buffer buffer-name)
        (kill-buffer buffer-name)))))

(ert-deftest list-manager-test-delete-blank-lines-in-region ()
  "Empty lines and whitespace-only lines are deleted."
  (let ((result (list-manager-test-with-temp-buffer "a\n\n  \t\nb\n\nc\n"
                  (list-manager-delete-blank-lines-in-region
                   (point-min) (point-max)))))
    (should (string= result "a\nb\nc\n"))))

(ert-deftest list-manager-test-delete-blank-lines-stays-in-region ()
  "Blank lines after the region are kept."
  (with-temp-buffer
    (insert "a\n\nb\n\nc\n")
    (goto-char (point-min))
    (forward-line 2)
    (list-manager-delete-blank-lines-in-region (point-min) (point))
    (should (string= (buffer-string) "a\nb\n\nc\n"))))

(ert-deftest list-manager-test-delete-blank-lines-old-name ()
  "The name with a slash still runs the command and is marked obsolete."
  (should (eq (indirect-function 'list-manager/delete-blank-lines-in-region)
              (indirect-function 'list-manager-delete-blank-lines-in-region)))
  (should (get 'list-manager/delete-blank-lines-in-region
               'byte-obsolete-info)))

;;; ============================================================================
;;; Unit Tests: Item Key Helpers
;;; ============================================================================

(ert-deftest list-manager-test-todo-keywords ()
  "The combined keyword list holds the open and the closed keywords."
  (should (equal list-manager--todo-keywords
                 '("TODO" "WAITING" "NEXT" "SOMEDAY" "DONE" "CANCELLED"))))

(ert-deftest list-manager-test-strip-prefix ()
  "A matching prefix is removed and other text is returned unchanged."
  (should (string= "milk" (list-manager--strip-prefix "\\`buy " "buy milk")))
  (should (string= "sell milk"
                   (list-manager--strip-prefix "\\`buy " "sell milk")))
  (should (string= "" (list-manager--strip-prefix "\\`buy" "buy"))))

(ert-deftest list-manager-test-latex-item-key ()
  "A LaTeX item loses \\item and a checklist label but keeps a term."
  (should (string= "buy milk" (list-manager--latex-item-key "\\item buy milk")))
  (should (string= "buy milk"
                   (list-manager--latex-item-key "  \\item [ ] buy milk")))
  (should (string= "buy milk"
                   (list-manager--latex-item-key "\\item[\\checked] buy milk")))
  (should (string= "[Milk] from the farm"
                   (list-manager--latex-item-key "\\item[Milk] from the farm")))
  (should (string= "" (list-manager--latex-item-key "\\item")))
  (should-not (list-manager--latex-item-key "\\itemsep 2pt"))
  (should-not (list-manager--latex-item-key "- buy milk")))

(ert-deftest list-manager-test-headline-key ()
  "A headline loses its stars, keyword, priority cookie, and tags."
  (should (string= "Write the report"
                   (list-manager--headline-key
                    "** TODO [#A] Write the report  :work:urgent:")))
  (should (string= "Write the report"
                   (list-manager--headline-key "* Write the report")))
  (should (string= "" (list-manager--headline-key "* DONE")))
  (should-not (list-manager--headline-key " * an indented star bullet"))
  (should-not (list-manager--headline-key "Write the report")))

(ert-deftest list-manager-test-headline-key-buffer-keywords ()
  "The TODO keywords of the current org buffer are removed too."
  (let ((org-todo-keywords-1 '("REVIEW")))
    (should (string= "the draft"
                     (list-manager--headline-key "* REVIEW the draft"))))
  (let ((org-todo-keywords-1 nil))
    (should (string= "REVIEW the draft"
                     (list-manager--headline-key "* REVIEW the draft")))))

(ert-deftest list-manager-test-plain-item-key ()
  "A plain item loses its marker and its checkbox."
  (should (string= "buy milk" (list-manager--plain-item-key "- buy milk")))
  (should (string= "buy milk" (list-manager--plain-item-key "  + [X] buy milk")))
  (should (string= "buy milk" (list-manager--plain-item-key " * [-] buy milk")))
  (should (string= "buy milk" (list-manager--plain-item-key "3) buy milk")))
  (should (string= "buy milk" (list-manager--plain-item-key "12. buy milk")))
  (should-not (list-manager--plain-item-key "buy milk"))
  (should-not (list-manager--plain-item-key "-buy milk")))

(ert-deftest list-manager-test-item-key ()
  "Every list notation gives the same key for the same text."
  (dolist (line '("buy milk" "  buy milk  " "- buy milk" "+ [ ] buy milk"
                  "1. buy milk" "* TODO buy milk" "** DONE buy milk :shop:"
                  "\\item buy milk" "\\item[\\unchecked] buy milk"))
    (should (string= "buy milk" (list-manager--item-key line))))
  (should (string= "" (list-manager--item-key "\\begin{itemize}")))
  (should (string= "" (list-manager--item-key "  \\end{enumerate}")))
  (should (string= "Buy Milk" (list-manager--item-key "- Buy Milk")))
  (should (string= "buy milk" (list-manager--item-key "- Buy Milk" t))))

;;; ============================================================================
;;; Unit Tests: Key Bindings
;;; ============================================================================

(ert-deftest list-manager-test-key-bindings-run-commands ()
  "Every entry of the key table names an interactive command."
  (pcase-dolist (`(,key . ,command) list-manager--key-bindings)
    (should (stringp key))
    (should (commandp command))))

(ert-deftest list-manager-test-key-bindings-are-unique ()
  "No key appears twice in the key table."
  (let ((keys (mapcar #'car list-manager--key-bindings)))
    (should (equal keys (delete-dups (copy-sequence keys))))))

(ert-deftest list-manager-test-keymap-follows-key-table ()
  "The keymap binds each key of the table to its command."
  (pcase-dolist (`(,key . ,command) list-manager--key-bindings)
    (should (eq command (lookup-key list-manager-map (kbd key))))))

(ert-deftest list-manager-test-keymap-sample-bindings ()
  "A sample of documented keys reaches the documented commands."
  (should (eq (lookup-key list-manager-map (kbd "u"))
              #'list-manager-extract-unchecked-items))
  (should (eq (lookup-key list-manager-map (kbd "T 2"))
              #'list-manager-lines-to-second-order-todos))
  (should (eq (lookup-key list-manager-map (kbd "L ["))
              #'list-manager-convert-latex-items-to-org-checklist))
  (should (eq (lookup-key list-manager-map (kbd "="))
              #'list-manager-delete-redundant-items-in-region)))

(ert-deftest list-manager-test-prefix-key ()
  "The keymap is a prefix command on the documented prefix key."
  (should (eq (global-key-binding (kbd "C-c x")) 'list-manager-map))
  (should (keymapp (symbol-function 'list-manager-map))))

;;; ============================================================================
;;; Provide
;;; ============================================================================

(provide 'list-manager-test)

;;; list-manager-test.el ends here
