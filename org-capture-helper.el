;;; org-capture-helper.el --- Helper functions for org-capture templates -*- lexical-binding: t; -*-

;; Version: 2.0.0

;;; Commentary:
;; This package provides helper functions for org-capture templates,
;; making it easier to create complex and conditional templates with
;; proper TODO states, indentation, and interactive prompts.
;;
;; Main functions:
;; - `insert-todo`: Insert a TODO item with specified keyword and indentation
;; - `whether-insert-tasks`: Conditionally insert tasks based on yes/no question
;; - `insert-org-capture-task`: Insert an org-capture task with custom arguments
;; - `whether-insert-org-capture-task`: Conditionally insert an org-capture task

;; - `make-file`: Create a file in a directory
;;
;; Version 2.0.0 Changes:
;; - Removed unused functions: `whether-insert-function` and `whether-add-org-capture-task`
;; - Removed redundant function: `whether-add-next-task` (replaced with `whether-insert-tasks`)
;; - Added helper function: `apply-heading-level-change` to reduce code duplication
;; - Streamlined API based on real usage patterns

;;; Code:

(require 'org)
(require 'org-capture)

(defun make-file (file-name directory)
  "Make file FILE-NAME in directory DIRECTORY.
Create directory if it doesn't exist yet."
  (let ((file-name-full (expand-file-name file-name directory)))
    (unless (file-exists-p file-name-full)
      (make-directory directory t)
      (find-file file-name-full))))

(defun insert-todo (keyword-number-in-sequence &optional demote base-level)
  "Insert todo heading with specified keyword and indentation.

KEYWORD-NUMBER-IN-SEQUENCE is the number of org-todo-keyword in org-todo-keywords:
````
(setq org-todo-keywords
      \`((sequence \"PROJECT(p)\" \"TODO(t)\" \"NEXT(n)\" \"WAIT(w@/!)\" 
         \"DELEGATED(l@/!)\" \"MAYBE(m)\" \"|\" \"DONE(d)\" \"CANCELED(c@)\" \"FAILED(f@)\"))
)
````

DEMOTE is how far the current task will demote (> 0) or promote (< 0) from BASE-LEVEL.
BASE-LEVEL is the base heading level (default 1).

In a template instead of typing
````
** PROJECT Hard project
*** NEXT Turn on the computer
````
you can type
````
%(insert-todo 1)Hard project
%(insert-todo 3 1)Turn on the computer
````
"
  (let* ((keyword (org-capture-helper--keyword-from-index keyword-number-in-sequence))
         (level (+ (or base-level 1) (or demote 0)))
         (stars (make-string level ?*)))
    (concat stars " " keyword " ")))

(defun org-capture-helper--keyword-from-index (index &optional todo-keywords)
  "Return the keyword name for the given INDEX in org-todo-keywords.
INDEX is 1-based. If TODO-KEYWORDS is nil, use the buffer-local org-todo-keywords."
  (let* ((keywords (or todo-keywords org-todo-keywords))
         (seq (cdr (assoc 'sequence keywords)))
         (keyword-full (nth (1- index) seq)))
    (when keyword-full
      (substring keyword-full 0 (string-match "(" keyword-full)))))



(defun kill-condition ()
  "Kill condition for inserting task.
Removes the current line after cycling visibility."
  (move-beginning-of-line nil)
  (org-cycle)
  (kill-line 1))

(defun apply-heading-level-change (demote)
  "Apply DEMOTE level changes to current heading.
DEMOTE specifies how many levels to demote (positive) or promote (negative)."
  (when demote
    (cond
     ;; Demote the heading
     ((> demote 0)
      (dotimes (_ demote) (org-do-demote)))
     ;; Promote the heading
     ((< demote 0)
      (dotimes (_ (abs demote)) (org-do-promote))))))



(defun todo (keyword demote base-level)
  "Create an org-todo heading with KEYWORD index and DEMOTE levels.
KEYWORD is the index of the todo keyword to use.
DEMOTE specifies how many levels to demote (positive) or promote (negative).
BASE-LEVEL is the base heading level (default 1). If nil, no stars are added."
  (let* ((keyword-name (org-capture-helper--keyword-from-index keyword)))
    (if base-level
        (concat (make-string (+ (or base-level 1) (or demote 0)) ?*) " " keyword-name " ")
      (concat keyword-name " "))))

(defun insert-task (task &optional keyword demote base-level)
  "Insert TASK as an org heading.
Optional KEYWORD specifies the todo keyword index to use (default 1 = PROJECT).
Optional DEMOTE specifies how many levels to demote (positive) or promote (negative).
Optional BASE-LEVEL specifies the base heading level (default 1)."
  (insert (todo keyword demote base-level))
  (insert task)
  (insert "\n"))



(defun whether-insert-org-capture-task (question abbreviation &rest args)
  "Conditionally insert an org-capture task based on yes/no response.
Ask QUESTION that requires a yes or no answer.
If the answer is yes, insert an org-capture task using ABBREVIATION with any additional ARGS.
If the answer is no, do nothing."
  (if (y-or-n-p question)
      (apply #'insert-org-capture-task abbreviation args)
    (kill-condition)))



(defun whether-insert-tasks-3 (question tasks-1 tasks-2 tasks-3 &optional keyword demote)
  "Insert tasks based on a 3-choice response.
Ask QUESTION with 3 possible answers (1, 2, or 3).
Insert TASKS-1, TASKS-2, or TASKS-3 depending on the answer.
Optional KEYWORD specifies the todo keyword index to use.
Optional DEMOTE specifies how many levels to demote (positive) or promote (negative)."
  (let ((answer (read-char-choice (concat question " (1/2/3)? ") '(?1 ?2 ?3))))
    (cond
     ((eq answer ?1) (insert-tasks tasks-1 keyword demote))
     ((eq answer ?2) (insert-tasks tasks-2 keyword demote))
     ((eq answer ?3) (insert-tasks tasks-3 keyword demote))
     (t (kill-condition)))))

(defun whether-insert-tasks (question true-tasks &optional false-tasks keyword demote base-level)
  "Conditionally insert tasks based on yes/no response.
Ask QUESTION and insert TRUE-TASKS if answer is yes, 
or FALSE-TASKS if answer is no and FALSE-TASKS is provided.
Optional KEYWORD specifies the todo keyword index to use (default 1 = PROJECT).
Optional DEMOTE specifies how many levels to demote (positive) or promote (negative) (default 0).
Optional BASE-LEVEL specifies the base heading level. If specified, uses that level.
If nil (default) and in org-capture-mode during template expansion: returns string for template.
If nil (default) and in org-mode (not capture or post-expansion): inserts at point using current heading level (or 1)."
  (let ((detected-base (cond
                          (base-level base-level)
                          ((and (bound-and-true-p org-capture-mode)
                                (bound-and-true-p org-capture-template))
                           nil)  ; during template expansion: return string
                          ((and (derived-mode-p 'org-mode)
                                (or (not (bound-and-true-p org-capture-mode))
                                    (not (bound-and-true-p org-capture-template))))
                           ;; Interactive in org buffer: use current heading level
                           (save-excursion
                             (beginning-of-line)
                             (when (string-match "^\\*+ " (buffer-substring (point) (line-end-position)))
                               (org-current-level))))
                          (t nil))))  ; fallback: template mode
    (let ((tasks-to-insert (if (y-or-n-p question)
                               true-tasks
                             (or false-tasks (progn (kill-condition) nil)))))
      (when tasks-to-insert
        (if detected-base
            ;; Interactive in org buffer: delete current line and insert tasks at that level
            (progn
              (kill-whole-line)
              (insert-tasks tasks-to-insert (or keyword 1) (or demote 0) detected-base))
          ;; Template mode: return string for capture template
          (insert-tasks tasks-to-insert (or keyword 1) (or demote 0) nil))))))

(defun insert-tasks (tasks keyword demote &optional base-level)
  "Insert multiple TASKS with specified KEYWORD and DEMOTE level.
TASKS is a list of task descriptions.
KEYWORD specifies the todo keyword index to use (default 1 = PROJECT).
DEMOTE specifies how many levels to demote (positive) or promote (negative) (default 0).
Optional BASE-LEVEL specifies the base heading level. If nil (default), no stars are added -
the template should provide them, and the function returns a concatenated string.
If specified, stars = BASE-LEVEL + DEMOTE and tasks are inserted into buffer.
All tasks get the same heading level."
  (if base-level
      (progn
        (kill-condition)
        (let ((kw (or keyword 1))
              (bl base-level)
              (dm (or demote 0)))
          (dolist (task tasks)
            (insert-task task kw dm bl))))
    ;; Inline mode: return concatenated strings without stars
    (let ((kw (or keyword 1))
          (dm (or demote 0)))
      (mapconcat (lambda (task) (concat (todo kw dm nil) task)) tasks "\n"))))

(defun insert-org-capture-task (abbreviation &rest args)
  "Insert org-capture task using ABBREVIATION with extra arguments ARGS.
ARGS is a list of cons cells where each cell contains (KEY . VALUE)."
  (kill-condition)
  
  ;; Set variables from arguments for use in the template
  (dolist (pair args)
    (when (consp pair)
      (let ((key (car pair))
            (value (cdr pair)))
        (set key value))))
  
  ;; Call org-capture with the abbreviation key
  (condition-case err
      (org-capture 0 abbreviation)
    (error
     (message "Error inserting org capture task with key '%s': %s" 
              abbreviation (error-message-string err)))))

(defun org-capture-helper--in-capture-context-p ()
  "Return non-nil if called within an org-capture template context.
This is a utility function to determine if we should perform
certain operations that only make sense during org-capture."
  (or (bound-and-true-p org-capture-mode)
      (and (boundp 'org-capture-current-plist)
           org-capture-current-plist)))

(defun org-capture-helper-auto-insert-tasks (condition true-tasks &optional false-tasks keyword demote replace-heading)
  "Automatically insert tasks based on a condition result or function.
CONDITION can be either a boolean value or a function that returns a boolean.
If CONDITION is non-nil/returns non-nil, insert TRUE-TASKS.
If CONDITION is nil/returns nil and FALSE-TASKS is provided, insert FALSE-TASKS instead.
TRUE-TASKS and FALSE-TASKS should be lists of strings, each representing a task to insert.
This is similar to `whether-insert-tasks` but automatically decides based on
the condition instead of asking the user.
With REPLACE-HEADING, replace the current Org question with sibling tasks
at its level.  In this mode a task may also be a cons of its title and
EVAL_EXPR string.  Keep other metadata on the first task.  An error or
quit in CONDITION leaves the question intact."
  (let* ((result (if (functionp condition) (funcall condition) condition))
         (tasks (if result true-tasks false-tasks)))
    (cond
     ((and replace-heading tasks)
      (org-back-to-heading t)
      (let ((prefix (insert-todo (or keyword 1) demote (org-current-level))))
        (atomic-change-group
          (let ((first (car tasks)))
            (beginning-of-line)
            (delete-region (point) (line-end-position))
            (insert prefix (if (consp first) (car first) first))
            (if (cdr-safe first)
                (org-entry-put nil "EVAL_EXPR" (cdr first))
              (org-entry-delete nil "EVAL_EXPR")))
          (org-end-of-subtree t t)
          (dolist (task (cdr tasks))
            (unless (bolp) (insert "\n"))
            (insert prefix (if (consp task) (car task) task) "\n")
            (forward-line -1)
            (when (cdr-safe task)
              (org-entry-put nil "EVAL_EXPR" (cdr task)))
            (org-end-of-subtree t t)))))
     ((or result false-tasks) (insert-tasks tasks keyword demote))
     (t (kill-condition)))))

(provide 'org-capture-helper)
;;; org-capture-helper.el ends here

