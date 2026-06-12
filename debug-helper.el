;;; debug-helper.el --- Debug org-capture-helper functions

(require 'org)
(require 'org-capture)
(load-file "./org-capture-helper.el")

;; Set up test org-todo-keywords
(setq org-todo-keywords
      '((sequence "TODO(t)" "PROJECT(p)" "NEXT(n)" "WAIT(w@/!)" 
                  "DELEGATED(l@/!)" "MAYBE(m)" "|" "DONE(d)" "CANCELED(c@)" "FAILED(f@)")))

(defun debug-insert-todo ()
  "Debug insert-todo function with different parameters."
  (message "=== Testing insert-todo function ===")
  
  ;; Test different keyword numbers
  (dolist (i (number-sequence 1 6))
    (condition-case err
        (let ((result (insert-todo i)))
          (message "insert-todo %d: %S" i (substring result 0 (min 50 (length result)))))
      (error (message "insert-todo %d: ERROR: %s" i (error-message-string err)))))
  
  ;; Test demote
  (condition-case err
      (let ((result (insert-todo 3 1)))
        (message "insert-todo 3 1: %S" (substring result 0 (min 50 (length result)))))
    (error (message "insert-todo 3 1: ERROR: %s" (error-message-string err)))))

(defun debug-todo-function ()
  "Debug todo function."
  (message "=== Testing todo function ===")
  
  (dolist (i (number-sequence 1 6))
    (condition-case err
        (with-temp-buffer
          (org-mode)
          (let ((org-todo-keywords 
                 '((sequence "TODO(t)" "PROJECT(p)" "NEXT(n)" "WAIT(w@/!)" 
                            "DELEGATED(l@/!)" "MAYBE(m)" "|" "DONE(d)" "CANCELED(c@)" "FAILED(f@)"))))
            (todo i nil)
            (message "todo %d: %S" i (buffer-string))))
      (error (message "todo %d: ERROR: %s" i (error-message-string err))))))

(defun debug-insert-task ()
  "Debug insert-task function."
  (message "=== Testing insert-task function ===")
  
  (dolist (i (number-sequence 1 6))
    (condition-case err
        (with-temp-buffer
          (org-mode)
          (let ((org-todo-keywords 
                 '((sequence "TODO(t)" "PROJECT(p)" "NEXT(n)" "WAIT(w@/!)" 
                            "DELEGATED(l@/!)" "MAYBE(m)" "|" "DONE(d)" "CANCELED(c@)" "FAILED(f@)"))))
            (insert-task "Test task" i nil)
            (message "insert-task with keyword %d: %S" i (buffer-string))))
      (error (message "insert-task %d: ERROR: %s" i (error-message-string err))))))

;; Run the debug functions
(debug-insert-todo)
(debug-todo-function)  
(debug-insert-task)