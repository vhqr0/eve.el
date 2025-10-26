(require 'cl-lib)
(require 'thingatpt)

(defvar-keymap vi-mode-map)
(defvar-keymap vi-operator-map)

(define-minor-mode vi-mode
  "Vi mode."
  :keymap vi-mode-map
  :lighter " <V>")

(defvar vi-pending-operator nil)
(defvar vi-current-pending-operator nil)

(defun vi-post-command-set-pending-operator ()
  (cl-shiftf vi-current-pending-operator vi-pending-operator nil))

(defun vi-process-operator (region-function)
  (if (use-region-p)
      (progn
        (funcall region-function (region-beginning) (region-end))
        (deactivate-mark))
    (setq prefix-arg current-prefix-arg)
    (setq vi-pending-operator region-function)
    (let ((map (make-sparse-keymap)))
      (set-keymap-parent map vi-operator-map)
      (define-key map (vector last-command-event) 'vi-operator-repeat)
      (set-transient-map map))))

(defun vi-process-motion (move-function type)
  (if (null vi-current-pending-operator)
      (call-interactively move-function)
    (let ((region-function vi-current-pending-operator)
          (start (point))
          (end (save-excursion
                 (call-interactively move-function)
                 (point))))
      (cl-destructuring-bind (start . end)
          (cons (min start end) (max start end))
        (cl-destructuring-bind (start . end)
            (cond ((eq type 'exclusive)
                   (cons start end))
                  ((eq type 'inclusive)
                   (cons start (1+ end)))
                  ((eq type 'line)
                   (cons (save-excursion
                           (goto-char start)
                           (line-beginning-position))
                         (save-excursion
                           (goto-char end)
                           (end-of-line)
                           (unless (eobp)
                             (forward-char))
                           (point))))
                  (t
                   (user-error "Invalid motion type")))
          (save-excursion
            (funcall region-function start end)))))))

(defun vi-process-textobject (thing)
  (cl-destructuring-bind (start . end)
      (bounds-of-thing-at-point thing)
    (if (use-region-p)
        (progn
          (set-mark start)
          (goto-char end))
      (save-excursion
        (funcall vi-current-pending-operator start end)))))

(defun vi-operator-repeat-move (arg)
  (interactive "P")
  (let ((arg (or arg 1)))
    (forward-line (1- arg))))

(defun vi-operator-repeat ()
  (interactive)
  (vi-process-motion #'vi-operator-repeat-move 'line))

(defun vi-adjust-cursor ()
  (when (and (not (bolp)) (eolp))
    (backward-char)))

(defun vi-j-move ()
  (interactive)
  (call-interactively #'next-line)
  (vi-adjust-cursor))

(defun vi-j ()
  (interactive)
  (vi-process-motion #'vi-j-move 'line))

(defun vi-k-move ()
  (interactive)
  (call-interactively #'previous-line)
  (vi-adjust-cursor))

(defun vi-k ()
  (interactive)
  (vi-process-motion #'vi-k-move 'line))

(defun vi-h-move ()
  (interactive)
  (save-restriction
    (narrow-to-region (line-beginning-position) (line-end-position))
    (call-interactively #'backward-char)))

(defun vi-h ()
  (interactive)
  (vi-process-motion #'vi-h-move 'exclusive))

(defun vi-l-move ()
  (interactive)
  (save-restriction
    (narrow-to-region (line-beginning-position) (1- (line-end-position)))
    (call-interactively #'forward-char)))

(defun vi-l ()
  (interactive)
  (vi-process-motion #'vi-l-move 'exclusive))

(defun vi-gg ()
  (interactive)
  (vi-process-motion #'beginning-of-buffer 'line))

(defun vi-G ()
  (interactive)
  (vi-process-motion #'end-of-buffer 'line))

;; (defun vi-0 ()
;;   (interactive)
;;   (vi-process-motion #'beginning-of-line 'exclusive))

(defun vi-^ ()
  (interactive)
  (vi-process-motion #'back-to-indentation 'exclusive))

(defun vi-$ ()
  (interactive)
  (vi-process-motion #'end-of-line 'inclusive))

(defun vi-/ ()
  (interactive)
  (vi-process-motion #'isearch-forward-regexp 'exclusive))

(defun vi-? ()
  (interactive)
  (vi-process-motion #'isearch-backward-regexp 'exclusive))

(defun vi-search-forward-regexp (regexp n)
  (goto-char
   (save-excursion
     (save-match-data
       (forward-char)
       (re-search-forward regexp nil nil n)
       (re-search-backward regexp)
       (point)))))

(defun vi-search-backward-regexp (regexp n)
  (save-match-data
    (re-search-backward regexp nil nil n)))

(defun vi-search-forward (string n)
  (goto-char
   (save-excursion
     (save-match-data
       (forward-char)
       (search-forward string nil nil n)
       (search-backward string)
       (point)))))

(defun vi-search-backward (string n)
  (save-match-data
    (search-backward string nil nil n)))

(defun vi-n-move (arg)
  (interactive "P")
  (vi-search-forward-regexp isearch-string arg))

(defun vi-n ()
  (interactive)
  (vi-process-motion #'vi-n-move 'exclusive))

(defun vi-N-move (arg)
  (interactive "P")
  (vi-search-backward-regexp isearch-string arg))

(defun vi-N ()
  (interactive)
  (vi-process-motion #'vi-N-move 'exclusive))

(defun vi-e-move (arg)
  (interactive "P")
  (vi-search-forward-regexp "\\w\\b" arg))

(defun vi-e ()
  (interactive)
  (vi-process-motion #'vi-e-move 'inclusive))

(defun vi-w-move (arg)
  (interactive "P")
  (vi-search-forward-regexp "\\b\\w" arg))

(defun vi-w ()
  (interactive)
  (vi-process-motion #'vi-w-move 'exclusive))

(defun vi-b ()
  (interactive)
  (vi-process-motion #'backward-word 'exclusive))

(defun vi-f-move (arg)
  (interactive "P")
  (let ((string (char-to-string (read-char))))
    (save-restriction
      (narrow-to-region (line-beginning-position) (line-end-position))
      (vi-search-forward string arg))))

(defun vi-f ()
  (interactive)
  (vi-process-motion #'vi-f-move 'inclusive))

(defun vi-F-move (arg)
  (interactive "P")
  (vi-search-backward (char-to-string (read-char)) arg))

(defun vi-F ()
  (interactive)
  (vi-process-motion #'vi-F-move 'inclusive))

(defun vi-t-move (arg)
  (interactive "P")
  (let ((string (char-to-string (read-char))))
    (save-restriction
      (narrow-to-region (line-beginning-position) (line-end-position))
      (forward-char)
      (vi-search-forward string arg)
      (backward-char))))

(defun vi-t ()
  (interactive)
  (vi-process-motion #'vi-t-move 'inclusive))

(defun vi-T-move (arg)
  (interactive "P")
  (let ((string (char-to-string (read-char))))
    (vi-search-backward string arg)
    (forward-char)))

(defun vi-T ()
  (interactive)
  (vi-process-motion #'vi-T-move #'inclusive))

(defun vi-%-move ()
  (interactive)
  (cl-destructuring-bind (start . end)
      (bounds-of-thing-at-point 'sexp)
    (if (= (point) start)
        (goto-char (1- end))
      (goto-char start))))

(defun vi-% ()
  (interactive)
  (vi-process-motion #'vi-%-move #'inclusive))

(defun vi-il ()
  (interactive)
  (vi-process-textobject 'line))

(defun vi-ip ()
  (interactive)
  (vi-process-textobject 'paragraph))

(defun vi-iw ()
  (interactive)
  (vi-process-textobject 'word))

(defun vi-io ()
  (interactive)
  (vi-process-textobject 'sexp))

(defun vi-ih ()
  (interactive)
  (vi-process-textobject 'buffer))

(defun vi-y ()
  (interactive)
  (vi-process-operator #'copy-region-as-kill))

(defun vi-d ()
  (interactive)
  (vi-process-operator #'kill-region))

(defun vi-c-region (start end)
  (kill-region start end)
  (vi-mode -1))

(defun vi-c ()
  (interactive)
  (vi-process-operator #'vi-c-region))

(defun vi-= ()
  (interactive)
  (vi-process-operator #'indent-region))

(defun vi-gu ()
  (interactive)
  (vi-process-operator #'downcase-region))

(defun vi-gU ()
  (interactive)
  (vi-process-operator #'upcase-region))

(defun vi-gc ()
  (interactive)
  (vi-process-operator #'comment-region))

(defun vi-i ()
  (interactive)
  (vi-mode -1))

(defun vi-I ()
  (interactive)
  (back-to-indentation)
  (vi-mode -1))

(defun vi-a ()
  (interactive)
  (unless (eolp)
    (forward-char))
  (vi-mode -1))

(defun vi-A ()
  (interactive)
  (end-of-line)
  (vi-mode -1))

(defun vi-O ()
  (interactive)
  (back-to-indentation)
  (split-line)
  (vi-mode -1))

(defun vi-o ()
  (interactive)
  (end-of-line)
  (newline-and-indent)
  (vi-mode -1))

(defun vi-s ()
  (interactive)
  (delete-char 1)
  (vi-mode -1))

(defun vi-S ()
  (interactive)
  (back-to-indentation)
  (kill-line))

(defun vi-r ()
  (interactive)
  (let ((char (read-char)))
    (delete-char 1)
    (insert-char char)
    (backward-char)))

(defun vi-R-exit ()
  (interactive)
  (vi-mode 1)
  (overwrite-mode -1))

(defun vi-R ()
  (interactive)
  (vi-mode -1)
  (overwrite-mode 1)
  (keymap-local-set "<escape>" #'vi-R-exit))

(defun vi-v ()
  (interactive)
  (if (use-region-p)
      (deactivate-mark)
    (set-mark (point))
    (forward-char)))

(defun vi-V ()
  (interactive)
  (if (use-region-p)
      (deactivate-mark)
    (set-mark (line-beginning-position))
    (end-of-line)
    (unless (eobp)
      (forward-char))))

(defun vi-p ()
  (interactive)
  (let ((string (car kill-ring)))
    (save-excursion
      (if (eq ?\n (aref string (1- (length string))))
          (progn
            (end-of-line)
            (forward-char)
            (insert string))
        (forward-char)
        (insert string)))))

(defun vi-P ()
  (interactive)
  (let ((string (car kill-ring)))
    (save-excursion
      (if (eq ?\n (aref string (1- (length string))))
          (progn
            (beginning-of-line)
            (insert string))
        (insert string)))))

(defun vi-J ()
  (interactive)
  (forward-line)
  (delete-indentation))

(defun vi-gJ-region (start end)
  (delete-indentation nil start end))

(defun vi-gJ ()
  (interactive)
  (vi-process-operator #'vi-gJ-region))

(keymap-set vi-mode-map "<escape>" #'ignore)
(keymap-set vi-mode-map "u" #'undo)
(keymap-set vi-mode-map "U" #'undo-redo)
(keymap-set vi-mode-map "C-r" #'undo-redo)
(keymap-set vi-mode-map "." #'repeat)
(keymap-set vi-mode-map ":" #'execute-extended-command)
(keymap-set vi-mode-map ";" #'execute-extended-command)
(keymap-set vi-mode-map "C-d" #'scroll-up-command)
(keymap-set vi-mode-map "C-u" #'scroll-down-command)
(keymap-set vi-mode-map "C-o" #'pop-to-mark-command)
(keymap-set vi-mode-map "g d" #'xref-find-definitions)
(keymap-set vi-mode-map "g f" #'find-file-at-point)

(keymap-set vi-mode-map "0" #'digit-argument)
(keymap-set vi-mode-map "1" #'digit-argument)
(keymap-set vi-mode-map "2" #'digit-argument)
(keymap-set vi-mode-map "3" #'digit-argument)
(keymap-set vi-mode-map "4" #'digit-argument)
(keymap-set vi-mode-map "5" #'digit-argument)
(keymap-set vi-mode-map "6" #'digit-argument)
(keymap-set vi-mode-map "7" #'digit-argument)
(keymap-set vi-mode-map "8" #'digit-argument)
(keymap-set vi-mode-map "9" #'digit-argument)

(keymap-set vi-mode-map "m" #'point-to-register)
(keymap-set vi-mode-map "'" #'jump-to-register)
(keymap-set vi-mode-map "x" #'delete-char)
(keymap-set vi-mode-map "X" #'backward-delete-char)

(keymap-set vi-mode-map "j" #'vi-j)
(keymap-set vi-mode-map "k" #'vi-k)
(keymap-set vi-mode-map "h" #'vi-h)
(keymap-set vi-mode-map "l" #'vi-l)
(keymap-set vi-mode-map "g g" #'vi-gg)
(keymap-set vi-mode-map "G" #'vi-G)
;; (keymap-set vi-mode-map "0" #'vi-0)
(keymap-set vi-mode-map "^" #'vi-^)
(keymap-set vi-mode-map "$" #'vi-$)
(keymap-set vi-mode-map "/" #'vi-/)
(keymap-set vi-mode-map "?" #'vi-?)
(keymap-set vi-mode-map "n" #'vi-n)
(keymap-set vi-mode-map "N" #'vi-N)
(keymap-set vi-mode-map "e" #'vi-e)
(keymap-set vi-mode-map "w" #'vi-w)
(keymap-set vi-mode-map "b" #'vi-b)
(keymap-set vi-mode-map "f" #'vi-f)
(keymap-set vi-mode-map "F" #'vi-F)
(keymap-set vi-mode-map "t" #'vi-t)
(keymap-set vi-mode-map "T" #'vi-T)
(keymap-set vi-mode-map "%" #'vi-%)
(keymap-set vi-mode-map "y" #'vi-y)
(keymap-set vi-mode-map "d" #'vi-d)
(keymap-set vi-mode-map "c" #'vi-c)
(keymap-set vi-mode-map "=" #'vi-=)
(keymap-set vi-mode-map "g u" #'vi-gu)
(keymap-set vi-mode-map "g U" #'vi-gU)
(keymap-set vi-mode-map "g c" #'vi-gc)
(keymap-set vi-mode-map "i" #'vi-i)
(keymap-set vi-mode-map "I" #'vi-I)
(keymap-set vi-mode-map "a" #'vi-a)
(keymap-set vi-mode-map "A" #'vi-A)
(keymap-set vi-mode-map "O" #'vi-O)
(keymap-set vi-mode-map "o" #'vi-o)
(keymap-set vi-mode-map "s" #'vi-s)
(keymap-set vi-mode-map "S" #'vi-S)
(keymap-set vi-mode-map "r" #'vi-r)
(keymap-set vi-mode-map "R" #'vi-R)
(keymap-set vi-mode-map "v" #'vi-v)
(keymap-set vi-mode-map "V" #'vi-V)
(keymap-set vi-mode-map "p" #'vi-p)
(keymap-set vi-mode-map "P" #'vi-P)
(keymap-set vi-mode-map "J" #'vi-J)
(keymap-set vi-mode-map "g J" #'vi-gJ)

(keymap-set vi-operator-map "i l" #'vi-il)
(keymap-set vi-operator-map "i p" #'vi-ip)
(keymap-set vi-operator-map "i w" #'vi-iw)
(keymap-set vi-operator-map "i o" #'vi-io)
(keymap-set vi-operator-map "i h" #'vi-ih)

(keymap-set vi-operator-map "m" #'vi-%)
(keymap-set vi-operator-map "p" #'vi-ip)
(keymap-set vi-operator-map "o" #'vi-io)

(add-hook 'post-command-hook #'vi-post-command-set-pending-operator)

(defun vi-exit-insert ()
  (interactive)
  (vi-mode 1)
  (unless (bolp)
    (backward-char)))

(keymap-global-set "<escape>" #'vi-exit-insert)

(keymap-set vi-mode-map "SPC" init-leader-map)

(advice-add #'init-ignore-input-method-p
            :around (lambda (orig-func) (or vi-mode (funcall orig-func))))
