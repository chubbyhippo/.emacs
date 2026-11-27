;;; mark-delimited.el --- Mark text inside or around delimiters -*- lexical-binding: t; -*-

;;; Commentary:
;;
;; C-c i followed by a delimiter marks its contents.
;; C-c a followed by a delimiter marks the contents and delimiters.
;;
;; Examples, with point inside the delimiters:
;;   C-c i (  marks the contents of parentheses.
;;   C-c a "  marks the contents and surrounding quotes.
;;   C-c i t  marks an HTML/XML element's contents in web-mode.
;;   C-c a t  marks the entire HTML/XML element in web-mode.
;;
;; Tag selection requires the separately installed web-mode package
;; and a buffer currently using web-mode.
;;
;; For ordinary delimiters, place point inside the pair, not on the
;; opening delimiter.  Both paired and symmetric delimiters can span
;; multiple lines.
;;
;; Delimiter matching is text-based, not a language parser.
;; Delimiters inside strings or comments can affect matching, and an
;; unmatched delimiter may match an unrelated one farther away.

;;; Code:

(defconst mark-delimited--pairs
  '(;; Paired delimiters: opening character . closing character.
    (?\( . ?\))
    (?<  . ?>)
    (?\[ . ?\])
    (?\{ . ?\})

    ;; Symmetric delimiters: the same character opens and closes.
    (?'  . ?')
    (?-  . ?-)
    (?/  . ?/)
    (?\" . ?\")
    (?\? . ?\?)
    (?_  . ?_)
    (?`  . ?`)
    (?|  . ?|))
  "Supported opening and closing delimiters.")

(defun mark-delimited--escaped-p (position)
  "Return non-nil if the character at POSITION is backslash-escaped."
  (save-excursion
    (goto-char position)
    (let ((count 0))
      ;; Count consecutive backslashes immediately before POSITION.
      (while (eq (char-before) ?\\)
        (setq count (1+ count))
        (backward-char))
      ;; An odd number of backslashes means the character is escaped.
      (= (% count 2) 1))))

(defun mark-delimited--bounds (character)
  "Find the delimiter pair containing point for CHARACTER.
Return a cons cell containing the opening and closing positions."
  (let* (;; Accept either the opening or closing character as input.
         (pair (or (assq character mark-delimited--pairs)
                   (rassq character mark-delimited--pairs)))
         (open (car pair))
         (close (cdr pair))
         ;; Symmetric delimiters use the same opening and closing character.
         (same (eq open close))
         (pattern (and pair
                       (regexp-opt (list (char-to-string open)
                                         (char-to-string close)))))
         (origin (point))
         (depth 0)
         begin end)
    (unless pair
      (user-error "Unsupported delimiter: %c" character))

    ;; Search backward for the opening delimiter.
    (save-excursion
      (while (and (not begin)
                  (re-search-backward pattern nil t))
        (let ((pos (match-beginning 0))
              (ch (char-after (match-beginning 0))))
          ;; Ignore escaped delimiters.
          (unless (mark-delimited--escaped-p pos)
            (cond
             ;; For symmetric delimiters, use the nearest match.
             (same (setq begin pos))
             ;; Track nested pairs while moving backward.
             ((eq ch close) (setq depth (1+ depth)))
             ((zerop depth) (setq begin pos))
             (t (setq depth (1- depth))))))))

    ;; Search forward for the closing delimiter.
    (setq depth 0)
    (save-excursion
      (goto-char origin)
      (while (and (not end)
                  (re-search-forward pattern nil t))
        (let ((pos (match-beginning 0))
              (ch (char-after (match-beginning 0))))
          (unless (mark-delimited--escaped-p pos)
            (cond
             (same (setq end pos))
             ;; Track nested pairs while moving forward.
             ((eq ch open) (setq depth (1+ depth)))
             ((zerop depth) (setq end pos))
             (t (setq depth (1- depth))))))))

    (unless (and begin end)
      (user-error "No matching delimiters found around point"))
    (cons begin end)))

(defun mark-delimited--mark (character around)
  "Mark text inside CHARACTER delimiters, or AROUND them."
  (let* ((bounds (mark-delimited--bounds character))
         (begin (car bounds))
         (end (cdr bounds)))
    ;; Place point at the start and activate the mark at the end.
    ;; Exclude the delimiters unless AROUND is non-nil.
    (goto-char (if around begin (1+ begin)))
    (push-mark (if around (1+ end) end) t t)))

(defun mark-delimited-inner (character)
  "Mark text inside the chosen delimiters.
Use t to mark the content of an HTML/XML element in `web-mode'."
  (interactive (list (read-char "Mark inside delimiter (t for tag): ")))
  (if (eq character ?t)
      (if (derived-mode-p 'web-mode)
          (web-mode-element-content-select)
        (user-error "Tag selection requires web-mode"))
    (mark-delimited--mark character nil)))

(defun mark-delimited-around (character)
  "Mark text including the chosen delimiters.
Use t to mark an entire HTML/XML element in `web-mode'."
  (interactive (list (read-char "Mark around delimiter (t for tag): ")))
  (if (eq character ?t)
      (if (derived-mode-p 'web-mode)
          (web-mode-element-select)
        (user-error "Tag selection requires web-mode"))
    (mark-delimited--mark character t)))

;; Change these global bindings if they conflict with your configuration.
;; Major modes can override global bindings; for example, Org mode uses
;; C-c C-a for attachment commands.
(global-set-key (kbd "C-c i") #'mark-delimited-inner)
(global-set-key (kbd "C-c a") #'mark-delimited-around)
(global-set-key (kbd "C-c C-i") #'mark-delimited-inner)
(global-set-key (kbd "C-c C-a") #'mark-delimited-around)

(provide 'mark-delimited)
;;; mark-delimited.el ends here
