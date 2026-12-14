;;; md-preview.el --- Live rendered preview of Markdown buffers -*- lexical-binding: t; -*-

;;; Commentary:
;; Renders the current Markdown buffer into a read-only side window and
;; keeps it up to date while you edit.  Rendering is done entirely in
;; Emacs Lisp, so no external Markdown converter is needed.
;;
;; Supported: ATX and setext headings, paragraphs with hard breaks,
;; emphasis, strong, strikethrough, inline code, links (inline,
;; reference and autolinks), images, block quotes, nested ordered,
;; unordered and task lists, fenced and indented code blocks (fontified
;; with the language's major mode), horizontal rules, GFM tables with
;; column alignment, and the common inline HTML used in READMEs
;; (<details>/<summary>, <code>, <b>, <br>, <img>, ...).
;;
;; Tables are drawn with box characters and sized to the preview
;; window; cell text wraps when the table would not otherwise fit.
;;
;; Usage:
;;   M-x md-preview       toggle the preview for the current buffer
;;
;; In the preview buffer:
;;   n / p      next / previous heading
;;   TAB        next link, S-TAB previous link, RET follows a link
;;   o          jump to the source line of the text at point
;;   g          re-render
;;   q          close the preview

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'button)
(require 'url-util)

;;;; Customization

(defgroup md-preview nil
  "Live rendered Markdown preview."
  :group 'text
  :prefix "md-preview-")

(defcustom md-preview-delay 0.2
  "Seconds of idle time after an edit before the preview is re-rendered."
  :type 'number)

(defcustom md-preview-window-width 0.5
  "Width of the preview window, as a fraction of the frame or in columns."
  :type 'number)

(defcustom md-preview-max-width nil
  "Maximum rendering width in columns, or nil to use the window width."
  :type '(choice (const :tag "Window width" nil) integer))

(defcustom md-preview-sync-scroll t
  "When non-nil, keep the preview scrolled to the text at point in the source."
  :type 'boolean)

(defcustom md-preview-fontify-code-blocks t
  "When non-nil, fontify fenced code blocks with their language's major mode."
  :type 'boolean)

(defcustom md-preview-table-min-column-width 6
  "Narrowest a table column is squeezed to before the table overflows."
  :type 'integer)

(defcustom md-preview-code-languages
  '(("elisp" . emacs-lisp-mode) ("emacs-lisp" . emacs-lisp-mode)
    ("lisp" . lisp-mode) ("c" . c-mode) ("h" . c-mode)
    ("cpp" . c++-mode) ("c++" . c++-mode) ("cc" . c++-mode)
    ("cxx" . c++-mode) ("hpp" . c++-mode) ("cs" . csharp-mode)
    ("csharp" . csharp-mode) ("py" . python-mode) ("python" . python-mode)
    ("sh" . sh-mode) ("bash" . sh-mode) ("shell" . sh-mode)
    ("zsh" . sh-mode) ("console" . sh-mode)
    ("ps1" . powershell-mode) ("powershell" . powershell-mode)
    ("js" . js-mode) ("javascript" . js-mode) ("json" . js-json-mode)
    ("rust" . rust-mode) ("rs" . rust-mode) ("go" . go-mode)
    ("java" . java-mode) ("cmake" . cmake-mode)
    ("make" . makefile-mode) ("makefile" . makefile-mode)
    ("diff" . diff-mode) ("patch" . diff-mode) ("xml" . nxml-mode)
    ("html" . mhtml-mode) ("css" . css-mode) ("sql" . sql-mode)
    ("yaml" . yaml-mode) ("yml" . yaml-mode) ("toml" . conf-toml-mode)
    ("ini" . conf-mode) ("lua" . lua-mode) ("scala" . scala-mode))
  "Alist mapping fenced code block languages to major modes.
Languages not listed fall back to LANG-mode when that is a known
programming or text mode."
  :type '(alist :key-type string :value-type function))

(defface md-preview-heading-1
  '((t :inherit outline-1 :weight bold :height 1.6))
  "Face for level 1 headings.")
(defface md-preview-heading-2
  '((t :inherit outline-2 :weight bold :height 1.35))
  "Face for level 2 headings.")
(defface md-preview-heading-3
  '((t :inherit outline-3 :weight bold :height 1.2))
  "Face for level 3 headings.")
(defface md-preview-heading-4
  '((t :inherit outline-4 :weight bold :height 1.1))
  "Face for level 4 headings.")
(defface md-preview-heading-5
  '((t :inherit outline-5 :weight bold))
  "Face for level 5 headings.")
(defface md-preview-heading-6
  '((t :inherit outline-6 :weight bold))
  "Face for level 6 headings.")

(defface md-preview-heading-rule
  '((t :inherit shadow))
  "Face for the rule under level 1 and 2 headings.")

(defface md-preview-code
  '((((class color) (background dark))
     :inherit font-lock-constant-face :background "#2a2d33")
    (((class color) (background light))
     :inherit font-lock-constant-face :background "#eef0f3")
    (t :inherit font-lock-constant-face))
  "Face for inline code.")

(defface md-preview-code-block
  '((((class color) (background dark)) :background "#23262b" :extend t)
    (((class color) (background light)) :background "#f4f5f7" :extend t)
    (t :inherit fixed-pitch))
  "Face for fenced and indented code blocks.")

(defface md-preview-code-language
  '((t :inherit (shadow md-preview-code-block) :slant italic))
  "Face for the language label of a code block.")

(defface md-preview-link
  '((t :inherit link))
  "Face for links.")

(defface md-preview-strike
  '((t :strike-through t))
  "Face for strikethrough text.")

(defface md-preview-quote
  '((t :inherit font-lock-doc-face))
  "Face for block quote text.")

(defface md-preview-quote-bar
  '((t :inherit shadow))
  "Face for the bar in front of block quotes.")

(defface md-preview-bullet
  '((t :inherit font-lock-keyword-face))
  "Face for list bullets and numbers.")

(defface md-preview-task-done
  '((t :inherit success))
  "Face for checked task list boxes.")

(defface md-preview-rule
  '((t :inherit shadow))
  "Face for horizontal rules.")

(defface md-preview-table-border
  '((t :inherit shadow))
  "Face for table borders.")

(defface md-preview-table-header
  '((t :weight bold))
  "Face for table header cells.")

(defface md-preview-summary
  '((t :inherit bold))
  "Face for <summary> lines of <details> blocks.")

;;;; State

(defvar md-preview-mode)

(defvar-local md-preview--buffer nil
  "In a source buffer, its preview buffer.")

(defvar-local md-preview--source nil
  "In a preview buffer, its source buffer.")

(defvar-local md-preview--timer nil
  "In a source buffer, the pending re-render timer.")

(defvar-local md-preview--last-sync nil
  "In a source buffer, the state the preview was last scrolled to.")

(defvar-local md-preview--positions nil
  "In a preview buffer, a vector of (SOURCE-LINE . POSITION), ascending.")

(defvar-local md-preview--rendered-width nil
  "In a preview buffer, the width it was last rendered for.")

;; Dynamically bound while rendering.
(defvar md-preview--width 80)
(defvar md-preview--prefix "")
(defvar md-preview--first-prefix nil)
(defvar md-preview--text-face nil)
(defvar md-preview--list-depth 0)
(defvar md-preview--line-map nil)
(defvar md-preview--refs nil)

;;;; Block syntax

(defconst md-preview--fence-re
  "\\`\\( \\{0,3\\}\\)\\(`\\{3,\\}\\|~\\{3,\\}\\)[ \t]*\\([^ \t`]*\\)")

(defconst md-preview--heading-re
  "\\` \\{0,3\\}\\(#\\{1,6\\}\\)\\(?:[ \t]+\\(.*?\\)\\)?[ \t]*\\'")

(defconst md-preview--hr-re
  "\\` \\{0,3\\}\\([-*_]\\)\\(?:[ \t]*\\1\\)\\{2,\\}[ \t]*\\'")

(defconst md-preview--list-re
  "\\`\\( *\\)\\([-+*]\\|[0-9]\\{1,9\\}[.)]\\)\\(?:\\([ \t]+\\)\\(.*\\)\\)?\\'")

(defconst md-preview--quote-re "\\` \\{0,3\\}>")

(defconst md-preview--summary-re
  "\\`[ \t]*\\(?:<details[^>]*>[ \t]*\\)?<summary>\\(.*?\\)</summary>[ \t]*\\'")

(defconst md-preview--html-skip-re
  "\\`[ \t]*</?\\(?:details\\|div\\|p\\|center\\|summary\\)\\(?:[ \t][^>]*\\)?>[ \t]*\\'")

(defconst md-preview--refdef-re
  "\\` \\{0,3\\}\\[\\([^]^][^]]*\\)\\]:[ \t]*\\([^ \t]+\\)")

(defconst md-preview--table-delim-re
  "\\`[ \t]*|?\\(?:[ \t]*:?-+:?[ \t]*|\\)*[ \t]*:?-+:?[ \t]*|?[ \t]*\\'")

(defun md-preview--blank-p (line)
  "Return non-nil if LINE is empty or whitespace."
  (string-match-p "\\`[ \t]*\\'" line))

(defun md-preview--indentation (line)
  "Return the number of leading spaces in LINE."
  (string-match "\\` *" line)
  (match-end 0))

(defun md-preview--strip-indent (line count)
  "Remove up to COUNT leading spaces from LINE."
  (let ((i 0) (n (length line)))
    (while (and (< i count) (< i n) (eq (aref line i) ?\s))
      (cl-incf i))
    (substring line i)))

(defun md-preview--expand-tabs (line)
  "Expand tabs in LINE to four-column tab stops."
  (if (not (string-search "\t" line))
      line
    (let ((col 0) (out nil))
      (dotimes (i (length line))
        (let ((c (aref line i)))
          (if (eq c ?\t)
              (let ((k (- 4 (% col 4))))
                (push (make-string k ?\s) out)
                (setq col (+ col k)))
            (push (string c) out)
            (cl-incf col))))
      (apply #'concat (nreverse out)))))

(defun md-preview--split-lines (text)
  "Split TEXT into a list of (LINE-NUMBER . LINE)."
  (let ((num 0))
    (mapcar (lambda (line)
              (cl-incf num)
              (cons num (md-preview--expand-tabs (string-trim-right line "\r"))))
            (split-string text "\n"))))

(defun md-preview--list-interrupts-p (line)
  "Return non-nil if LINE starts a list item that can interrupt a paragraph."
  (when (string-match md-preview--list-re line)
    (let ((marker (match-string 2 line))
          (content (match-string 4 line)))
      (and content
           (not (md-preview--blank-p content))
           (or (not (string-match-p "\\`[0-9]" marker))
               (string-match-p "\\`1[.)]" marker))))))

(defun md-preview--interrupts-p (v j)
  "Return non-nil if line J of V ends a paragraph."
  (let ((line (cdr (aref v j))))
    (or (md-preview--blank-p line)
        (string-match-p md-preview--fence-re line)
        (string-match-p md-preview--heading-re line)
        (string-match-p md-preview--hr-re line)
        (string-match-p md-preview--quote-re line)
        (string-match-p "\\`[ \t]*<!--" line)
        (string-match-p md-preview--summary-re line)
        (string-match-p md-preview--html-skip-re line)
        (md-preview--list-interrupts-p line)
        (md-preview--table-start-p v j))))

;;;; Block parsing

(defun md-preview--parse (lines)
  "Parse LINES, a list of (LINE-NUMBER . TEXT), into a list of blocks."
  (let* ((v (vconcat lines)) (n (length v)) (i 0) (blank nil) (blocks nil))
    (while (< i n)
      (if (md-preview--blank-p (cdr (aref v i)))
          (setq blank t
                i (1+ i))
        (let ((res (md-preview--parse-block v i)))
          (when (car res)
            (push (append (car res) (list :blank-before blank)) blocks)
            (setq blank nil))
          (setq i (cdr res)))))
    (nreverse blocks)))

(defun md-preview--parse-block (v i)
  "Parse the block starting at line I of V.
Return (BLOCK . NEXT-INDEX); BLOCK is nil for lines that render nothing."
  (let* ((lnum (car (aref v i)))
         (line (cdr (aref v i))))
    (cond
     ((string-match-p md-preview--fence-re line)
      (md-preview--parse-fence v i))
     ((string-match md-preview--heading-re line)
      (cons (list :type 'heading :lnum lnum
                  :level (length (match-string 1 line))
                  :text (md-preview--strip-closing-hashes
                         (or (match-string 2 line) "")))
            (1+ i)))
     ((string-match-p md-preview--hr-re line)
      (cons (list :type 'hr :lnum lnum) (1+ i)))
     ((string-match-p "\\`[ \t]*<!--" line)
      (md-preview--skip-comment v i))
     ((string-match md-preview--summary-re line)
      (cons (list :type 'summary :lnum lnum :text (match-string 1 line))
            (1+ i)))
     ((string-match-p md-preview--html-skip-re line)
      (cons nil (1+ i)))
     ((string-match-p md-preview--quote-re line)
      (md-preview--parse-quote v i))
     ((string-match-p md-preview--list-re line)
      (md-preview--parse-list v i))
     ((md-preview--table-start-p v i)
      (md-preview--parse-table v i))
     ((string-match-p "\\` \\{4,\\}" line)
      (md-preview--parse-indented-code v i))
     ((string-match-p md-preview--refdef-re line)
      (cons nil (1+ i)))
     (t
      (md-preview--parse-paragraph v i)))))

(defun md-preview--strip-closing-hashes (text)
  "Remove an optional closing sequence of #s from heading TEXT."
  (cond
   ((string-match-p "\\`#+\\'" text) "")
   ((string-match "[ \t]+#+[ \t]*\\'" text) (substring text 0 (match-beginning 0)))
   (t text)))

(defun md-preview--skip-comment (v i)
  "Skip the HTML comment starting at line I of V."
  (let ((j i) (n (length v)))
    (while (and (< j n) (not (string-search "-->" (cdr (aref v j)))))
      (cl-incf j))
    (cons nil (min n (1+ j)))))

(defun md-preview--parse-fence (v i)
  "Parse the fenced code block starting at line I of V."
  (let* ((line (cdr (aref v i)))
         (_ (string-match md-preview--fence-re line))
         (indent (length (match-string 1 line)))
         (fence (match-string 2 line))
         (lang (match-string 3 line))
         (close-re (concat "\\` \\{0,3\\}" (regexp-quote (substring fence 0 1))
                           "\\{" (number-to-string (length fence)) ",\\}[ \t]*\\'"))
         (n (length v))
         (j (1+ i))
         (lines nil))
    (while (and (< j n) (not (string-match-p close-re (cdr (aref v j)))))
      (push (cons (car (aref v j)) (md-preview--strip-indent (cdr (aref v j)) indent))
            lines)
      (cl-incf j))
    (cons (list :type 'code :lnum (car (aref v i))
                :lang (and (not (string-empty-p lang)) lang)
                :lines (nreverse lines))
          (min n (1+ j)))))

(defun md-preview--parse-indented-code (v i)
  "Parse the indented code block starting at line I of V."
  (let ((n (length v)) (j i) (last i) (lines nil))
    (while (and (< j n)
                (let ((l (cdr (aref v j))))
                  (or (md-preview--blank-p l) (string-match-p "\\` \\{4,\\}" l))))
      (unless (md-preview--blank-p (cdr (aref v j)))
        (setq last j))
      (cl-incf j))
    (cl-loop for k from i to last
             do (push (cons (car (aref v k)) (md-preview--strip-indent (cdr (aref v k)) 4))
                      lines))
    (cons (list :type 'code :lnum (car (aref v i)) :lines (nreverse lines))
          (1+ last))))

(defun md-preview--parse-quote (v i)
  "Parse the block quote starting at line I of V."
  (let ((n (length v)) (j i) (lines nil))
    (while (and (< j n)
                (let ((l (cdr (aref v j))))
                  (or (string-match-p md-preview--quote-re l)
                      ;; Lazy continuation of a quoted paragraph.
                      (and lines
                           (not (md-preview--blank-p (cdr (car lines))))
                           (not (md-preview--interrupts-p v j))))))
      (let ((l (cdr (aref v j))))
        (push (cons (car (aref v j))
                    (if (string-match "\\` \\{0,3\\}> ?" l)
                        (substring l (match-end 0))
                      l))
              lines))
      (cl-incf j))
    (cons (list :type 'quote :lnum (car (aref v i)) :lines (nreverse lines)) j)))

(defun md-preview--list-marker (line)
  "Return (ORDERED . KIND) for the list item on LINE, or nil."
  (when (and (string-match md-preview--list-re line)
             (not (string-match-p md-preview--hr-re line)))
    (let ((marker (match-string 2 line)))
      (if (string-match-p "\\`[0-9]" marker)
          (cons t (substring marker -1))
        (cons nil marker)))))

(defun md-preview--parse-list (v i)
  "Parse the list starting at line I of V."
  (let* ((n (length v))
         (first (cdr (aref v i)))
         (kind (md-preview--list-marker first))
         (start (if (car kind)
                    (progn (string-match md-preview--list-re first)
                           (string-to-number (match-string 2 first)))
                  1))
         (items nil) (loose nil) (j i) (last-content i) (done nil))
    (while (and (< j n) (not done))
      (let* ((l (cdr (aref v j)))
             (_ (string-match md-preview--list-re l))
             (indent (length (match-string 1 l)))
             (marker (match-string 2 l))
             (spaces (and (match-beginning 3) (length (match-string 3 l))))
             (content (or (match-string 4 l) ""))
             (wide (and spaces (> spaces 4)))
             (content-indent (+ indent (length marker)
                                (if (or (null spaces) wide (string-empty-p content))
                                    1
                                  spaces)))
             (item-lines (list (cons (car (aref v j))
                                     (if wide
                                         (concat (make-string (1- spaces) ?\s) content)
                                       content))))
             (k (1+ j)) (prev-blank nil) (item-done nil))
        (setq last-content j)
        (while (and (< k n) (not item-done))
          (let ((kl (cdr (aref v k))))
            (cond
             ((md-preview--blank-p kl)
              (push (cons (car (aref v k)) "") item-lines)
              (setq prev-blank t)
              (cl-incf k))
             ((>= (md-preview--indentation kl) content-indent)
              (push (cons (car (aref v k)) (substring kl content-indent)) item-lines)
              (setq prev-blank nil last-content k)
              (cl-incf k))
             ((and (not prev-blank)
                   (not (md-preview--interrupts-p v k))
                   (not (md-preview--list-marker kl)))
              ;; Lazy paragraph continuation.
              (push (cons (car (aref v k)) (string-trim-left kl)) item-lines)
              (setq last-content k)
              (cl-incf k))
             (t (setq item-done t)))))
        (while (and item-lines (md-preview--blank-p (cdr (car item-lines))))
          (pop item-lines))
        (push (nreverse item-lines) items)
        (if (and (< k n) (equal (md-preview--list-marker (cdr (aref v k))) kind))
            (progn
              (when prev-blank (setq loose t))
              (setq j k))
          (setq done t))))
    (cons (list :type 'list :lnum (car (aref v i))
                :ordered (car kind) :start start :loose loose
                :items (nreverse items))
          (1+ last-content))))

(defun md-preview--split-row (line)
  "Split table row LINE into a list of trimmed cell strings."
  (let* ((s (string-trim line))
         (n (length s))
         (i (if (and (> n 0) (eq (aref s 0) ?|)) 1 0))
         (cells nil) (buf nil) (trailing nil))
    (while (< i n)
      (let ((c (aref s i)))
        (setq trailing nil)
        (cond
         ((and (eq c ?\\) (< (1+ i) n) (eq (aref s (1+ i)) ?|))
          (push "|" buf)
          (setq i (+ i 2)))
         ((eq c ?`)
          (let ((j i))
            (while (and (< j n) (eq (aref s j) ?`)) (cl-incf j))
            (let ((close (md-preview--find-backticks s j (- j i))))
              (if close
                  (let ((end (+ close (- j i))))
                    (push (string-replace "\\|" "|" (substring s i end)) buf)
                    (setq i end))
                (push (substring s i j) buf)
                (setq i j)))))
         ((eq c ?|)
          (push (apply #'concat (nreverse buf)) cells)
          (setq buf nil trailing t i (1+ i)))
         (t (push (string c) buf)
            (cl-incf i)))))
    (unless (and trailing (null buf))
      (push (apply #'concat (nreverse buf)) cells))
    (mapcar #'string-trim (nreverse cells))))

(defun md-preview--table-start-p (v i)
  "Return non-nil if a GFM table starts at line I of V."
  (and (< (1+ i) (length v))
       (let ((head (cdr (aref v i)))
             (delim (cdr (aref v (1+ i)))))
         (and (string-search "|" head)
              (string-search "|" delim)
              (string-match-p md-preview--table-delim-re delim)
              (= (length (md-preview--split-row head))
                 (length (md-preview--split-row delim)))))))

(defun md-preview--parse-table (v i)
  "Parse the table starting at line I of V."
  (let* ((n (length v))
         (aligns (mapcar (lambda (d)
                           (let ((l (string-prefix-p ":" d))
                                 (r (string-suffix-p ":" d)))
                             (cond ((and l r) 'center) (r 'right) (t 'left))))
                         (md-preview--split-row (cdr (aref v (1+ i))))))
         (rows (list (cons (car (aref v i)) (md-preview--split-row (cdr (aref v i))))))
         (j (+ i 2)))
    (while (and (< j n)
                (let ((l (cdr (aref v j))))
                  (and (string-search "|" l)
                       (not (string-match-p md-preview--quote-re l))
                       (not (string-match-p md-preview--fence-re l))
                       (not (string-match-p md-preview--heading-re l)))))
      (push (cons (car (aref v j)) (md-preview--split-row (cdr (aref v j)))) rows)
      (cl-incf j))
    (cons (list :type 'table :lnum (car (aref v i)) :aligns aligns
                :rows (nreverse rows))
          j)))

(defun md-preview--parse-paragraph (v i)
  "Parse the paragraph (or setext heading) starting at line I of V."
  (let ((n (length v)) (j (1+ i)) (lines (list (aref v i))) (level nil) (done nil))
    (while (and (< j n) (not done))
      (let ((l (cdr (aref v j))))
        (cond
         ((string-match-p "\\` \\{0,3\\}=+[ \t]*\\'" l)
          (setq level 1 done t j (1+ j)))
         ((string-match-p "\\` \\{0,3\\}-+[ \t]*\\'" l)
          (setq level 2 done t j (1+ j)))
         ((md-preview--interrupts-p v j)
          (setq done t))
         (t (push (aref v j) lines)
            (cl-incf j)))))
    (setq lines (nreverse lines))
    (cons (if level
              (list :type 'heading :lnum (car (aref v i)) :level level
                    :text (mapconcat (lambda (e) (string-trim (cdr e))) lines " "))
            (list :type 'paragraph :lnum (car (aref v i)) :lines lines))
          j)))

(defun md-preview--normalize-ref (label)
  "Normalize reference LABEL for lookup."
  (downcase (replace-regexp-in-string "[ \t\n]+" " " (string-trim label))))

(defun md-preview--collect-refs (lines)
  "Record link reference definitions in LINES into `md-preview--refs'."
  (let ((in-fence nil))
    (dolist (e lines)
      (let ((l (cdr e)))
        (cond
         ((string-match-p md-preview--fence-re l) (setq in-fence (not in-fence)))
         ((and (not in-fence) (string-match md-preview--refdef-re l))
          (let ((url (match-string 2 l)))
            (when (string-match "\\`<\\(.*\\)>\\'" url)
              (setq url (match-string 1 url)))
            (puthash (md-preview--normalize-ref (match-string 1 l)) url
                     md-preview--refs))))))))

;;;; Inline rendering

(defconst md-preview--entities
  '(("amp" . "&") ("lt" . "<") ("gt" . ">") ("quot" . "\"") ("apos" . "'")
    ("nbsp" . "\u00a0") ("mdash" . "—") ("ndash" . "–") ("hellip" . "…")
    ("copy" . "©") ("reg" . "®") ("trade" . "™") ("times" . "×")
    ("rarr" . "→") ("larr" . "←") ("uarr" . "↑") ("darr" . "↓")
    ("middot" . "·") ("bull" . "•") ("deg" . "°") ("le" . "≤") ("ge" . "≥")
    ("ne" . "≠") ("plusmn" . "±") ("laquo" . "«") ("raquo" . "»")
    ("check" . "✓") ("emsp" . " ") ("ensp" . " ") ("thinsp" . " "))
  "HTML entities decoded in Markdown text.")

(defconst md-preview--paired-tags
  '(("code" . md-preview-code) ("kbd" . md-preview-code) ("tt" . md-preview-code)
    ("samp" . md-preview-code) ("b" . bold) ("strong" . bold) ("i" . italic)
    ("em" . italic) ("s" . md-preview-strike) ("del" . md-preview-strike)
    ("strike" . md-preview-strike) ("u" . underline) ("ins" . underline)
    ("mark" . highlight) ("sup" . nil) ("sub" . nil) ("span" . nil)
    ("small" . nil) ("summary" . md-preview-summary))
  "Inline HTML tags rendered with a face (nil means plain text).")

(define-button-type 'md-preview-link
  'action #'md-preview--follow-link
  'follow-link t
  'face nil
  'mouse-face 'highlight)

(defun md-preview--space-p (c)
  "Return non-nil if C is whitespace."
  (memq c '(?\s ?\t ?\n ?\u00a0)))

(defun md-preview--word-char-p (c)
  "Return non-nil if C is a letter or digit."
  (memq (get-char-code-property c 'general-category)
        '(Lu Ll Lt Lm Lo Nd Nl No)))

(defun md-preview--add-face (str face)
  "Return a copy of STR with FACE added below its existing faces."
  (let ((s (copy-sequence str)))
    (add-face-text-property 0 (length s) face t s)
    s))

(defun md-preview--inline (s)
  "Render the inline Markdown in S and return a propertized string."
  (let ((i 0) (n (length s)) (lit 0) (out nil))
    (while (< i n)
      (let ((res (md-preview--inline-at s i)))
        (if (not res)
            (cl-incf i)
          (when (< lit i) (push (substring s lit i) out))
          (push (car res) out)
          (setq i (cdr res) lit i))))
    (when (< lit n) (push (substring s lit n) out))
    (apply #'concat (nreverse out))))

(defun md-preview--inline-at (s i)
  "Try to render an inline construct at index I of S.
Return (STRING . END) or nil when the character is plain text."
  (pcase (aref s i)
    (?\\ (md-preview--inline-escape s i))
    (?` (md-preview--inline-code s i))
    (?! (and (< (1+ i) (length s)) (eq (aref s (1+ i)) ?\[)
             (md-preview--inline-link s (1+ i) t)))
    (?\[ (md-preview--inline-link s i nil))
    (?< (md-preview--inline-tag s i))
    ((or ?* ?_) (md-preview--inline-emphasis s i))
    (?~ (md-preview--inline-strike s i))
    (?& (md-preview--inline-entity s i))
    (?h (md-preview--inline-url s i))
    (_ nil)))

(defun md-preview--inline-escape (s i)
  "Render a backslash escape at index I of S."
  (when (and (< (1+ i) (length s))
             (string-match-p "[!-/:-@[-`{-~]" (string (aref s (1+ i)))))
    (cons (string (aref s (1+ i))) (+ i 2))))

(defun md-preview--find-backticks (s start len)
  "Return the index of the next run of exactly LEN backticks in S from START."
  (let ((pos start) (found nil))
    (while (and (not found) (string-match "`+" s pos))
      (if (= (- (match-end 0) (match-beginning 0)) len)
          (setq found (match-beginning 0))
        (setq pos (match-end 0))))
    found))

(defun md-preview--inline-code (s i)
  "Render the code span starting at index I of S."
  (let ((n (length s)) (j i))
    (while (and (< j n) (eq (aref s j) ?`)) (cl-incf j))
    (let* ((len (- j i))
           (close (md-preview--find-backticks s j len)))
      (if (not close)
          (cons (substring s i j) j)
        (let ((code (string-replace "\n" " " (substring s j close))))
          (when (and (string-match-p "\\` .* \\'" code)
                     (string-match-p "[^ ]" code))
            (setq code (substring code 1 -1)))
          (cons (propertize code 'face 'md-preview-code) (+ close len)))))))

(defun md-preview--skip-code-span (s p)
  "If a closed code span starts at index P of S, return its end, else nil."
  (let ((n (length s)) (q p))
    (while (and (< q n) (eq (aref s q) ?`)) (cl-incf q))
    (let ((close (md-preview--find-backticks s q (- q p))))
      (and close (+ close (- q p))))))

(defun md-preview--matching-bracket (s i)
  "Return the index of the `]' matching the `[' at index I of S."
  (let ((n (length s)) (p (1+ i)) (depth 1) (found nil))
    (while (and (< p n) (not found))
      (let ((c (aref s p)))
        (cond
         ((eq c ?\\) (setq p (+ p 2)))
         ((eq c ?`) (setq p (or (md-preview--skip-code-span s p) (1+ p))))
         ((eq c ?\[) (cl-incf depth) (cl-incf p))
         ((eq c ?\]) (cl-decf depth)
          (if (= depth 0) (setq found p) (cl-incf p)))
         (t (cl-incf p)))))
    found))

(defun md-preview--matching-paren (s i)
  "Return the index of the `)' matching the `(' at index I of S."
  (let ((n (length s)) (p (1+ i)) (depth 1) (found nil))
    (while (and (< p n) (not found))
      (let ((c (aref s p)))
        (cond
         ((eq c ?\\) (setq p (+ p 2)))
         ((eq c ?\() (cl-incf depth) (cl-incf p))
         ((eq c ?\)) (cl-decf depth)
          (if (= depth 0) (setq found p) (cl-incf p)))
         (t (cl-incf p)))))
    found))

(defun md-preview--link-destination (dest)
  "Return the URL part of link destination DEST, dropping any title."
  (cond
   ((string-match "\\`<\\([^>]*\\)>" dest) (match-string 1 dest))
   ((string-match "\\`[^ \t\n]*" dest) (match-string 0 dest))
   (t dest)))

(defun md-preview--lookup-ref (label)
  "Return the URL for reference LABEL, or nil."
  (and md-preview--refs
       (gethash (md-preview--normalize-ref label) md-preview--refs)))

(defun md-preview--inline-link (s i image)
  "Render the link (or image when IMAGE) whose `[' is at index I of S."
  (let ((close (md-preview--matching-bracket s i))
        (n (length s)))
    (when close
      (let ((label (substring s (1+ i) close))
            (after (1+ close))
            (url nil) (end nil))
        (cond
         ((and (< after n) (eq (aref s after) ?\())
          (let ((pclose (md-preview--matching-paren s after)))
            (when pclose
              (setq url (md-preview--link-destination
                         (string-trim (substring s (1+ after) pclose)))
                    end (1+ pclose)))))
         ((and (< after n) (eq (aref s after) ?\[))
          (let ((rclose (string-search "]" s after)))
            (when rclose
              (let ((ref (substring s (1+ after) rclose)))
                (setq url (md-preview--lookup-ref (if (string-empty-p ref) label ref))
                      end (1+ rclose))))))
         (t (setq url (md-preview--lookup-ref label)
                  end after)))
        (when url
          (cons (if image
                    (md-preview--image label url)
                  (md-preview--link (md-preview--inline label) url))
                end))))))

(defun md-preview--link (text url)
  "Return TEXT made into a button that follows URL."
  (make-text-button (md-preview--add-face (if (string-empty-p text) url text) 'md-preview-link)
                    nil 'type 'md-preview-link 'md-preview-url url 'help-echo url))

(defun md-preview--external-url-p (url)
  "Return non-nil if URL has a scheme (and is not a Windows drive path)."
  (and (string-match-p "\\`[a-zA-Z][a-zA-Z0-9+.-]*:" url)
       (not (string-match-p "\\`[a-zA-Z]:[/\\\\]" url))))

(defun md-preview--image (alt src)
  "Render an image with ALT text and source SRC."
  (let* ((file (and (not (md-preview--external-url-p src))
                    (expand-file-name (url-unhex-string (car (split-string src "[?#]"))))))
         (label (if (string-empty-p alt) "image" alt)))
    (if (and file (display-images-p) (file-readable-p file)
             (image-supported-file-p file))
        (propertize "*" 'display
                    (create-image file nil nil
                                  :max-width (* (md-preview--avail) (frame-char-width))
                                  :max-height (* 30 (frame-char-height))))
      (md-preview--link (propertize (concat "[image: " label "]") 'face 'shadow) src))))

(defun md-preview--attr (attrs name)
  "Return the value of attribute NAME in the HTML attribute string ATTRS."
  (let ((case-fold-search t))
    (when (string-match
           (concat "\\_<" name "[ \t]*=[ \t]*"
                   "\\(?:\"\\([^\"]*\\)\"\\|'\\([^']*\\)'\\|\\([^ \t>]+\\)\\)")
           attrs)
      (or (match-string 1 attrs) (match-string 2 attrs) (match-string 3 attrs)))))

(defun md-preview--decode-entities (s)
  "Decode HTML entities in S."
  (replace-regexp-in-string
   "&\\(#[0-9]+\\|#[xX][0-9a-fA-F]+\\|[a-zA-Z][a-zA-Z0-9]*\\);"
   (lambda (m) (or (md-preview--entity (match-string 1 m)) m))
   s t t))

(defun md-preview--entity (name)
  "Return the string for HTML entity NAME, or nil."
  (cond
   ((string-match "\\`#[xX]\\([0-9a-fA-F]+\\)\\'" name)
    (string (string-to-number (match-string 1 name) 16)))
   ((string-match "\\`#\\([0-9]+\\)\\'" name)
    (string (string-to-number (match-string 1 name))))
   (t (cdr (assoc name md-preview--entities)))))

(defun md-preview--inline-entity (s i)
  "Render the HTML entity at index I of S."
  (when (eq (string-match "&\\(#[0-9]+\\|#[xX][0-9a-fA-F]+\\|[a-zA-Z][a-zA-Z0-9]*\\);"
                          s i)
            i)
    (let ((end (match-end 0))
          (ch (md-preview--entity (match-string 1 s))))
      (when ch (cons ch end)))))

(defun md-preview--inline-tag (s i)
  "Render the autolink, comment or inline HTML tag at index I of S."
  (let ((case-fold-search t))
    (cond
     ((eq (string-match "<\\([a-zA-Z][a-zA-Z0-9+.-]*:[^ \t<>]*\\)>" s i) i)
      (let ((url (match-string 1 s)))
        (cons (md-preview--link (copy-sequence url) url) (match-end 0))))
     ((eq (string-match "<\\([^ \t<>@]+@[^ \t<>@]+\\.[^ \t<>@]+\\)>" s i) i)
      (let ((addr (match-string 1 s)))
        (cons (md-preview--link (copy-sequence addr) (concat "mailto:" addr))
              (match-end 0))))
     ((eq (string-match "<!--\\(?:.\\|\n\\)*?-->" s i) i)
      (cons "" (match-end 0)))
     ((eq (string-match "<\\(/?\\)\\([a-zA-Z][a-zA-Z0-9]*\\)\\([^>]*\\)>" s i) i)
      (let ((closing (string= (match-string 1 s) "/"))
            (tag (downcase (match-string 2 s)))
            (attrs (match-string 3 s))
            (end (match-end 0)))
        (cond
         (closing (cons "" end))
         ((string= tag "br") (cons "\n" end))
         ((string= tag "img")
          (cons (md-preview--image (or (md-preview--attr attrs "alt") "")
                                   (or (md-preview--attr attrs "src") ""))
                end))
         ((string= tag "a")
          (let ((close (md-preview--find-close-tag s end tag))
                (href (md-preview--attr attrs "href")))
            (if (not close)
                (cons "" end)
              (let ((inner (md-preview--inline (substring s end (car close)))))
                (cons (if href (md-preview--link inner href) inner) (cdr close))))))
         ((assoc tag md-preview--paired-tags)
          (let ((close (md-preview--find-close-tag s end tag))
                (face (cdr (assoc tag md-preview--paired-tags))))
            (if (not close)
                (cons "" end)
              (let* ((inner (substring s end (car close)))
                     (str (if (eq face 'md-preview-code)
                              (propertize (md-preview--decode-entities inner)
                                          'face face)
                            (md-preview--inline inner))))
                (when (and face (not (eq face 'md-preview-code)))
                  (setq str (md-preview--add-face str face)))
                (cons str (cdr close))))))
         (t (cons "" end)))))
     (t nil))))

(defun md-preview--find-close-tag (s start tag)
  "Return (BEG . END) of the closing TAG in S after START, or nil."
  (let ((case-fold-search t))
    (when (string-match (concat "</" (regexp-quote tag) "[ \t]*>") s start)
      (cons (match-beginning 0) (match-end 0)))))

(defun md-preview--find-closer (s start c k loose)
  "Find a closing run of K characters C in S after START.
When LOOSE is non-nil, a longer run is also accepted."
  (let ((n (length s)) (p start) (found nil))
    (while (and (not found) (< p n))
      (let ((ch (aref s p)))
        (cond
         ((eq ch ?\\) (setq p (+ p 2)))
         ((eq ch ?`) (setq p (or (md-preview--skip-code-span s p) (1+ p))))
         ((eq ch c)
          (let ((q p))
            (while (and (< q n) (eq (aref s q) c)) (cl-incf q))
            (when (and (> p start)
                       (if loose (>= (- q p) k) (= (- q p) k))
                       (not (md-preview--space-p (aref s (1- p))))
                       (or (not (eq c ?_))
                           (>= q n)
                           (not (md-preview--word-char-p (aref s q)))))
              (setq found p))
            (setq p q)))
         (t (cl-incf p)))))
    found))

(defun md-preview--inline-emphasis (s i)
  "Render emphasis delimited by `*' or `_' starting at index I of S."
  (let* ((n (length s)) (c (aref s i)) (j i))
    (while (and (< j n) (eq (aref s j) c)) (cl-incf j))
    (let ((run (- j i)))
      (if (or (>= j n)
              (md-preview--space-p (aref s j))
              (and (eq c ?_) (> i 0) (md-preview--word-char-p (aref s (1- i)))))
          (cons (substring s i j) j)
        (or (cl-loop for loose in '(nil t)
                     thereis
                     (cl-loop for k from (min run 3) downto 1
                              for close = (md-preview--find-closer s j c k loose)
                              when close
                              return
                              (let ((inner (md-preview--inline (substring s j close)))
                                    (face (pcase k (1 'italic) (2 'bold) (_ '(bold italic)))))
                                (cons (concat (substring s i (- j k))
                                              (md-preview--add-face inner face))
                                      (+ close k)))))
            (cons (substring s i j) j))))))

(defun md-preview--inline-strike (s i)
  "Render `~~strikethrough~~' starting at index I of S."
  (let ((n (length s)))
    (when (and (< (+ i 2) n)
               (eq (aref s (1+ i)) ?~)
               (not (md-preview--space-p (aref s (+ i 2)))))
      (let ((close (md-preview--find-closer s (+ i 2) ?~ 2 nil)))
        (when close
          (cons (md-preview--add-face (md-preview--inline (substring s (+ i 2) close))
                                      'md-preview-strike)
                (+ close 2)))))))

(defun md-preview--inline-url (s i)
  "Render a bare http(s) URL starting at index I of S."
  (when (and (or (= i 0) (not (md-preview--word-char-p (aref s (1- i)))))
             (string-prefix-p "http" (substring s i (min (length s) (+ i 4))))
             (eq (string-match "https?://[^ \t\n<>\"`]+" s i) i))
    (let ((end (match-end 0)))
      (while (and (> end i)
                  (let ((ch (aref s (1- end))))
                    (or (memq ch '(?. ?, ?: ?\; ?! ?? ?' ?* ?_))
                        (and (eq ch ?\))
                             (let ((url (substring s i end)))
                               (> (cl-count ?\) url) (cl-count ?\( url)))))))
        (cl-decf end))
      (let ((url (substring s i end)))
        (cons (md-preview--link (copy-sequence url) url) end)))))

;;;; Text layout

(defun md-preview--avail ()
  "Return the columns available for content at the current nesting."
  (max 10 (- md-preview--width (string-width md-preview--prefix))))

(defun md-preview--split-words (s)
  "Split S at whitespace into a list of (WORD . SEPARATOR).
SEPARATOR is the propertized space before WORD, or nil."
  (let ((pos 0) (n (length s)) (sep nil) (words nil))
    (while (< pos n)
      (if (string-match "[ \t]+" s pos)
          (let ((b (match-beginning 0)) (e (match-end 0)))
            (when (> b pos)
              (push (cons (substring s pos b) sep) words))
            (setq sep (substring s b (1+ b)) pos e))
        (push (cons (substring s pos) sep) words)
        (setq pos n)))
    (nreverse words)))

(defun md-preview--chop (word width)
  "Break WORD into pieces no wider than WIDTH."
  (let ((chunks nil) (start 0) (cw 0) (i 0) (n (length word)))
    (while (< i n)
      (let ((chw (char-width (aref word i))))
        (when (and (> (+ cw chw) width) (> i start))
          (push (substring word start i) chunks)
          (setq start i cw 0))
        (setq cw (+ cw chw))
        (cl-incf i)))
    (push (substring word start) chunks)
    (nreverse chunks)))

(defun md-preview--wrap (str width &optional hard)
  "Word-wrap propertized STR to WIDTH columns, returning a list of lines.
Newlines in STR force line breaks.  With HARD, words wider than WIDTH
are broken; otherwise they overflow."
  (let ((result nil))
    (dolist (para (split-string str "\n"))
      (let ((cur nil) (cur-w 0) (words (md-preview--split-words para)))
        (if (null words)
            (push "" result)
          (dolist (entry words)
            (let* ((w (car entry)) (ww (string-width w)))
              (when (and cur (> (+ cur-w 1 ww) width))
                (push cur result)
                (setq cur nil cur-w 0))
              (if cur
                  (setq cur (concat cur (or (cdr entry) " ") w)
                        cur-w (+ cur-w 1 ww))
                (if (and hard (> ww width))
                    (let ((chunks (md-preview--chop w width)))
                      (dolist (chunk (butlast chunks)) (push chunk result))
                      (setq cur (car (last chunks)) cur-w (string-width cur)))
                  (setq cur w cur-w ww)))))
          (push cur result))))
    (nreverse result)))

(defun md-preview--pad (s width align)
  "Pad S to WIDTH columns according to ALIGN (left, right or center)."
  (let ((gap (max 0 (- width (string-width s)))))
    (pcase align
      ('right (concat (make-string gap ?\s) s))
      ('center (let ((l (/ gap 2)))
                 (concat (make-string l ?\s) s (make-string (- gap l) ?\s))))
      (_ (concat s (make-string gap ?\s))))))

;;;; Output

(defun md-preview--emit (text lnum &optional newline-face)
  "Insert TEXT as one output line mapped to source line LNUM.
NEWLINE-FACE, when non-nil, is put on the line's newline."
  (let ((start (point))
        (prefix (or md-preview--first-prefix md-preview--prefix)))
    (setq md-preview--first-prefix nil)
    (when md-preview--text-face
      (setq text (md-preview--add-face text md-preview--text-face)))
    (insert prefix text (if newline-face (propertize "\n" 'face newline-face) "\n"))
    (when lnum
      (put-text-property start (point) 'md-preview-line lnum)
      (unless (eql lnum (car (car md-preview--line-map)))
        (push (cons lnum start) md-preview--line-map)))))

(defun md-preview--emit-blank ()
  "Insert an empty output line, keeping container bars."
  (insert (string-trim-right md-preview--prefix) "\n"))

(defun md-preview--render-blocks (blocks tight)
  "Render BLOCKS.
When TIGHT, separate blocks with a blank line only where the source
had one; otherwise always."
  (let ((first t))
    (dolist (b blocks)
      (unless first
        (when (or (not tight) (plist-get b :blank-before))
          (md-preview--emit-blank)))
      (setq first nil)
      (md-preview--render-block b))))

(defun md-preview--render-nested (first rest lines tight &optional face)
  "Render LINES as nested blocks with line prefixes FIRST and REST.
TIGHT is passed to `md-preview--render-blocks'; FACE is added to text."
  (let ((blocks (md-preview--parse lines)))
    (let ((md-preview--first-prefix first)
          (md-preview--prefix rest)
          (md-preview--text-face (or face md-preview--text-face)))
      (if blocks
          (md-preview--render-blocks blocks tight)
        (md-preview--emit "" (car (car lines))))))
  (setq md-preview--first-prefix nil))

(defun md-preview--render-block (b)
  "Render block B."
  (pcase (plist-get b :type)
    ('paragraph (md-preview--render-paragraph b))
    ('heading (md-preview--render-heading b))
    ('code (md-preview--render-code b))
    ('table (md-preview--render-table b))
    ('quote (md-preview--render-quote b))
    ('list (md-preview--render-list b))
    ('hr (md-preview--emit (propertize (make-string (md-preview--avail) ?─)
                                       'face 'md-preview-rule)
                           (plist-get b :lnum)))
    ('summary
     (md-preview--emit (concat (propertize "▼ " 'face 'md-preview-summary)
                               (md-preview--add-face
                                (md-preview--inline (plist-get b :text))
                                'md-preview-summary))
                       (plist-get b :lnum)))))

(defun md-preview--join-paragraph (lines)
  "Join paragraph LINES, turning hard line breaks into newlines."
  (let ((parts nil))
    (while lines
      (let ((line (string-trim-left (car lines))))
        (cond
         ((null (cdr lines)) (push (string-trim-right line) parts))
         ((string-match "\\(?:  +\\|\\\\\\)\\'" line)
          (push (substring line 0 (match-beginning 0)) parts)
          (push "\n" parts))
         (t (push (string-trim-right line) parts)
            (push " " parts))))
      (setq lines (cdr lines)))
    (apply #'concat (nreverse parts))))

(defun md-preview--render-paragraph (b)
  "Render paragraph block B."
  (let ((lines (plist-get b :lines)))
    (dolist (line (md-preview--wrap
                   (md-preview--inline (md-preview--join-paragraph (mapcar #'cdr lines)))
                   (md-preview--avail)))
      (md-preview--emit line (plist-get b :lnum)))))

(defun md-preview--slug (text)
  "Return the GitHub-style anchor for heading TEXT."
  (replace-regexp-in-string
   " " "-"
   (replace-regexp-in-string "[^[:alnum:] _-]" "" (downcase (string-trim text)))))

(defun md-preview--render-heading (b)
  "Render heading block B."
  (let* ((level (plist-get b :level))
         (text (md-preview--inline (plist-get b :text)))
         (face (intern (format "md-preview-heading-%d" level)))
         (styled (copy-sequence text))
         (start (point)))
    (add-face-text-property 0 (length styled) face nil styled)
    ;; Headings are larger than body text, so wrap them earlier.
    (dolist (line (md-preview--wrap styled (max 10 (floor (md-preview--avail)
                                                          (pcase level (1 1.6) (2 1.35) (3 1.2) (_ 1.1))))))
      (md-preview--emit line (plist-get b :lnum)))
    (add-text-properties start (point)
                         (list 'md-preview-heading level
                               'md-preview-slug (md-preview--slug
                                                 (substring-no-properties text))))
    (when (<= level 2)
      (md-preview--emit (propertize (make-string (md-preview--avail) (if (= level 1) ?═ ?─))
                                    'face 'md-preview-heading-rule)
                        (plist-get b :lnum)))))

(defun md-preview--lang-mode (lang)
  "Return the major mode for code block language LANG, or nil."
  (let* ((l (downcase lang))
         (known (cdr (assoc l md-preview-code-languages)))
         (mode (or known (intern-soft (concat l "-mode")))))
    (when (and mode (fboundp mode)
               (or known
                   (provided-mode-derived-p mode 'prog-mode)
                   (provided-mode-derived-p mode 'text-mode)))
      mode)))

(defun md-preview--fontify (code lang)
  "Return CODE fontified with the major mode for LANG."
  (let ((mode (md-preview--lang-mode lang)))
    (if (not mode)
        code
      (condition-case nil
          (with-temp-buffer
            (insert code)
            (delay-mode-hooks (funcall mode))
            (font-lock-ensure)
            (let ((result (buffer-substring-no-properties (point-min) (point-max)))
                  (pos (point-min)))
              (while (< pos (point-max))
                (let ((next (min (next-single-property-change pos 'face nil (point-max))
                                 (next-single-property-change pos 'font-lock-face nil (point-max))))
                      (face (or (get-text-property pos 'face)
                                (get-text-property pos 'font-lock-face))))
                  (when face
                    (put-text-property (1- pos) (1- next) 'face face result))
                  (setq pos next)))
              result))
        (error code)))))

(defun md-preview--render-code (b)
  "Render code block B."
  (let* ((lines (plist-get b :lines))
         (lang (plist-get b :lang))
         (code (mapconcat #'cdr lines "\n"))
         (text (if (and lang md-preview-fontify-code-blocks)
                   (md-preview--fontify code lang)
                 code)))
    (md-preview--emit (if lang (propertize (concat "  " lang) 'face 'md-preview-code-language)
                        (propertize " " 'face 'md-preview-code-block))
                      (plist-get b :lnum) 'md-preview-code-block)
    (cl-loop for line in (split-string text "\n")
             for entry in lines
             do (md-preview--emit (md-preview--add-face (concat "  " line) 'md-preview-code-block)
                                  (car entry) 'md-preview-code-block))
    (md-preview--emit (propertize " " 'face 'md-preview-code-block) nil
                      'md-preview-code-block)))

(defun md-preview--render-quote (b)
  "Render block quote B."
  (let ((bar (propertize "▌ " 'face 'md-preview-quote-bar)))
    (md-preview--render-nested
     (concat (or md-preview--first-prefix md-preview--prefix) bar)
     (concat md-preview--prefix bar)
     (plist-get b :lines) nil 'md-preview-quote)))

(defun md-preview--render-list (b)
  "Render list block B."
  (let* ((ordered (plist-get b :ordered))
         (start (plist-get b :start))
         (items (plist-get b :items))
         (depth md-preview--list-depth)
         (num-width (length (number-to-string (+ start (length items) -1))))
         (outer md-preview--prefix)
         (idx 0))
    (dolist (lines items)
      (when (and (plist-get b :loose) (> idx 0))
        (md-preview--emit-blank))
      (let* ((first-line (cdr (car lines)))
             (task (when (and first-line
                              (string-match "\\`\\[\\([ xX]\\)\\][ \t]+" first-line))
                     (prog1 (if (string= (match-string 1 first-line) " ") 'todo 'done)
                       (setq lines (cons (cons (car (car lines))
                                               (substring first-line (match-end 0)))
                                         (cdr lines))))))
             (marker (cond
                      ((eq task 'done) (propertize "☑" 'face 'md-preview-task-done))
                      ((eq task 'todo) (propertize "☐" 'face 'md-preview-bullet))
                      (ordered (propertize (format (format "%%%dd." num-width) (+ start idx))
                                           'face 'md-preview-bullet))
                      (t (propertize (nth (mod depth 4) '("•" "◦" "▪" "‣"))
                                     'face 'md-preview-bullet))))
             (mstr (concat marker " "))
             (md-preview--list-depth (1+ depth)))
        (md-preview--render-nested
         (concat (or md-preview--first-prefix outer) mstr)
         (concat outer (make-string (string-width mstr) ?\s))
         lines t))
      (cl-incf idx))))

;;;; Tables

(defun md-preview--table-widths (natural minword avail)
  "Choose column widths from NATURAL and MINWORD widths to fit AVAIL columns."
  (let ((widths (copy-sequence natural))
        (floors (list (cl-map 'vector #'min natural minword)
                      (cl-map 'vector (lambda (w) (min w md-preview-table-min-column-width))
                              natural))))
    (dolist (floor floors)
      (let ((col t))
        (while (and col (> (cl-reduce #'+ widths) avail))
          (setq col nil)
          (dotimes (c (length widths))
            (when (and (> (aref widths c) (aref floor c))
                       (or (null col) (> (aref widths c) (aref widths col))))
              (setq col c)))
          (when col (cl-decf (aref widths col))))))
    widths))

(defun md-preview--table-rule (widths left mid right fill)
  "Return a table border line for WIDTHS using LEFT, MID, RIGHT and FILL."
  (propertize (concat left
                      (mapconcat (lambda (w) (make-string (+ w 2) fill)) widths mid)
                      right)
              'face 'md-preview-table-border))

(defun md-preview--render-table (b)
  "Render table block B."
  (let* ((aligns (plist-get b :aligns))
         (ncols (length aligns))
         (rows (mapcar (lambda (row)
                         (cons (car row)
                               (cl-loop for c below ncols
                                        collect (md-preview--inline (or (nth c (cdr row)) "")))))
                       (plist-get b :rows)))
         (natural (make-vector ncols 1))
         (minword (make-vector ncols 1)))
    (dolist (row rows)
      (cl-loop for cell in (cdr row) for c from 0
               do (dolist (line (split-string cell "\n"))
                    (aset natural c (max (aref natural c) (string-width line)))
                    (dolist (w (split-string line "[ \t]+" t))
                      (aset minword c (max (aref minword c) (string-width w)))))))
    (let* ((widths (md-preview--table-widths natural minword
                                             (- (md-preview--avail) (1+ (* 3 ncols)))))
           (cells (mapcar (lambda (row)
                            (cons (car row)
                                  (cl-loop for cell in (cdr row) for c from 0
                                           collect (md-preview--wrap cell (aref widths c) t))))
                          rows))
           (multi (cl-some (lambda (row) (cl-some (lambda (l) (cdr l)) (cdr row))) cells))
           (lnum (plist-get b :lnum)))
      (md-preview--emit (md-preview--table-rule widths "┌" "┬" "┐" ?─) lnum)
      (cl-loop for row in cells for idx from 0
               do (cond ((= idx 1)
                         (md-preview--emit (md-preview--table-rule widths "╞" "╪" "╡" ?═)
                                           (car row)))
                        ((and multi (> idx 1))
                         (md-preview--emit (md-preview--table-rule widths "├" "┼" "┤" ?─)
                                           (car row))))
               do (md-preview--emit-table-row row widths aligns (= idx 0)))
      (md-preview--emit (md-preview--table-rule widths "└" "┴" "┘" ?─)
                        (car (car (last cells)))))))

(defun md-preview--emit-table-row (row widths aligns header)
  "Emit table ROW (LNUM . WRAPPED-CELLS) using WIDTHS and ALIGNS.
HEADER non-nil renders the cells as header cells."
  (let ((height (apply #'max 1 (mapcar #'length (cdr row))))
        (bar (propertize "│" 'face 'md-preview-table-border)))
    (dotimes (k height)
      (md-preview--emit
       (concat bar
               (mapconcat
                #'identity
                (cl-loop for cell in (cdr row) for c from 0 for align in aligns
                         collect (let ((text (or (nth k cell) "")))
                                   (when header
                                     (setq text (md-preview--add-face
                                                 text 'md-preview-table-header)))
                                   (concat " " (md-preview--pad text (aref widths c) align) " ")))
                bar)
               bar)
       (car row)))))

;;;; Rendering a buffer

(defun md-preview--target-width (win)
  "Return the rendering width for preview window WIN."
  (let ((w (if (window-live-p win) (1- (window-max-chars-per-line win)) 80)))
    (max 20 (if md-preview-max-width (min w md-preview-max-width) w))))

(defun md-preview--render (source preview)
  "Render the Markdown in SOURCE into the buffer PREVIEW."
  (let ((text (with-current-buffer source
                (save-restriction
                  (widen)
                  (buffer-substring-no-properties (point-min) (point-max)))))
        (windows (get-buffer-window-list preview nil t)))
    (with-current-buffer preview
      (let ((states (mapcar (lambda (w)
                              (list w (line-number-at-pos (window-start w))
                                    (line-number-at-pos (window-point w))))
                            windows))
            (inhibit-read-only t)
            (md-preview--width (md-preview--target-width (car windows)))
            (md-preview--prefix "")
            (md-preview--first-prefix nil)
            (md-preview--text-face nil)
            (md-preview--list-depth 0)
            (md-preview--line-map nil)
            (md-preview--refs (make-hash-table :test #'equal)))
        (erase-buffer)
        (let ((lines (md-preview--split-lines text)))
          (md-preview--collect-refs lines)
          (md-preview--render-blocks (md-preview--parse lines) nil))
        (setq md-preview--positions (vconcat (nreverse md-preview--line-map))
              md-preview--rendered-width md-preview--width)
        (dolist (state states)
          (pcase-let ((`(,w ,start-line ,point-line) state))
            (save-excursion
              (goto-char (point-min))
              (forward-line (1- start-line))
              (set-window-start w (point) t)
              (goto-char (point-min))
              (forward-line (1- point-line))
              (set-window-point w (point)))))))))

(defun md-preview--position-for-line (line)
  "Return the preview position rendered from source LINE."
  (let ((v md-preview--positions) (lo 0) (hi (1- (length md-preview--positions))) (best nil))
    (while (<= lo hi)
      (let ((mid (/ (+ lo hi) 2)))
        (if (<= (car (aref v mid)) line)
            (setq best mid lo (1+ mid))
          (setq hi (1- mid)))))
    (if best (cdr (aref v best)) (point-min))))

(defun md-preview--sync (&optional force)
  "Scroll the preview to the text at point in the current source buffer.
Do nothing if the source position is unchanged, unless FORCE."
  (when (and md-preview-sync-scroll (buffer-live-p md-preview--buffer))
    (let ((pwin (get-buffer-window md-preview--buffer))
          (swin (if (eq (window-buffer) (current-buffer))
                    (selected-window)
                  (get-buffer-window (current-buffer)))))
      (when (and pwin swin)
        (let* ((pt (window-point swin))
               (line (line-number-at-pos pt))
               (row (max 0 (count-screen-lines (window-start swin)
                                               (save-excursion (goto-char pt)
                                                               (line-beginning-position))
                                               nil swin)))
               (state (list line row (window-start swin) (window-width pwin))))
          (when (or force (not (equal state md-preview--last-sync)))
            (setq md-preview--last-sync state)
            (with-current-buffer md-preview--buffer
              (let ((pos (md-preview--position-for-line line)))
                (save-excursion
                  (goto-char pos)
                  (forward-line (- (min row (max 0 (- (window-body-height pwin) 2)))))
                  (set-window-start pwin (point)))
                (set-window-point pwin pos)))))))))

;;;; Source buffer hooks

(defun md-preview--refresh (source)
  "Re-render the preview of SOURCE."
  (when (buffer-live-p source)
    (with-current-buffer source
      (setq md-preview--timer nil)
      (when (and md-preview-mode (buffer-live-p md-preview--buffer))
        (md-preview--render source md-preview--buffer)
        (md-preview--sync t)))))

(defun md-preview--schedule ()
  "Re-render the current source buffer's preview once Emacs is idle."
  (when (timerp md-preview--timer)
    (cancel-timer md-preview--timer))
  (setq md-preview--timer
        (run-with-idle-timer md-preview-delay nil #'md-preview--refresh (current-buffer))))

(defun md-preview--after-change (&rest _)
  "Schedule a re-render after the source buffer changes."
  (md-preview--schedule))

(defun md-preview--post-command ()
  "Keep the preview scrolled with point in the source buffer."
  (when md-preview-sync-scroll
    (md-preview--sync)))

(defun md-preview--source-killed ()
  "Close the preview when its source buffer is killed."
  (md-preview--disable))

(defun md-preview--preview-killed ()
  "Turn off `md-preview-mode' in the source when its preview is killed."
  (let ((source md-preview--source))
    (when (buffer-live-p source)
      (with-current-buffer source
        (setq md-preview--buffer nil)
        (when md-preview-mode
          (md-preview-mode -1))))))

(defun md-preview--window-size-changed (win)
  "Re-render the preview shown in WIN if its width changed."
  (with-current-buffer (window-buffer win)
    (when (and (buffer-live-p md-preview--source)
               (not (eql (md-preview--target-width win) md-preview--rendered-width)))
      (with-current-buffer md-preview--source
        (md-preview--schedule)))))

(defun md-preview--display ()
  "Show the current source buffer's preview to the right."
  (let ((buf md-preview--buffer))
    (unless (get-buffer-window buf)
      (display-buffer buf `((display-buffer-reuse-window display-buffer-in-direction)
                            (direction . right)
                            (window-width . ,md-preview-window-width)
                            (inhibit-same-window . t))))))

(defun md-preview--enable ()
  "Create, show and render the preview for the current buffer."
  (let ((source (current-buffer))
        (dir default-directory)
        (buf (get-buffer-create (format "*Markdown Preview: %s*" (buffer-name)))))
    (setq md-preview--buffer buf
          md-preview--last-sync nil)
    (with-current-buffer buf
      (md-preview-view-mode)
      (setq md-preview--source source
            default-directory dir))
    (add-hook 'after-change-functions #'md-preview--after-change nil t)
    (add-hook 'post-command-hook #'md-preview--post-command nil t)
    (add-hook 'kill-buffer-hook #'md-preview--source-killed nil t)
    (md-preview--display)
    (md-preview--refresh source)))

(defun md-preview--disable ()
  "Stop updating and close the preview for the current buffer."
  (remove-hook 'after-change-functions #'md-preview--after-change t)
  (remove-hook 'post-command-hook #'md-preview--post-command t)
  (remove-hook 'kill-buffer-hook #'md-preview--source-killed t)
  (when (timerp md-preview--timer)
    (cancel-timer md-preview--timer))
  (setq md-preview--timer nil)
  (let ((buf md-preview--buffer))
    (setq md-preview--buffer nil)
    (when (buffer-live-p buf)
      (with-current-buffer buf
        (setq md-preview--source nil))
      (dolist (win (get-buffer-window-list buf nil t))
        (when (window-live-p win)
          (quit-window nil win)))
      (kill-buffer buf))))

;;;; Commands

;;;###autoload
(define-minor-mode md-preview-mode
  "Show a live rendered preview of the current Markdown buffer.
The preview opens in a window to the right, re-renders shortly after
each edit and follows point in the source buffer."
  :lighter " MdPrev"
  (if md-preview-mode
      (md-preview--enable)
    (md-preview--disable)))

;;;###autoload
(defun md-preview ()
  "Toggle a live rendered preview of the current Markdown buffer.
If the preview is enabled but hidden, show it again instead."
  (interactive)
  (cond
   ((not md-preview-mode) (md-preview-mode 1))
   ((and (buffer-live-p md-preview--buffer)
         (not (get-buffer-window md-preview--buffer)))
    (md-preview--display)
    (md-preview--refresh (current-buffer)))
   (t (md-preview-mode -1))))

(defun md-preview--heading-starts ()
  "Return the start positions of headings in the preview buffer."
  (let ((pos (point-min)) (starts nil))
    (when (get-text-property pos 'md-preview-heading)
      (push pos starts))
    (while (setq pos (next-single-property-change pos 'md-preview-heading))
      (when (get-text-property pos 'md-preview-heading)
        (push pos starts)))
    (nreverse starts)))

(defun md-preview-next-heading ()
  "Move to the next heading in the preview."
  (interactive)
  (let ((pos (cl-find-if (lambda (p) (> p (point))) (md-preview--heading-starts))))
    (if pos (goto-char pos) (message "No next heading"))))

(defun md-preview-previous-heading ()
  "Move to the previous heading in the preview."
  (interactive)
  (let ((pos (cl-find-if (lambda (p) (< p (point))) (md-preview--heading-starts)
                         :from-end t)))
    (if pos (goto-char pos) (message "No previous heading"))))

(defun md-preview-goto-source ()
  "Jump to the source line that the preview text at point was rendered from."
  (interactive)
  (let ((line (get-text-property (point) 'md-preview-line))
        (source md-preview--source))
    (unless (buffer-live-p source)
      (user-error "The source buffer is gone"))
    (pop-to-buffer source)
    (when line
      (goto-char (point-min))
      (forward-line (1- line)))))

(defun md-preview-quit ()
  "Close the preview and stop updating it."
  (interactive)
  (let ((source md-preview--source))
    (if (buffer-live-p source)
        (with-current-buffer source (md-preview-mode -1))
      (kill-buffer (current-buffer)))))

(defun md-preview--goto-anchor (anchor)
  "Move to the heading whose anchor is ANCHOR."
  (let ((pos (cl-find-if (lambda (p) (equal (get-text-property p 'md-preview-slug)
                                            (downcase anchor)))
                         (md-preview--heading-starts))))
    (if (not pos)
        (message "No heading #%s" anchor)
      (push-mark)
      (goto-char pos)
      (let ((win (get-buffer-window (current-buffer))))
        (when win
          (set-window-point win pos)
          (set-window-start win (line-beginning-position)))))))

(defun md-preview--follow-link (button)
  "Follow the link in BUTTON."
  (let ((url (button-get button 'md-preview-url)))
    (cond
     ((string-prefix-p "#" url) (md-preview--goto-anchor (substring url 1)))
     ((md-preview--external-url-p url) (browse-url url))
     (t (let ((file (expand-file-name
                     (url-unhex-string (car (split-string url "#"))))))
          (find-file-other-window file))))))

(defvar-keymap md-preview-view-mode-map
  "n" #'md-preview-next-heading
  "p" #'md-preview-previous-heading
  "o" #'md-preview-goto-source
  "q" #'md-preview-quit
  "TAB" #'forward-button
  "<backtab>" #'backward-button)

(define-derived-mode md-preview-view-mode special-mode "MdPreview"
  "Major mode for rendered Markdown previews.

\\{md-preview-view-mode-map}"
  (setq-local truncate-lines t
              buffer-undo-list t
              revert-buffer-function
              (lambda (&rest _) (md-preview--refresh md-preview--source)))
  (add-hook 'window-size-change-functions #'md-preview--window-size-changed nil t)
  (add-hook 'kill-buffer-hook #'md-preview--preview-killed nil t))

(provide 'md-preview)

;;; md-preview.el ends here
