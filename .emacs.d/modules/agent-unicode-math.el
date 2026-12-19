;;; agent-unicode-math.el --- Plain text math in terminal chats -*- lexical-binding: t; -*-

(require 'agent-shell-math-renderer)
(require 'cl-lib)
(require 'org-entities)
(require 'math-symbol-lists nil t)
(defvar math-symbol-list-basic)
(defvar math-symbol-list-extended)

(defvar-local agent-unicode-math--source-only nil)
(defconst agent-unicode-math--property 'agent-shell-math-renderer-source)
(defconst agent-unicode-math--symbols
  (let ((table (make-hash-table :test #'equal)))
    (when (featurep 'math-symbol-lists)
      (dolist (entry (append math-symbol-list-extended math-symbol-list-basic))
        (let ((code (nth 2 entry)))
          (when (and (characterp code)
                     (memq (get-char-code-property code 'general-category)
                           '(Lu Ll Sm So)))
            (puthash (nth 1 entry) (char-to-string code) table)))))
    (dolist (pair '(("\\ell" . "ℓ")
                    ("\\hbar" . "ℏ") ("\\partial" . "∂") ("\\nabla" . "∇")
                    ("\\phi" . "ϕ") ("\\varphi" . "φ") ("\\infty" . "∞")
                    ("\\epsilon" . "ϵ") ("\\varepsilon" . "ε")
                    ("\\quad" . "  ") ("\\qquad" . "    ")))
      (puthash (car pair) (cdr pair) table))
    table))

(defun agent-unicode-math--symbol (token)
  (or (gethash token agent-unicode-math--symbols)
      (let ((s (nth 6 (org-entity-get (substring token 1)))))
        (and (stringp s) (= (length s) 1) (> (aref s 0) 127)
             (not (memq (get-char-code-property (aref s 0) 'general-category)
                        '(Mn Cf))) s))
      token))

(defconst agent-unicode-math--commands
  '(("sum" . "∑") ("prod" . "∏") ("coprod" . "∐") ("int" . "∫")
    ("iint" . "∬") ("iiint" . "∭") ("oint" . "∮") ("oiint" . "∯")
    ("odot" . "⊙") ("oplus" . "⊕") ("otimes" . "⊗") ("cdot" . "⋅")
    ("times" . "×") ("pm" . "±") ("mp" . "∓") ("ast" . "∗")
    ("le" . "≤") ("ge" . "≥") ("leq" . "≤") ("geq" . "≥")
    ("neq" . "≠") ("ne" . "≠") ("lesssim" . "≲") ("gtrsim" . "≳")
    ("simeq" . "≃") ("approx" . "≈") ("sim" . "∼") ("propto" . "∝")
    ("equiv" . "≡") ("ll" . "≪") ("gg" . "≫") ("perp" . "⊥")
    ("to" . "→") ("mapsto" . "↦") ("implies" . "⟹") ("iff" . "⟺")
    ("rightarrow" . "→") ("leftarrow" . "←") ("Rightarrow" . "⇒")
    ("leftrightarrow" . "↔") ("longrightarrow" . "⟶") ("Leftrightarrow" . "⇔")
    ("langle" . "⟨") ("rangle" . "⟩") ("lvert" . "|") ("rvert" . "|")
    ("vert" . "|") ("Vert" . "‖") ("lVert" . "‖") ("rVert" . "‖")
    ("lbrace" . "{") ("rbrace" . "}") ("mid" . "∣") ("|" . "‖")
    ("dagger" . "†") ("ddagger" . "‡") ("star" . "⋆") ("prime" . "′")
    ("dots" . "…") ("ldots" . "…") ("cdots" . "⋯") ("ddots" . "⋱")
    ("vdots" . "⋮") ("Box" . "□") ("square" . "□") ("degree" . "°")
    ("circ" . "∘") ("Re" . "ℜ") ("Im" . "ℑ") ("emptyset" . "∅")
    ("div" . "÷") ("bullet" . "∙") ("angle" . "∠")
    ("parallel" . "∥") ("therefore" . "∴")
    ("subset" . "⊂") ("subseteq" . "⊆") ("supset" . "⊃") ("supseteq" . "⊇")
    ("cup" . "∪") ("cap" . "∩") ("bigcup" . "⋃") ("bigcap" . "⋂")
    ("lceil" . "⌈") ("rceil" . "⌉") ("lfloor" . "⌊") ("rfloor" . "⌋")
    ("varnothing" . "∅") ("setminus" . "∖") ("notin" . "∉")
    ("forall" . "∀") ("exists" . "∃") ("in" . "∈") ("wedge" . "∧")
    ("vee" . "∨") ("land" . "∧") ("lor" . "∨") ("neg" . "¬")
    ("vartheta" . "ϑ") ("varrho" . "ϱ") ("varkappa" . "ϰ")
    ("varpi" . "ϖ") ("varsigma" . "ς") ("ell" . "ℓ")
    ("," . " ") (";" . " ") (":" . " ") (" " . " ") ("!" . "")
    ("thinspace" . " ") ("enspace" . " ") ("quad" . "  ") ("qquad" . "    ")
    ("displaystyle" . "") ("textstyle" . "") ("limits" . "") ("nolimits" . "")
    ("%" . "%") ("#" . "#") ("&" . "&") ("_" . "_") ("$" . "$")
    ("{" . "{") ("}" . "}")))

(defconst agent-unicode-math--operators
  '("sin" "cos" "tan" "cot" "sec" "csc" "arcsin" "arccos" "arctan"
    "sinh" "cosh" "tanh" "coth" "log" "ln" "lg" "exp" "lim" "sup" "inf"
    "min" "max" "arg" "det" "dim" "ker" "gcd" "hom" "deg" "Pr" "mod"))

(defconst agent-unicode-math--accents
  '(("hat" . #x302) ("widehat" . #x302) ("bar" . #x304) ("overline" . #x305)
    ("dot" . #x307) ("ddot" . #x308) ("tilde" . #x303) ("widetilde" . #x303)
    ("vec" . #x20d7) ("check" . #x30c) ("breve" . #x306) ("acute" . #x301)
    ("grave" . #x300) ("mathring" . #x30a)))

(defun agent-unicode-math--alphabet (name body)
  "Translate Latin letters only when the whole styled label is representable."
  (let ((letters
         (pcase name
           ("mathbb" "𝔸𝔹ℂ𝔻𝔼𝔽𝔾ℍ𝕀𝕁𝕂𝕃𝕄ℕ𝕆ℙℚℝ𝕊𝕋𝕌𝕍𝕎𝕏𝕐ℤ𝕒𝕓𝕔𝕕𝕖𝕗𝕘𝕙𝕚𝕛𝕜𝕝𝕞𝕟𝕠𝕡𝕢𝕣𝕤𝕥𝕦𝕧𝕨𝕩𝕪𝕫")
           ("mathcal" "𝒜ℬ𝒞𝒟ℰℱ𝒢ℋℐ𝒥𝒦ℒℳ𝒩𝒪𝒫𝒬ℛ𝒮𝒯𝒰𝒱𝒲𝒳𝒴𝒵")
           ("mathbf" "𝐀𝐁𝐂𝐃𝐄𝐅𝐆𝐇𝐈𝐉𝐊𝐋𝐌𝐍𝐎𝐏𝐐𝐑𝐒𝐓𝐔𝐕𝐖𝐗𝐘𝐙𝐚𝐛𝐜𝐝𝐞𝐟𝐠𝐡𝐢𝐣𝐤𝐥𝐦𝐧𝐨𝐩𝐪𝐫𝐬𝐭𝐮𝐯𝐰𝐱𝐲𝐳"))))
    (when (and letters (string-match-p (if (= (length letters) 26)
                                           "\\`[A-Z]+\\'" "\\`[A-Za-z]+\\'") body))
      (apply #'string (mapcar (lambda (c) (aref letters (if (>= c ?a)
                                                            (+ 26 (- c ?a)) (- c ?A))))
                              body)))))

(defun agent-unicode-math--script (token)
  "Keep the complete group if even one glyph is missing."
  (let* ((up (= (aref token 0) ?^))
         (body (if (= (aref token 1) ?{) (substring token 2 -1) (substring token 1)))
         (plain (if up "0123456789+-=()abcdefghijklmnoprstuvwxyzαβγδθφχ"
                  "0123456789+-=()aeijklmnoprstuvxβγρφχ"))
         (glyph (if up "⁰¹²³⁴⁵⁶⁷⁸⁹⁺⁻⁼⁽⁾ᵃᵇᶜᵈᵉᶠᵍʰⁱʲᵏˡᵐⁿᵒᵖʳˢᵗᵘᵛʷˣʸᶻᵅᵝᵞᵟᶿᵠᵡ"
                  "₀₁₂₃₄₅₆₇₈₉₊₋₌₍₎ₐₑᵢⱼₖₗₘₙₒₚᵣₛₜᵤᵥₓᵦᵧᵨᵩᵪ")))
    (or (catch 'missing
          (apply #'string
                 (mapcar (lambda (c)
                           (let ((index (cl-position c plain)))
                             (unless index (throw 'missing nil))
                             (aref glyph index))) body)))
        token)))

(defun agent-unicode-math--group (depth &optional closing)
  "Read until CLOSING, retaining explicit grouping outside macro arguments."
  (let (parts)
    (while (and (not (eobp)) (not (eq (char-after) closing)))
      (let ((start (point)))
        (if (> (skip-chars-forward (if (eq closing ?\])
                                       "^][\\\\{}_^" "^\\\\{}_^")) 0)
            (push (buffer-substring-no-properties start (point)) parts)
          (push (agent-unicode-math--atom depth) parts))))
    (when closing
      (when (eobp) (throw 'incomplete nil))
      (forward-char))
    (apply #'concat (nreverse parts))))

(defun agent-unicode-math--braced (depth &optional keep)
  "Read a group just after its opener, retaining braces when KEEP is set."
  (if (looking-at "\\\\rm[ \t]+\\([A-Za-z0-9]+\\)}")
      (prog1 (match-string-no-properties 1) (goto-char (match-end 0)))
    (let ((body (agent-unicode-math--group (1+ depth) ?})))
      (if keep (concat "{" body "}") body))))

(defun agent-unicode-math--argument (depth)
  "Read one TeX token or a balanced braced argument."
  (skip-chars-forward " \t\n")
  (if (eq (char-after) ?{)
      (progn (forward-char) (agent-unicode-math--braced depth))
    (agent-unicode-math--atom (1+ depth))))

(defun agent-unicode-math--command (depth)
  "Read a control sequence after a backslash. Never execute TeX."
  (let ((start (1- (point))))
    (when (eobp) (throw 'incomplete nil))
    (when (zerop (skip-chars-forward "a-zA-Z")) (forward-char))
    (let* ((token (buffer-substring-no-properties start (point)))
           (name (substring token 1))
           (simple (assoc-string name agent-unicode-math--commands))
           (accent (assoc-string name agent-unicode-math--accents)))
      (cond
       (simple
        (when (member name '("langle" "lvert" "lVert" "lceil" "lfloor" "lbrace"))
          (skip-chars-forward " \t"))
        (cdr simple))
       ((member name agent-unicode-math--operators) name)
       ((member name '("left" "right" "middle" "big" "Big" "bigg" "Bigg"
                       "bigl" "bigr" "Bigl" "Bigr" "biggl" "biggr" "Biggl" "Biggr"))
        (skip-chars-forward " \t\n")
        (when (eq (char-after) ?.) (forward-char))
        "")
       ((member name '("frac" "tfrac" "dfrac" "binom" "tbinom" "dbinom"))
        (let* ((a (agent-unicode-math--argument depth))
               (b (agent-unicode-math--argument depth)))
          (if (string-suffix-p "binom" name)
              (format "binom(%s, %s)" a b)
            (format "((%s)/(%s))" a b))))
       ((equal name "sqrt")
        (skip-chars-forward " \t\n")
        (let* ((n (when (eq (char-after) ?\[)
                    (forward-char) (agent-unicode-math--group (1+ depth) ?\])))
               (body (agent-unicode-math--argument depth)))
          (concat (pcase n ((or 'nil "2") "√") ("3" "∛") ("4" "∜")
                         (_ (concat (agent-unicode-math--script (concat "^{" n "}")) "√")))
                  "(" body ")")))
       ((member name '("text" "textrm" "mbox" "operatorname" "mathrm"
                       "mathbb" "mathbf" "mathcal" "ket" "bra" "braket"
                       "abs" "norm" "expval"))
        (let ((body (agent-unicode-math--argument depth)))
          (or (pcase name
                ("ket" (concat "|" body "⟩"))
                ("bra" (concat "⟨" body "|"))
                ((or "braket" "expval") (concat "⟨" body "⟩"))
                ("abs" (concat "|" body "|"))
                ("norm" (concat "‖" body "‖"))
                ((or "text" "textrm" "mbox" "operatorname" "mathrm")
                 (and (string-match-p "\\`[[:alnum:] .,:/⋅⁰¹²³⁴⁵⁶⁷⁸⁹⁺⁻-]+\\'" body)
                      body))
                (_ (agent-unicode-math--alphabet name body)))
              (buffer-substring-no-properties start (point)))))
       (accent
        (let ((body (agent-unicode-math--argument depth)))
          (if (and (= (length body) 1) (string-match-p "[[:alnum:]]" body))
              (concat body (char-to-string (cdr accent)))
            (buffer-substring-no-properties start (point)))))
       (t (agent-unicode-math--symbol token))))))

(defun agent-unicode-math--atom (depth)
  (when (or (> depth 32) (eobp)) (throw 'incomplete nil))
  (let ((c (char-after)))
    (forward-char)
    (pcase c
      (?\\ (agent-unicode-math--command depth))
      (?{ (agent-unicode-math--braced depth t))
      (?} (throw 'incomplete nil))
      ((or ?^ ?_)
       (let ((body (agent-unicode-math--argument depth)))
         (when (string-empty-p body) (throw 'incomplete nil))
         (if (and (= c ?^) (equal body "∘")) "°"
           (agent-unicode-math--script (concat (char-to-string c) "{" body "}")))))
      (_ (char-to-string c)))))

(defun agent-unicode-math--text (latex)
  "Linearize supported notation and leave incomplete input intact."
  (save-match-data
    (or (and (< (length latex) 16384)
             (not (string-match-p "\\\\begin[ \t\n]*{" latex))
             (catch 'incomplete
               (with-temp-buffer
                 (insert (substring-no-properties latex))
                 (goto-char (point-min))
                 (let ((case-fold-search nil))
                   (string-trim
                    (replace-regexp-in-string
                     "{}\\([⁰¹²³⁴⁵⁶⁷⁸⁹]+[A-Z]\\)" "\\1"
                     (replace-regexp-in-string
                      "\\([⁰¹²³⁴⁵⁶⁷⁸⁹]\\){}\\([⁰¹²³⁴⁵⁶⁷⁸⁹]+[A-Z]\\)" "\\1 \\2"
                      (agent-unicode-math--group 0) t) t))))))
        latex)))

(defun agent-unicode-math--place (win start end latex)
  (when (and (window-live-p win) (not (display-graphic-p (window-frame win)))
             (not agent-unicode-math--source-only)
             (not (agent-shell-math-renderer--in-table-p (current-buffer) start)))
    (let ((ov (make-overlay start end nil t nil)))
      (overlay-put ov 'agent-unicode-math t)
      (overlay-put ov 'window win)
      (overlay-put ov 'evaporate t)
      (overlay-put ov 'display (agent-unicode-math--text latex))
      (overlay-put ov 'modification-hooks
                   (list (lambda (o &rest _) (delete-overlay o)))))))

(defun agent-unicode-math--update (buffer start end latex &rest _)
  "Process only newly marked spans, with no scroll or timer callbacks."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (and agent-shell-math-renderer-mode (< start end))
        (remove-overlays start end 'agent-unicode-math t)
        (dolist (win (get-buffer-window-list buffer nil t))
          (agent-unicode-math--place win start end latex))))))

(defun agent-unicode-math--window (win)
  "Restore previously marked formulas when a terminal client attaches."
  (with-current-buffer (window-buffer win)
    (save-restriction
      (widen)
      (dolist (ov (overlays-in (point-min) (point-max)))
        (when (and (overlay-get ov 'agent-unicode-math)
                   (let ((w (overlay-get ov 'window)))
                     (or (eq w win) (not (window-live-p w))
                         (not (eq (window-buffer w) (current-buffer))))))
          (delete-overlay ov)))
      (when (and agent-shell-math-renderer-mode
                 (not agent-unicode-math--source-only)
                 (not (display-graphic-p (window-frame win))))
        (let ((pos (point-min)))
          (while (setq pos (text-property-not-all
                            pos (point-max) agent-unicode-math--property nil))
            (let ((end (next-single-property-change
                        pos agent-unicode-math--property nil (point-max))))
              (agent-unicode-math--place win pos end
                                        (get-text-property pos agent-unicode-math--property))
              (setq pos end))))))))

(defun agent-unicode-math-toggle ()
  "Toggle terminal Unicode and original LaTeX in this conversation."
  (interactive)
  (setq agent-unicode-math--source-only (not agent-unicode-math--source-only))
  (dolist (w (get-buffer-window-list (current-buffer) nil t))
    (agent-unicode-math--window w))
  (message "Terminal math: %s" (if agent-unicode-math--source-only "LaTeX" "Unicode")))

(defun agent-unicode-math-preview ()
  "Preview the current formula in a graphical frame on this daemon."
  (interactive)
  (let ((latex (get-text-property (point) agent-unicode-math--property))
        (frame (seq-find #'display-graphic-p (frame-list))))
    (unless latex (user-error "Place point on a formula"))
    (unless frame (user-error "A graphical Emacs frame is required for SVG preview"))
    (with-selected-frame frame
      (pop-to-buffer (get-buffer-create "*Equation preview*"))
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert latex)
        (goto-char (point-min))
        (agent-shell-math-renderer--render (current-buffer) (point-min) (point-max) latex)))))

(defun agent-unicode-math--setup ()
  (if agent-shell-math-renderer-mode
      (progn
        (add-hook 'window-buffer-change-functions #'agent-unicode-math--window nil t)
        (dolist (win (get-buffer-window-list (current-buffer) nil t))
          (agent-unicode-math--window win)))
    (remove-hook 'window-buffer-change-functions #'agent-unicode-math--window t)
    (remove-overlays (point-min) (point-max) 'agent-unicode-math t)))

(advice-add 'agent-shell-math-renderer--render :after #'agent-unicode-math--update)
(add-hook 'agent-shell-math-renderer-mode-hook #'agent-unicode-math--setup)
(with-eval-after-load 'agent-shell
  (define-key agent-shell-mode-map (kbd "C-c A u") #'agent-unicode-math-toggle)
  (define-key agent-shell-mode-map (kbd "C-c A p") #'agent-unicode-math-preview))
(provide 'agent-unicode-math)
