;;; hel-keymap.el --- Compile hel-leader translations into native keymaps -*- lexical-binding: t -*-
;;
;; Copyright © 2026 Mihir-Null
;;
;; Author: Mihir-Null <https://github.com/Mihir-Null>
;;
;; Version: 0.1 (experimental)
;; Homepage: https://github.com/anuvyklack/hel-leader
;; Package-Requires: ((emacs "29.1") (hel "0.12.0"))
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; This file is not part of GNU Emacs.
;;
;;; Commentary:
;;
;; Experimental.  `hel-leader' translates `SPC' key chords into native Emacs
;; key sequences at runtime (`SPC x x f' -> `C-x C-f').  Because the
;; translation happens inside a private `read-key' loop, the translated
;; bindings are invisible to `describe-key', `where-is', `describe-bindings',
;; Helpful and which-key.
;;
;; This package checks whether the same translation grammar can be compiled
;; ahead of time into ordinary sparse prefix keymaps instead:
;;
;; 1. Enumerate the `C-c', `C-x', `M-' and `C-M-' bindings of selected native
;;    keymaps (`hel-keymap-enumerate').
;; 2. Translate each native sequence into the `SPC' sequence hel-leader v2
;;    would accept for it (`hel-keymap-native-to-leader'), and back again
;;    (`hel-keymap-leader-to-native').  Every translation is verified by
;;    round trip, so the two directions can never disagree.
;; 3. Mark sequences hel-leader cannot reach (reserved keys, shadowed keys)
;;    and prefix conflicts (`hel-keymap-records').
;; 4. Build a native sparse keymap from the reachable records
;;    (`hel-keymap-build') or write it as readable Elisp
;;    (`hel-keymap-write-file').
;; 5. `hel-keymap-mode' installs one generated `SPC' map per source keymap in
;;    that keymap's Hel nested state keymaps (the same mechanism Hel
;;    Collection uses), so native keymap precedence and major-mode context
;;    are preserved.  Disabling the mode restores whatever `SPC' was bound to
;;    in those nested maps before.  Original bindings are never modified.
;;
;; The generated maps are snapshots: they are not regenerated when keymaps
;; change.  Run `hel-keymap-mode' off and on again to regenerate.
;;
;;; Code:

(require 'cl-lib)
(require 'subr-x)

(declare-function hel-keymap-set "hel-core" (keymap &rest args))
(declare-function hel-get-nested-hel-keymap "hel-core" (keymap state &optional ignore-parent))
(declare-function hel-update-active-keymaps "hel-core" ())
(defvar hel-local-mode)
(defvar hel-leader-meta-prefix)
(defvar hel-leader-ctrl-meta-prefix)

;;; Customization

(defgroup hel-keymap nil
  "Compile hel-leader translations into native keymaps."
  :group 'hel)

(defcustom hel-keymap-source-keymaps '(global-map)
  "Keymaps whose bindings are translated into `SPC' maps.
Each element is a symbol whose value is a keymap.  Unbound symbols
\(packages not loaded yet) are skipped and reported."
  :type '(repeat symbol))

(defcustom hel-keymap-states '(normal emacs)
  "Hel states in which the generated `SPC' maps are active.
Same states in which `hel-leader' binds `SPC'."
  :type '(repeat symbol))

(defcustom hel-keymap-max-depth 6
  "Maximum key sequence length visited while enumerating keymaps."
  :type 'natnum)

(defconst hel-keymap-service-keys
  '("DEL" "<backspace>" "ESC" "<escape>" "C-g")
  "Keys consumed by `hel-leader-map' and therefore never translated.")

(defun hel-keymap--meta-prefix ()
  "The hel-leader key that stands for the M- modifier."
  (if (boundp 'hel-leader-meta-prefix) hel-leader-meta-prefix "m"))

(defun hel-keymap--ctrl-meta-prefix ()
  "The hel-leader key that stands for the C-M- modifier."
  (if (boundp 'hel-leader-ctrl-meta-prefix) hel-leader-ctrl-meta-prefix "g"))

;;; Key helpers
;;
;; Keys are strings that satisfy `key-valid-p', one key per string.  Key
;; sequences are lists of such strings.

(defun hel-keymap--split (keys)
  "Return KEYS as a list of single key strings.
KEYS is a string such as \"C-x C-f\", a list of strings, or a vector."
  (cond ((vectorp keys) (split-string (key-description keys) " " t))
        ((stringp keys) (split-string keys " " t))
        (t keys)))

(defun hel-keymap--join (keys)
  (string-join keys " "))

(defun hel-keymap--normalize (keys)
  "Fold \"ESC KEY\" pairs in KEYS into \"M-KEY\".
`key-description' folds ESC into M- only for characters, so a binding
stored as [ESC <f10>] is described as \"ESC <f10>\".  Emacs looks
M-<f10> up as ESC <f10>, and hel-leader sends M-<f10>, so both are
the same binding."
  (let (out)
    (while keys
      (let ((k (pop keys)))
        (if (and (equal k "ESC") keys
                 (not (equal (car keys) "ESC"))
                 (not (string-match-p "\\`\\(?:C-\\)?M-" (car keys))))
            (let ((next (pop keys)))
              (push (if (string-prefix-p "C-" next)
                        (concat "C-M-" (substring next 2))
                      (concat "M-" next))
                    out))
          (push k out))))
    (nreverse out)))

(defun hel-keymap--same-key-p (a b)
  "Return non-nil if key strings A and B parse to the same event."
  (or (equal a b)
      (ignore-errors (equal (key-parse a) (key-parse b)))))

(defun hel-keymap--same-keys-p (as bs)
  (and (= (length as) (length bs))
       (cl-every #'hel-keymap--same-key-p as bs)))

(defun hel-keymap--modifier-free-p (key)
  "Return non-nil if KEY can be typed without C- or M- modifiers."
  (not (string-match-p "\\`\\(?:[CMsHA]-\\)" key)))

;;; Modifier rules (copied from hel-leader v2, without dependencies)

(defun hel-keymap--handle-shift (key)
  (if (and (length= key 1) (<= ?A (string-to-char key) ?Z))
      (concat "S-" (downcase key))
    key))

(defun hel-keymap--add-control (key)
  (pcase key
    ("TAB" "C-<tab>")
    ("RET" "C-RET")
    ("ESC" "ESC")
    (_ (if (string-prefix-p "C-" key)
           key
         (concat "C-" (hel-keymap--handle-shift key))))))

(defun hel-keymap--add-control-meta (key)
  (pcase key
    ("TAB" "C-M-<tab>")
    ("RET" "C-M-<return>")
    ("ESC" "ESC")
    (_ (concat "C-M-" (thread-last key
                                   (string-replace "C-" "")
                                   (string-replace "M-" "")
                                   (hel-keymap--handle-shift))))))

(defun hel-keymap--add-meta (key)
  (if (string-prefix-p "C-" key)
      (hel-keymap--add-control-meta key)
    (pcase key
      ("TAB" "M-TAB")
      ("RET" "M-RET")
      ("ESC" "ESC")
      (_ (concat "M-" key)))))

(defun hel-keymap--apply-modifier (modifier key)
  (pcase modifier
    ("C-"   (hel-keymap--add-control key))
    ("M-"   (hel-keymap--add-meta key))
    ("C-M-" (hel-keymap--add-control-meta key))))

;;; Leader -> native

(defun hel-keymap-meta-available-in (&rest keymaps)
  "Return a predicate telling whether a native prefix has M- bindings.
The predicate takes a list of native key strings.  It mirrors
`hel-leader--meta-keybindings-available-p', but looks only in KEYMAPS
instead of in all currently active keymaps.  At top level (empty prefix)
it is always true, because `global-map' binds ESC."
  (lambda (prefix)
    (or (null prefix)
        (let ((key (key-parse (hel-keymap--join (append prefix '("ESC"))))))
          (cl-some (lambda (map)
                     (let ((b (lookup-key map key)))
                       (and b (not (numberp b)))))
                   keymaps)))))

(defun hel-keymap--leader-step (state key meta-available-p)
  "Advance hel-leader STATE by KEY.  STATE is (KEYS . PENDING).
This is a pure copy of `hel-leader--handle-input-event' without the
command lookup."
  (let ((keys (car state))
        (pending (cdr state)))
    (cond ((and (equal keys '("C-x")) (equal key "x") (null pending))
           (cons keys "C-"))
          (pending
           (cons (append keys (list (hel-keymap--apply-modifier pending key))) nil))
          ((and (equal key (hel-keymap--meta-prefix))
                (funcall meta-available-p keys))
           (cons keys "M-"))
          ((and (equal key (hel-keymap--ctrl-meta-prefix))
                (funcall meta-available-p keys))
           (cons keys "C-M-"))
          (keys (cons (append keys (list key)) nil))
          ((equal key "SPC") (cons '("C-c" "C-c") nil))
          ((equal key "c") (cons '("C-c") "C-"))
          ((equal key "x") (cons '("C-x") nil))
          (t (cons (list "C-c" key) nil)))))

(defun hel-keymap-leader-to-native-state (leader &optional meta-available-p)
  "Translate LEADER keys into hel-leader's internal state (KEYS . PENDING).
LEADER is a string or list of keys, with or without the leading \"SPC\".
Returns nil if LEADER contains a service key (see
`hel-keymap-service-keys').  PENDING is a modifier string such as \"C-\"
when the last key only selected a modifier layer."
  (let* ((keys (hel-keymap--split leader))
         (keys (if (equal (car keys) "SPC") (cdr keys) keys))
         (meta-available-p (or meta-available-p (lambda (_) t)))
         (state (cons nil nil)))
    (catch 'service
      (dolist (key keys state)
        (when (member key hel-keymap-service-keys)
          (throw 'service nil))
        (setq state (hel-keymap--leader-step state key meta-available-p))))))

(defun hel-keymap-leader-to-native (leader &optional meta-available-p)
  "Return the native key sequence string that hel-leader sends for LEADER.
LEADER is a string like \"SPC x x f\".  Returns nil if LEADER does not
end on a complete key (for example \"SPC x x\", which only selects the
C- layer) or contains a service key.

META-AVAILABLE-P is a predicate on native prefixes, see
`hel-keymap-meta-available-in'.  It decides whether `m' and `g' act as
modifier prefixes; the default treats them as modifiers everywhere.

  (hel-keymap-leader-to-native \"SPC x x f\") => \"C-x C-f\""
  (pcase (hel-keymap-leader-to-native-state leader meta-available-p)
    (`(,keys . nil) (and keys (hel-keymap--join keys)))))

(defun hel-keymap-leader-label (leader &optional meta-available-p)
  "Return a label for the leader prefix LEADER, like \"C-x C-\"."
  (pcase (hel-keymap-leader-to-native-state leader meta-available-p)
    ('nil nil)
    (`(nil . nil) "C-c")
    (`(,keys . ,pending)
     (string-join (append keys (and pending (list pending))) " "))))

;;; Native -> leader

(defun hel-keymap--layer-candidates (key modifier)
  "Return keys that, typed in the MODIFIER layer, might produce KEY."
  (let ((len (length modifier)))
    (when (and (string-prefix-p modifier key)
               (or (not (equal modifier "C-"))
                   (not (string-prefix-p "C-M-" key))))
      (let ((base (substring key len)))
        (delete-dups
         (delq nil
               ;; Shift+k arrives as "K", never as "S-k", so try it first.
               (list (and (string-match "\\`S-\\([a-z]\\)\\'" base)
                          (upcase (match-string 1 base)))
                     base
                     (pcase base ("<tab>" "TAB") ("<return>" "RET")))))))))

(defun hel-keymap--layer-key (key modifier)
  "Return the key to type in MODIFIER layer to produce KEY, or nil."
  (cl-find-if (lambda (c)
                (and (not (member c hel-keymap-service-keys))
                     (hel-keymap--same-key-p
                      (hel-keymap--apply-modifier modifier c) key)))
              (hel-keymap--layer-candidates key modifier)))

(defun hel-keymap--native-to-leader-1 (native meta-available-p)
  "Return (STATUS LEADER-KEYS REASON) for NATIVE key list."
  (let* ((meta (hel-keymap--meta-prefix))
         (cmeta (hel-keymap--ctrl-meta-prefix))
         (k1 (car native))
         (rest (cdr native))
         (physical nil)
         leader prefix)
    (cl-flet ((tail (key)
                ;; One key after the first two leader steps.
                (cond ((member key hel-keymap-service-keys)
                       (throw 'fail (format "%s is a hel-leader service key" key)))
                      ((and (funcall meta-available-p prefix)
                            (let ((c (hel-keymap--layer-key key "M-")))
                              (and c (list meta c)))))
                      ((and (funcall meta-available-p prefix)
                            (let ((c (hel-keymap--layer-key key "C-M-")))
                              (and c (list cmeta c)))))
                      ((and (member key (list meta cmeta))
                            (funcall meta-available-p prefix))
                       (throw 'fail (format "`%s' is shadowed by the %s modifier prefix"
                                            key (if (equal key meta) "M-" "C-M-"))))
                      (t (unless (hel-keymap--modifier-free-p key)
                           (setq physical t))
                         (list key)))))
      (let ((reason
             (catch 'fail
               (cond
                ((equal k1 "C-c")
                 (setq leader (list "SPC") prefix (list "C-c"))
                 (when rest
                   (let* ((k2 (pop rest))
                          (c (hel-keymap--layer-key k2 "C-")))
                     (setq prefix (list "C-c" k2))
                     (cond ((equal k2 "C-c") (setq leader (list "SPC" "SPC")))
                           (c (setq leader (list "SPC" "c" c)))
                           ((member k2 hel-keymap-service-keys)
                            (throw 'fail (format "%s is a hel-leader service key" k2)))
                           ((member k2 (list "SPC" "c" "x" meta cmeta))
                            (throw 'fail (format "SPC %s is reserved by hel-leader" k2)))
                           (t (unless (hel-keymap--modifier-free-p k2)
                                (setq physical t))
                              (setq leader (list "SPC" k2)))))))
                ((equal k1 "C-x")
                 (setq leader (list "SPC" "x") prefix (list "C-x"))
                 (when rest
                   (let* ((k2 (pop rest))
                          (c (hel-keymap--layer-key k2 "C-")))
                     (cond (c (setq leader (list "SPC" "x" "x" c)))
                           ((equal k2 "x")
                            (throw 'fail "C-x x is shadowed by the SPC x x (C-x C-) layer"))
                           (t (setq leader (append leader (tail k2)))))
                     (setq prefix (list "C-x" k2)))))
                ((hel-keymap--layer-key k1 "M-")
                 (setq leader (list "SPC" meta (hel-keymap--layer-key k1 "M-"))
                       prefix (list k1)))
                ((hel-keymap--layer-key k1 "C-M-")
                 (setq leader (list "SPC" cmeta (hel-keymap--layer-key k1 "C-M-"))
                       prefix (list k1)))
                ((string-match-p "\\`\\(?:C-\\)?M-" k1)
                 (throw 'fail (format "no plain key produces %s in the M-/C-M- layer" k1)))
                (t (throw 'fail (format "%s does not start with C-c, C-x, M- or C-M-" k1))))
               (dolist (key rest)
                 (setq leader (append leader (tail key)))
                 (setq prefix (append prefix (list key))))
               nil)))
        (cond
         (reason (list 'unreachable nil reason))
         ;; Safety net: the result must translate back to NATIVE.
         ((not (pcase (hel-keymap-leader-to-native-state leader meta-available-p)
                 (`(,keys . nil) (hel-keymap--same-keys-p keys native))))
          (list 'unreachable nil "round trip through hel-leader rules failed"))
         (physical (list 'modifier leader
                         "needs a physically held modifier after SPC"))
         (t (list 'ok leader nil)))))))

(defun hel-keymap-native-to-leader-explain (native &optional meta-available-p)
  "Explain how NATIVE is reached through hel-leader.
Return a plist (:native STRING :leader STRING-OR-NIL :status STATUS
:reason STRING-OR-NIL).  STATUS is `ok', `modifier' (reachable only by
holding a modifier after SPC) or `unreachable'."
  (let* ((keys (hel-keymap--normalize (hel-keymap--split native)))
         (result (hel-keymap--native-to-leader-1
                  keys (or meta-available-p (lambda (_) t)))))
    (list :native (hel-keymap--join keys)
          :leader (and (nth 1 result) (hel-keymap--join (nth 1 result)))
          :status (nth 0 result)
          :reason (nth 2 result))))

(defun hel-keymap-native-to-leader (native &optional meta-available-p)
  "Return the hel-leader `SPC' sequence that produces NATIVE, or nil.
NATIVE is a key string like \"C-x C-f\" or a key vector.

  (hel-keymap-native-to-leader \"C-x C-f\") => \"SPC x x f\""
  (plist-get (hel-keymap-native-to-leader-explain native meta-available-p)
             :leader))

;;; Enumeration

(defun hel-keymap--root-event-p (event)
  "Return non-nil if top-level EVENT can start a hel-leader sequence."
  (or (memql event '(?\C-c ?\C-x ?\e))
      (and (or (integerp event) (symbolp event))
           (memq 'meta (event-modifiers event)))))

(defun hel-keymap--skip-event-p (event)
  (or (consp event)                     ; char range (self-insert)
      (eq event t)                      ; default binding
      (and (symbolp event)
           (or (memq event '(menu-bar tool-bar tab-bar remap header-line
                             mode-line compose-last-chars))
               (string-match-p "mouse\\|wheel\\|drag\\|-state\\'"
                               (symbol-name event))))))

(defun hel-keymap--definition (def)
  "Strip menu-item wrappers from DEF."
  (pcase def
    (`(menu-item ,_ ,binding . ,_) binding)
    (`(,(pred stringp) . ,binding) binding)
    (_ def)))

(defun hel-keymap-enumerate (keymap)
  "Return a list of (KEY-VECTOR . COMMAND) for KEYMAP.
Only sequences starting with `C-c', `C-x', `M-' or `C-M-' are listed,
because only those can be reached through hel-leader.  Bindings
inherited from parent keymaps are included; shadowed ones are not."
  (let ((root keymap) result)
    (cl-labels
        ((walk (map prefix)
           (map-keymap
            (lambda (event def)
              (let ((def (hel-keymap--definition def))
                    (key (vconcat prefix (vector event))))
                (unless (or (hel-keymap--skip-event-p event)
                            (and (null prefix)
                                 (not (hel-keymap--root-event-p event))))
                  (cond ((keymapp def)
                         (when (< (length key) hel-keymap-max-depth)
                           (walk def key)))
                        ((and def (not (eq def 'undefined)) (commandp def))
                         (push (cons key def) result))))))
            map)))
      (walk keymap nil))
    ;; Keep only the binding that actually wins in KEYMAP.
    (let ((seen (make-hash-table :test #'equal)) final)
      (dolist (entry (nreverse result))
        (let* ((desc (hel-keymap--join
                      (hel-keymap--normalize (hel-keymap--split (car entry)))))
               (actual (hel-keymap--definition (lookup-key root (key-parse desc)))))
          (unless (or (gethash desc seen)
                      (not (eq actual (cdr entry))))
            (puthash desc t seen)
            (push (cons (key-parse desc) (cdr entry)) final))))
      (nreverse final))))

;;; Records and conflicts

(defun hel-keymap-records (keymap-symbol &optional keymap)
  "Return translation records for the keymap named KEYMAP-SYMBOL.
Each record is a plist:

  (:native \"C-x C-f\" :leader \"SPC x x f\" :command find-file
   :keymap global-map :status ok :reason nil)

STATUS is `ok', `modifier', `unreachable', `duplicate' or
`prefix-conflict'.  Only `ok' and `modifier' records are compiled into
keymaps."
  (let* ((map (or keymap (symbol-value keymap-symbol)))
         (meta-p (hel-keymap-meta-available-in map global-map))
         (records
          (mapcar (lambda (entry)
                    (append (hel-keymap-native-to-leader-explain (car entry) meta-p)
                            (list :command (cdr entry) :keymap keymap-symbol)))
                  (hel-keymap-enumerate map))))
    (hel-keymap-detect-conflicts records)))

(defun hel-keymap--usable-p (record)
  (memq (plist-get record :status) '(ok modifier)))

(defun hel-keymap--mark (record status reason)
  (let ((r (copy-sequence record)))
    (plist-put (plist-put r :status status) :reason reason)))

(defun hel-keymap-detect-conflicts (records)
  "Mark duplicate leader sequences and prefix conflicts in RECORDS.
A duplicate is a second record whose leader sequence is already used.
A prefix conflict is a record whose leader sequence is a proper prefix
of another usable record's sequence, so it cannot be bound to a command
in a prefix keymap."
  (let ((seen (make-hash-table :test #'equal))
        (prefixes (make-hash-table :test #'equal)))
    (dolist (r records)
      (when (hel-keymap--usable-p r)
        (let ((keys (split-string (plist-get r :leader) " ")))
          (cl-loop for i from 1 below (length keys)
                   do (puthash (hel-keymap--join (seq-take keys i)) t prefixes)))))
    (mapcar
     (lambda (r)
       (let ((leader (plist-get r :leader)))
         (cond ((not (hel-keymap--usable-p r)) r)
               ((gethash leader seen)
                (hel-keymap--mark r 'duplicate
                                  (format "%s already used by %s"
                                          leader (gethash leader seen))))
               ((gethash leader prefixes)
                (hel-keymap--mark r 'prefix-conflict
                                  (format "%s is also a prefix" leader)))
               (t (puthash leader (plist-get r :native) seen)
                  r))))
     records)))

;;; Keymap generation

(defun hel-keymap-build (records &optional meta-available-p)
  "Return a sparse keymap holding the usable RECORDS.
Keys are relative to `SPC'.  Every prefix is labeled with its native
equivalent (for example \"C-x C-\"), which which-key displays."
  (let ((map (make-sparse-keymap))
        (prefixes nil))
    (dolist (r records)
      (when (hel-keymap--usable-p r)
        (let ((keys (cdr (split-string (plist-get r :leader) " "))))
          (keymap-set map (hel-keymap--join keys) (plist-get r :command))
          (cl-loop for i from 1 below (length keys)
                   do (cl-pushnew (seq-take keys i) prefixes :test #'equal)))))
    ;; Shortest first, so outer labels exist before inner ones are set.
    (dolist (prefix (sort prefixes (lambda (a b) (< (length a) (length b)))))
      (let* ((key (hel-keymap--join prefix))
             (sub (keymap-lookup map key))
             (label (hel-keymap-leader-label (cons "SPC" prefix) meta-available-p)))
        (when (and (keymapp sub) label)
          (keymap-set map key (cons label sub)))))
    map))

(defun hel-keymap--pp (form)
  (let ((print-quoted t) (print-length nil) (print-level nil))
    (pp-to-string form)))

(defun hel-keymap-write-file (file &optional keymap-symbols)
  "Write generated records and keymaps for KEYMAP-SYMBOLS to FILE.
KEYMAP-SYMBOLS defaults to `hel-keymap-source-keymaps'.  The file is
plain Elisp: one `defvar-keymap' per source keymap, and the full record
list (including unreachable and conflicting bindings) as data."
  (interactive "FWrite generated keymaps to file: ")
  (let ((symbols (seq-filter #'boundp (or keymap-symbols hel-keymap-source-keymaps))))
    (with-temp-file file
      (insert ";;; Generated by hel-keymap.  Do not edit.  -*- lexical-binding: t -*-\n\n")
      (dolist (sym symbols)
        (let* ((records (hel-keymap-records sym))
               (name (intern (format "hel-keymap-%s-spc-map" sym))))
          (insert (format ";;; %s\n\n" sym))
          (insert (hel-keymap--pp
                   `(defvar ,(intern (format "%s-records" name)) ',records
                      ,(format "Translation records for `%s'." sym))))
          (insert "\n")
          (insert (hel-keymap--pp
                   `(defvar-keymap ,name
                      :doc ,(format "SPC map generated from `%s'." sym)
                      ,@(cl-loop for r in records
                                 when (hel-keymap--usable-p r)
                                 append (list (string-join
                                               (cdr (split-string (plist-get r :leader) " "))
                                               " ")
                                              `#',(plist-get r :command))))))
          (insert "\n"))))
    file))

;;; Activation

(defvar hel-keymap--installed nil
  "List of (KEYMAP-SYMBOL STATE PREVIOUS-SPC-BINDING) installed by us.")

(defvar hel-keymap--skipped nil
  "Keymap symbols skipped at the last activation because they were unbound.")

(defun hel-keymap--refresh-hel-buffers ()
  (dolist (buf (buffer-list))
    (with-current-buffer buf
      (when (bound-and-true-p hel-local-mode)
        (hel-update-active-keymaps)))))

(defun hel-keymap-install ()
  "Generate and install `SPC' maps for `hel-keymap-source-keymaps'."
  (require 'hel)
  (setq hel-keymap--skipped nil)
  (dolist (sym hel-keymap-source-keymaps)
    (if (not (and (boundp sym) (keymapp (symbol-value sym))))
        (push sym hel-keymap--skipped)
      (let* ((map (symbol-value sym))
             (spc (hel-keymap-build (hel-keymap-records sym)
                                    (hel-keymap-meta-available-in map global-map))))
        (dolist (state hel-keymap-states)
          (let* ((nested (hel-get-nested-hel-keymap map state t))
                 (previous (and nested (keymap-lookup nested "SPC"))))
            (push (list sym state previous) hel-keymap--installed)
            (hel-keymap-set map :state state "SPC" (cons "C-c" spc)))))))
  (hel-keymap--refresh-hel-buffers)
  (when hel-keymap--skipped
    (message "hel-keymap: skipped unbound keymaps: %s"
             (mapconcat #'symbol-name hel-keymap--skipped ", "))))

(defun hel-keymap-uninstall ()
  "Remove installed `SPC' maps and restore previous `SPC' bindings."
  (dolist (entry hel-keymap--installed)
    (pcase-let ((`(,sym ,state ,previous) entry))
      (when (boundp sym)
        (hel-keymap-set (symbol-value sym) :state state "SPC" previous))))
  (setq hel-keymap--installed nil)
  (hel-keymap--refresh-hel-buffers))

;;;###autoload
(define-minor-mode hel-keymap-mode
  "Make translated hel-leader `SPC' bindings native keymaps.
When enabled, every keymap in `hel-keymap-source-keymaps' gets a
generated `SPC' prefix map in its Hel nested state keymaps for
`hel-keymap-states'.  `describe-key', `where-is', which-key and Helpful
then see the translated bindings.  The maps are snapshots; toggle the
mode to regenerate.  Disabling restores the previous `SPC' bindings."
  :global t
  :group 'hel-keymap
  (hel-keymap-uninstall)
  (when hel-keymap-mode
    (hel-keymap-install)))

;;; Inspection

;;;###autoload
(defun hel-keymap-translate (keys)
  "Show the hel-leader equivalent of native KEYS, or the reverse.
Interactively, read a native key sequence and show its `SPC' sequence."
  (interactive (list (key-description (read-key-sequence-vector "Native key: "))))
  (let* ((leader-p (string-prefix-p "SPC" keys))
         (result (if leader-p
                     (hel-keymap-leader-to-native keys)
                   (let ((e (hel-keymap-native-to-leader-explain keys)))
                     (or (plist-get e :leader)
                         (format "unreachable (%s)" (plist-get e :reason)))))))
    (message "%s  ->  %s" keys (or result "incomplete"))
    result))

;;;###autoload
(defun hel-keymap-report (&optional keymap-symbol)
  "Show translation records for KEYMAP-SYMBOL in a read-only buffer."
  (interactive
   (list (intern (completing-read "Keymap: " obarray
                                  (lambda (s) (and (boundp s) (keymapp (symbol-value s))))
                                  t nil nil "global-map"))))
  (let ((records (hel-keymap-records (or keymap-symbol 'global-map))))
    (with-current-buffer (get-buffer-create "*hel-keymap*")
      (let ((inhibit-read-only t))
        (erase-buffer)
        (dolist (r records)
          (insert (format "%-12s %-22s %-22s %s%s\n"
                          (plist-get r :status)
                          (or (plist-get r :leader) "")
                          (plist-get r :native)
                          (plist-get r :command)
                          (if (plist-get r :reason)
                              (format "  ; %s" (plist-get r :reason))
                            "")))))
      (goto-char (point-min))
      (special-mode)
      (display-buffer (current-buffer)))))

(provide 'hel-keymap)
;;; hel-keymap.el ends here
