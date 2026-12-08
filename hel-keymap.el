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
;; 5. When `hel-keymap-mode' is turned on, it translates every keymap
;;    loaded by then that can be active in a buffer into a cache
;;    (`hel-keymap-warm-up').  Keymaps loaded later are translated lazily.
;;    Just before Hel rebuilds a buffer's active keymaps, every keymap
;;    active there (overlay or text-property keymap at point, enabled
;;    minor modes, major mode, global) gets a generated `SPC' map per Hel state in its Hel nested
;;    state keymaps, the same mechanism Hel Collection uses.  Each keymap is
;;    translated as hel-leader sees it in that state, with Hel's own state
;;    keymaps first.  Native keymap precedence and major-mode context are
;;    preserved.  Translations are cached per keymap and state and
;;    regenerated when `define-key' changes the keymap, one of its prefix
;;    submaps, a parent or a Hel state map; a buffer is re-synced after any
;;    command that changed a keymap.  Original bindings are never
;;    modified, and disabling the mode restores the previous `SPC' bindings.
;; 6. `SPC' sequences that no generated map covers fall back to hel-leader's
;;    runtime translation (`hel-keymap-fallback').
;;
;; Enable it once init is done, so the warm-up sees every loaded keymap:
;;
;;   (add-hook 'emacs-startup-hook #'hel-keymap-mode)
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

(defcustom hel-keymap-source-keymaps 'auto
  "Keymaps whose bindings are translated into `SPC' maps.
The symbol `auto' (the default) means every keymap that becomes active
in a Hel buffer: the global map, the major mode map and enabled minor
mode maps.  A list of symbols whose values are keymaps restricts
translation to those keymaps; unbound symbols (packages not loaded yet)
are ignored until they are bound."
  :type '(choice (const :tag "All active keymaps" auto)
                 (repeat :tag "Only these keymaps" symbol)))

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

(defun hel-keymap--valid-key (key)
  "Return KEY in the form `key-valid-p' accepts.
`key-description' writes a modified function-key symbol such as the
event C-m (distinct from the character C-m) as \"<C-m>\", which
`key-valid-p' rejects; the valid spelling is \"C-<m>\"."
  (if (and (not (key-valid-p key))
           (string-match "\\`<\\(\\(?:[ACHMSs]-\\)+\\)\\([^>]+\\)>\\'" key))
      (concat (match-string 1 key) "<" (match-string 2 key) ">")
    key))

(defun hel-keymap--split (keys)
  "Return KEYS as a list of single key strings that satisfy `key-valid-p'.
KEYS is a string such as \"C-x C-f\", a list of strings, or a vector."
  (mapcar #'hel-keymap--valid-key
          (cond ((vectorp keys) (split-string (key-description keys) " " t))
                ((stringp keys) (split-string keys " " t))
                (t keys))))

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

(declare-function which-key--maybe-replace "which-key" (key-binding))

(defun hel-keymap--esc-form (keys)
  "Return the key vector KEYS with every meta event written as ESC KEY.
Keymaps store `M-g' under `ESC g', so that is where its name is."
  (vconcat
   (mapcan (lambda (ev)
             (let ((mods (event-modifiers ev)))
               (if (memq 'meta mods)
                   (list ?\e (event-convert-list
                               (append (remq 'meta mods)
                                       (list (event-basic-type ev)))))
                 (list ev))))
           keys)))

(defun hel-keymap--menu-name (native &optional source)
  "Return the string NATIVE (\"C-c t l\") is bound with in SOURCE, or nil.
SOURCE defaults to `global-map'.  Covers (NAME . DEF) bindings, as in
\(keymap-set map KEY (cons NAME DEF)), and menu items.  `lookup-key'
drops these names, so the binding is read from its parent keymap."
  (when (key-valid-p native)
    (let* ((keys (hel-keymap--esc-form (key-parse native)))
           (parent (if (> (length keys) 1)
                       (lookup-key (or source global-map)
                                   (seq-take keys (1- (length keys))))
                     (or source global-map)))
           (event (aref keys (1- (length keys))))
           name)
      (when (keymapp parent)
        (map-keymap (lambda (ev binding)
                      (when (and (not name) (eq ev event))
                        (setq name (pcase binding
                                     (`(menu-item ,(and (pred stringp) n) . ,_) n)
                                     (`(,(and (pred stringp) n) . ,_) n)))))
                    parent))
      name)))

(defun hel-keymap--native-prefix-name (native &optional source mode)
  "Return a group name for the native prefix NATIVE (\"C-c b\"), or nil.
That is what which-key shows under NATIVE itself: the name NATIVE is
bound with in SOURCE (default `global-map', see `hel-keymap--menu-name'),
or \"prefix\" when it has none, passed through
`which-key-replacement-alist' with the key-based names of major mode
MODE."
  (when (key-valid-p native)
    (let* ((desc (or (hel-keymap--menu-name native source) "prefix"))
           (name (if (fboundp 'which-key--maybe-replace)
                     (let ((major-mode (or mode 'fundamental-mode)))
                       (cdr (which-key--maybe-replace (cons native desc))))
                   desc)))
      (and (stringp name) (not (member name '("" "prefix"))) name))))

(defun hel-keymap--source-mode (keymap-symbol)
  "Return the major mode whose map KEYMAP-SYMBOL is, or nil.
`org-mode-map' gives `org-mode'."
  (when (symbolp keymap-symbol)
    (let ((mode (intern-soft (string-remove-suffix
                              "-map" (symbol-name keymap-symbol)))))
      (and mode (not (eq mode keymap-symbol)) (fboundp mode) mode))))

(defun hel-keymap--native-command-name (native command &optional source mode)
  "Return the name which-key shows for COMMAND under NATIVE, or nil.
That is the name NATIVE is bound with in SOURCE (see
`hel-keymap--menu-name'), passed through `which-key-replacement-alist'
as which-key does for NATIVE itself, with the key-based replacements of
major mode MODE (for a mode's own keymap).  Nil when the result is just
COMMAND's name, or when which-key would hide the entry."
  (when (and (symbolp command) (key-valid-p native))
    (let* ((cmd-name (symbol-name command))
           (desc (or (hel-keymap--menu-name native source) cmd-name))
           (name (if (fboundp 'which-key--maybe-replace)
                     (let ((major-mode (or mode 'fundamental-mode)))
                       (cdr (which-key--maybe-replace (cons native desc))))
                   desc)))
      (and (stringp name) (not (string-empty-p name))
           (not (equal name cmd-name))
           name))))

(defun hel-keymap-build (records &optional meta-available-p source)
  "Return a sparse keymap holding the usable RECORDS.
Keys are relative to `SPC'.  Every prefix is labeled for which-key with
the group name of its native equivalent when it has one (see
`hel-keymap--native-prefix-name'; SOURCE is the keymap RECORDS came
from), else with the native equivalent itself (for example \"C-x C-\").
Every command keeps the name which-key shows under its native key, if
that is not just the command's name (see
`hel-keymap--native-command-name')."
  (let ((map (make-sparse-keymap))
        (prefixes nil)
        (mode (hel-keymap--source-mode (plist-get (car records) :keymap))))
    (dolist (r records)
      (when (hel-keymap--usable-p r)
        (let* ((keys (cdr (split-string (plist-get r :leader) " ")))
               (command (plist-get r :command))
               (name (hel-keymap--native-command-name
                      (plist-get r :native) command source mode)))
          ;; Keep the name which-key shows under the native key, as
          ;; (NAME . COMMAND): `lookup-key' and `key-binding' still return
          ;; COMMAND, and which-key shows NAME.
          (keymap-set map (hel-keymap--join keys)
                      (if name (cons name command) command))
          (cl-loop for i from 1 below (length keys)
                   do (cl-pushnew (seq-take keys i) prefixes :test #'equal)))))
    ;; Shortest first, so outer labels exist before inner ones are set.
    (dolist (prefix (sort prefixes (lambda (a b) (< (length a) (length b)))))
      (let* ((key (hel-keymap--join prefix))
             (sub (keymap-lookup map key))
             (native (hel-keymap-leader-label (cons "SPC" prefix) meta-available-p))
             (label (and native
                         (or (hel-keymap--native-prefix-name native source mode)
                             (cdr (assoc native hel-keymap-group-names))
                             native))))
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
  (let ((symbols (seq-filter #'boundp (or keymap-symbols
                                           (and (listp hel-keymap-source-keymaps)
                                                hel-keymap-source-keymaps)
                                           '(global-map)))))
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
;;
;; `hel-keymap-mode' works lazily.  Just before Hel rebuilds its active
;; keymaps in a buffer (`hel-update-active-keymaps'), every keymap that is
;; active there and has hel-leader-reachable bindings gets a translated
;; `SPC' map in its Hel nested state keymaps.  Translations are cached per
;; keymap object.  A cached translation goes stale when `define-key' or
;; `set-keymap-parent' touches the keymap, one of its prefix submaps or one
;; of its parents; it is then regenerated the next time it is active.
;;
;; With `hel-keymap-fallback', the main Hel state keymaps get a skeleton
;; `SPC' map whose default bindings send any key sequence that no generated
;; map covers to hel-leader's runtime translation.  That also brings back
;; hel-leader's DEL (undo last key) and ESC (quit) inside SPC sequences.

(defcustom hel-keymap-group-names nil
  "Which-key names for SPC groups that have no name of their own.
An alist of (NATIVE . NAME): NATIVE is the native prefix a group stands
for, as which-key would show it (\"C-c C-\", \"M-\", \"C-M-\", \"C-x\").
Groups whose native prefix has a which-key or binding name use that
name instead.  nil (the default) labels such groups with NATIVE, as
hel-leader does."
  :type '(alist :key-type string :value-type string))

(defcustom hel-keymap-fallback t
  "Non-nil means hand untranslated `SPC' sequences to hel-leader.
Requires the `hel-leader' package."
  :type 'boolean)

(defcustom hel-keymap-warm-up 'all
  "Which keymaps `hel-keymap-mode' translates when it is turned on.
`all' (the default) translates every keymap loaded at that moment that
can be active in a buffer: the global map, Hel's state maps, every
minor mode map in `minor-mode-map-alist' and every keymap variable
named after a mode function (`org-mode-map' for `org-mode').
`core' translates only the global map and Hel's state maps.  nil
translates nothing up front.  Keymaps not translated then (packages
loaded later, text-property keymaps) are translated lazily, the first
time they are active in a Hel buffer."
  :type '(choice (const :tag "Every loaded mode keymap" all)
                 (const :tag "Global map and Hel state maps" core)
                 (const :tag "Nothing" nil)))

(defvar hel-keymap-warm-up-stats nil
  "Plist (:keymaps N :seconds S) for the last `hel-keymap-warm-up'.")

(defvar hel-keymap-mode)

(defconst hel-keymap--skeleton-prefix-name "hel-keymap-fallback"
  "Name of skeleton prefixes that only lead to the fallback.")

(defconst hel-keymap--which-key-hide
  '((nil . "\\`\\(?:group:\\)?hel-keymap-fallback\\'") . ignore)
  "`which-key-replacement-alist' entry hiding fallback default bindings
and skeleton prefixes that only lead to the fallback.")

(defvar which-key-replacement-alist)

(defvar hel-keymap--cache (make-hash-table :test #'eq :weakness 'key)
  "Keymap object -> plist (:tick TICK :spc MAP :records RECORDS :watch MAPS).")

(defvar hel-keymap--dirty (make-hash-table :test #'eq :weakness 'key)
  "Keymap object -> tick of its last modification by `define-key'.")

(defvar hel-keymap--tick 0
  "Counter bumped on every keymap modification hel-keymap observes.")

(defvar hel-keymap--inhibit-tracking nil
  "Non-nil while hel-keymap itself modifies keymaps.")

(defvar hel-keymap--installed nil
  "List of (KEYMAP STATE PREVIOUS-SPC-BINDING) for nested maps we changed.")

(defvar hel-keymap--skeletons nil
  "List of (STATE PREVIOUS-SPC-BINDING SKELETON ENTRY) for skeletons.
SKELETON is the `SPC' map in Hel's main STATE map; ENTRY tells when it
must be rebuilt (see `hel-keymap--fresh-p').")

(defvar hel-keymap--skipped nil
  "Keymap symbols in `hel-keymap-source-keymaps' that were unbound when
they were last looked for.")

(defun hel-keymap--note-change (keymap &rest _)
  "Mark KEYMAP as modified.  Advice for `define-key' and friends."
  (unless hel-keymap--inhibit-tracking
    (when (keymapp keymap)
      (puthash (if (symbolp keymap) (indirect-function keymap) keymap)
               (cl-incf hel-keymap--tick)
               hel-keymap--dirty))))

(defun hel-keymap--watched-maps (keymap)
  "Return KEYMAP, its parents and all prefix submaps reachable from them.
At the top level only prefixes hel-leader can reach (`C-c', `C-x', `ESC'
and meta keys) are followed, so a Hel state map's own `SPC' map and
other plain-key prefixes are not watched."
  (let (seen)
    (cl-labels ((visit (map depth)
                  (let ((map (if (symbolp map) (indirect-function map) map)))
                    (when (and (keymapp map) (not (memq map seen))
                               (< depth hel-keymap-max-depth))
                      (push map seen)
                      (when-let* ((parent (keymap-parent map)))
                        (visit parent depth))
                      ;; The parts of a composed keymap (`help-mode-map').
                      (dolist (part (cdr map))
                        (when (eq (car-safe part) 'keymap)
                          (visit part depth)))
                      (map-keymap
                       (lambda (event def)
                         (unless (or (hel-keymap--skip-event-p event)
                                     (and (= depth 0)
                                          (not (hel-keymap--root-event-p event))))
                           (let ((def (hel-keymap--definition def)))
                             (when (keymapp def)
                               (visit def (1+ depth))))))
                       map)))))
      (visit keymap 0))
    seen))

(defun hel-keymap--fresh-p (entry)
  (let ((tick (plist-get entry :tick)))
    ;; Fast path: nothing changed anywhere since ENTRY was made.
    (or (= tick hel-keymap--tick)
        (cl-notany (lambda (map) (> (gethash map hel-keymap--dirty -1) tick))
               (plist-get entry :watch)))))

(defun hel-keymap--cached (keymap state)
  "Return the cache entry of KEYMAP for Hel STATE, fresh or not."
  (alist-get state (gethash keymap hel-keymap--cache)))

(defun hel-keymap--state-map (state)
  "Hel's main keymap for STATE."
  (hel-state-property state :keymap))

(defun hel-keymap--bound-p (map key)
  "Non-nil if KEY (a vector) is bound in MAP, or one of its prefixes is
bound there to a command (which then runs before the rest of KEY)."
  (and map
       (cl-loop for i from 1 to (length key)
                for b = (hel-keymap--definition (lookup-key map (seq-take key i)))
                thereis (and b (not (numberp b)) (not (eq b 'undefined))
                             (or (= i (length key)) (not (keymapp b))))
                while (keymapp b))))

(defun hel-keymap--state-records (keymap name state)
  "Translation records for KEYMAP (named NAME) as hel-leader sees it in STATE.
hel-leader looks native keys up in all active keymaps, where Hel's
keymaps come first: KEYMAP's own nested STATE map, then Hel's main STATE
map, then KEYMAP itself.  So the records are made from those three
keymaps composed in that order.  Bindings that come from the main STATE
map are dropped: they belong to the main map's own translation (see
`hel-keymap--skeleton-records'), not to every keymap's."
  (let* ((nested (hel-get-nested-hel-keymap keymap state))
         (main (hel-keymap--state-map state))
         (composed (make-composed-keymap (delq nil (list nested main keymap))))
         (records (hel-keymap-records name composed)))
    (cl-remove-if (lambda (r)
                    (let ((key (key-parse (plist-get r :native))))
                      (and (not (hel-keymap--bound-p nested key))
                           (hel-keymap--bound-p main key)
                           (eq (plist-get r :command)
                               (hel-keymap--definition (lookup-key main key))))))
                  records)))

(defun hel-keymap--skeleton-records (state)
  "Translation records for the native keys bound in Hel's main STATE map.
`M-s' in normal state, for example, is `hel-split-region-on-newline', so
`SPC m s' runs it, as with hel-leader."
  (let ((main (hel-keymap--state-map state)))
    (cl-remove-if-not
     (lambda (r) (hel-keymap--bound-p main (key-parse (plist-get r :native))))
     (hel-keymap-records (hel-state-property state :variable)
                         (make-composed-keymap (list main global-map))))))

(defun hel-keymap--translation (keymap name state)
  "Return the cache entry for KEYMAP (named NAME) in Hel STATE.
The entry is regenerated if KEYMAP, its nested STATE map or Hel's main
STATE map changed since it was made."
  (let ((entry (hel-keymap--cached keymap state)))
    (if (and entry (hel-keymap--fresh-p entry))
        entry
      (let* ((hel-keymap--inhibit-tracking t)
             (tick hel-keymap--tick)
             (nested (hel-get-nested-hel-keymap keymap state))
             (main (hel-keymap--state-map state))
             (records (hel-keymap--state-records keymap name state))
             (spc (and (cl-some #'hel-keymap--usable-p records)
                       (hel-keymap-build
                        records
                        (hel-keymap-meta-available-in
                         (make-composed-keymap (delq nil (list nested main keymap)))
                         global-map)
                        keymap)))
             (entry (list :tick tick :spc spc :records records :name name
                          :watch (delete-dups
                                  (append (hel-keymap--watched-maps keymap)
                                          (and nested (hel-keymap--watched-maps nested))
                                          (hel-keymap--watched-maps main))))))
        (setf (alist-get state (gethash keymap hel-keymap--cache)) entry)
        entry))))

(defun hel-keymap--hel-own-map-p (keymap)
  (or (eq keymap (bound-and-true-p hel-multiple-cursors-mode-map))
      (and (fboundp 'hel-nested-keymap-p) (hel-nested-keymap-p keymap))))

(defun hel-keymap--active-keymaps ()
  "Return (KEYMAP . NAME) for keymaps active in the current buffer.
Covers the `keymap' text or overlay property at point, enabled minor mode
maps, the local map (the `local-map' property at point when there is
one, else the major mode map) and the global map.  Hel puts their nested
maps in that same order, so a generated `SPC' map has the precedence of
the keymap it comes from.  When
`hel-keymap-source-keymaps' is a list, only those keymaps are returned."
  (let ((result nil))
    (cl-flet ((add (map name)
                (let ((map (if (and map (symbolp map)) (indirect-function map) map)))
                  (when (and (keymapp map)
                             (not (hel-keymap--hel-own-map-p map))
                             (not (assq map result)))
                    (push (cons map name) result)))))
      (add (get-char-property (point) 'keymap) 'keymap-property)
      (dolist (alist (list minor-mode-overriding-map-alist minor-mode-map-alist))
        (pcase-dolist (`(,mode . ,map) alist)
          (when (and (boundp mode) (symbol-value mode))
            (add map (intern (format "%s-map" mode))))))
      (if-let* ((prop (get-char-property (point) 'local-map)))
          (add prop 'local-map-property)
        (add (current-local-map)
             (let ((sym (intern (format "%s-map" major-mode))))
               (if (and (boundp sym) (eq (symbol-value sym) (current-local-map)))
                   sym
                 'local-map))))
      (add (current-global-map) 'global-map))
    (setq result (nreverse result))
    (if (listp hel-keymap-source-keymaps)
        (let ((wanted (delq nil (mapcar (lambda (sym)
                                          (if (boundp sym)
                                              (symbol-value sym)
                                            (cl-pushnew sym hel-keymap--skipped)
                                            nil))
                                        hel-keymap-source-keymaps))))
          (cl-remove-if-not (lambda (cell) (memq (car cell) wanted)) result))
      result)))

(defun hel-keymap--own-binding (map key)
  "KEY's binding in MAP itself, not inherited from MAP's parent.
A mode map's nested Hel map inherits from its parent mode's nested
map (`org-mode-map' from `outline-mode-map'), where this mode may
already have installed its own SPC map."
  (let ((parent (keymap-parent map)))
    (unwind-protect
        (progn (set-keymap-parent map nil)
               (keymap-lookup map key))
      (set-keymap-parent map parent))))

(defun hel-keymap--install-in (keymap state spc)
  "Put SPC under `SPC' in KEYMAP's nested map for Hel STATE."
  (let* ((hel-keymap--inhibit-tracking t)
         (nested (hel-get-nested-hel-keymap keymap state t))
         (current (and nested (lookup-key nested " "))))
    (unless (eq (hel-keymap--definition current) spc)
      (unless (cl-find-if (lambda (e) (and (eq (nth 0 e) keymap)
                                           (eq (nth 1 e) state)))
                          hel-keymap--installed)
        (push (list keymap state (and nested (hel-keymap--own-binding nested "SPC")))
              hel-keymap--installed))
      (hel-keymap-set keymap :state state "SPC" (cons "C-c" spc)))))

(defvar hel-keymap--mirrored (make-hash-table :test #'eq :weakness 'key)
  "Generated SPC maps whose prefixes are already in the skeletons.")

(defun hel-keymap--add-to-skeletons (spc)
  "Mirror the prefix structure of SPC into the fallback skeletons."
  (unless (or (gethash spc hel-keymap--mirrored)
              (not (hel-keymap--fallback-p)))
    (puthash spc t hel-keymap--mirrored)
    (hel-keymap--mirror-into-skeletons spc)))

(defun hel-keymap--mirror-into-skeletons (spc)
  (dolist (entry hel-keymap--skeletons)
    (let ((skeleton (nth 2 entry))
          (hel-keymap--inhibit-tracking t))
      (cl-labels ((mirror (src dst)
                    (map-keymap
                     (lambda (event def)
                       (let ((def (hel-keymap--definition def)))
                         (when (and (keymapp def) (not (eq event t)))
                           (let ((sub (lookup-key dst (vector event))))
                             (unless sub
                               (setq sub (define-keymap "<t>" #'hel-keymap-fallback))
                               ;; Named so which-key can hide it: in a
                               ;; buffer where no generated map has this
                               ;; prefix, it holds only the fallback.
                               (define-key dst (vector event)
                                           (cons hel-keymap--skeleton-prefix-name sub)))
                             ;; A command of the skeleton's own stays.
                             (when (keymapp sub)
                               (mirror def sub))))))
                     src)))
        (mirror spc skeleton)))))

(defvar-local hel-keymap--buffer-tick -1
  "Value of `hel-keymap--tick' when this buffer's keymaps were last synced.")

(defun hel-keymap--uninstall-from (keymap state)
  "Restore the `SPC' binding hel-keymap replaced in KEYMAP's STATE map."
  (when-let* ((entry (cl-find-if (lambda (e) (and (eq (nth 0 e) keymap)
                                                  (eq (nth 1 e) state)))
                                 hel-keymap--installed)))
    (let ((hel-keymap--inhibit-tracking t))
      (hel-keymap-set keymap :state state "SPC" (nth 2 entry)))
    (setq hel-keymap--installed (delq entry hel-keymap--installed))))

(defun hel-keymap-sync ()
  "Translate and install `SPC' maps for the keymaps active in this buffer.
A keymap that no longer has translatable bindings gets its previous
`SPC' binding back."
  (when hel-keymap-mode
    (setq hel-keymap--buffer-tick hel-keymap--tick)
    (hel-keymap--sync-skeletons)
    (dolist (cell (hel-keymap--active-keymaps))
      (dolist (state hel-keymap-states)
        (let* ((entry (hel-keymap--translation (car cell) (cdr cell) state))
               (spc (plist-get entry :spc)))
          (if (not spc)
              (hel-keymap--uninstall-from (car cell) state)
            (hel-keymap--install-in (car cell) state spc)
            (hel-keymap--add-to-skeletons spc)))))))

(defun hel-keymap--post-command ()
  "Re-sync this buffer if any keymap changed since its last sync.
Hel rebuilds a buffer's keymaps only when the set of active keymaps
changes, so without this a rebound key would keep its old `SPC'
binding until the next state or mode change."
  (when (and (bound-and-true-p hel-local-mode)
             (/= hel-keymap--buffer-tick hel-keymap--tick))
    (hel-update-active-keymaps)))

(defun hel-keymap--sync-a (&rest _)
  "Before advice for `hel-update-active-keymaps'."
  (hel-keymap-sync))

(defun hel-keymap--fallback-p ()
  (and hel-keymap-fallback (require 'hel-leader nil t)))

(defun hel-keymap--add-fallback-defaults (map)
  "Give MAP and every prefix map in it a default binding to the fallback."
  (unless (keymap-lookup map "<t>")
    (keymap-set map "<t>" #'hel-keymap-fallback))
  (map-keymap (lambda (event def)
                (let ((def (hel-keymap--definition def)))
                  (when (and (keymapp def) (not (eq event t)))
                    (hel-keymap--add-fallback-defaults def))))
              map))

(defun hel-keymap--make-skeleton (state)
  "Return a fresh skeleton `SPC' map for Hel STATE and its cache entry.
It holds the translation of the native keys bound in Hel's main STATE
map and, with `hel-keymap-fallback', default bindings that send any
other key to hel-leader."
  (let* ((hel-keymap--inhibit-tracking t)
         (tick hel-keymap--tick)
         (main (hel-keymap--state-map state))
         (records (hel-keymap--skeleton-records state))
         (skeleton (hel-keymap-build
                    records
                    (hel-keymap-meta-available-in
                     (make-composed-keymap (list main global-map)))
                    main)))
    (when (hel-keymap--fallback-p)
      (hel-keymap--add-fallback-defaults skeleton))
    (list skeleton
          (list :tick tick :watch (hel-keymap--watched-maps main)))))

(defun hel-keymap--install-skeletons ()
  (let ((hel-keymap--inhibit-tracking t))
    (clrhash hel-keymap--mirrored)
    (dolist (state hel-keymap-states)
      (let* ((map (hel-keymap--state-map state))
             (made (hel-keymap--make-skeleton state)))
        (push (list state (keymap-lookup map "SPC") (car made) (cadr made))
              hel-keymap--skeletons)
        (keymap-set map "SPC" (cons "C-c" (car made)))))))

(defun hel-keymap--sync-skeletons ()
  "Rebuild skeletons whose Hel main state map changed."
  (let ((hel-keymap--inhibit-tracking t))
    (dolist (entry hel-keymap--skeletons)
      (unless (hel-keymap--fresh-p (nth 3 entry))
        (let ((made (hel-keymap--make-skeleton (nth 0 entry))))
          (setf (nth 2 entry) (car made)
                (nth 3 entry) (cadr made))
          (keymap-set (hel-keymap--state-map (nth 0 entry))
                      "SPC" (cons "C-c" (car made)))
          ;; Generated maps are mirrored again into the new skeleton.
          (clrhash hel-keymap--mirrored))))))

(defun hel-keymap--refresh-hel-buffers ()
  (dolist (buf (buffer-list))
    ;; Updating one buffer can run code that kills a later one.
    (when (buffer-live-p buf)
      (with-current-buffer buf
        (when (bound-and-true-p hel-local-mode)
          (hel-update-active-keymaps))))))

(defun hel-keymap--warm-up-keymaps ()
  "Return (KEYMAP . NAME) for the keymaps `hel-keymap-warm-up' covers.
Hel's state maps are not listed: their skeletons are built when the
mode is enabled (`hel-keymap--install-skeletons')."
  (when hel-keymap-warm-up
    (let ((result (list (cons global-map 'global-map))))
      (when (eq hel-keymap-warm-up 'all)
        (cl-flet ((add (map name)
                    (when (and (keymapp map) (not (symbolp map))
                               (not (hel-keymap--hel-own-map-p map))
                               (not (assq map result)))
                      (push (cons map name) result))))
          (dolist (alist (list minor-mode-overriding-map-alist
                               minor-mode-map-alist))
            (pcase-dolist (`(,mode . ,map) alist)
              (add (if (symbolp map) (indirect-function map) map)
                   (intern (format "%s-map" mode)))))
          (mapatoms
           (lambda (sym)
             (let ((name (symbol-name sym)))
               (when (and (boundp sym)
                          (string-suffix-p "-mode-map" name)
                          (fboundp (intern (substring name 0 -4))))
                 (add (symbol-value sym) sym))))))
        (setq result (nreverse result)))
      (if (listp hel-keymap-source-keymaps)
          (cl-remove-if-not
           (lambda (cell)
             (cl-some (lambda (sym) (and (boundp sym)
                                         (eq (symbol-value sym) (car cell))))
                      hel-keymap-source-keymaps))
           result)
        result))))

(defun hel-keymap-warm-up ()
  "Translate the keymaps `hel-keymap-warm-up' names into the cache.
Runs when `hel-keymap-mode' is turned on.  Translations are only cached
here; a keymap's `SPC' map is installed when it is active in a buffer.
A keymap that fails to translate is reported and skipped."
  (interactive)
  (let ((start (float-time))
        (count 0))
    (pcase-dolist (`(,keymap . ,name) (hel-keymap--warm-up-keymaps))
      (cl-incf count)
      (dolist (state hel-keymap-states)
        (with-demoted-errors "hel-keymap warm-up: %S"
          (hel-keymap--translation keymap name state))))
    (setq hel-keymap-warm-up-stats
          (list :keymaps count :seconds (- (float-time) start)))
    (when (called-interactively-p 'interactive)
      (message "hel-keymap: translated %d keymaps in %.0f ms"
               count (* 1000 (plist-get hel-keymap-warm-up-stats :seconds))))))

(defun hel-keymap--enable ()
  (require 'hel)
  (setq hel-keymap--skipped nil)
  ;; Changes made while the mode was off were not tracked.
  (clrhash hel-keymap--cache)
  (advice-add 'define-key :after #'hel-keymap--note-change)
  (advice-add 'set-keymap-parent :after #'hel-keymap--note-change)
  (advice-add 'hel-update-active-keymaps :before #'hel-keymap--sync-a)
  (add-hook 'post-command-hook #'hel-keymap--post-command 90)
  (hel-keymap--install-skeletons)
  (hel-keymap-warm-up)
  (with-eval-after-load 'which-key
    (when hel-keymap-mode
      (add-to-list 'which-key-replacement-alist hel-keymap--which-key-hide)))
  (hel-keymap--refresh-hel-buffers))

(defun hel-keymap--disable ()
  (advice-remove 'define-key #'hel-keymap--note-change)
  (advice-remove 'set-keymap-parent #'hel-keymap--note-change)
  (advice-remove 'hel-update-active-keymaps #'hel-keymap--sync-a)
  (remove-hook 'post-command-hook #'hel-keymap--post-command)
  (let ((hel-keymap--inhibit-tracking t))
    (pcase-dolist (`(,keymap ,state ,previous) hel-keymap--installed)
      (hel-keymap-set keymap :state state "SPC" previous))
    (pcase-dolist (`(,state ,previous . ,_) hel-keymap--skeletons)
      (hel-keymap-set (hel-state-property state :keymap) "SPC" previous)))
  (setq hel-keymap--installed nil
        hel-keymap--skeletons nil)
  (when (boundp 'which-key-replacement-alist)
    (setq which-key-replacement-alist
          (delete hel-keymap--which-key-hide which-key-replacement-alist)))
  (when (featurep 'hel-core)
    (hel-keymap--refresh-hel-buffers)))

;;;###autoload
(define-minor-mode hel-keymap-mode
  "Make translated hel-leader `SPC' bindings native keymaps.
When enabled, keymaps active in a buffer get a generated `SPC' prefix
map in their Hel nested state keymaps for `hel-keymap-states', so
`describe-key', `where-is', which-key and Helpful see the translated
bindings.  Enabling the mode translates the keymaps named by
`hel-keymap-warm-up' at once; any other keymap is translated the first
time it is active in a Hel buffer.  Translations are cached until the
keymap changes.  With `hel-keymap-fallback', sequences no generated map
covers are handed to hel-leader.  Disabling restores the previous `SPC'
bindings."
  :global t
  :group 'hel-keymap
  (hel-keymap--disable)
  (when hel-keymap-mode
    (hel-keymap--enable)))

(defun hel-keymap-refresh ()
  "Mark every cached translation stale and regenerate active ones."
  (interactive)
  (clrhash hel-keymap--cache)
  (when hel-keymap-mode
    (hel-keymap--refresh-hel-buffers))
  (message "hel-keymap: translations refreshed"))

(defun hel-keymap-purge ()
  "Remove all generated maps and clear the cache.
If `hel-keymap-mode' is on, the warm-up runs again and the rest
is regenerated lazily."
  (interactive)
  (let ((on hel-keymap-mode))
    (hel-keymap--disable)
    (clrhash hel-keymap--cache)
    (clrhash hel-keymap--dirty)
    (when on (hel-keymap--enable)))
  (message "hel-keymap: cache purged"))

;;; Fallback

(defvar hel-leader--keys)
(defvar hel-leader--pending-modifier)
(defvar hel-leader--command)
(defvar hel-this-command)
(declare-function hel-leader--handle-input-event "hel-leader" (event))
(declare-function hel-leader--show-preview "hel-leader" ())
(declare-function hel-leader--hide-preview "hel-leader" ())
(declare-function hel-state-property "hel-core" (state property))

(defun hel-keymap--fallback-events (keys)
  "Return the events of KEYS after the `SPC' that started the sequence.
Leading prefix-argument keys are dropped.  Function keys that
`local-function-key-map' turns into one ASCII event (`return' into
RET, `tab' into TAB, `escape' into ESC, `backspace' into DEL) are
translated, as `read-key-sequence' would do: the prefix maps' default
binding catches them before that translation happens, and hel-leader
would then look up \"C-c <return>\" instead of \"C-c RET\"."
  (let ((events (append keys nil)))
    (while (and events (not (eql (car events) ?\s)))
      (pop events))
    (mapcar #'hel-keymap--ascii-event (cdr events))))

(defun hel-keymap--ascii-event (event)
  "Return EVENT, or the single event `local-function-key-map' maps it to."
  (let ((tr (and (symbolp event)
                 (lookup-key local-function-key-map (vector event)))))
    (if (and (vectorp tr) (= (length tr) 1)) (aref tr 0) event)))

(defun hel-keymap-fallback ()
  "Continue an untranslated `SPC' sequence with hel-leader.
The keys typed so far are replayed through hel-leader's translation;
if they do not complete a command, hel-leader keeps reading keys.
`C-h' (`help-char') after a prefix runs `prefix-help-command' instead,
as it does after any native prefix."
  (interactive)
  (if (hel-keymap--help-event-p
       (let ((keys (this-command-keys-vector)))
         (and (> (length keys) 0) (aref keys (1- (length keys))))))
      ;; C-h after a prefix: the default binding caught it before
      ;; `read-key-sequence' could run `prefix-help-command', so run it
      ;; here.  It reads the prefix from `this-command-keys'.
      (call-interactively prefix-help-command)
    (hel-keymap--fallback-to-leader)))

(defun hel-keymap--help-event-p (event)
  "Non-nil if EVENT asks for prefix help (`help-char', `help-event-list')."
  (and event prefix-help-command
       (or (eql event help-char) (memq event help-event-list))))

(defun hel-keymap--fallback-to-leader ()
  "Replay the keys typed after `SPC' through hel-leader, see `hel-keymap-fallback'."
  (require 'hel-leader)
  (let ((events (hel-keymap--fallback-events (this-command-keys-vector)))
        (done nil))
    (setq this-command last-command)
    (setq hel-leader--keys nil
          hel-leader--pending-modifier nil
          hel-leader--command nil)
    (dolist (event events)
      (unless done
        (setq done (eq (hel-leader--handle-input-event event) :quit))))
    (unless done
      (hel-leader--show-preview)
      (unwind-protect
          (while (not (eq (hel-leader--handle-input-event (read-key)) :quit))
            (hel-leader--show-preview))
        (hel-leader--hide-preview)))
    (when-let* ((cmd hel-leader--command))
      (setq this-command cmd
            hel-this-command cmd)
      (call-interactively cmd))))

;; Like `hel-leader': run once, the found command handles multiple cursors.
(put 'hel-keymap-fallback 'multiple-cursors nil)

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
