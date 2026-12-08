;;; hel-keymap-test.el --- Tests for hel-keymap -*- lexical-binding: t -*-
;;
;; Run with:
;;
;;   emacs -Q --batch -L . -L <hel> -L <dash> -L <s> ... \
;;         -l test/hel-keymap-test.el -f ert-run-tests-batch-and-exit
;;
;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'hel)
(require 'hel-leader)
(require 'hel-keymap)

;;; Translation rules

(defconst hel-keymap-test--readme-table
  ;; From hel-leader README "Usage" and "Examples".
  '(("SPC a"        . "C-c a")
    ("SPC c t"      . "C-c C-t")
    ("SPC c t t"    . "C-c C-t t")
    ("SPC x f"      . "C-x f")
    ("SPC x x f"    . "C-x C-f")
    ("SPC x m t"    . "C-x M-t")
    ("SPC m x"      . "M-x")
    ("SPC g x"      . "C-M-x")
    ("SPC g S-left" . "C-M-S-left")
    ("SPC SPC"      . "C-c C-c")))

(ert-deftest hel-keymap-test-own-binding ()
  "A binding inherited from the parent map is not the map's own."
  (let ((parent (make-sparse-keymap))
        (child (make-sparse-keymap)))
    (define-key parent " " 'from-parent)
    (set-keymap-parent child parent)
    (should (eq (keymap-lookup child "SPC") 'from-parent))
    (should-not (hel-keymap--own-binding child "SPC"))
    (should (eq (keymap-parent child) parent))))

(ert-deftest hel-keymap-test-split-valid-keys ()
  "Function-key events with modifiers come out in `key-valid-p' form."
  (should (equal (hel-keymap--split [C-m ?a]) '("C-<m>" "a")))
  (should (equal (hel-keymap--split "C-x C-f") '("C-x" "C-f")))
  (should (equal (hel-keymap--valid-key "<C-M-return>") "C-M-<return>"))
  (should (equal (hel-keymap--valid-key "<f5>") "<f5>")))

(ert-deftest hel-keymap-test-leader-to-native-readme ()
  (pcase-dolist (`(,leader . ,native) hel-keymap-test--readme-table)
    (should (equal (hel-keymap-leader-to-native leader) native))))

(ert-deftest hel-keymap-test-native-to-leader-readme ()
  (pcase-dolist (`(,leader . ,native) hel-keymap-test--readme-table)
    (should (equal (hel-keymap-native-to-leader native) leader))))

(ert-deftest hel-keymap-test-leader-alternatives ()
  "Several leader sequences may produce one native sequence."
  (should (equal (hel-keymap-leader-to-native "SPC c c") "C-c C-c"))
  (should (equal (hel-keymap-leader-to-native "SPC SPC") "C-c C-c"))
  ;; The canonical inverse is the shortest one.
  (should (equal (hel-keymap-native-to-leader "C-c C-c") "SPC SPC")))

(ert-deftest hel-keymap-test-shift ()
  (should (equal (hel-keymap-native-to-leader "C-c C-S-k") "SPC c K"))
  (should (equal (hel-keymap-leader-to-native "SPC c K") "C-c C-S-k"))
  (should (equal (hel-keymap-native-to-leader "C-M-S-k") "SPC g K")))

(ert-deftest hel-keymap-test-incomplete-and-service ()
  (should-not (hel-keymap-leader-to-native "SPC c"))
  (should-not (hel-keymap-leader-to-native "SPC x x"))
  (should-not (hel-keymap-leader-to-native "SPC m"))
  (should (equal (hel-keymap-leader-label "SPC x x") "C-x C-"))
  (should (equal (hel-keymap-leader-label "SPC c") "C-c C-"))
  (should (equal (hel-keymap-leader-label "SPC m") "M-"))
  (should-not (hel-keymap-leader-to-native-state "SPC a DEL")))

(ert-deftest hel-keymap-test-unreachable ()
  (let ((meta-p (hel-keymap-meta-available-in global-map)))
    (dolist (native '("C-c m" "C-c g" "C-c c" "C-c x" "C-c SPC" "C-c DEL"
                      "C-x x u" "C-s" "<f5>"))
      (should (eq 'unreachable
                  (plist-get (hel-keymap-native-to-leader-explain native meta-p)
                             :status))))
    ;; `g' after M-g is the C-M- layer, because M-g has M- bindings
    ;; (M-g M-g).  So M-g g is reachable only as M-g M-g.
    (should (eq 'unreachable
                (plist-get (hel-keymap-native-to-leader-explain "M-g g" meta-p)
                           :status)))
    (should (equal (hel-keymap-native-to-leader "M-g M-g" meta-p)
                   "SPC m g m g"))))

(ert-deftest hel-keymap-test-modifier-status ()
  (let ((e (hel-keymap-native-to-leader-explain "C-c M-x")))
    (should (eq (plist-get e :status) 'modifier))
    (should (equal (plist-get e :leader) "SPC M-x"))))

(ert-deftest hel-keymap-test-round-trip-global-map ()
  "Every usable translation maps back to its native sequence."
  (let ((meta-p (hel-keymap-meta-available-in global-map)))
    (dolist (r (hel-keymap-records 'global-map))
      (when (memq (plist-get r :status) '(ok modifier))
        (should (equal (hel-keymap-leader-to-native (plist-get r :leader) meta-p)
                       (plist-get r :native)))))))

;;; Cross-validation against the real hel-leader interpreter

(defun hel-keymap-test--run-hel-leader (leader)
  "Feed LEADER keys to the real hel-leader state machine.
Return the command it finds, or nil."
  (let ((hel-leader--keys nil)
        (hel-leader--pending-modifier nil)
        (hel-leader--command nil)
        (hel-leader-echo nil)
        (which-key-mode nil)
        (result nil))
    (catch 'done
      (dolist (key (cdr (split-string leader " ")))
        (setq result (hel-leader--handle-input-event
                      (aref (key-parse key) 0)))
        (when (eq result :quit) (throw 'done nil))))
    hel-leader--command))

(ert-deftest hel-keymap-test-matches-hel-leader-interpreter ()
  "For every usable global-map record, hel-leader finds the same command."
  (let ((mismatches nil) (checked 0))
    (with-temp-buffer
      (dolist (r (hel-keymap-records 'global-map))
        (when (memq (plist-get r :status) '(ok modifier))
          (cl-incf checked)
          (let ((cmd (let ((inhibit-message t))
                       (hel-keymap-test--run-hel-leader (plist-get r :leader)))))
            (unless (eq cmd (plist-get r :command))
              (push (list (plist-get r :leader) (plist-get r :native)
                          cmd (plist-get r :command))
                    mismatches))))))
    (message "hel-keymap: cross-checked %d global-map bindings" checked)
    (should (> checked 100))
    (should (null mismatches))))

;;; Conflicts

(ert-deftest hel-keymap-test-conflicts ()
  (let* ((records (list (list :native "C-c a" :leader "SPC a" :command 'a :status 'ok)
                        (list :native "C-c a b" :leader "SPC a b" :command 'b :status 'ok)
                        (list :native "C-c q" :leader "SPC q" :command 'c :status 'ok)
                        (list :native "C-c q" :leader "SPC q" :command 'd :status 'ok)))
         (marked (hel-keymap-detect-conflicts records)))
    (should (eq (plist-get (nth 0 marked) :status) 'prefix-conflict))
    (should (eq (plist-get (nth 1 marked) :status) 'ok))
    (should (eq (plist-get (nth 2 marked) :status) 'ok))
    (should (eq (plist-get (nth 3 marked) :status) 'duplicate))))

;;; Generated keymaps

(defvar-keymap hel-keymap-test-mode-map
  "C-c C-z" #'hel-keymap-test-cmd
  "C-c z"   #'hel-keymap-test-cmd2
  "C-x C-z" #'hel-keymap-test-cmd2)

(defun hel-keymap-test-cmd () (interactive) 'cmd)
(defun hel-keymap-test-cmd2 () (interactive) 'cmd2)

(define-derived-mode hel-keymap-test-mode fundamental-mode "HKT")

(ert-deftest hel-keymap-test-build ()
  (let ((map (hel-keymap-build (hel-keymap-records 'hel-keymap-test-mode-map))))
    (should (eq (keymap-lookup map "c z") #'hel-keymap-test-cmd))
    (should (eq (keymap-lookup map "z") #'hel-keymap-test-cmd2))
    (should (eq (keymap-lookup map "x x z") #'hel-keymap-test-cmd2))
    ;; Prefix labels carry the native prefix, for which-key.
    ;; Stored as (LABEL . KEYMAP) menu items; `lookup-key' strips them.
    (should (equal (cadr (assq ?c map)) "C-c C-"))
    (should (equal (cadr (assq ?x map)) "C-x"))
    (should (equal (cadr (assq ?x (cddr (assq ?x map)))) "C-x C-"))))

(defvar-keymap hel-keymap-test-cmd-names-mode-map
  "C-c t l" (cons "latex preview" #'hel-keymap-test-cmd)
  "C-c C-z" #'hel-keymap-test-cmd2
  "C-c q"   #'hel-keymap-test-cmd2)
(define-derived-mode hel-keymap-test-cmd-names-mode fundamental-mode "HKN")

(ert-deftest hel-keymap-test-build-command-names ()
  "Commands keep the name which-key shows under their native key."
  (require 'which-key)
  (let ((which-key-replacement-alist (copy-tree which-key-replacement-alist)))
    (which-key-add-major-mode-key-based-replacements
      'hel-keymap-test-cmd-names-mode "C-c C-z" "zap")
    (let ((map (hel-keymap-build
                (hel-keymap-records 'hel-keymap-test-cmd-names-mode-map)
                nil hel-keymap-test-cmd-names-mode-map)))
      ;; Binding name, as (NAME . COMMAND); `keymap-lookup' strips it.
      (should (equal (cadr (assq ?l (cddr (assq ?t map)))) "latex preview"))
      (should (eq (keymap-lookup map "t l") #'hel-keymap-test-cmd))
      ;; Key-based name of the source map's own major mode.
      (should (equal (car (alist-get ?z (cdr (assq ?c map)))) "zap"))
      ;; No name: the bare command.
      (should (eq (alist-get ?q map) #'hel-keymap-test-cmd2)))
    ;; The same records from another map do not get that mode's names.
    (let ((map (hel-keymap-build
                (mapcar (lambda (r) (plist-put (copy-sequence r) :keymap 'global-map))
                        (hel-keymap-records 'hel-keymap-test-cmd-names-mode-map))
                nil hel-keymap-test-cmd-names-mode-map)))
      (should (eq (alist-get ?z (cdr (assq ?c map))) #'hel-keymap-test-cmd2)))))

(ert-deftest hel-keymap-test-group-names ()
  "`hel-keymap-group-names' names groups that have no name of their own."
  (let* ((hel-keymap-group-names '(("C-c C-" . "mode") ("C-x" . "ctl-x")))
         (map (hel-keymap-build (hel-keymap-records 'hel-keymap-test-mode-map))))
    (should (equal (cadr (assq ?c map)) "mode"))
    (should (equal (cadr (assq ?x map)) "ctl-x"))
    ;; Not in the alist: the native prefix.
    (should (equal (cadr (assq ?x (cddr (assq ?x map)))) "C-x C-"))))

(defvar-keymap hel-keymap-test-named-map
  "C-c n" (cons "notes" (define-keymap "a" #'hel-keymap-test-cmd))
  "C-c b a" #'hel-keymap-test-cmd2)

(ert-deftest hel-keymap-test-build-group-names ()
  "Prefixes take which-key's name, else the native menu-item string."
  (require 'which-key)
  (let ((which-key-replacement-alist
         (cons '(("\\`C-c b\\'" . nil) . (nil . "buffer"))
               which-key-replacement-alist)))
    (let ((map (hel-keymap-build (hel-keymap-records 'hel-keymap-test-named-map
                                                     hel-keymap-test-named-map)
                                 nil hel-keymap-test-named-map)))
      (should (eq (keymap-lookup map "n a") #'hel-keymap-test-cmd))
      (should (equal (cadr (assq ?n map)) "notes"))
      (should (equal (cadr (assq ?b map)) "buffer")))))

(ert-deftest hel-keymap-test-write-file ()
  (let ((file (make-temp-file "hel-keymap" nil ".el")))
    (unwind-protect
        (progn
          (hel-keymap-write-file file '(hel-keymap-test-mode-map))
          (load file nil t)
          (should (keymapp (symbol-value 'hel-keymap-hel-keymap-test-mode-map-spc-map)))
          (should (eq (keymap-lookup (symbol-value 'hel-keymap-hel-keymap-test-mode-map-spc-map)
                                     "c z")
                      #'hel-keymap-test-cmd))
          (should (consp (symbol-value
                          'hel-keymap-hel-keymap-test-mode-map-spc-map-records))))
      (delete-file file))))

;;; Activation

(defmacro hel-keymap-test--with-mode (&rest body)
  `(let ((hel-keymap-source-keymaps '(global-map hel-keymap-test-mode-map)))
     (unwind-protect
         (progn (hel-mode 1)
                (hel-keymap-mode 1)
                ,@body)
       (hel-keymap-mode -1)
       (hel-mode -1))))

(defun hel-keymap-test--refresh ()
  (hel-update-active-keymaps))

(ert-deftest hel-keymap-test-activation-global ()
  (hel-keymap-test--with-mode
   (with-temp-buffer
     (hel-local-mode 1)
     (hel-keymap-test--refresh)
     (should (eq hel-state 'normal))
     (should (eq (key-binding (kbd "SPC x x f")) #'find-file))
     (should (eq (key-binding (kbd "SPC m x")) #'execute-extended-command))
     ;; Discoverability: `where-is' finds the SPC sequence.
     (should (member (key-parse "SPC x x f")
                     (where-is-internal #'find-file nil nil t))))))

(ert-deftest hel-keymap-test-activation-mode-local ()
  (hel-keymap-test--with-mode
   (with-temp-buffer
     (hel-keymap-test-mode)
     (hel-local-mode 1)
     (hel-keymap-test--refresh)
     (should (eq (key-binding (kbd "SPC c z")) #'hel-keymap-test-cmd))
     (should (eq (key-binding (kbd "SPC z")) #'hel-keymap-test-cmd2))
     ;; Global translations still work beside the mode-local ones.
     (should (eq (key-binding (kbd "SPC x x f")) #'find-file)))
   (with-temp-buffer
     (hel-local-mode 1)
     (hel-keymap-test--refresh)
     ;; Mode-local bindings do not leak into other buffers.
     (should-not (eq (key-binding (kbd "SPC c z")) #'hel-keymap-test-cmd)))))

(ert-deftest hel-keymap-test-insert-state-untouched ()
  (hel-keymap-test--with-mode
   (with-temp-buffer
     (hel-local-mode 1)
     (hel-insert-state 1)
     (hel-keymap-test--refresh)
     (should (eq (key-binding (kbd "SPC")) #'self-insert-command)))))

(ert-deftest hel-keymap-test-deactivation-restores ()
  (with-temp-buffer
    (hel-keymap-test--with-mode
     (hel-local-mode 1)
     (hel-keymap-test--refresh)
     (should (keymapp (key-binding (kbd "SPC")))))
    (hel-mode 1)
    (unwind-protect
        (progn
          (hel-local-mode 1)
          (hel-keymap-test--refresh)
          (should (eq (key-binding (kbd "SPC")) #'hel-leader))
          ;; The source keymap itself was never changed.
          (should (eq (keymap-lookup hel-keymap-test-mode-map "C-c C-z")
                      #'hel-keymap-test-cmd)))
      (hel-mode -1))))

;;; Validation of editing semantics and discoverability

(defvar hel-keymap-test--log nil)
(defun hel-keymap-test-log-cmd () (interactive)
  (push (list 'cmd current-prefix-arg) hel-keymap-test--log))
(defvar-keymap hel-keymap-test-log-mode-map "C-c C-p" #'hel-keymap-test-log-cmd)
(define-derived-mode hel-keymap-test-log-mode fundamental-mode "HKL")

(defvar-keymap hel-keymap-test-minor-map
  "C-c k" #'hel-keymap-test-log-cmd
  "C-c C-p" #'ignore)
(define-minor-mode hel-keymap-test-minor "Not a hel-keymap source."
  :keymap hel-keymap-test-minor-map)

(defun hel-keymap-test--run (keys)
  "Run KEYS as a keyboard macro in a fresh Hel buffer; return the log."
  (setq hel-keymap-test--log nil)
  (let ((buf (get-buffer-create "*hel-keymap-test*")))
    (switch-to-buffer buf)
    (hel-keymap-test-log-mode)
    (hel-local-mode 1)
    (hel-update-active-keymaps)
    (let ((inhibit-message t))
      (condition-case err
          (execute-kbd-macro (key-parse keys))
        (error (push (list 'error (error-message-string err)) hel-keymap-test--log))))
    (kill-buffer buf)
    (reverse hel-keymap-test--log)))

(defmacro hel-keymap-test--with-log-mode (on &rest body)
  (declare (indent 1))
  `(let ((hel-keymap-source-keymaps '(global-map hel-keymap-test-log-mode-map)))
     (unwind-protect
         (progn (hel-mode 1)
                (when ,on (hel-keymap-mode 1))
                ,@body)
       (hel-keymap-mode -1)
       (hel-mode -1))))

(ert-deftest hel-keymap-test-semantics-match-hel-leader ()
  "Plain execution and numeric prefix arguments behave like hel-leader."
  (dolist (keys '("SPC c p" "4 SPC c p"))
    (should (equal (hel-keymap-test--with-log-mode nil (hel-keymap-test--run keys))
                   (hel-keymap-test--with-log-mode t (hel-keymap-test--run keys))))))

(ert-deftest hel-keymap-test-repeat ()
  "`repeat' (SPC x z = C-x z) repeats the translated command.
With hel-leader it re-runs `hel-leader' itself instead."
  (should (equal (hel-keymap-test--with-log-mode t
                   (hel-keymap-test--run "SPC c p SPC x z"))
                 '((cmd nil) (cmd nil))))
  (should-not (equal (hel-keymap-test--with-log-mode nil
                       (hel-keymap-test--run "SPC c p SPC x z"))
                     '((cmd nil) (cmd nil)))))

(ert-deftest hel-keymap-test-which-key ()
  (require 'which-key)
  (hel-keymap-test--with-log-mode t
    (with-temp-buffer
      (hel-keymap-test-log-mode)
      (hel-local-mode 1)
      (hel-update-active-keymaps)
      (let ((entries (mapcar (lambda (x) (substring-no-properties
                                          (concat (nth 0 x) " " (nth 2 x))))
                             (which-key--get-bindings (key-parse "SPC")))))
        ;; Groups are labeled with the native prefix they stand for.
        (should (member "x +C-x" entries))
        (should (member "c +C-c C-" entries))
        (should (member "m +M-" entries))
        ;; The fallback default bindings are hidden.
        (should-not (cl-find-if (lambda (e) (string-match-p "fallback" e)) entries)))
      (should (member "p hel-keymap-test-log-cmd"
                      (mapcar (lambda (x) (substring-no-properties
                                           (concat (nth 0 x) " " (nth 2 x))))
                              (which-key--get-bindings (key-parse "SPC c"))))))))

(defvar-keymap hel-keymap-test-other-mode-map
  "C-c C-v C-a" #'hel-keymap-test-cmd
  "C-c !" (define-keymap "a" #'hel-keymap-test-cmd2))
(define-derived-mode hel-keymap-test-other-mode fundamental-mode "Other")

(defun hel-keymap-test--which-key-entries (keys)
  (mapcar (lambda (x) (substring-no-properties (concat (nth 0 x) " " (nth 2 x))))
          (which-key--get-bindings (key-parse keys))))

(ert-deftest hel-keymap-test-which-key-no-foreign-prefixes ()
  "Prefixes another mode's SPC map added to the fallback skeleton do not
show in which-key elsewhere as empty \"+prefix\" groups."
  (require 'which-key)
  (hel-keymap-test--with-auto-mode
   (with-temp-buffer
     (hel-keymap-test-other-mode)
     (hel-local-mode 1)
     (hel-update-active-keymaps)
     (should (member "! +C-c !" (hel-keymap-test--which-key-entries "SPC"))))
   (with-temp-buffer
     (fundamental-mode)
     (hel-local-mode 1)
     (hel-update-active-keymaps)
     (let ((top (hel-keymap-test--which-key-entries "SPC"))
           (c (hel-keymap-test--which-key-entries "SPC c")))
       (should-not (cl-find-if (lambda (e) (string-match-p "prefix\\|fallback\\|\\`! " e)) top))
       (should-not (cl-find-if (lambda (e) (string-match-p "\\`v " e)) c)))
     ;; The hidden prefix still sends keys to hel-leader.
     (should (eq (key-binding (key-parse "SPC ! a") t) #'hel-keymap-fallback)))))

(ert-deftest hel-keymap-test-meta-prefix-name ()
  "An M- prefix bound with a name is labeled with that name."
  (let ((map (define-keymap "M-o" (cons "Outline" (define-keymap "a" #'ignore)))))
    (should (equal (hel-keymap--native-prefix-name "M-o" map) "Outline"))
    (should (equal (hel-keymap--esc-form (key-parse "C-M-g a")) [27 7 ?a]))))

(ert-deftest hel-keymap-test-overlay-keymap-wins ()
  "An overlay keymap at point outranks the mode map under SPC, as it
does natively and in hel-leader."
  (hel-keymap-test--with-auto-mode
   (unwind-protect
       (with-temp-buffer
         (keymap-set hel-keymap-test-log-mode-map "C-c C-c" #'hel-keymap-test-cmd)
         (hel-keymap-test-log-mode)
         (hel-local-mode 1)
         (insert "abc")
         (goto-char (point-min))
         (hel-update-active-keymaps)
         (should (eq (key-binding (key-parse "SPC SPC")) #'hel-keymap-test-cmd))
         (let ((ov (make-overlay (point-min) (point-max))))
           (overlay-put ov 'keymap (define-keymap "C-c C-c" #'hel-keymap-test-cmd2))
           (hel-maybe-update-active-keymaps)
           (should (eq (key-binding (kbd "C-c C-c")) #'hel-keymap-test-cmd2))
           (should (eq (key-binding (key-parse "SPC SPC")) #'hel-keymap-test-cmd2))
           (delete-overlay ov)
           (hel-maybe-update-active-keymaps)
           (should (eq (key-binding (key-parse "SPC SPC")) #'hel-keymap-test-cmd))))
     (keymap-unset hel-keymap-test-log-mode-map "C-c C-c" t))))

(ert-deftest hel-keymap-test-describe-key ()
  (hel-keymap-test--with-mode
   (with-temp-buffer
     (hel-local-mode 1)
     (hel-update-active-keymaps)
     (let ((inhibit-message t))
       (describe-key (key-parse "SPC x x f")))
     (with-current-buffer (help-buffer)
       (goto-char (point-min))
       (should (looking-at-p "SPC x x f runs the command find-file")))
     (should (string-prefix-p "SPC x x f"
                              (substitute-command-keys "\\[find-file]"))))))

(defun hel-keymap-test--run-with-minor (keys)
  "Like `hel-keymap-test--run', with `hel-keymap-test-minor' enabled."
  (let ((hel-keymap-test-log-mode-hook (list (lambda () (hel-keymap-test-minor 1)))))
    (hel-keymap-test--run keys)))

(defmacro hel-keymap-test--with-auto-mode (&rest body)
  `(let ((hel-keymap-source-keymaps 'auto))
     (unwind-protect
         (progn (hel-mode 1)
                (hel-keymap-mode 1)
                ,@body)
       (hel-keymap-mode -1)
       (hel-mode -1))))

;;; Agreement with hel-leader inside Hel states

(defun hel-keymap-test--generated-bindings ()
  "Every (LEADER . COMMAND) the active `SPC' maps bind in this buffer.
Keys reached only through the fallback are left out."
  (let (result)
    (cl-labels ((walk (prefix depth)
                  (let ((map (key-binding prefix t)) events)
                    (when (keymapp map)
                      (map-keymap (lambda (ev _) (unless (or (eq ev t) (consp ev))
                                                   (cl-pushnew ev events)))
                                  map)
                      (dolist (ev events)
                        (let* ((keys (vconcat prefix (vector ev)))
                               (b (key-binding keys t)))
                          (cond ((keymapp b) (when (< depth 6) (walk keys (1+ depth))))
                                ((and b (not (eq b 'hel-keymap-fallback)))
                                 (push (cons (key-description keys) b) result)))))))))
      (walk [?\s] 0))
    result))

(defun hel-keymap-test--disagreements ()
  "Generated bindings in this buffer where hel-leader finds another command."
  (let (bad)
    (pcase-dolist (`(,leader . ,cmd) (hel-keymap-test--generated-bindings))
      (let ((found (let ((inhibit-message t))
                     (hel-keymap-test--run-hel-leader leader))))
        (unless (eq found cmd)
          (push (list leader cmd found) bad))))
    bad))

(ert-deftest hel-keymap-test-matches-hel-leader-in-states ()
  "In Hel normal and emacs state, every generated binding runs what
hel-leader runs.  hel-leader sees Hel's own keymaps, so `SPC m s' is
normal state's `M-s', not the native `M-s' search prefix."
  (hel-keymap-test--with-auto-mode
   (with-temp-buffer
     (emacs-lisp-mode)
     (hel-local-mode 1)
     (dolist (state '(normal emacs))
       (hel-switch-state state)
       (hel-update-active-keymaps)
       (should (> (length (hel-keymap-test--generated-bindings)) 300))
       (should (null (hel-keymap-test--disagreements))))
     (hel-switch-state 'normal)
     (hel-update-active-keymaps)
     (let ((m-s (keymap-lookup hel-normal-state-map "M-s")))
       (when (and m-s (not (keymapp m-s)))
         (should (eq (key-binding (key-parse "SPC m s") t) m-s)))))))

(ert-deftest hel-keymap-test-skeleton-records ()
  "The skeleton holds only keys Hel's main state map binds itself."
  (require 'hel)
  (dolist (state '(normal emacs))
    (let ((main (hel-state-property state :keymap)))
      (dolist (r (hel-keymap--skeleton-records state))
        (should (hel-keymap--bound-p main (key-parse (plist-get r :native))))))))

(ert-deftest hel-keymap-test-nested-state-binding ()
  "A mode's own Hel state binding wins over its native one under SPC."
  (hel-keymap-test--with-auto-mode
   (unwind-protect
       (progn
         (keymap-set hel-keymap-test-log-mode-map "M-q" #'hel-keymap-test-cmd)
         (hel-keymap-set hel-keymap-test-log-mode-map :state 'normal
                         "M-q" #'hel-keymap-test-cmd2)
         (with-temp-buffer
           (hel-keymap-test-log-mode)
           (hel-local-mode 1)
           (hel-switch-state 'normal)
           (hel-update-active-keymaps)
           (should (eq (key-binding (key-parse "SPC m q") t) #'hel-keymap-test-cmd2))
           (hel-switch-state 'emacs)
           (hel-update-active-keymaps)
           (should (eq (key-binding (key-parse "SPC m q") t) #'hel-keymap-test-cmd))))
     (hel-keymap-set hel-keymap-test-log-mode-map :state 'normal "M-q" nil)
     (keymap-unset hel-keymap-test-log-mode-map "M-q" t))))

(ert-deftest hel-keymap-test-auto-detects-minor-modes ()
  "In `auto' mode, enabled minor mode maps are translated, and their
precedence over the major mode map is the native one."
  (hel-keymap-test--with-auto-mode
   (with-temp-buffer
     (hel-keymap-test-log-mode)
     (hel-keymap-test-minor 1)
     (hel-local-mode 1)
     (hel-update-active-keymaps)
     (should (eq (key-binding (key-parse "SPC k")) #'hel-keymap-test-log-cmd))
     (should (eq (key-binding (kbd "C-c C-p")) #'ignore))
     (should (eq (key-binding (key-parse "SPC c p")) #'ignore))
     ;; Major mode and global bindings are translated too.
     (should (eq (key-binding (key-parse "SPC x x f")) #'find-file)))))

(ert-deftest hel-keymap-test-auto-is-lazy ()
  "Without warm-up, a keymap is not translated until it is active in a
Hel buffer."
  (let ((hel-keymap-warm-up nil))
   (hel-keymap-test--with-auto-mode
   (should-not (hel-keymap--cached hel-keymap-test-minor-map 'normal))
   (with-temp-buffer
     (hel-keymap-test-log-mode)
     (hel-keymap-test-minor 1)
     (hel-local-mode 1)
     (hel-update-active-keymaps)
     (should (hel-keymap--cached hel-keymap-test-minor-map 'normal))))))

;;; Warm-up at enable

(ert-deftest hel-keymap-test-warm-up-all ()
  "With `all', loaded mode keymaps are translated when the mode is
enabled, before any buffer uses them."
  (let ((hel-keymap-warm-up 'all))
    (hel-keymap-test--with-auto-mode
     (dolist (state hel-keymap-states)
       (should (hel-keymap--cached global-map state))
       (should (hel-keymap--cached hel-keymap-test-minor-map state))
       (should (hel-keymap--cached hel-keymap-test-log-mode-map state)))
     (should (>= (plist-get hel-keymap-warm-up-stats :keymaps) 3))
     ;; A warmed translation is reused, not rebuilt, by the first sync.
     (let ((entry (hel-keymap--cached hel-keymap-test-log-mode-map 'normal)))
       (with-temp-buffer
         (hel-keymap-test-log-mode)
         (hel-local-mode 1)
         (hel-switch-state 'normal)
         (hel-update-active-keymaps)
         (should (eq (hel-keymap--cached hel-keymap-test-log-mode-map 'normal)
                     entry))
         (should (eq (key-binding (key-parse "SPC c p"))
                     #'hel-keymap-test-log-cmd)))))))

(ert-deftest hel-keymap-test-warm-up-core ()
  "With `core', only the global map is translated up front."
  (let ((hel-keymap-warm-up 'core))
    (hel-keymap-test--with-auto-mode
     (should (hel-keymap--cached global-map 'normal))
     (should-not (hel-keymap--cached hel-keymap-test-minor-map 'normal))
     (should (equal (plist-get hel-keymap-warm-up-stats :keymaps) 1)))))

(ert-deftest hel-keymap-test-warm-up-later-keymap-is-lazy ()
  "A mode defined after the mode was enabled is translated lazily."
  (let ((hel-keymap-warm-up 'all))
    (hel-keymap-test--with-auto-mode
     (defvar-keymap hel-keymap-test-late-mode-map "C-c C-l" #'ignore)
     (define-derived-mode hel-keymap-test-late-mode fundamental-mode "Late")
     (should-not (hel-keymap--cached hel-keymap-test-late-mode-map 'normal))
     (with-temp-buffer
       (hel-keymap-test-late-mode)
       (hel-local-mode 1)
       (hel-update-active-keymaps)
       (should (hel-keymap--cached hel-keymap-test-late-mode-map 'normal))))))

(ert-deftest hel-keymap-test-warm-up-respects-source-list ()
  "With a source list, warm-up translates only the listed keymaps."
  (let ((hel-keymap-warm-up 'all)
        (hel-keymap-source-keymaps '(hel-keymap-test-log-mode-map)))
    (unwind-protect
        (progn (hel-mode 1)
               (hel-keymap-mode 1)
               (should (hel-keymap--cached hel-keymap-test-log-mode-map 'normal))
               (should-not (hel-keymap--cached global-map 'normal))
               (should-not (hel-keymap--cached hel-keymap-test-minor-map 'normal)))
      (hel-keymap-mode -1)
      (hel-mode -1))))

(ert-deftest hel-keymap-test-cache-hit ()
  "An unchanged keymap is not translated again."
  (hel-keymap-test--with-auto-mode
   (with-temp-buffer
     (hel-keymap-test-log-mode)
     (hel-local-mode 1)
     (hel-update-active-keymaps)
     (let ((entry (hel-keymap--cached hel-keymap-test-log-mode-map 'normal)))
       (should entry)
       (hel-update-active-keymaps)
       (should (eq entry (hel-keymap--cached hel-keymap-test-log-mode-map 'normal)))))))

(ert-deftest hel-keymap-test-staleness ()
  "Changing a keymap regenerates its translation on next use, and only its."
  (hel-keymap-test--with-auto-mode
   (unwind-protect
       (with-temp-buffer
         (hel-keymap-test-log-mode)
         (hel-local-mode 1)
         (hel-update-active-keymaps)
         (let ((global-entry (hel-keymap--cached global-map 'normal)))
           (keymap-set hel-keymap-test-log-mode-map "C-c C-n" #'ignore)
           (hel-update-active-keymaps)
           (should (eq (key-binding (key-parse "SPC c n")) #'ignore))
           ;; global-map was not touched, so its translation is reused.
           (should (eq global-entry (hel-keymap--cached global-map 'normal))))
         ;; Changes inside a prefix submap count too.
         (keymap-set ctl-x-4-map "C-z" #'ignore)
         (hel-update-active-keymaps)
         (should (eq (key-binding (key-parse "SPC x 4 C-z")) #'ignore)))
     (keymap-unset ctl-x-4-map "C-z" t)
     (keymap-unset hel-keymap-test-log-mode-map "C-c C-n" t))))

(ert-deftest hel-keymap-test-rebind-seen-after-command ()
  "A rebound or unbound key shows under SPC after the next command,
without waiting for a Hel state or mode change."
  (hel-keymap-test--with-auto-mode
   (unwind-protect
       (with-temp-buffer
         (hel-keymap-test-log-mode)
         (hel-local-mode 1)
         (hel-update-active-keymaps)
         (keymap-global-set "C-c q" #'hel-keymap-test-cmd)
         (run-hooks 'post-command-hook)
         (should (eq (key-binding (key-parse "SPC q")) #'hel-keymap-test-cmd))
         (keymap-global-set "C-c q" #'hel-keymap-test-cmd2)
         (run-hooks 'post-command-hook)
         (should (eq (key-binding (key-parse "SPC q")) #'hel-keymap-test-cmd2))
         (keymap-global-unset "C-c q" t)
         (run-hooks 'post-command-hook)
         (should-not (memq (key-binding (key-parse "SPC q") t)
                           '(hel-keymap-test-cmd hel-keymap-test-cmd2))))
     (keymap-global-unset "C-c q" t))))

(defvar-keymap hel-keymap-test-lonely-map "C-c C-o" #'hel-keymap-test-cmd)
(define-minor-mode hel-keymap-test-lonely "Test." :keymap hel-keymap-test-lonely-map)

(ert-deftest hel-keymap-test-uninstall-when-empty ()
  "A keymap that loses its last translatable binding loses its SPC map."
  (hel-keymap-test--with-auto-mode
   (unwind-protect
       (with-temp-buffer
         (hel-keymap-test-lonely 1)
         (hel-local-mode 1)
         (hel-update-active-keymaps)
         (should (eq (key-binding (key-parse "SPC c o")) #'hel-keymap-test-cmd))
         (keymap-unset hel-keymap-test-lonely-map "C-c C-o" t)
         (run-hooks 'post-command-hook)
         (should-not (eq (key-binding (key-parse "SPC c o") t) #'hel-keymap-test-cmd))
         (should-not (hel-keymap--own-binding
                      (hel-get-nested-hel-keymap hel-keymap-test-lonely-map 'normal t)
                      "SPC")))
     (keymap-set hel-keymap-test-lonely-map "C-c C-o" #'hel-keymap-test-cmd))))

(ert-deftest hel-keymap-test-composed-parts-watched ()
  "A change inside a part of a composed keymap regenerates it."
  (let* ((part (define-keymap "C-c C-a" #'hel-keymap-test-cmd))
         (composed (make-composed-keymap (list part))))
    (should (memq part (hel-keymap--watched-maps composed)))))

(ert-deftest hel-keymap-test-refresh-and-purge ()
  (hel-keymap-test--with-auto-mode
   (with-temp-buffer
     (hel-keymap-test-log-mode)
     (hel-local-mode 1)
     (hel-update-active-keymaps)
     (let ((inhibit-message t))
       (hel-keymap-refresh))
     ;; Refresh regenerates in Hel buffers right away.
     (should (hel-keymap--cached global-map 'normal))
     (let ((inhibit-message t))
       (hel-keymap-purge))
     (should hel-keymap-mode)
     (hel-update-active-keymaps)
     (should (eq (key-binding (key-parse "SPC x x f")) #'find-file)))))

(ert-deftest hel-keymap-test-fallback-unlisted-keymap ()
  "With an explicit source list, unlisted keymaps are reached through
the hel-leader fallback."
  (hel-keymap-test--with-log-mode t
    (should (equal (hel-keymap-test--run-with-minor "SPC k") '((cmd nil))))
    (should (equal (hel-keymap-test--run-with-minor "4 SPC k") '((cmd 4))))))

(ert-deftest hel-keymap-test-fallback-default-binding ()
  (hel-keymap-test--with-auto-mode
   (with-temp-buffer
     (hel-local-mode 1)
     (hel-update-active-keymaps)
     (should (eq (key-binding (key-parse "SPC x 9") t) #'hel-keymap-fallback))
     (should (eq (key-binding (key-parse "SPC DEL") t) #'hel-keymap-fallback))
     ;; Generated bindings still win over the fallback.
     (should (eq (key-binding (key-parse "SPC x x f") t) #'find-file)))))

(ert-deftest hel-keymap-test-fallback-del-undoes-key ()
  "DEL inside a SPC sequence undoes the last key, as in hel-leader."
  (hel-keymap-test--with-log-mode t
    (should (equal (hel-keymap-test--run "SPC x DEL c p") '((cmd nil))))))

(ert-deftest hel-keymap-test-fallback-off ()
  (let ((hel-keymap-fallback nil))
    (hel-keymap-test--with-log-mode t
      (with-temp-buffer
        (hel-local-mode 1)
        (hel-update-active-keymaps)
        (should-not (key-binding (key-parse "SPC x 9") t))))))

(ert-deftest hel-keymap-test-unbound-source-skipped ()
  (let ((hel-keymap-source-keymaps '(global-map hel-keymap-test-not-loaded-map))
        (inhibit-message t))
    (unwind-protect
        (progn (hel-mode 1)
               (hel-keymap-mode 1)
               (with-temp-buffer
                 (hel-local-mode 1)
                 (hel-update-active-keymaps))
               (should (equal hel-keymap--skipped '(hel-keymap-test-not-loaded-map))))
      (hel-keymap-mode -1)
      (hel-mode -1))))

;; Command remapping applies to generated bindings like to native ones.
(ert-deftest hel-keymap-test-remap ()
  (hel-keymap-test--with-log-mode t
    (unwind-protect
        (with-temp-buffer
          (hel-keymap-test-log-mode)
          (hel-local-mode 1)
          (keymap-set hel-keymap-test-log-mode-map "<remap> <find-file>" #'ignore)
          (hel-update-active-keymaps)
          (should (eq (key-binding (kbd "C-x C-f")) #'ignore))
          (should (eq (key-binding (key-parse "SPC x x f")) #'ignore)))
      (keymap-unset hel-keymap-test-log-mode-map "<remap> <find-file>" t))))

(ert-deftest hel-keymap-test-fallback-events-ascii ()
  "GUI function keys reach hel-leader as their ASCII events.
In a GUI, Enter is `return'; the prefix maps' default binding catches it
before `local-function-key-map' turns it into RET, so `SPC a <return>'
was looked up as \"C-c a <return>\" (unbound) instead of \"C-c a RET\"."
  (should (equal (hel-keymap--fallback-events (vector ?\s ?a 'return))
                 (list ?a ?\r)))
  (should (equal (hel-keymap--fallback-events (vector ?\s 'tab 'backspace))
                 (list ?\t ?\d)))
  ;; Other function keys and modified events are left alone.
  (should (equal (hel-keymap--fallback-events (vector ?\C-u ?\s 'f5 ?\C-h))
                 (list 'f5 ?\C-h))))

(ert-deftest hel-keymap-test-fallback-prefix-help ()
  "C-h after an untranslated SPC prefix runs `prefix-help-command'.
The prefix maps' default binding caught C-h, which hel-leader then
looked up as \"C-c C-h\" (unbound)."
  (let* ((seen nil)
         (prefix-help-command
          (lambda () (interactive) (setq seen (this-command-keys-vector)))))
    (cl-letf (((symbol-function 'this-command-keys-vector)
               (lambda () (vector ?\s ?x ?\C-h)))
              ((symbol-function 'hel-keymap--fallback-to-leader)
               (lambda () (setq seen 'leader))))
      (hel-keymap-fallback)
      (should (equal seen (vector ?\s ?x ?\C-h))))
    ;; Any other key still goes to hel-leader.
    (cl-letf (((symbol-function 'this-command-keys-vector)
               (lambda () (vector ?\s ?x ?f)))
              ((symbol-function 'hel-keymap--fallback-to-leader)
               (lambda () (setq seen 'leader))))
      (hel-keymap-fallback)
      (should (eq seen 'leader)))))

(provide 'hel-keymap-test)
;;; hel-keymap-test.el ends here
