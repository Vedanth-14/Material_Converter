;;; ============================================================================
;;; Material_Converter.lsp
;;; Material Standard Converter - AutoCAD 2026 (AutoLISP + DCL)
;;; ----------------------------------------------------------------------------
;;; STAGE 3.2 - Core skeleton and configuration infrastructure.
;;;   M01 Project-root discovery and canonical path resolution
;;;   M02 Strict configuration parser and raw configuration loading
;;;   M00 Minimal session controller, session state and event buffer
;;;
;;; Conventions (fixed from Stage 1):
;;;   - Single file, sectioned, namespace prefix MC:, private helpers MC:--
;;;   - Project root resolved via the explicit loading contract below (no
;;;     hardcoded paths)
;;;   - No internet access, no external data transmission
;;;   - Reference DWGs opened read-only by policy: no Save/SaveAs ever called
;;;   - All code is UNTESTED in AutoCAD until run by the user
;;;   - Configuration parsing follows Database/README.txt exactly:
;;;     '#' starts a comment only as the first non-blank character of a line;
;;;     '#' inside a value is literal data; inline comments are NOT stripped.
;;;
;;; NOT implemented in this stage (do not expect these to exist yet):
;;;   schema validation (M03), runtime settings resolution (M04),
;;;   manifest/integrity (M05), ObjectDBX loading (M06/M07), matching
;;;   (M08/M09), classification (M10), drawing scanning (M11), planning
;;;   (M12), DCL dialogs (M13), writers (M14), transactions (M15),
;;;   reporting (M16), cleanup (M17), synthetic record adapter (M18).
;;;
;;; LOADING CONTRACT (Stage 3.2 correction)
;;;   AutoLISP cannot reliably report the path of the file being loaded, and
;;;   findfile may return a different copy earlier on the support path.
;;;   Therefore set ONE of these variables before loading this file:
;;;     (setq *MC:load-path* "<project-folder>/Material_Converter.lsp")
;;;     (load *MC:load-path*)
;;;   or
;;;     (setq *MC:project-root* "<project-folder>")
;;;     (load (strcat *MC:project-root* "/Material_Converter.lsp"))
;;;   No computer-specific path is stored in this file. If neither variable
;;;   is set, MC fails clearly instead of guessing.
;;;
;;; Command: MC  - loads raw configuration and prints a session summary.
;;; ============================================================================

(setq MC:*version* "0.3.2")
(setq MC:*session* nil)
(if (null *MC:load-path*) (setq *MC:load-path* nil))
(if (null *MC:project-root*) (setq *MC:project-root* nil))

;;; ---------------------------------------------------------------------------
;;; SECTION 1 - Small string / list / path helpers (MC:--)
;;; ---------------------------------------------------------------------------

(defun MC:--trim (s)
  (if s (vl-string-trim " \t\r\n" s) "")
)

(defun MC:--lower (s)
  (if s (strcase s T) "")
)

(defun MC:--assoc-set (al key val / old)
  (setq old (assoc key al))
  (if old
    (subst (cons key val) old al)
    (cons (cons key val) al))
)

(defun MC:--dir-with-sep (dir / d)
  (if dir
    (progn
      (setq d (vl-string-right-trim "\\/" dir))
      (if (= d "") "\\" (strcat d "\\")))
    nil)
)

(defun MC:--path-join (dir name / base)
  (if (and dir name)
    (progn
      (setq base (vl-string-right-trim "\\/" dir))
      (if (= base "") (strcat "\\" name) (strcat base "\\" name)))
    nil)
)

(defun MC:--file-exists-p (path / sz)
  (if path
    (if (setq sz (vl-file-size path)) T nil)
    nil)
)

(defun MC:--dir-exists-p (path)
  (if path (if (vl-file-directory-p path) T nil) nil)
)

;;; Permitted key names: letters, digits, underscore; first char letter or '_'.
(defun MC:--key-name-valid-p (k / i n c ok)
  (setq n (strlen k))
  (setq i 0)
  (setq ok (if (> n 0) T nil))
  (while (and ok (< i n))
    (setq i (1+ i))
    (setq c (ascii (substr k i 1)))
    (if (= i 1)
      (if (or (and (>= c 97) (<= c 122)) (= c 95)) nil (setq ok nil))
      (if (or (and (>= c 97) (<= c 122)) (and (>= c 48) (<= c 57)) (= c 95)) nil (setq ok nil))))
  (if ok T nil)
)

;;; A record-like line contains '|' before any '=' (or has no '=').
;;; It is valid only inside a designated record section.
(defun MC:--record-like-p (t1 / pb pe)
  (setq pb (vl-string-search "|" t1 0))
  (if pb
    (progn
      (setq pe (vl-string-search "=" t1 0))
      (if (null pe) T (if (< pb pe) T nil)))
    nil)
)

(defun MC:--has-bom (line / c1)
  (if (and line (> (strlen line) 0))
    (progn
      (setq c1 (ascii (substr line 1 1)))
      (or (= c1 65279)
          (and (= c1 239)
               (>= (strlen line) 3)
               (= (ascii (substr line 2 1)) 187)
               (= (ascii (substr line 3 1)) 191))))
    nil)
)

(defun MC:--section-name (line / t1 len)
  (setq t1 (MC:--trim line))
  (setq len (strlen t1))
  (if (and (>= len 2) (= (substr t1 1 1) "[") (= (substr t1 len 1) "]"))
    (if (<= len 2)
      ""
      (MC:--lower (MC:--trim (substr t1 2 (- len 2)))))
    nil)
)

;;; Split string s on delimiter delim (plain split, no escaping).
(defun MC:--split (s delim / dlen slen pos start out seg)
  (setq dlen (strlen delim))
  (setq slen (strlen s))
  (setq pos (vl-string-search delim s 0))
  (setq start 0)
  (setq out nil)
  (while pos
    (setq seg (if (= pos start) "" (substr s (1+ start) (- pos start))))
    (setq out (cons seg out))
    (setq start (+ pos dlen))
    (setq pos (vl-string-search delim s start)))
  (setq seg (if (>= start slen) "" (substr s (1+ start))))
  (setq out (cons seg out))
  (reverse out)
)

;;; Parse one key = value line. Returns:
;;;   nil                 -> line has no '='
;;;   (error . "message") -> invalid (empty key)
;;;   (key . value)       -> valid raw pair (key lowercased, value trimmed)
(defun MC:--kv-pair (t1 / pos key val)
  (if (setq pos (vl-string-search "=" t1 0))
    (progn
      (setq key (MC:--lower (MC:--trim (if (= pos 0) "" (substr t1 1 pos)))))
      (setq val (MC:--trim (if (> (+ pos 2) (strlen t1)) "" (substr t1 (+ pos 2)))))
      (cond
        ((= key "") (cons 'error "key is empty"))
        ((not (MC:--key-name-valid-p key))
         (cons 'error (strcat "invalid key name '" key "' (allowed: letters, digits, underscore; must start with a letter or underscore)")))
        (T (cons key val))))
    nil)
)

;;; ---------------------------------------------------------------------------
;;; SECTION 2 - M01 Project-root discovery and canonical paths
;;; ---------------------------------------------------------------------------

;;; Root discovery uses the explicit loading contract (no findfile guessing,
;;; so another copy earlier on the support path can never be selected).
;;; Returns (root . nil) on success or (nil . "error message").
(defun MC:--root-looks-valid-p (root / db)
  (if root
    (progn
      (setq db (MC:--path-join root "Database"))
      (if (and (MC:--dir-exists-p root)
               (MC:--dir-exists-p db)
               (MC:--file-exists-p (MC:--path-join db "reference_schema.txt")))
        T nil))
    nil)
)

(defun MC:--discover-root ( / lp pr root)
  (setq lp *MC:load-path*)
  (setq pr *MC:project-root*)
  (cond
    ((and lp (eq (type lp) 'STR) (/= (MC:--trim lp) ""))
     (setq root (if (MC:--dir-exists-p lp)
                  (MC:--dir-with-sep lp)
                  (MC:--dir-with-sep (vl-filename-directory lp))))
     (if (MC:--root-looks-valid-p root)
       (cons root nil)
       (cons nil (strcat "*MC:load-path* does not point to a valid Material_Converter project root (Database/reference_schema.txt not found): " (if root root lp)))))
    ((and pr (eq (type pr) 'STR) (/= (MC:--trim pr) ""))
     (setq root (MC:--dir-with-sep (MC:--trim pr)))
     (if (MC:--root-looks-valid-p root)
       (cons root nil)
       (cons nil (strcat "*MC:project-root* does not point to a valid Material_Converter project root (Database/reference_schema.txt not found): " root))))
    (T
     (cons nil "Project root not established. Set *MC:load-path* to the full path of Material_Converter.lsp (or *MC:project-root* to the project folder) before loading, e.g. (setq *MC:load-path* \"<project-folder>/Material_Converter.lsp\") then (load *MC:load-path*).")))
)

(defun MC:--build-paths (root / db tests)
  (setq db (MC:--path-join root "Database"))
  (setq tests (MC:--path-join root "Tests"))
  (list
    (cons 'root root)
    (cons 'database (MC:--dir-with-sep db))
    (cons 'tests (MC:--dir-with-sep tests))
    (cons 'reports (MC:--dir-with-sep (MC:--path-join root "Reports")))
    (cons 'synthetic_data (MC:--dir-with-sep (MC:--path-join tests "Synthetic_Data")))
    (cons 'synthetic_reports (MC:--dir-with-sep (MC:--path-join tests "Test_Reports")))
    (cons 'reference_folder_default (MC:--dir-with-sep (MC:--path-join db "Reference_DWGs")))
    (cons 'schema (MC:--path-join db "reference_schema.txt"))
    (cons 'manual_pairs (MC:--path-join db "manual_pairs.txt"))
    (cons 'component_rules (MC:--path-join db "component_rules.txt"))
    (cons 'runtime (MC:--path-join db "runtime_settings.txt"))
    (cons 'manifest (MC:--path-join db "reference_manifest.txt"))
    (cons 'dcl (MC:--path-join root "Material_Converter.dcl"))
  )
)

;;; ---------------------------------------------------------------------------
;;; SECTION 3 - M02 Strict configuration parser (raw, generic)
;;; ---------------------------------------------------------------------------
;;; Rules implemented from Database/README.txt:
;;;   1. plain text; UTF-8 BOM is NOT allowed (detected and rejected)
;;;   2. CRLF or LF accepted (trailing CR stripped)
;;;   3. comment line: first non-blank character is '#'; NO inline comments
;;;   4. blank lines ignored
;;;   5. section header: [name] on a line by itself, case-insensitive
;;;   6. key = value inside a section; keys case-insensitive; blanks trimmed;
;;;      keys before the first section are ignored with a warning
;;;   7. booleans and numbers are NOT interpreted here (raw values returned)
;;;   9. record lines only in the supplied record sections; pipe separated;
;;;      fields trimmed; field count must match the expected count exactly
;;;   The parser never strips '#' from a value and never "corrects" data.
;;; ---------------------------------------------------------------------------

(defun MC:--flush-section (name line kv recs)
  (list (cons 'name name)
        (cons 'line line)
        (cons 'kv (reverse kv))
        (cons 'records (reverse recs)))
)

(defun MC:--section-find-list (sections name / res)
  (setq res nil)
  (foreach s sections
    (if (and (null res) (= (cdr (assoc 'name s)) name))
      (setq res s)))
  res
)

(defun MC:--kv-get-section (section key / e)
  (setq e (if section (assoc key (cdr (assoc 'kv section))) nil))
  (if e (cadr e) nil)
)

;;; Validate [meta] data_class against the expected class. Returns error list.
(defun MC:--meta-errors (sections expected-class / meta-sec dc)
  (setq meta-sec (MC:--section-find-list sections "meta"))
  (cond
    ((null meta-sec)
     (list "missing [meta] section"))
    ((null (setq dc (MC:--kv-get-section meta-sec "data_class")))
     (list "missing [meta] data_class"))
    ((/= (MC:--lower dc) (MC:--lower expected-class))
     (list (strcat "data_class mismatch: expected " expected-class " but found " dc)))
    (T nil))
)

;;; path             : file to parse
;;; expected-class   : required [meta] data_class ("production" / "runtime")
;;; record-sections  : list of lowercase section names treated as record sections
;;; expected-counts  : alist (section-name . field-count) for record sections
;;; Returns: ((path . p) (status . "ok"|"error") (errors . list)
;;;           (warnings . list) (sections . list))
(defun MC:--parse-config-file (path expected-class record-sections expected-counts
                               / fp line lineno t1 secname cur-name cur-line cur-kv
                                 cur-rec sections errs warns fields got exp kv seen dup)
  (setq errs nil warns nil sections nil
        cur-name nil cur-line nil cur-kv nil cur-rec nil
        lineno 0 seen nil)
  (cond
    ((not (MC:--file-exists-p path))
     (setq errs (cons (strcat "file not found: " path) errs)))
    ((not (setq fp (open path "r")))
     (setq errs (cons (strcat "cannot open file for reading: " path) errs)))
    (T
     (while (setq line (read-line fp))
       (setq lineno (1+ lineno))
       (if (and (= lineno 1) (MC:--has-bom line))
         (setq errs (cons "UTF-8 BOM detected at start of file; BOM is not allowed" errs)))
       (setq line (vl-string-right-trim "\r" line))
       (setq t1 (MC:--trim line))
       (cond
         ((= t1 "") nil)
         ((= (substr t1 1 1) "#") nil)
         ((setq secname (MC:--section-name t1))
          (if (= secname "")
            (setq errs (cons (strcat "line " (itoa lineno) ": empty section name") errs))
            (progn
              (if (setq dup (assoc secname seen))
                (setq errs (cons (strcat "line " (itoa lineno) ": duplicate section [" secname "] (first defined at line " (itoa (cdr dup)) ")") errs))
                (setq seen (cons (cons secname lineno) seen)))
              (if cur-name
                (setq sections (cons (MC:--flush-section cur-name cur-line cur-kv cur-rec) sections)))
              (setq cur-name secname cur-line lineno cur-kv nil cur-rec nil))))
         ((null cur-name)
          (if (MC:--record-like-p t1)
            (setq errs (cons (strcat "line " (itoa lineno) ": record-like line containing '|' outside a designated record section") errs))
            (setq warns (cons (strcat "line " (itoa lineno) ": content before first section ignored") warns))))
         ((MC:--record-like-p t1)
          (setq errs (cons (strcat "line " (itoa lineno) ": record-like line containing '|' outside a designated record section") errs)))
         ((member cur-name record-sections)
          (setq fields (mapcar 'MC:--trim (MC:--split t1 "|")))
          (setq exp (cdr (assoc cur-name expected-counts)))
          (setq got (length fields))
          (if (and exp (/= got exp))
            (setq errs (cons (strcat "line " (itoa lineno) ": record in [" cur-name "] has "
                                     (itoa got) " fields, expected " (itoa exp)) errs))
            (setq cur-rec (cons (list fields lineno) cur-rec))))
         ((setq kv (MC:--kv-pair t1))
          (if (eq (car kv) 'error)
            (setq errs (cons (strcat "line " (itoa lineno) ": " (cdr kv)) errs))
            (progn
              (if (setq dup (assoc (car kv) cur-kv))
                (setq errs (cons (strcat "line " (itoa lineno) ": duplicate key '" (car kv) "' in section [" cur-name "] (first defined at line " (itoa (caddr dup)) ")") errs)))
              (setq cur-kv (cons (list (car kv) (cdr kv) lineno) cur-kv)))))
         (T
          (setq errs (cons (strcat "line " (itoa lineno) ": unrecognised line") errs)))))
     (close fp)
     (if cur-name
       (setq sections (cons (MC:--flush-section cur-name cur-line cur-kv cur-rec) sections)))
     (setq sections (reverse sections))
     (foreach e (MC:--meta-errors sections expected-class)
       (setq errs (cons e errs)))))
  (list (cons 'path path)
        (cons 'status (if errs "error" "ok"))
        (cons 'errors (reverse errs))
        (cons 'warnings (reverse warns))
        (cons 'sections sections))
)

;;; File specifications for raw configuration loading (M02 scope only).
;;; Each spec: (key filename expected-data-class record-sections expected-counts)
(defun MC:--config-file-specs ()
  (list
    (list 'runtime "runtime_settings.txt" "runtime" nil nil)
    (list 'schema "reference_schema.txt" "production" nil nil)
    (list 'manual_pairs "manual_pairs.txt" "production" '("pairs") '(("pairs" . 10)))
    (list 'component_rules "component_rules.txt" "production" nil nil)
    (list 'manifest "reference_manifest.txt" "production" '("files") '(("files" . 7)))
  )
)

;;; ---------------------------------------------------------------------------
;;; SECTION 4 - M00 Minimal session controller and event buffer
;;; ---------------------------------------------------------------------------

(defun MC:--new-session ()
  (list
    (cons 'version MC:*version*)
    (cons 'status "error")
    (cons 'root nil)
    (cons 'paths nil)
    (cons 'reference_folder nil)
    (cons 'config nil)
    (cons 'events nil))
)

(defun MC:--log-event (severity module message context)
  (if (null MC:*session*) (setq MC:*session* (MC:--new-session)))
  (setq MC:*session*
    (MC:--assoc-set MC:*session* 'events
      (cons (list severity module message context)
            (cdr (assoc 'events MC:*session*)))))
  T
)

(defun MC:--load-raw-config ( / paths cfg)
  (setq paths (cdr (assoc 'paths MC:*session*)))
  (foreach spec (MC:--config-file-specs)
    (setq cfg (MC:--parse-config-file
                (MC:--path-join (cdr (assoc 'database paths)) (cadr spec))
                (caddr spec)
                (cadddr spec)
                (car (cddddr spec))))
    (setq MC:*session*
      (MC:--assoc-set MC:*session* 'config
        (cons (cons (car spec) cfg) (cdr (assoc 'config MC:*session*)))))
    (MC:--log-event (if (= (cdr (assoc 'status cfg)) "ok") "info" "error")
                    "M02"
                    (strcat "Loaded " (cadr spec) ": " (cdr (assoc 'status cfg)))
                    (car spec))
    (foreach w (cdr (assoc 'warnings cfg))
      (MC:--log-event "warning" "M02" (strcat (cadr spec) ": " w) (car spec)))
    (foreach e (cdr (assoc 'errors cfg))
      (MC:--log-event "error" "M02" (strcat (cadr spec) ": " e) (car spec))))
  MC:*session*
)

;;; Join a list of strings with a separator.
(defun MC:--join-strings (lst sep / out first)
  (setq out "")
  (setq first T)
  (foreach s lst
    (if first
      (setq out s first nil)
      (setq out (strcat out sep s))))
  out
)

;;; Readiness of required configuration: every spec from MC:--config-file-specs
;;; must exist in session config AND have parse status exactly "ok".
(defun MC:--required-config-ok-p (sess / ok spec entry)
  (setq ok T)
  (if (null sess)
    (setq ok nil)
    (foreach spec (MC:--config-file-specs)
      (setq entry (cdr (assoc (car spec) (cdr (assoc 'config sess)))))
      (if (null entry)
        (setq ok nil)
        (if (not (equal (cdr (assoc 'status entry)) "ok"))
          (setq ok nil)))))
  (if ok T nil)
)

;;; Return one summary string per failing required config file, in spec order.
(defun MC:--required-config-failures (sess / out spec entry errs first)
  (setq out nil)
  (foreach spec (MC:--config-file-specs)
    (setq entry (cdr (assoc (car spec) (cdr (assoc 'config sess)))))
    (cond
      ((null entry)
       (setq out (cons (strcat (cadr spec) ": not loaded") out)))
      ((not (equal (cdr (assoc 'status entry)) "ok"))
       (setq errs (cdr (assoc 'errors entry)))
       (setq first (if errs (car errs) "parse error"))
       (setq out (cons (strcat (cadr spec) ": " first
                               (if (and errs (> (length errs) 1))
                                 (strcat " (+" (itoa (1- (length errs))) " more errors)")
                                 ""))
                        out)))))
  (reverse out)
)

;;; ---------------------------------------------------------------------------
;;; M01 reference-folder selection (per session)
;;; ---------------------------------------------------------------------------
;;; Default: <root>/Database/Reference_DWGs
;;; Optional machine-local override OUTSIDE the portable project:
;;;   environment variable MC_REFERENCE_OVERRIDE (an existing folder path).
;;; The override only supplies the suggested default; the user confirms or
;;; enters another folder per session. Cancellation (Esc or "Cancel") or an
;;; invalid folder stops reference loading safely (session status = error).
;;; No absolute machine path is stored in portable project configuration.

;;; Conservative path normalization for case-insensitive Windows comparison.
;;; Returns a normalized lowercase path with a drive prefix and no trailing
;;; separator (e.g. "c:\\projects\\folder"), or nil when the path cannot be
;;; normalized reliably (empty, relative, UNC, malformed drive).
(defun MC:--path-norm (path / s c drive rest segs stack seg)
  (setq s (if (eq (type path) 'STR) (MC:--trim path) ""))
  (if (= s "")
    nil
    (progn
      (setq s (vl-string-translate "/" "\\" s))
      (setq c (if (> (strlen s) 0) (ascii (MC:--lower (substr s 1 1))) 0))
      (if (or (< (strlen s) 2)
              (/= (substr s 2 1) ":")
              (not (and (>= c 97) (<= c 122))))
        nil
        (progn
          (setq drive (MC:--lower (substr s 1 2)))
          (setq rest (if (> (strlen s) 2) (substr s 3) ""))
          (if (and (/= rest "") (/= (substr rest 1 1) "\\"))
            nil
            (progn
              (setq segs (MC:--split rest "\\"))
              (setq stack nil)
              (foreach seg segs
                (setq seg (MC:--lower seg))
                (cond
                  ((or (= seg "") (= seg ".")) nil)
                  ((= seg "..")
                   (if stack (setq stack (cdr stack)) nil))
                  (T (setq stack (cons seg stack)))))
              (setq s drive)
              (foreach seg (reverse stack)
                (setq s (strcat s "\\" seg)))
              s))))))
)

;;; Boundary check on already-normalized paths (np, nr).
;;; True only when np equals nr or lies under nr + separator, so a sibling
;;; such as "c:\\projects\\material_converter_backup" is NOT inside
;;; "c:\\projects\\material_converter".
(defun MC:--path-inside-norm-p (np nr / base)
  (if (and np nr)
    (progn
      (setq base (vl-string-right-trim "\\" nr))
      (if (or (= np base)
              (and (>= (strlen np) (1+ (strlen base)))
                   (= (substr np 1 (1+ (strlen base))) (strcat base "\\"))))
        T nil))
    nil)
)

(defun MC:--reference-override ( / ov)
  (setq ov (getenv "MC_REFERENCE_OVERRIDE"))
  (if (and ov (eq (type ov) 'STR) (/= (MC:--trim ov) "")) (MC:--trim ov) nil)
)

(defun MC:--validate-reference-folder (folder / f)
  (if (and folder (eq (type folder) 'STR) (/= (MC:--trim folder) ""))
    (progn
      (setq f (MC:--dir-with-sep (MC:--trim folder)))
      (if (MC:--dir-exists-p f)
        (cons f nil)
        (cons nil (strcat "reference folder is not an existing folder: " folder))))
    (cons nil "reference folder is empty"))
)

(defun MC:--select-reference-folder (default / ov suggestion res input ovp rootn)
  (setq suggestion default)
  (setq ov (MC:--reference-override))
  (if ov
    (progn
      (setq res (MC:--validate-reference-folder ov))
      (if (car res)
        (progn
          (setq ovp (MC:--path-norm (car res)))
          (setq rootn (MC:--path-norm (cdr (assoc 'root MC:*session*))))
          (cond
            ((or (null ovp) (null rootn))
             (MC:--log-event "warning" "M01"
               "Ignoring machine-local reference-folder override: path could not be normalized reliably; using portable default." nil))
            ((MC:--path-inside-norm-p ovp rootn)
             (MC:--log-event "warning" "M01"
               (strcat "Ignoring machine-local reference-folder override inside the project root: " (car res)) nil))
            (T
             (setq suggestion (car res)))))
        (MC:--log-event "warning" "M01"
          (strcat "Ignoring invalid machine-local reference-folder override: " (cdr res)) nil))))
  (initget "Cancel")
  (setq input (getstring T (strcat "\nReference folder [default: " suggestion "] (Cancel): ")))
  (cond
    ((null input)
     (cons nil "reference folder selection cancelled"))
    ((= (MC:--lower (MC:--trim input)) "cancel")
     (cons nil "reference folder selection cancelled"))
    ((= (MC:--trim input) "")
     (MC:--validate-reference-folder suggestion))
    (T
     (MC:--validate-reference-folder input)))
)

(defun MC:--bootstrap ( / rres root msg res folder fails)
  (setq MC:*session* (MC:--new-session))
  (setq rres (MC:--discover-root))
  (setq root (car rres))
  (setq msg (cdr rres))
  (if (null root)
    (progn
      (MC:--log-event "error" "M01"
        (if (and msg (/= msg "")) msg "Project root could not be resolved.") nil))
    (progn
      (setq MC:*session* (MC:--assoc-set MC:*session* 'root root))
      (setq MC:*session* (MC:--assoc-set MC:*session* 'paths (MC:--build-paths root)))
      (MC:--log-event "info" "M01" (strcat "Project root resolved: " root) nil)
      (setq res (MC:--select-reference-folder
                  (cdr (assoc 'reference_folder_default (cdr (assoc 'paths MC:*session*))))))
      (if (null (car res))
        (progn
          (MC:--log-event "error" "M01" (cdr res) nil))
        (progn
          (setq folder (car res))
          (setq MC:*session* (MC:--assoc-set MC:*session* 'reference_folder folder))
          (MC:--log-event "info" "M01" (strcat "Reference folder selected: " folder) nil)
          (MC:--load-raw-config)
          (setq fails (MC:--required-config-failures MC:*session*))
          (if fails
            (progn
              (MC:--log-event "error" "M01"
                (strcat "Required configuration invalid: " (MC:--join-strings fails "; ")) nil)
              (setq MC:*session* (MC:--assoc-set MC:*session* 'status "error")))
            (setq MC:*session* (MC:--assoc-set MC:*session* 'status "ok")))))))
  MC:*session*
)

;;; ---------------------------------------------------------------------------
;;; SECTION 5 - Public API (MC:)
;;; ---------------------------------------------------------------------------

(defun MC:session ()
  (if (null MC:*session*) (MC:--bootstrap))
  MC:*session*
)

(defun MC:session-reset ()
  (setq MC:*session* nil)
  nil
)

(defun MC:session-ready-p ()
  (if (null MC:*session*) (MC:--bootstrap))
  (if (and (= (cdr (assoc 'status MC:*session*)) "ok")
           (MC:--required-config-ok-p MC:*session*))
    T nil)
)

(defun MC:reference-folder ()
  (if (null MC:*session*) (MC:--bootstrap))
  (cdr (assoc 'reference_folder MC:*session*))
)

(defun MC:reload-session ()
  (MC:session-reset)
  (MC:session)
)

;;; Raw parsed configuration for a key: runtime | schema | manual_pairs |
;;; component_rules | manifest. Returns the parsed result alist or nil.
(defun MC:get-raw-config (key / sess)
  (setq sess (MC:session))
  (cdr (assoc key (cdr (assoc 'config sess))))
)

;;; Public wrappers for the generic parser (M02).
(defun MC:parse-config-file (path expected-class record-sections expected-counts)
  (MC:--parse-config-file path expected-class record-sections expected-counts)
)

(defun MC:section-get (parsed name)
  (MC:--section-find-list (cdr (assoc 'sections parsed)) name)
)

(defun MC:value-get (parsed section-name key / sec)
  (setq sec (MC:section-get parsed section-name))
  (if sec (MC:--kv-get-section sec key) nil)
)

(defun MC:records-get (parsed section-name / sec out)
  (setq sec (MC:section-get parsed section-name))
  (setq out nil)
  (if sec
    (foreach r (cdr (assoc 'records sec))
      (setq out (cons (car r) out))))
  (reverse out)
)

(defun MC:session-summary (sess / paths lines cfg)
  (if (null sess) (setq sess (MC:session)))
  (setq paths (cdr (assoc 'paths sess)))
  (setq lines nil)
  (setq lines (cons (strcat "Material Standard Converter " (cdr (assoc 'version sess))
                            " - Stage 3.2 core skeleton")
                    lines))
  (setq lines (cons (strcat "Project root : "
                            (if (cdr (assoc 'root sess))
                              (cdr (assoc 'root sess))
                              "<not resolved>"))
                    lines))
  (setq lines (cons (strcat "Session status : "
                            (if (cdr (assoc 'status sess)) (cdr (assoc 'status sess)) "unknown"))
                    lines))
  (setq lines (cons (strcat "Reference folder : "
                            (if (cdr (assoc 'reference_folder sess))
                              (cdr (assoc 'reference_folder sess))
                              "<not selected>"))
                    lines))
  (if paths
    (foreach p (list (cons "Database" 'database)
                     (cons "Reports" 'reports)
                     (cons "Tests" 'tests)
                     (cons "Synthetic reports" 'synthetic_reports)
                     (cons "Default reference folder" 'reference_folder_default)
                     (cons "DCL" 'dcl))
      (setq lines (cons (strcat (car p) " : " (cdr (assoc (cdr p) paths))) lines))))
  (setq cfg (cdr (assoc 'config sess)))
  (if cfg
    (foreach c cfg
      (setq lines (cons (strcat "Config " (vl-symbol-name (car c)) " : "
                                (cdr (assoc 'status (cdr c)))
                                " (errors " (itoa (length (cdr (assoc 'errors (cdr c)))))
                                ", warnings " (itoa (length (cdr (assoc 'warnings (cdr c))))) ")")
                        lines))))
  (foreach e (reverse (cdr (assoc 'events sess)))
    (if (member (car e) '("error" "warning"))
      (setq lines (cons (strcat (car e) " [" (cadr e) "] " (caddr e)) lines))))
  (reverse lines)
)

;;; ---------------------------------------------------------------------------
;;; SECTION 6 - Command entry point
;;; ---------------------------------------------------------------------------

(defun c:MC ( / sess)
  (setq sess (MC:session))
  (foreach ln (MC:session-summary sess)
    (princ (strcat "\n" ln)))
  (princ)
)

(princ "\nMaterial_Converter Stage 3.2 loaded. Command: MC")
(princ)
