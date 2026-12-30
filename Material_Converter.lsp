;;; ============================================================================
;;; Material_Converter.lsp
;;; Material Standard Converter - AutoCAD 2026 (AutoLISP + DCL)
;;; ----------------------------------------------------------------------------
;;; STAGE 3.4 - M00-M13 foundation and synthetic reference inspection.
;;;   M00 Minimal session controller, session state and event buffer
;;;   M01 Project-root discovery, path resolution and authorization gates
;;;   M02 Strict configuration parser and raw configuration loading
;;;   M03 Semantic configuration validation
;;;   M04 Runtime settings validation and resolution
;;;   M05 SHA-256 and synthetic integrity verification
;;;   M06 Disposable ObjectDBX access to two synthetic test drawings
;;;   M07-R5-R1 Merged ITEM headers and source-cell observations
;;;
;;;   M08 Comparison normalization and direction-aware synthetic AUTO matching
;;;
;;;   M09 Synthetic manual pair validation and evidence merge
;;;
;;;   M10 In-memory component rule classification
;;;
;;;   M11 Read-only discovery in an explicitly approved synthetic working drawing
;;;   M12 Synthetic conversion previews; no approval or execution authorization
;;;   M13 DCL synthetic review receipts; all operational gates remain nil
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
;;; STAGE 3.3 STATUS:
;;;   Native synthetic validation testing is completed based on user-reported
;;;   AutoCAD 2026 evidence. This source does not claim independent execution.
;;;   Contract B remains synthetic-test-only; physical locality and confidential
;;;   production authorization remain unresolved and false.
;;;
;;; NOT implemented in this stage (do not expect these to exist yet):
;;;   production reference access, writers (M14), transactions (M15),
;;;   reporting (M16), cleanup (M17), synthetic record adapter (M18).
;;;   M06 opens only digest-checked synthetic inputs. Production reference
;;;   processing and drawing conversion remain unauthorized and disabled.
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

;;; Administrator-provisioned exact path attestations in local HKLM. Approve
;;; only stable machine-local volumes with protected, reparse-free ancestry.
;;; Deployment must prevent drive remapping and link substitution during use.
(defun MC:--approved-path-p (path / p tail answer)
  (if (and (MC:--str-p path) (>= (strlen path) 3))
    (progn
      (setq p (strcase (vl-string-translate "/" "\\" path)))
      (if (and (<= 65 (ascii p)) (<= (ascii p) 90) (= (substr p 2 2) ":\\"))
        (progn
          (if (and (> (strlen p) 3) (= (substr p (strlen p)) "\\"))
            (setq p (substr p 1 (1- (strlen p)))))
          (setq tail (substr p 4))
          (if (or (= (strlen path) 3) (MC:--relfile-ok-p tail nil))
            (progn
              (setq answer (vl-catch-all-apply 'vl-registry-read
                (list "HKEY_LOCAL_MACHINE\\SOFTWARE\\Material_Converter\\LocalPaths" p)))
              (and (not (vl-catch-all-error-p answer)) (equal answer "local"))))))))
)

(defun MC:--file-exists-p (path / sz)
  (if (MC:--approved-path-p path)
    (if (setq sz (vl-file-size path)) T nil)
    nil)
)

(defun MC:--dir-exists-p (path)
  (if (MC:--approved-path-p path) (if (vl-file-directory-p path) T nil) nil)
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
    ((and lp (not (equal lp "")) (not (MC:--approved-path-p lp)))
     (cons nil "Explicit load path lacks local path approval."))
    ((and lp (eq (type lp) 'STR) (/= (MC:--trim lp) ""))
     (setq root (if (MC:--dir-exists-p lp)
                  (MC:--dir-with-sep lp)
                  (MC:--dir-with-sep (vl-filename-directory lp))))
     (if (MC:--root-looks-valid-p root)
       (cons root nil)
       (cons nil (strcat "*MC:load-path* does not point to a valid Material_Converter project root (Database/reference_schema.txt not found): " (if root root lp)))))
    ((and pr (not (equal pr "")) (not (MC:--approved-path-p pr)))
     (cons nil "Explicit project root lacks local path approval."))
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
(defun MC:--parse-config-core (path expected-class record-sections expected-counts access-mode sess
                               / fp line lineno t1 secname cur-name cur-line cur-kv
                                 cur-rec sections errs warns fields got exp kv seen dup open-res parse-err close-err e)
  (setq errs nil warns nil sections nil
        cur-name nil cur-line nil cur-kv nil cur-rec nil
        lineno 0 seen nil)
  (cond
    ((not (cond
            ((eq access-mode 'synthetic) (and sess (MC:--synthetic-config-access-p sess path)))
            ((eq access-mode 'dbx-meta) (MC:--workspace-authorized-p sess path 'dbx-meta))
            ((eq access-mode 'production) (MC:--file-exists-p path))))
     (setq errs (cons (if (member access-mode '(synthetic dbx-meta))
                        (strcat "file not found or not authorized for synthetic access: " path)
                        (strcat "file not found: " path))
                      errs)))
    ((progn
       (setq open-res (vl-catch-all-apply 'open (list path "r")))
       (or (vl-catch-all-error-p open-res) (null open-res)))
     (setq errs (cons (strcat "cannot open file for reading: " path) errs)))
    (T
     (setq fp open-res)
     (setq parse-err
       (vl-catch-all-apply
         '(lambda ()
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
         ;; The existing synthetic manifest ends with an unprefixed footer.
         ((and (eq access-mode 'dbx-meta) (equal cur-name "files")
               (equal t1 "END OF synthetic_reference_manifest.txt")) nil)
         ((member cur-name record-sections)
          (setq fields (mapcar 'MC:--trim (MC:--split t1 "|")))
          (setq exp (cdr (assoc cur-name expected-counts)))
          (setq got (length fields))
          (if (and exp (/= got exp))
            (setq errs (cons (strcat "line " (itoa lineno) ": record in [" cur-name "] has "
                                     (itoa got) " fields, expected " (itoa exp)) errs))
            (setq cur-rec (cons (list fields lineno) cur-rec))))
         ((MC:--record-like-p t1)
          (setq errs (cons (strcat "line " (itoa lineno) ": record-like line containing '|' outside a designated record section") errs)))
         ((setq kv (MC:--kv-pair t1))
          (if (eq (car kv) 'error)
            (setq errs (cons (strcat "line " (itoa lineno) ": " (cdr kv)) errs))
            (progn
              (if (setq dup (assoc (car kv) cur-kv))
                (setq errs (cons (strcat "line " (itoa lineno) ": duplicate key '" (car kv) "' in section [" cur-name "] (first defined at line " (itoa (caddr dup)) ")") errs)))
              (setq cur-kv (cons (list (car kv) (cdr kv) lineno) cur-kv)))))
         (T
          (setq errs (cons (strcat "line " (itoa lineno) ": unrecognised line") errs))))))))
     (if (vl-catch-all-error-p parse-err)
       (setq errs (cons (strcat "parse failure: " (vl-catch-all-error-message parse-err)) errs)))
     (setq close-err (vl-catch-all-apply 'close (list fp)))
     (if (vl-catch-all-error-p close-err)
       (setq errs (cons (strcat "file close failure: " (vl-catch-all-error-message close-err)) errs)))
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

;;; Production parser entry: retains E9 file authorization via MC:--file-exists-p.
(defun MC:--parse-config-file (path expected-class record-sections expected-counts)
  (MC:--parse-config-core path expected-class record-sections expected-counts 'production nil)
)

;;; Synthetic parser entry: requires explicit synthetic session authorization
;;; at the filesystem-access boundary; never invokes E9 checks and never falls
;;; back to production authorization.
(defun MC:--parse-config-file-synthetic (path expected-class record-sections expected-counts sess)
  (MC:--parse-config-core path expected-class record-sections expected-counts 'synthetic sess)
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
;;; SECTION 3B - M03 semantic configuration validation
;;; ---------------------------------------------------------------------------
;;; Validates the raw M02 parse result against the specifications documented in
;;; Database/README.txt and the configuration file headers. Structure is M02's
;;; responsibility; M03 checks meaning (versions, data classes, enums, ranges,
;;; identifiers, timestamps, cross references). Invalid entries are reported,
;;; never repaired. No DWG is read and no file hash is calculated here.

;;; Generic validation helpers (AutoLISP only; no STRINGP).
(defun MC:--str-p (v)
  (eq (type v) 'STR)
)

(defun MC:--mk-result (errs warns details)
  (list (cons 'status (if errs "error" "ok"))
        (cons 'errors errs)
        (cons 'warnings warns)
        (cons 'details details))
)

(defun MC:--sect-find (sections name)
  (MC:--section-find-list sections name)
)

(defun MC:--sect-val (sec key / e)
  (if sec
    (progn
      (setq e (assoc key (cdr (assoc 'kv sec))))
      (if e (cadr e) nil))
    nil)
)

(defun MC:--sect-has-p (sec key)
  (if sec (if (assoc key (cdr (assoc 'kv sec))) T nil) nil)
)

(defun MC:--sect-prefixed (sections prefix / n out nm s)
  (setq n (strlen prefix))
  (setq out nil)
  (foreach s sections
    (setq nm (cdr (assoc 'name s)))
    (if (and (>= (strlen nm) n) (= (substr nm 1 n) prefix))
      (setq out (cons s out))))
  (reverse out)
)

(defun MC:--digits-p (s / i n ok c)
  (if (MC:--str-p s)
    (progn
      (setq n (strlen s))
      (setq ok (if (> n 0) T nil))
      (setq i 0)
      (while (and ok (< i n))
        (setq i (1+ i))
        (setq c (ascii (substr s i 1)))
        (if (or (< c 48) (> c 57)) (setq ok nil)))
      (if ok T nil))
    nil)
)

(defun MC:--int-value (s / neg d i n ok dig)
  (cond
    ((not (MC:--str-p s)) nil)
    ((= s "") nil)
    (T
     (if (= (substr s 1 1) "-")
       (progn (setq neg T) (setq d (substr s 2)))
       (setq d s))
     (if (MC:--digits-p d)
       (progn
         (setq i 0 n 0 ok T)
         (while (and ok (< i (strlen d)))
           (setq i (1+ i))
           (setq dig (- (ascii (substr d i 1)) 48))
           ;; Check the signed prefix and final digit before multiplying.
           (if (if neg
                 (or (< n -214748364) (and (= n -214748364) (> dig 8)))
                 (or (> n 214748364) (and (= n 214748364) (> dig 7))))
             (setq ok nil)
             (setq n (if neg (- (* n 10) dig) (+ (* n 10) dig)))))
         (if ok n nil))
       nil)))
)

(defun MC:--int-in-p (v lo hi / n)
  (setq n (MC:--int-value v))
  (if n
    (if (and (>= n lo) (if hi (<= n hi) T)) n nil)
    nil)
)

(defun MC:--bool-ok-p (v)
  (if (member v '("on" "off")) T nil)
)

(defun MC:--enum-ok-p (v lst)
  (if (member v lst) T nil)
)

(defun MC:--ident-ok-p (v / i n ok c)
  (if (MC:--str-p v)
    (progn
      (setq n (strlen v) i 0 ok (if (> n 0) T nil))
      (while (and ok (< i n))
        (setq i (1+ i))
        (setq c (ascii (substr v i 1)))
        (if (or (and (>= c 97) (<= c 122))
                (and (>= c 65) (<= c 90))
                (and (>= c 48) (<= c 57))
                (= c 95))
          nil
          (setq ok nil)))
      (if ok T nil))
    nil)
)

(defun MC:--pair-id-ok-p (v / i n ok c)
  (if (MC:--str-p v)
    (progn
      (setq n (strlen v) i 0 ok (if (> n 0) T nil))
      (while (and ok (< i n))
        (setq i (1+ i))
        (setq c (ascii (substr v i 1)))
        (if (or (and (>= c 97) (<= c 122))
                (and (>= c 65) (<= c 90))
                (and (>= c 48) (<= c 57))
                (= c 45))
          nil
          (setq ok nil)))
      (if ok T nil))
    nil)
)

(defun MC:--sha256-ok-p (v / i ok c)
  (cond
    ((null v) nil)
    ((= v "-") T)
    ((= (strlen v) 64)
     (setq i 0 ok T)
     (while (and ok (< i 64))
       (setq i (1+ i))
       (setq c (ascii (substr v i 1)))
       (if (or (and (>= c 48) (<= c 57)) (and (>= c 97) (<= c 102)))
         nil
         (setq ok nil)))
     (if ok T nil))
    (T nil))
)

(defun MC:--timestamp-ok-p (v sep utc / ok n base y m d dim)
  (if (MC:--str-p v)
    (progn
      (setq n (strlen v))
      (setq ok (if utc (= n 20) (= n 19)))
      (if ok
        (progn
          (setq base (if utc (substr v 1 19) v))
          (if (and (MC:--digits-p (substr base 1 4))
                   (= (substr base 5 1) "-")
                   (MC:--digits-p (substr base 6 2))
                   (= (substr base 8 1) "-")
                   (MC:--digits-p (substr base 9 2))
                   (= (substr base 11 1) sep)
                   (MC:--digits-p (substr base 12 2))
                   (= (substr base 14 1) ":")
                   (MC:--digits-p (substr base 15 2))
                   (= (substr base 17 1) ":")
                   (MC:--digits-p (substr base 18 2)))
            (progn
              (if utc (if (/= (substr v 20 1) "Z") (setq ok nil)))
              (setq y (atoi (substr base 1 4)))
              (setq m (atoi (substr base 6 2)))
              (if (< y 1) (setq ok nil))
              (if (or (< m 1) (> m 12)) (setq ok nil))
              (if ok
                (progn
                  (setq dim
                    (cond
                      ((= m 2)
                       (if (and (= (rem y 4) 0)
                                (or (/= (rem y 100) 0) (= (rem y 400) 0)))
                         29 28))
                      ((member m '(4 6 9 11)) 30)
                      (T 31)))
                  (setq d (atoi (substr base 9 2)))
                  (if (or (< d 1) (> d dim)) (setq ok nil))))
              (if (> (atoi (substr base 12 2)) 23) (setq ok nil))
              (if (> (atoi (substr base 15 2)) 59) (setq ok nil))
              (if (> (atoi (substr base 18 2)) 59) (setq ok nil)))
            (setq ok nil))))
      (if ok T nil))
    nil)
)

;;; Lexical checks only. Junctions and symbolic links are not resolved.
(defun MC:--relfile-ok-p (v wildcards / nv segs seg i n c ok lastc stem)
  (if (MC:--str-p v)
    (if (= (MC:--trim v) "")
      nil
      (progn
        (setq ok T)
        (if (vl-string-search ":" v 0) (setq ok nil))
        (setq c (ascii (substr v 1 1)))
        (if (or (= c 47) (= c 92)) (setq ok nil))
        (if ok
          (progn
            (setq nv (vl-string-translate "\\" "/" v))
            (setq segs (MC:--split nv "/"))
            (foreach seg segs
              (if ok
                (progn
                  (if (or (= seg "") (= seg ".") (= seg "..")) (setq ok nil))
                  (if ok
                    (progn
                      ;; Windows also reserves device stems before extensions.
                      (setq stem (strcase (vl-string-right-trim " " (car (MC:--split seg ".")))))
                      (if (or (member stem '("CON" "PRN" "AUX" "NUL" "CONIN$" "CONOUT$" "CLOCK$"))
                              (and (= (strlen stem) 4)
                                   (member (substr stem 1 3) '("COM" "LPT"))
                                   (member (ascii (substr stem 4 1))
                                           '(49 50 51 52 53 54 55 56 57 185 178 179))))
                        (setq ok nil))
                      (setq n (strlen seg))
                      (setq lastc (ascii (substr seg n 1)))
                      (if (or (= lastc 46) (= lastc 32)) (setq ok nil))
                      (setq i 0)
                      (while (and ok (< i n))
                        (setq i (1+ i))
                        (setq c (ascii (substr seg i 1)))
                        (if (or (< c 32) (= c 34) (= c 60) (= c 62) (= c 124))
                          (setq ok nil))
                        (if (and (or (= c 42) (= c 63)) (not wildcards))
                          (setq ok nil))))))))))
        (if ok T nil)))
    nil)
)

(defun MC:--req-keys-errors (sec label keys / errs k v)
  (setq errs nil)
  (foreach k keys
    (setq v (MC:--sect-val sec k))
    (if (or (null v) (= (MC:--trim v) ""))
      (setq errs (cons (strcat label ": missing required key '" k "'") errs))))
  (reverse errs)
)

(defun MC:--semantic-meta-errors (cfg label expected-class req-keys / sec errs k v)
  (setq sec (MC:--sect-find (cdr (assoc 'sections cfg)) "meta"))
  (setq errs nil)
  (cond
    ((null sec)
     (setq errs (list (strcat label ": missing [meta] section"))))
    (T
     (if (/= (MC:--sect-val sec "format_version") "1")
       (setq errs (cons (strcat label ": unsupported or missing [meta] format_version (only 1 is supported)") errs)))
     (if (/= (MC:--sect-val sec "data_class") expected-class)
       (setq errs (cons (strcat label ": [meta] data_class must be '" expected-class "'") errs)))
     (foreach k req-keys
       (setq v (MC:--sect-val sec k))
       (if (or (null v) (= (MC:--trim v) ""))
         (setq errs (cons (strcat label ": missing required [meta] key '" k "'") errs))))))
  errs
)

(defun MC:--extra-field-p (key)
  (and (MC:--str-p key) (> (strlen key) 6)
       (= (substr key 1 6) "extra_")
       (= key (MC:--lower key))
       (MC:--ident-ok-p (substr key 7)))
)

;;; M02 normalizes section/key names and rejects duplicates. Inspect only
;;; key/value entries here, never the positional records in [pairs] or [files].
(defun MC:--unknown-key-warnings (secs kind / sec name keys columns e k warns)
  (foreach sec secs
    (setq name (cdr (assoc 'name sec)))
    (setq columns (and (eq kind 'schema) (equal (vl-string-search "columns:" name) 0)))
    (setq keys
      (cond
        ((= name "meta")
         (append '("format_version" "data_class" "description")
           (cond
             ((eq kind 'schema) '("schema_id" "status"))
             ((eq kind 'pairs) '("origin"))
             ((eq kind 'rules) '("default_category" "conflict_policy" "categories"))
             ((eq kind 'manifest) '("hash_algorithm")))))
        (columns '("column_mode" "designation" "description" "uns" "cross_ref"))
        ((eq kind 'schema)
         (cond
           ((= name "integrity") '("hash_algorithm" "manifest_file" "verify_before_read" "on_mismatch"))
           ((= name "manual_pairing") '("enabled" "pair_file" "allow_free_text_override" "conflict_policy"))
           ((equal (vl-string-search "reference_set:" name) 0)
            '("side" "material_class" "file" "layout" "table_select" "table_match" "table_index"
              "header_row" "data_start_row" "data_end_row" "enabled"))
           ((equal (vl-string-search "join:" name) 0)
            '("order" "enabled" "strategy" "from_set" "from_field" "to_set" "to_field"
              "require_unique" "material_class_must_match" "allow_manual_fallback" "description"))))
        ((eq kind 'rules)
         (cond
           ((= name "category_aliases") '("plates" "flanges" "fasteners" "pipes_bars" "fittings"))
           ((equal (vl-string-search "rule:" name) 0)
            '("enabled" "priority" "source" "category" "match_type" "pattern" "field" "attribute_tag" "description"))))))
    (foreach e (cdr (assoc 'kv sec))
      (setq k (car e))
      (if (not (or (member k keys) (and columns (MC:--extra-field-p k))))
        (setq warns (cons (strcat "[" name "] line " (itoa (caddr e)) ": unknown key '" k "' ignored") warns)))))
  (reverse warns)
)

(defun MC:--columns-sec (sections id / res s)
  (setq res nil)
  (foreach s (MC:--sect-prefixed sections "columns:")
    (if (= (substr (cdr (assoc 'name s)) 9) id)
      (setq res s)))
  res
)

(defun MC:--field-declared-p (colsec fld / v ok)
  (if (and colsec (MC:--str-p fld))
    (progn
      (setq ok
        (cond
          ((member fld '("designation" "description" "uns" "cross_ref")) T)
          ((and (> (strlen fld) 6)
                (= (substr fld 1 6) "extra_")
                (MC:--ident-ok-p (substr fld 7)))
           T)
          (T nil)))
      (if ok
        (progn
          (setq v (MC:--sect-val colsec fld))
          (if (and v (/= (MC:--trim v) "")) T nil))
        nil))
    nil)
)

(defun MC:--set-lookup (schema-cfg / out sid s)
  (setq out nil)
  (foreach s (MC:--sect-prefixed (cdr (assoc 'sections schema-cfg)) "reference_set:")
    (setq sid (substr (cdr (assoc 'name s)) 15))
    (setq out (cons (list sid
                          (MC:--sect-val s "side")
                          (MC:--sect-val s "material_class")
                          (= (MC:--sect-val s "enabled") "on"))
                    out)))
  (reverse out)
)

;;; Reference-schema section validators.
(defun MC:--schema-set-errors (sec sid / label errs v)
  (setq label (strcat "schema reference_set:" sid))
  (setq errs nil)
  (if (not (MC:--ident-ok-p sid))
    (setq errs (cons (strcat "schema: invalid reference_set id '" sid "' (letters, digits, underscore)") errs)))
  (setq errs (append errs (MC:--req-keys-errors sec label '("side" "material_class" "file" "layout" "table_select" "header_row" "data_start_row" "data_end_row" "enabled"))))
  (if (not (MC:--enum-ok-p (MC:--sect-val sec "side") '("EN" "ASTM" "ASME")))
    (setq errs (cons (strcat label ": side must be EN, ASTM or ASME") errs)))
  (if (not (MC:--enum-ok-p (MC:--sect-val sec "material_class") '("carbon" "stainless")))
    (setq errs (cons (strcat label ": material_class must be carbon or stainless") errs)))
  (if (not (MC:--relfile-ok-p (MC:--sect-val sec "file") T))
    (setq errs (cons (strcat label ": file must be a relative DWG name (wildcards allowed)") errs)))
  (if (= (MC:--trim (MC:--sect-val sec "layout")) "")
    (setq errs (cons (strcat label ": layout must be '*' or an exact layout name") errs)))
  (if (not (MC:--enum-ok-p (MC:--sect-val sec "table_select") '("title_contains" "index")))
    (setq errs (cons (strcat label ": table_select must be title_contains or index") errs))
    (progn
      (if (= (MC:--sect-val sec "table_select") "title_contains")
        (if (= (MC:--trim (MC:--sect-val sec "table_match")) "")
          (setq errs (cons (strcat label ": table_match is required when table_select = title_contains") errs))))
      (if (= (MC:--sect-val sec "table_select") "index")
        (if (null (MC:--int-in-p (MC:--sect-val sec "table_index") 1 nil))
          (setq errs (cons (strcat label ": table_index must be a 1-based integer when table_select = index") errs))))))
  (if (null (MC:--int-in-p (MC:--sect-val sec "header_row") 1 nil))
    (setq errs (cons (strcat label ": header_row must be a 1-based integer") errs)))
  (if (null (MC:--int-in-p (MC:--sect-val sec "data_start_row") 1 nil))
    (setq errs (cons (strcat label ": data_start_row must be a 1-based integer") errs)))
  (setq v (MC:--sect-val sec "data_end_row"))
  (if (/= v "auto")
    (if (null (MC:--int-in-p v 1 nil))
      (setq errs (cons (strcat label ": data_end_row must be auto or a positive integer") errs))
      (if (and (MC:--int-in-p (MC:--sect-val sec "data_start_row") 1 nil)
               (< (atoi v) (atoi (MC:--sect-val sec "data_start_row"))))
        (setq errs (cons (strcat label ": data_end_row must not be less than data_start_row") errs)))))
  (if (not (MC:--bool-ok-p (MC:--sect-val sec "enabled")))
    (setq errs (cons (strcat label ": enabled must be on or off") errs)))
  errs
)

(defun MC:--schema-columns-errors (sec cid setids / label errs mode v k e)
  (setq label (strcat "schema columns:" cid))
  (setq errs nil)
  (if (not (member cid setids))
    (setq errs (cons (strcat label ": no matching [reference_set:" cid "] section") errs)))
  (setq mode (MC:--sect-val sec "column_mode"))
  (if (not (MC:--enum-ok-p mode '("index" "header")))
    (setq errs (cons (strcat label ": column_mode must be index or header") errs)))
  (setq v (MC:--trim (MC:--sect-val sec "designation")))
  (if (= v "")
    (setq errs (cons (strcat label ": designation column is required") errs))
    (if (= mode "index")
      (if (null (MC:--int-in-p (MC:--sect-val sec "designation") 1 nil))
        (setq errs (cons (strcat label ": designation must be a 1-based column number") errs)))))
  (foreach k '("description" "uns" "cross_ref")
    (if (MC:--sect-has-p sec k)
      (progn
        (setq v (MC:--sect-val sec k))
        (if (= mode "index")
          (if (null (MC:--int-in-p v 1 nil))
            (setq errs (cons (strcat label ": " k " must be a 1-based column number") errs)))
          (if (= (MC:--trim v) "")
            (setq errs (cons (strcat label ": " k " must be a non-empty header text") errs)))))))
  (foreach e (cdr (assoc 'kv sec))
    (setq k (car e))
    (if (MC:--extra-field-p k)
      (progn
        (setq v (cadr e))
        (if (= mode "index")
          (if (null (MC:--int-in-p v 1 nil))
            (setq errs (cons (strcat label ": " k " must be a 1-based column number") errs)))
          (if (= (MC:--trim v) "")
            (setq errs (cons (strcat label ": " k " must be a non-empty header text") errs)))))))
  errs
)

(defun MC:--schema-join-errors (sec jid sets sections / label errs fs ts fcol tcol v)
  (setq label (strcat "schema join:" jid))
  (setq errs nil)
  (if (not (MC:--ident-ok-p jid))
    (setq errs (cons (strcat "schema: invalid join id '" jid "'") errs)))
  (setq errs (append errs (MC:--req-keys-errors sec label '("order" "enabled" "strategy" "from_set" "from_field" "to_set" "to_field" "require_unique" "material_class_must_match" "allow_manual_fallback"))))
  (if (null (MC:--int-in-p (MC:--sect-val sec "order") 1 nil))
    (setq errs (cons (strcat label ": order must be a positive integer") errs)))
  (if (not (MC:--bool-ok-p (MC:--sect-val sec "enabled")))
    (setq errs (cons (strcat label ": enabled must be on or off") errs)))
  (if (not (MC:--bool-ok-p (MC:--sect-val sec "allow_manual_fallback")))
    (setq errs (cons (strcat label ": allow_manual_fallback must be on or off") errs)))
  (if (not (MC:--enum-ok-p (MC:--sect-val sec "strategy") '("explicit_cross_reference" "shared_field" "field_to_field")))
    (setq errs (cons (strcat label ": strategy must be explicit_cross_reference, shared_field or field_to_field") errs)))
  (if (/= (MC:--sect-val sec "require_unique") "on")
    (setq errs (cons (strcat label ": require_unique must be on") errs)))
  (if (/= (MC:--sect-val sec "material_class_must_match") "on")
    (setq errs (cons (strcat label ": material_class_must_match must be on") errs)))
  (setq fs (assoc (MC:--lower (MC:--trim (MC:--sect-val sec "from_set"))) sets))
  (setq ts (assoc (MC:--lower (MC:--trim (MC:--sect-val sec "to_set"))) sets))
  (if (null fs)
    (setq errs (cons (strcat label ": from_set '" (MC:--trim (MC:--sect-val sec "from_set")) "' does not exist in reference_schema.txt") errs)))
  (if (null ts)
    (setq errs (cons (strcat label ": to_set '" (MC:--trim (MC:--sect-val sec "to_set")) "' does not exist in reference_schema.txt") errs)))
  (if (and fs ts (equal (car fs) (car ts)))
    (setq errs (cons (strcat label ": from_set and to_set must be different reference sets") errs)))
  (if (and fs ts)
    (progn
      (if (not (or (and (= (cadr fs) "EN") (member (cadr ts) '("ASTM" "ASME")))
                   (and (= (cadr ts) "EN") (member (cadr fs) '("ASTM" "ASME")))))
        (setq errs (cons (strcat label ": sides must join EN with ASTM or ASME (ASTM and ASME are separate sides)") errs)))
      (if (not (equal (caddr fs) (caddr ts)))
        (setq errs (cons (strcat label ": from_set and to_set must have the same material_class") errs)))
      (if (= (MC:--sect-val sec "enabled") "on")
        (progn
          (if (not (cadddr fs))
            (setq errs (cons (strcat label ": enabled join references a disabled from_set") errs)))
          (if (not (cadddr ts))
            (setq errs (cons (strcat label ": enabled join references a disabled to_set") errs)))))))
  (if fs
    (progn
      (setq fcol (MC:--columns-sec sections (car fs)))
      (if (not (MC:--field-declared-p fcol (MC:--sect-val sec "from_field")))
        (setq errs (cons (strcat label ": from_field '" (MC:--trim (MC:--sect-val sec "from_field")) "' is not declared in [columns:" (car fs) "]") errs)))))
  (if ts
    (progn
      (setq tcol (MC:--columns-sec sections (car ts)))
      (if (not (MC:--field-declared-p tcol (MC:--sect-val sec "to_field")))
        (setq errs (cons (strcat label ": to_field '" (MC:--trim (MC:--sect-val sec "to_field")) "' is not declared in [columns:" (car ts) "]") errs)))))
  (if (and (= (MC:--sect-val sec "strategy") "explicit_cross_reference")
           (/= (MC:--sect-val sec "to_field") "designation"))
    (setq errs (cons (strcat label ": explicit_cross_reference requires to_field = designation") errs)))
  (if (and (= (MC:--sect-val sec "strategy") "shared_field")
           (/= (MC:--sect-val sec "from_field") (MC:--sect-val sec "to_field")))
    (setq errs (cons (strcat label ": shared_field requires from_field and to_field to be the same field name") errs)))
  errs
)

(defun MC:--validate-schema (cfg / secs errs warns meta sec sid sets njoin nun st det v s)
  (setq errs nil warns nil secs nil sets nil njoin 0 nun 0)
  (if (or (null cfg) (/= (cdr (assoc 'status cfg)) "ok"))
    (MC:--mk-result (list "schema: raw configuration could not be parsed") nil nil)
    (progn
      (setq secs (cdr (assoc 'sections cfg)))
      (setq meta (MC:--sect-find secs "meta"))
      (setq warns (MC:--unknown-key-warnings secs 'schema))
      (setq errs (append errs (MC:--semantic-meta-errors cfg "schema" "production" '("schema_id" "status"))))
      (setq st (MC:--sect-val meta "status"))
      (if (not (MC:--enum-ok-p st '("unconfigured" "verified")))
        (setq errs (cons "schema: [meta] status must be unconfigured or verified" errs)))
      (setq sec (MC:--sect-find secs "integrity"))
      (if (null sec)
        (setq errs (cons "schema: missing [integrity] section" errs))
        (progn
          (setq errs (append errs (MC:--req-keys-errors sec "schema integrity" '("hash_algorithm" "manifest_file" "verify_before_read" "on_mismatch"))))
          (if (/= (MC:--sect-val sec "hash_algorithm") "SHA-256")
            (setq errs (cons "schema integrity: hash_algorithm must be SHA-256" errs)))
          (if (not (MC:--bool-ok-p (MC:--sect-val sec "verify_before_read")))
            (setq errs (cons "schema integrity: verify_before_read must be on or off" errs)))
          (if (not (MC:--enum-ok-p (MC:--sect-val sec "on_mismatch") '("abort" "warn")))
            (setq errs (cons "schema integrity: on_mismatch must be abort or warn" errs)))
          (if (not (MC:--relfile-ok-p (MC:--sect-val sec "manifest_file") nil))
            (setq errs (cons "schema integrity: manifest_file must be a relative file name" errs)))))
      (setq sec (MC:--sect-find secs "manual_pairing"))
      (if (null sec)
        (setq errs (cons "schema: missing [manual_pairing] section" errs))
        (progn
          (setq errs (append errs (MC:--req-keys-errors sec "schema manual_pairing" '("enabled" "pair_file" "allow_free_text_override" "conflict_policy"))))
          (if (not (MC:--bool-ok-p (MC:--sect-val sec "enabled")))
            (setq errs (cons "schema manual_pairing: enabled must be on or off" errs)))
          (if (not (MC:--bool-ok-p (MC:--sect-val sec "allow_free_text_override")))
            (setq errs (cons "schema manual_pairing: allow_free_text_override must be on or off" errs)))
          (if (/= (MC:--sect-val sec "conflict_policy") "flag")
            (setq errs (cons "schema manual_pairing: conflict_policy must be flag" errs)))
          (if (not (MC:--relfile-ok-p (MC:--sect-val sec "pair_file") nil))
            (setq errs (cons "schema manual_pairing: pair_file must be a relative file name" errs)))))
      (foreach s (MC:--sect-prefixed secs "reference_set:")
        (setq sid (substr (cdr (assoc 'name s)) 15))
        (setq errs (append errs (MC:--schema-set-errors s sid)))
        (if (assoc sid sets)
          (setq errs (cons (strcat "schema: duplicate reference_set id '" sid "'") errs))
          (setq sets (cons (list sid (MC:--sect-val s "side") (MC:--sect-val s "material_class") (= (MC:--sect-val s "enabled") "on")) sets))))
      (setq sets (reverse sets))
      (foreach s (MC:--sect-prefixed secs "columns:")
        (setq sid (substr (cdr (assoc 'name s)) 9))
        (setq errs (append errs (MC:--schema-columns-errors s sid (mapcar 'car sets)))))
      (foreach s sets
        (if (cadddr s)
          (progn
            (setq nun (1+ nun))
            (if (null (MC:--columns-sec secs (car s)))
              (setq errs (cons (strcat "schema: enabled reference_set:" (car s) " has no [columns:" (car s) "] section") errs))))))
      (foreach s (MC:--sect-prefixed secs "join:")
        (setq sid (substr (cdr (assoc 'name s)) 6))
        (setq errs (append errs (MC:--schema-join-errors s sid sets secs)))
        (if (= (MC:--sect-val s "enabled") "on") (setq njoin (1+ njoin))))
      (if (and (= st "unconfigured") (or (> nun 0) (> njoin 0)))
        (setq warns (cons "schema: status is unconfigured but enabled reference sets or enabled joins are declared; not authorized for production reference loading" warns)))
      (if (= st "verified")
        (progn
          (if (= nun 0)
            (setq errs (cons "schema: status is verified but no enabled reference set is configured" errs)))
          (if (= njoin 0)
            (setq errs (cons "schema: status is verified but no enabled [join:<id>] section is configured" errs)))))
      (setq det (list (cons 'configured-p (and (= st "verified") (null errs)))
                      (cons 'reference_sets (length sets))
                      (cons 'enabled_reference_sets nun)
                      (cons 'enabled_joins njoin)
                      (cons 'reference_processing_allowed nil)))
      (MC:--mk-result errs warns det)))
)

;;; Manual-pair validators (10-field format preserved; record matching is M09).
(defun MC:--pair-record-errors (fields line sets override-p / errs pid k f e)
  (setq errs nil)
  (if (/= (length fields) 10)
    (setq errs (cons (strcat "pairs line " (itoa line) ": wrong field count") errs))
    (progn
      (setq pid (nth 0 fields))
      (if (not (MC:--pair-id-ok-p pid))
        (setq errs (cons (strcat "pairs line " (itoa line) ": invalid pair_id '" pid "' (letters, digits, hyphen)") errs)))
      (if (= (MC:--trim (nth 1 fields)) "")
        (setq errs (cons (strcat "pairs line " (itoa line) ": en_designation is empty") errs)))
      (if (= (MC:--trim (nth 2 fields)) "")
        (setq errs (cons (strcat "pairs line " (itoa line) ": astm_designation is empty") errs)))
      (if (and (/= (MC:--trim (nth 1 fields)) "") (/= (MC:--trim (nth 2 fields)) ""))
        (if (equal (MC:--lower (MC:--trim (nth 1 fields))) (MC:--lower (MC:--trim (nth 2 fields))))
          (setq errs (cons (strcat "pairs line " (itoa line) ": en_designation and astm_designation must differ") errs))))
      (if (not (MC:--enum-ok-p (nth 3 fields) '("carbon" "stainless")))
        (setq errs (cons (strcat "pairs line " (itoa line) ": material_class must be carbon or stainless") errs)))
      (if (not (MC:--enum-ok-p (nth 4 fields) '("active" "disabled")))
        (setq errs (cons (strcat "pairs line " (itoa line) ": status must be active or disabled") errs)))
      (foreach k '(5 6)
        (setq f (nth k fields))
        (if (= f "-")
          (if (not override-p)
            (setq errs (cons (strcat "pairs line " (itoa line) ": '-' reference requires allow_free_text_override = on") errs))
            (if (= k 6)
              (setq errs (cons (strcat "pairs line " (itoa line) ": ref_astm is '-' with free-text override enabled but the target standard (ASTM or ASME) cannot be determined; specify an enabled ASTM or ASME reference set") errs))))
          (progn
            (setq e (assoc (MC:--lower f) sets))
            (if (null e)
              (setq errs (cons (strcat "pairs line " (itoa line) ": reference set '" f "' does not exist in reference_schema.txt") errs))
              (progn
                (if (not (cadddr e))
                  (setq errs (cons (strcat "pairs line " (itoa line) ": reference set '" (car e) "' is not enabled") errs)))
                (if (if (= k 5)
                      (/= (cadr e) "EN")
                      (not (member (cadr e) '("ASTM" "ASME"))))
                  (setq errs (cons (strcat "pairs line " (itoa line) ": reference set '" (car e) "' has the wrong side for this field") errs)))
                (if (/= (caddr e) (nth 3 fields))
                  (setq errs (cons (strcat "pairs line " (itoa line) ": reference set '" (car e) "' material_class does not match the pair") errs))))))))
      (if (not (MC:--timestamp-ok-p (nth 7 fields) " " nil))
        (setq errs (cons (strcat "pairs line " (itoa line) ": created must be YYYY-MM-DD HH:MM:SS") errs)))
      (if (not (MC:--timestamp-ok-p (nth 8 fields) " " nil))
        (setq errs (cons (strcat "pairs line " (itoa line) ": modified must be YYYY-MM-DD HH:MM:SS") errs)))))
  errs
)

(defun MC:--validate-pairs (cfg sets override-p / secs errs warns meta sec r fields line pid ids
                            row-errors repeated candidates cls en ast side domain sig sigs
                            dir key other hit targets members group groups amb)
  (setq errs nil warns nil)
  (if (or (null cfg) (/= (cdr (assoc 'status cfg)) "ok"))
    (MC:--mk-result (list "manual_pairs: raw configuration could not be parsed") nil nil)
    (progn
      (setq secs (cdr (assoc 'sections cfg)))
      (setq meta (MC:--sect-find secs "meta"))
      (setq warns (MC:--unknown-key-warnings secs 'pairs))
      (setq errs (append errs (MC:--semantic-meta-errors cfg "manual_pairs" "production" '("origin"))))
      (if (/= (MC:--sect-val meta "origin") "USER")
        (setq errs (cons "manual_pairs: [meta] origin must be USER" errs)))
      (setq sec (MC:--sect-find secs "pairs"))
      (if (null sec)
        (setq errs (cons "manual_pairs: missing [pairs] section" errs))
        (progn
          (foreach r (cdr (assoc 'records sec))
            (setq fields (car r))
            (setq line (cadr r))
            (setq row-errors (MC:--pair-record-errors fields line sets override-p))
            (setq errs (append errs row-errors))
            (if (= (length fields) 10)
              (progn
                (setq pid (MC:--trim (car fields)))
                (if (member pid ids)
                  (progn
                    (setq repeated (cons pid repeated))
                    (setq errs (cons (strcat "pairs line " (itoa line) ": duplicate pair_id '" pid "'") errs)))
                  (setq ids (cons pid ids)))
                (if (and (null row-errors) (= (nth 4 fields) "active"))
                  (setq candidates (cons r candidates))))))
          ;; Wait for file-wide ID validation so even the first copy is excluded.
          (foreach r (reverse candidates)
            (setq fields (car r) line (cadr r) pid (MC:--trim (car fields)))
            (if (not (member pid repeated))
              (progn
                (setq cls (nth 3 fields))
                (setq en (MC:--lower (MC:--trim (nth 1 fields))))
                (setq ast (MC:--lower (MC:--trim (nth 2 fields))))
                (setq side (cadr (assoc (MC:--lower (nth 6 fields)) sets)))
                (setq domain (strcat "|" cls "|" side))
                (setq sig (strcat en "|" ast domain))
                (if (member sig sigs)
                  (setq warns (cons (strcat "pairs line " (itoa line) ": duplicate active pair configuration") warns))
                  (setq sigs (cons sig sigs)))
                ;; Each group stores its key, distinct counterparts and every ID.
                (foreach dir '(1 2)
                  (setq key (strcat (if (= dir 1) "EN|" "TARGET|") (if (= dir 1) en ast) domain))
                  (setq other (if (= dir 1) ast en))
                  (setq hit (assoc key groups))
                  (setq targets (cadr hit) members (caddr hit))
                  (if (not (member other targets))
                    (progn
                      ;; Warn once when the group first becomes ambiguous.
                      (if (= (length targets) 1)
                        (setq warns
                          (cons (strcat "pairs line " (itoa line) ": AMBIGUOUS active mapping for "
                                        (if (= dir 1) "EN" side) " designation '" (nth dir fields)
                                        "' in class " cls (if (= dir 1) (strcat " target side " side) ""))
                                warns)))
                      (setq targets (cons other targets))))
                  (setq group (list key targets (cons pid members)))
                  (setq groups (if hit (subst group hit groups) (cons group groups)))))))
          ;; A pair can be ambiguous in both directions.
          (foreach group groups
            (if (cdr (cadr group))
              (foreach pid (caddr group)
                (if (not (member pid amb))
                  (setq amb (cons pid amb))))))))
      (MC:--mk-result errs warns (list (cons 'ambiguous_pair_ids (reverse amb))))))
)

;;; Component-rule validators (classification itself is M10).
(defun MC:--rule-errors (sec rid sch / label errs warns src fld msg)
  (setq label (strcat "rules rule:" rid))
  (setq errs nil warns nil)
  (if (not (MC:--ident-ok-p rid))
    (setq errs (cons (strcat "rules: invalid rule id '" rid "'") errs)))
  (setq errs (append errs (MC:--req-keys-errors sec label '("enabled" "priority" "source" "category" "match_type" "pattern"))))
  (setq src (MC:--sect-val sec "source"))
  (if (not (MC:--bool-ok-p (MC:--sect-val sec "enabled")))
    (setq errs (cons (strcat label ": enabled must be on or off") errs)))
  (if (null (MC:--int-value (MC:--sect-val sec "priority")))
    (setq errs (cons (strcat label ": priority must be a signed integer within the supported 32-bit range") errs)))
  (if (not (MC:--enum-ok-p src '("table_description" "layer" "block_name" "block_attribute")))
    (setq errs (cons (strcat label ": source must be table_description, layer, block_name or block_attribute") errs)))
  (if (not (MC:--enum-ok-p (MC:--sect-val sec "category") '("PLATES" "FLANGES" "FASTENERS" "PIPES_BARS" "FITTINGS")))
    (setq errs (cons (strcat label ": category must be PLATES, FLANGES, FASTENERS, PIPES_BARS or FITTINGS (UNCLASSIFIED is a fallback, never a rule category)") errs)))
  (if (not (MC:--enum-ok-p (MC:--sect-val sec "match_type") '("wildcard" "contains" "exact" "prefix")))
    (setq errs (cons (strcat label ": match_type must be wildcard, contains, exact or prefix") errs)))
  (if (= (MC:--trim (MC:--sect-val sec "pattern")) "")
    (setq errs (cons (strcat label ": pattern is required") errs)))
  (if (= src "table_description")
    (progn
      (setq fld (MC:--sect-val sec "field"))
      (if (null fld) (setq fld "description"))
      (cond
        ((not (or (member fld '("description" "component")) (MC:--extra-field-p fld)))
         (setq errs (cons (strcat label ": field must be description, component or a lowercase extra_<name> field") errs)))
        ((not (member fld (cdr (assoc 'declared-fields sch))))
         (setq msg (strcat label ": field '" fld "' "
                     (if (= fld "component")
                       "has no documented schema storage"
                       "cannot be confirmed in a valid enabled reference set")))
         (if (cdr (assoc 'verified-p sch))
           (setq errs (cons msg errs))
           (setq warns (cons msg warns)))))))
  (if (= src "block_attribute")
    (if (= (MC:--trim (MC:--sect-val sec "attribute_tag")) "")
      (setq errs (cons (strcat label ": attribute_tag is required when source = block_attribute") errs))))
  (list errs warns)
)

(defun MC:--validate-rules (cfg scfg sets / secs errs warns meta sec sid s toks tok e k com an ent
                                        sch ssecs sst flds res amap entry)
  (setq errs nil warns nil)
  (if (or (null cfg) (/= (cdr (assoc 'status cfg)) "ok"))
    (MC:--mk-result (list "component_rules: raw configuration could not be parsed") nil nil)
    (progn
      (setq secs (cdr (assoc 'sections cfg)))
      (setq sch nil)
      (if (and scfg (= (cdr (assoc 'status scfg)) "ok"))
        (progn
          (setq ssecs (cdr (assoc 'sections scfg)))
          (setq sst (MC:--sect-val (MC:--sect-find ssecs "meta") "status"))
          (setq flds nil)
          ;; Only a validated, configured schema supplies sets. This checks
          ;; configuration availability, not the matched record (M10).
          (foreach entry sets
            (if (nth 3 entry)
              (progn
                (setq s (MC:--columns-sec ssecs (car entry)))
                (foreach e (cdr (assoc 'kv s))
                  (setq k (car e))
                  (if (and (or (= k "description") (MC:--extra-field-p k))
                           (MC:--field-declared-p s k))
                    (setq flds (cons k flds)))))))
          (setq sch (list (cons 'verified-p (= sst "verified"))
                          (cons 'declared-fields flds)))))
      (setq meta (MC:--sect-find secs "meta"))
      (setq warns (MC:--unknown-key-warnings secs 'rules))
      (setq errs (append errs (MC:--semantic-meta-errors cfg "component_rules" "production" '("default_category" "conflict_policy" "categories"))))
      (if (/= (MC:--sect-val meta "default_category") "UNCLASSIFIED")
        (setq errs (cons "component_rules: [meta] default_category must be UNCLASSIFIED" errs)))
      (if (/= (MC:--sect-val meta "conflict_policy") "unclassified_on_conflict")
        (setq errs (cons "component_rules: [meta] conflict_policy must be unclassified_on_conflict" errs)))
      (setq toks (mapcar 'MC:--trim (MC:--split (MC:--trim (MC:--sect-val meta "categories")) ",")))
      (foreach tok toks
        (if (not (member tok '("PLATES" "FLANGES" "FASTENERS" "PIPES_BARS" "FITTINGS")))
          (setq errs (cons (strcat "component_rules: invalid [meta] category token '" tok "'") errs))))
      (setq amap nil)
      (setq sec (MC:--sect-find secs "category_aliases"))
      (if sec
        (foreach e (cdr (assoc 'kv sec))
          (setq k (strcase (car e)))
          (if (member k '("PLATES" "FLANGES" "FASTENERS" "PIPES_BARS" "FITTINGS"))
            (progn
              (setq com (mapcar 'MC:--trim (MC:--split (MC:--trim (cadr e)) ",")))
              (foreach tok com
                (if (= tok "")
                  (setq errs (cons (strcat "component_rules: empty alias for '" (car e) "'") errs))
                  (progn
                    (setq an (MC:--lower tok))
                    (setq ent (assoc an amap))
                    (if ent
                      (if (= (cadr ent) k)
                        (setq warns (cons (strcat "component_rules: duplicate alias '" tok "' for category " k) warns))
                        (setq errs (cons (strcat "component_rules: alias '" tok "' is assigned to conflicting categories " (cadr ent) " and " k) errs)))
                      (setq amap (cons (list an k) amap))))))))))
      (foreach s (MC:--sect-prefixed secs "rule:")
        (setq sid (substr (cdr (assoc 'name s)) 6))
        (setq res (MC:--rule-errors s sid sch))
        (setq errs (append errs (car res)))
        (setq warns (append warns (cadr res))))
      (MC:--mk-result errs warns nil)))
)

;;; Reference-manifest validators (no DWG reading, no hash calculation).
;;; Format 1 has no size ceiling or size placeholder. Keep the original digits.
(defun MC:--size-bytes-ok-p (v)
  (MC:--digits-p v)
)

(defun MC:--manifest-record-errors (fields line sets schema-secs
                                    / errs e file spec names patterns name pat
                                      ok i j star retry ch)
  (setq errs nil)
  (if (/= (length fields) 7)
    (setq errs (cons (strcat "manifest line " (itoa line) ": wrong field count") errs))
    (progn
      (setq e (assoc (MC:--lower (nth 0 fields)) sets))
      (if (null e)
        (setq errs (cons (strcat "manifest line " (itoa line) ": unknown reference set '" (nth 0 fields) "'") errs))
        (progn
          (if (not (nth 3 e))
            (setq errs (cons (strcat "manifest line " (itoa line) ": reference set '" (car e) "' is not enabled") errs)))
          (if (/= (nth 1 fields) (cadr e))
            (setq errs (cons (strcat "manifest line " (itoa line) ": side does not match reference set '" (car e) "'") errs)))
          (if (/= (nth 2 fields) (caddr e))
            (setq errs (cons (strcat "manifest line " (itoa line) ": material_class does not match reference set '" (car e) "'") errs)))))
      (setq file (nth 3 fields))
      (cond
        ((or (not (MC:--relfile-ok-p file nil))
             (< (strlen file) 5)
             (/= (strcase (substr file (- (strlen file) 3))) ".DWG"))
         (setq errs (cons (strcat "manifest line " (itoa line) ": expected a concrete relative DWG filename") errs)))
        (e
         (setq spec (MC:--sect-val
                      (MC:--sect-find schema-secs (strcat "reference_set:" (car e))) "file"))
         (setq ok (MC:--relfile-ok-p spec T))
         (if ok
           (progn
             (setq names (MC:--split (vl-string-translate "\\" "/" (MC:--lower file)) "/"))
             (setq patterns (MC:--split (vl-string-translate "\\" "/" (MC:--lower spec)) "/"))
             (setq ok (= (length names) (length patterns)))
             ;; Only * and ? have special meaning. Neither crosses a separator.
             (while (and ok names)
               (setq name (car names) pat (car patterns))
               (setq i 1 j 1 star nil retry nil)
               (while (and ok (<= i (strlen name)))
                 (setq ch (if (<= j (strlen pat)) (substr pat j 1) ""))
                 (cond
                   ((= ch "*") (setq star j retry i j (1+ j)))
                   ((or (= ch "?") (= ch (substr name i 1)))
                    (setq i (1+ i) j (1+ j)))
                   (star (setq retry (1+ retry) i retry j (1+ star)))
                   (T (setq ok nil))))
               (while (and (<= j (strlen pat)) (= (substr pat j 1) "*"))
                 (setq j (1+ j)))
               (setq ok (and ok (> j (strlen pat))))
               (setq names (cdr names) patterns (cdr patterns)))))
         (if (not ok)
           (setq errs (cons (strcat "manifest line " (itoa line) ": file does not match reference set '" (car e) "'") errs)))))
      (if (not (MC:--size-bytes-ok-p (nth 4 fields)))
        (setq errs (cons (strcat "manifest line " (itoa line) ": size_bytes must be a non-negative integer") errs)))
      (if (not (MC:--timestamp-ok-p (nth 5 fields) "T" T))
        (setq errs (cons (strcat "manifest line " (itoa line) ": modified_utc must be YYYY-MM-DDTHH:MM:SSZ") errs)))
      (if (not (MC:--sha256-ok-p (nth 6 fields)))
        (setq errs (cons (strcat "manifest line " (itoa line) ": sha256 must be 64 lowercase hex characters or '-'") errs)))))
  errs
)

(defun MC:--validate-manifest (cfg sets schema-secs
                              / secs errs warns meta sec r fields line sig seen
                                row-errors sid valid duplicates covered e)
  (setq errs nil warns nil seen nil)
  (if (or (null cfg) (/= (cdr (assoc 'status cfg)) "ok"))
    (MC:--mk-result (list "reference_manifest: raw configuration could not be parsed") nil nil)
    (progn
      (setq secs (cdr (assoc 'sections cfg)))
      (setq meta (MC:--sect-find secs "meta"))
      (setq warns (MC:--unknown-key-warnings secs 'manifest))
      (setq errs (append errs (MC:--semantic-meta-errors cfg "reference_manifest" "production" '("hash_algorithm"))))
      (if (/= (MC:--sect-val meta "hash_algorithm") "SHA-256")
        (setq errs (cons "reference_manifest: [meta] hash_algorithm must be SHA-256" errs)))
      (setq sec (MC:--sect-find secs "files"))
      (if (null sec)
        (setq errs (cons "reference_manifest: missing [files] section" errs))
        (progn
          (foreach r (cdr (assoc 'records sec))
            (setq fields (car r))
            (setq line (cadr r))
            (setq row-errors (MC:--manifest-record-errors fields line sets schema-secs))
            (setq errs (append errs row-errors))
            (if (= (length fields) 7)
              (progn
                (setq sid (MC:--lower (MC:--trim (car fields))))
                (setq sig (strcat sid "|" (vl-string-translate "\\" "/" (MC:--lower (MC:--trim (nth 3 fields))))))
                (if (member sig seen)
                  (progn
                    (setq duplicates (cons sig duplicates))
                    (setq errs (cons (strcat "manifest line " (itoa line) ": duplicate entry for the same reference set and file") errs)))
                  (setq seen (cons sig seen)))
                (if (null row-errors)
                  (setq valid (cons (cons sig sid) valid))))))))
      ;; Exclude both copies of a duplicate. M05 must still enumerate files
      ;; and verify actual digests. A "-" digest supplies no integrity evidence.
      (if (= (MC:--sect-val (MC:--sect-find schema-secs "meta") "status") "verified")
        (progn
          (foreach r valid
            (if (not (member (car r) duplicates))
              (setq covered (cons (cdr r) covered))))
          (foreach e sets
            (if (and (nth 3 e) (not (member (car e) covered)))
              (setq errs (cons (strcat "reference_manifest: no valid record for enabled reference set '" (car e) "'") errs))))))
      (MC:--mk-result errs warns (list (cons 'integrity_verified nil)))))
)

;;; Aggregate M03 validation for the session (stored under 'validation).
(defun MC:--session-cfg (sess key)
  (cdr (assoc key (cdr (assoc 'config sess))))
)

;;; Shared gates for fresh, skipped and completed M03/M04 results.
(defun MC:--validation-state (status)
  (list (cons 'status status)
        (cons 'm03_status status)
        (cons 'm04_status "not_run")
        (cons 'semantic_ready nil)
        (cons 'schema_configured nil)
        (cons 'reference_processing_allowed nil)
        (cons 'reference_data_ready nil)
        (cons 'integrity_verified nil)
        (cons 'conversion_ready nil))
)

;;; Cross-file filename consistency (M04-D). Compares runtime path preferences
;;; and schema-owned filename fields with the fixed files loaded by M02.
(defun MC:--config-consistency (sess / errs cfg full scfg sec v shots e)
  (setq errs nil)
  (setq cfg (cdr (assoc 'config sess)))
  (setq full (cdr (assoc 'runtime cfg)))
  (setq shots
    (list
      (list "paths" "schema_file" "reference_schema.txt")
      (list "paths" "pair_file" "manual_pairs.txt")
      (list "paths" "component_rules_file" "component_rules.txt")
      (list "paths" "manifest_file" "reference_manifest.txt")
      (list "integrity" "manifest_file" "reference_manifest.txt")))
  (if (and full (equal (cdr (assoc 'status full)) "ok"))
    (foreach e shots
      (setq sec (MC:--sect-find (cdr (assoc 'sections full)) (car e)))
      (setq v (MC:--sect-val sec (cadr e)))
      (if (and v (/= (MC:--trim v) "") (/= (MC:--trim v) (caddr e)))
        (setq errs (cons (strcat "consistency: runtime " (car e) "/" (cadr e) " = '" v "' conflicts with the configuration file loaded by M02 ('" (caddr e) "')") errs)))))
  (setq scfg (cdr (assoc 'schema cfg)))
  (if (and scfg (equal (cdr (assoc 'status scfg)) "ok"))
    (progn
      (setq sec (MC:--sect-find (cdr (assoc 'sections scfg)) "manual_pairing"))
      (setq v (MC:--sect-val sec "pair_file"))
      (if (and v (/= (MC:--trim v) "") (/= (MC:--trim v) "manual_pairs.txt"))
        (setq errs (cons (strcat "consistency: reference_schema [manual_pairing] pair_file = '" v "' conflicts with the manual-pairs file loaded by M02 ('manual_pairs.txt')") errs)))
      (setq sec (MC:--sect-find (cdr (assoc 'sections scfg)) "integrity"))
      (setq v (MC:--sect-val sec "manifest_file"))
      (if (and v (/= (MC:--trim v) "") (/= (MC:--trim v) "reference_manifest.txt"))
        (setq errs (cons (strcat "consistency: reference_schema [integrity] manifest_file = '" v "' conflicts with the manifest file loaded by M02 ('reference_manifest.txt')") errs)))))
  (list (cons 'status (if errs "error" "ok"))
        (cons 'errors (reverse errs)))
)

(defun MC:--validate-configs (sess / scfg pcfg rcfg mcfg sres pres rres mres sets schema-ok override-p secs mp ok rtcfg m04res consres m03ok st sconf)
  (if (not (MC:--required-config-ok-p sess))
    (MC:--validation-state "not_run")
    (progn
      (setq scfg (MC:--session-cfg sess 'schema))
      (setq pcfg (MC:--session-cfg sess 'manual_pairs))
      (setq rcfg (MC:--session-cfg sess 'component_rules))
      (setq mcfg (MC:--session-cfg sess 'manifest))
      (setq sres (MC:--validate-schema scfg))
      (setq schema-ok (= (cdr (assoc 'status sres)) "ok"))
      (setq sets nil override-p nil)
      (if (and schema-ok scfg)
        (progn
          (setq sets (MC:--set-lookup scfg))
          (setq secs (cdr (assoc 'sections scfg)))
          (setq mp (MC:--sect-find secs "manual_pairing"))
          (setq override-p (= (MC:--sect-val mp "allow_free_text_override") "on"))))
      (setq pres (MC:--validate-pairs pcfg sets override-p))
      (setq rres (MC:--validate-rules rcfg scfg
                   (if (and schema-ok (cdr (assoc 'configured-p (cdr (assoc 'details sres)))))
                     sets nil)))
      (setq mres (MC:--validate-manifest mcfg sets secs))
      (setq m03ok (and (equal (cdr (assoc 'status sres)) "ok")
                       (equal (cdr (assoc 'status pres)) "ok")
                       (equal (cdr (assoc 'status rres)) "ok")
                       (equal (cdr (assoc 'status mres)) "ok")))
      ;; M04 runs independently, even when M03 reported semantic errors.
      (setq rtcfg (MC:--session-cfg sess 'runtime))
      (setq m04res (MC:--resolve-settings rtcfg))
      (setq consres (MC:--config-consistency sess))
      (setq st (cond
                 ((or (not m03ok)
                      (equal (cdr (assoc 'status m04res)) "error")
                      (equal (cdr (assoc 'status consres)) "error")) "error")
                 ((equal (cdr (assoc 'status m04res)) "unresolved") "unresolved")
                 ((equal (cdr (assoc 'status m04res)) "not_run") "not_run")
                 (T "ok")))
      (setq sconf (if schema-ok
                    (cdr (assoc 'configured-p (cdr (assoc 'details sres))))
                    nil))
      (list (cons 'status st)
            (cons 'm03_status (if m03ok "ok" "error"))
            (cons 'm04_status (cdr (assoc 'status m04res)))
            (cons 'schema sres)
            (cons 'pairs pres)
            (cons 'rules rres)
            (cons 'manifest mres)
            (cons 'm04 m04res)
            (cons 'consistency consres)
            (cons 'semantic_ready (if (and m03ok (equal st "ok")) T nil))
            (cons 'schema_configured (if sconf T nil))
            (cons 'reference_processing_allowed nil)
            (cons 'reference_data_ready nil)
            (cons 'integrity_verified nil)
            (cons 'conversion_ready nil))))
)

(defun MC:--validate-session-config (sess / res m r e)
  (setq res (MC:--validate-configs sess))
  (if (MC:--session-alist-p sess)
    (setq MC:*session* (MC:--assoc-set sess 'validation res)))
  (if (/= (cdr (assoc 'status res)) "not_run")
    (progn
      (foreach m '(schema pairs rules manifest)
        (setq r (cdr (assoc m res)))
        (foreach e (cdr (assoc 'errors r))
          (MC:--log-event "error" "M03" e (vl-symbol-name m)))
        (foreach e (cdr (assoc 'warnings r))
          (MC:--log-event "warning" "M03" e (vl-symbol-name m))))
      (setq r (cdr (assoc 'm04 res)))
      (if r
        (progn
          (foreach e (cdr (assoc 'errors r))
            (MC:--log-event "error" "M04" e "runtime"))
          (foreach e (cdr (assoc 'warnings r))
            (MC:--log-event "warning" "M04" e "runtime"))
          (foreach e (cdr (assoc 'unresolved r))
            (MC:--log-event "warning" "M04" (strcat "unresolved mandatory preference: " e) "runtime"))))
      (setq r (cdr (assoc 'consistency res)))
      (if r
        (foreach e (cdr (assoc 'errors r))
          (MC:--log-event "error" "CONSISTENCY" e nil)))))
  res
)

;;; ---------------------------------------------------------------------------
;;; SECTION 3C - M04-B/M04-C runtime specification, validation and resolution
;;; ---------------------------------------------------------------------------
;;; Pure, side-effect-free runtime settings specification and resolution.
;;; No file I/O, registry, network, DWG access or filesystem probing.
;;; M04-B: ordinary types, defaults, canonical filename consistency and
;;; defensive raw-payload validation. M04-C: locked-setting enforcement,
;;; conversion direction resolution and explicit confirmation/approval
;;; request state. The resolver remains pure and standalone; its result is
;;; now consumed by the session-validation aggregate, which also performs
;;; cross-file consistency checks. M05+ operational readiness stays nil.

;;; Sole authoritative runtime settings specification table.
;;; 44 keys / 11 sections (3 [meta] metadata + 41 operational settings).
;;; Entry: (key type allowed default required locked policy explicit-note consumer)
(defun MC:--runtime-defaults ()
  (list
    (list "meta/format_version" 'enum '("1") nil T nil 'meta nil "M04")
    (list "meta/data_class" 'enum '("runtime") nil T nil 'meta nil "M04")
    (list "meta/description" 'text nil "" nil nil 'meta nil "M04")
    (list "paths/reference_folder" 'refpath nil "" nil nil 'ordinary "untrusted preference only; not filesystem authorization" "M01")
    (list "paths/schema_file" 'canonfile '("reference_schema.txt") "reference_schema.txt" nil nil 'ordinary "must match the file loaded by M02" "M03")
    (list "paths/pair_file" 'canonfile '("manual_pairs.txt") "manual_pairs.txt" nil nil 'ordinary "must match the file loaded by M02" "M03")
    (list "paths/component_rules_file" 'canonfile '("component_rules.txt") "component_rules.txt" nil nil 'ordinary "must match the file loaded by M02" "M03")
    (list "paths/manifest_file" 'canonfile '("reference_manifest.txt") "reference_manifest.txt" nil nil 'ordinary "must match the file loaded by M02" "M05")
    (list "paths/reports_folder" 'reldir nil "Reports" nil nil 'ordinary nil "M16")
    (list "paths/tests_folder" 'reldir nil "Tests" nil nil 'ordinary nil "M16")
    (list "conversion/default_direction" 'enum '("EN_TO_ASTM" "EN_TO_ASME" "ASTM_TO_EN" "ASME_TO_EN") nil nil nil 'direction "explicit valid selection required when unresolved" "M12")
    (list "conversion/default_mode" 'enum '("CONVERT_ALL" "REVIEW_INDIVIDUALLY") "REVIEW_INDIVIDUALLY" nil nil 'ordinary nil "M13")
    (list "conversion/default_scope" 'enum '("ENTIRE_DRAWING" "SELECTED_OBJECTS") "ENTIRE_DRAWING" nil nil 'ordinary nil "M13")
    (list "conversion/default_material_category" 'enum '("STAINLESS" "CARBON" "ALL") "ALL" nil nil 'ordinary nil "M13")
    (list "conversion/default_component_category" 'enum '("PLATES" "FLANGES" "FASTENERS" "PIPES_BARS" "FITTINGS" "ALL") "ALL" nil nil 'ordinary nil "M13")
    (list "conversion/include_unclassified" 'bool '("on" "off") "off" nil nil 'ordinary "setting on requires explicit user confirmation; value alone is not permission" "M13")
    (list "conversion/confirm_include_unclassified" 'bool '("on") "on" T T 'locked "confirmation dialog always required" "M13")
    (list "normalization/uppercase" 'bool '("on" "off") "on" nil nil 'ordinary nil "M08")
    (list "normalization/trim" 'bool '("on" "off") "on" nil nil 'ordinary nil "M08")
    (list "normalization/collapse_whitespace" 'bool '("on" "off") "on" nil nil 'ordinary nil "M08")
    (list "normalization/unify_separators" 'bool '("on" "off") "on" nil nil 'ordinary nil "M08")
    (list "normalization/fullwidth_to_ascii" 'bool '("on" "off") "on" nil nil 'ordinary nil "M08")
    (list "matching/boundary_aware" 'bool '("on" "off") "on" nil nil 'ordinary nil "M08")
    (list "matching/longest_match_first" 'bool '("on" "off") "on" nil nil 'ordinary nil "M08")
    (list "matching/require_unique_counterpart" 'bool '("on") "on" T T 'locked nil "M08")
    (list "matching/allow_ambiguous_autoconvert" 'bool '("off") "off" T T 'locked nil "M09")
    (list "matching/allow_unmatched_autoconvert" 'bool '("off") "off" T T 'locked nil "M09")
    (list "block_definitions/convert_block_definition_text" 'bool '("on" "off") "off" nil nil 'ordinary "on requires explicit per-use user approval; value alone is not permission" "M15")
    (list "block_definitions/require_explicit_approval" 'bool '("on") "on" T T 'locked "approval required every time block-definition text is enabled" "M15")
    (list "attributes/process_individual_attributes" 'bool '("on" "off") "on" nil nil 'ordinary nil "M11")
    (list "attributes/skip_constant_attributes" 'bool '("on" "off") "on" nil nil 'ordinary nil "M11")
    (list "integrity/hash_algorithm" 'enum '("SHA-256") "SHA-256" T T 'locked "verification performed only by M05/M06" "M05")
    (list "integrity/verify_before_read" 'bool '("on" "off") "on" nil nil 'ordinary "production default on; verification not performed by M04" "M05")
    (list "integrity/on_mismatch" 'enum '("abort" "warn") "abort" nil nil 'ordinary "warn is explicit opt-in only; never changes safe defaults" "M05")
    (list "integrity/manifest_file" 'canonfile '("reference_manifest.txt") "reference_manifest.txt" nil nil 'ordinary "must agree with paths/manifest_file and M02-loaded file" "M05")
    (list "reports/write_txt" 'bool '("on" "off") "on" nil nil 'ordinary nil "M16")
    (list "reports/write_csv" 'bool '("on" "off") "on" nil nil 'ordinary nil "M16")
    (list "reports/write_preview_file" 'bool '("on" "off") "on" nil nil 'ordinary nil "M16")
    (list "reports/recovery_journal" 'bool '("on" "off") "off" nil nil 'ordinary "opt-in; never auto-replayed" "M17")
    (list "ui/remember_last_options" 'bool '("on" "off") "on" nil nil 'ordinary nil "M13")
    (list "ui/list_line_width" 'intpos nil "132" nil nil 'ordinary "positive signed 32-bit representation limit only; practical rendering limits belong to M13/M16" "M13")
    (list "safety/undo_group" 'bool '("on" "off") "on" nil nil 'ordinary nil "M15")
    (list "safety/session_backup" 'bool '("on" "off") "on" nil nil 'ordinary nil "M15")
    (list "safety/network_access" 'enum '("disabled") "disabled" T T 'locked "no internet access exists in the application" "M06")
  )
)

;;; Known runtime section names (single source for unknown-section diagnostics).
(defun MC:--runtime-sections ()
  '("meta" "paths" "conversion" "normalization" "matching" "block_definitions"
    "attributes" "integrity" "reports" "ui" "safety")
)

;;; Lexical path validation for runtime path values (side-effect-free).
;;; kind: 'relfile 'reldir 'refpath. Never touches the filesystem.
(defun MC:--rt-path-ok-p (v kind / ok body cpos c nv segs seg n lastc i ch base)
  (if (not (MC:--str-p v))
    nil
    (progn
      (setq ok T body v)
      (cond
        ((eq kind 'refpath)
         (if (= (MC:--trim v) "")
           (setq ok T)
           (progn
             (setq cpos (vl-string-search ":" v 0))
             (if (vl-string-search "*" v 0) (setq ok nil))
             (if (vl-string-search "?" v 0) (setq ok nil))
             (if (vl-string-search "|" v 0) (setq ok nil))
             (if cpos
               (progn
                 (setq c (ascii (MC:--lower (substr v 1 1))))
                 (if (or (/= cpos 1) (< c 97) (> c 122)) (setq ok nil))
                 (if (< (strlen v) 4)
                   (setq ok nil)
                   (progn
                     (if (not (or (= (substr v 3 1) "\\") (= (substr v 3 1) "/")))
                       (setq ok nil))
                     (setq body (substr v 4)))))
               (progn
                 (if (or (= (substr v 1 1) "\\") (= (substr v 1 1) "/"))
                   (setq ok nil)))))))
        (T
         (if (not (MC:--relfile-ok-p v nil))
           (setq ok nil))))
      (if (and (eq kind 'refpath) (/= (MC:--trim v) "") ok)
        (if (and body (/= body ""))
          (if (not (MC:--relfile-ok-p body nil)) (setq ok nil))
          (setq ok nil)))
      (if (and ok (= body "") (not (eq kind 'refpath)))
        (setq ok nil))
      (if (and ok (or (not (eq kind 'refpath)) (/= (MC:--trim v) "")))
        (progn
          (setq nv (vl-string-translate "\\" "/" body))
          (setq segs (MC:--split nv "/"))
          (foreach seg segs
            (if ok
              (progn
                (if (or (= seg "") (= seg ".") (= seg "..")) (setq ok nil))
                (if ok
                  (progn
                    (setq n (strlen seg))
                    (setq lastc (ascii (substr seg n 1)))
                    (if (or (= lastc 46) (= lastc 32)) (setq ok nil))
                    (setq base (strcase (car (MC:--split seg "."))))
                    (setq i 0)
                    (while (and ok (< i n))
                      (setq i (1+ i))
                      (setq ch (ascii (substr seg i 1)))
                      (if (or (< ch 32) (= ch 34) (= ch 60) (= ch 62) (= ch 124)
                              (= ch 42) (= ch 63) (= ch 58))
                        (setq ok nil))))))))))
      (if ok T nil)))
)

;;; Type validation for one specification entry. No defaults are applied here.
;;; Boolean values must satisfy both on/off syntax and the specification's
;;; allowed list, so a locked Boolean accepts only its conservative value.
(defun MC:--rt-value-valid-p (spec v / typ allowed n)
  (setq typ (cadr spec) allowed (caddr spec))
  (cond
    ((eq typ 'text) (if (MC:--str-p v) T nil))
    ((eq typ 'bool) (if (and (MC:--bool-ok-p v) (member v allowed)) T nil))
    ((eq typ 'enum) (MC:--enum-ok-p v allowed))
    ((eq typ 'canonfile)
     (if (and (MC:--rt-path-ok-p v 'relfile) (equal v (car allowed))) T nil))
    ((eq typ 'relfile) (MC:--rt-path-ok-p v 'relfile))
    ((eq typ 'reldir) (MC:--rt-path-ok-p v 'reldir))
    ((eq typ 'refpath) (MC:--rt-path-ok-p v 'refpath))
    ((eq typ 'intpos)
     (setq n (MC:--int-value v))
     (if n (if (> n 0) T nil) nil))
    (T nil))
)

;;; Pure runtime settings resolution (M04-B ordinary layer + M04-C locked /
;;; direction / explicit confirmation policies; standalone, no session use).
;;; Input: parsed M02 runtime config alist (not mutated).
;;; Output: alist with status, ordinary_status, errors, warnings, settings,
;;; unresolved, request/authorization states and conservative readiness flags.
(defun MC:--resolve-settings (rt-cfg / spec rspec secs errs warns entries unresolved pending
                                        known s nm kv e k sp typ def policy
                                        sec-nm sec-obj present v ok diag eff src st
                                        entry idx m1 m2 inc-req blk-req ent2)
  (setq errs nil warns nil entries nil unresolved nil pending nil)
  (setq rspec (assoc 'runtime (MC:--config-file-specs)))
  (if (not (MC:--raw-payload-ok-p rt-cfg rspec))
    (list (cons 'status "not_run")
          (cons 'ordinary_status "not_run")
          (cons 'errors nil)
          (cons 'warnings nil)
          (cons 'settings nil)
          (cons 'unresolved nil)
          (cons 'policy_pending nil)
          (cons 'include_unclassified_requested nil)
          (cons 'include_unclassified_confirmation_required nil)
          (cons 'include_unclassified_authorized nil)
          (cons 'block_definition_modification_requested nil)
          (cons 'block_definition_approval_required nil)
          (cons 'block_definition_modification_authorized nil)
          (cons 'reference_processing_allowed nil)
          (cons 'reference_data_ready nil)
          (cons 'integrity_verified nil)
          (cons 'conversion_ready nil)
          (cons 'note "runtime validation not run (raw prerequisites not satisfied); session aggregate not invoked"))
    (progn
      (setq spec (MC:--runtime-defaults))
      (setq secs (cdr (assoc 'sections rt-cfg)))
      (setq known (MC:--runtime-sections))
      (foreach s secs
        (setq nm (cdr (assoc 'name s)))
        (if (not (member nm known))
          (setq warns (cons (strcat "runtime_settings: unknown section [" nm "] ignored") warns)))
        (if (member nm known)
          (foreach e (cdr (assoc 'kv s))
            (setq k (strcat nm "/" (car e)))
            (if (null (assoc k spec))
              (setq warns (cons (strcat "runtime_settings: unknown key '" k "' ignored") warns))))))
      (foreach sp spec
        (setq k (car sp))
        (setq idx (vl-string-search "/" k 0))
        (setq sec-nm (substr k 1 idx))
        (setq typ (cadr sp))
        (setq def (cadddr sp))
        (setq policy (nth 6 sp))
        (setq sec-obj (MC:--sect-find secs sec-nm))
        (setq present (MC:--sect-has-p sec-obj (substr k (+ 2 idx))))
        (setq v (MC:--sect-val sec-obj (substr k (+ 2 idx))))
        (setq ok (if present (MC:--rt-value-valid-p sp v) nil))
        (setq diag nil eff nil src "unresolved" st "ok")
        (cond
          ((eq policy 'meta)
           (cond
             ((not present)
              (if (nth 4 sp)
                (progn
                  (setq st "error" src "unresolved"
                        diag (list (strcat "runtime_settings: missing required metadata '" k "'")))
                  (setq errs (cons (car diag) errs)))
                (setq eff def src "default" st "ok")))
             (ok
              (setq eff v src "configured" st "ok"))
             (T
              (setq st "error" src "unresolved"
                    diag (list (strcat "runtime_settings: invalid required metadata '" k "'")))
              (setq errs (cons (car diag) errs)))))
          ((eq policy 'locked)
           (cond
             ((not present)
              (setq eff def src "forced_safe" st "error"
                    diag (list (strcat "runtime_settings: missing locked setting '" k "'; conservative value retained")))
              (setq errs (cons (car diag) errs)))
             (ok
              (setq eff v src "configured" st "ok"))
             (T
              (setq eff def src "forced_safe" st "error"
                    diag (list (strcat "runtime_settings: locked setting '" k "' unsafe/invalid override rejected (configured value '" (if v v "") "'); conservative value retained")))
              (setq errs (cons (car diag) errs)))))
          ((eq policy 'direction)
           (cond
             ((not present)
              (setq eff nil src "unresolved" st "unresolved"
                    diag (list (strcat "runtime_settings: conversion direction '" k "' is missing; unresolved until an explicit valid selection or correction")))
              (setq unresolved (cons k unresolved)))
             (ok
              (setq eff v src "configured" st "ok"))
             (T
              (setq eff nil src "unresolved" st "unresolved"
                    diag (list (strcat "runtime_settings: conversion direction '" k "' is empty or invalid; unresolved until an explicit valid selection or correction")))
              (setq unresolved (cons k unresolved)))))
          (T
           (cond
             ((not present)
              (setq eff def src "default" st "ok"))
             (ok
              (setq eff v src "configured" st "ok"))
             ((eq typ 'canonfile)
              (setq eff def src "forced_canonical" st "error"
                    diag (list (strcat "runtime_settings: noncanonical configuration filename rejected for '" k "'; canonical file preserved, no alternative file access authorized")))
              (setq errs (cons (car diag) errs)))
             (T
              (setq eff def src "default" st "warning"
                    diag (list (strcat "runtime_settings: invalid value for '" k "'; approved default used")))
              (setq warns (cons (car diag) warns))))))
        (setq entries (cons (list (cons 'key k)
                                  (cons 'section sec-nm)
                                  (cons 'name (substr k (+ 2 idx)))
                                  (cons 'configured (if present v nil))
                                  (cons 'value eff)
                                  (cons 'source src)
                                  (cons 'status st)
                                  (cons 'locked (nth 5 sp))
                                  (cons 'policy policy)
                                  (cons 'required (nth 4 sp))
                                  (cons 'explicit (nth 7 sp))
                                  (cons 'diagnostics diag))
                          entries)))
      ;; Duplicate manifest preference consistency (paths vs integrity).
      (setq m1 (MC:--sect-val (MC:--sect-find secs "paths") "manifest_file"))
      (setq m2 (MC:--sect-val (MC:--sect-find secs "integrity") "manifest_file"))
      (if (and m1 m2 (/= m1 m2))
        (setq errs (cons "runtime_settings: paths/manifest_file and integrity/manifest_file disagree; canonical manifest file preserved" errs)))
      ;; Operation-specific confirmation/approval requests are only requests.
      ;; No configuration value supplies actual user authorization.
      (setq inc-req nil blk-req nil)
      (foreach ent2 entries
        (if (= (cdr (assoc 'key ent2)) "conversion/include_unclassified")
          (if (= (cdr (assoc 'value ent2)) "on") (setq inc-req T)))
        (if (= (cdr (assoc 'key ent2)) "block_definitions/convert_block_definition_text")
          (if (= (cdr (assoc 'value ent2)) "on") (setq blk-req T))))
      (list (cons 'status (cond (errs "error")
                                ((if unresolved T nil) "unresolved")
                                (T "ok")))
            (cons 'ordinary_status (if errs "error" "ok"))
            (cons 'errors (reverse errs))
            (cons 'warnings (reverse warns))
            (cons 'settings (reverse entries))
            (cons 'unresolved (reverse unresolved))
            (cons 'policy_pending nil)
            (cons 'include_unclassified_requested (if inc-req T nil))
            (cons 'include_unclassified_confirmation_required (if inc-req T nil))
            (cons 'include_unclassified_authorized nil)
            (cons 'block_definition_modification_requested (if blk-req T nil))
            (cons 'block_definition_approval_required (if blk-req T nil))
            (cons 'block_definition_modification_authorized nil)
            (cons 'reference_processing_allowed nil)
            (cons 'reference_data_ready nil)
            (cons 'integrity_verified nil)
            (cons 'conversion_ready nil)
            (cons 'note "pure standalone runtime validation integrated by the session-validation aggregate; session semantic readiness and cross-file checks are performed by M04-D aggregate"))))
)

;;; ---------------------------------------------------------------------------
;;; SECTION 3D - M05 in-memory SHA-256 and manifest verification
;;; ---------------------------------------------------------------------------
;;; Computational core for supplied bytes, including bounded synthetic fixtures.

(defun MC:--sha-word (hi lo)
  (list (logand hi 65535) (logand lo 65535))
)

(defun MC:--sha-add2 (a b / lo hi carry)
  (setq lo (+ (cadr a) (cadr b)))
  (setq carry (if (>= lo 65536) 1 0))
  (setq lo (logand lo 65535))
  (setq hi (+ (car a) (car b) carry))
  (list (logand hi 65535) lo)
)

(defun MC:--sha-add4 (a b c d)
  (MC:--sha-add2 (MC:--sha-add2 a b) (MC:--sha-add2 c d))
)

(defun MC:--sha-xor (a b)
  (list (logand (boole 6 (car a) (car b)) 65535)
        (logand (boole 6 (cadr a) (cadr b)) 65535))
)

(defun MC:--sha-and (a b)
  (list (logand (car a) (car b)) (logand (cadr a) (cadr b)))
)

(defun MC:--sha-not (a)
  (list (logand (~ (car a)) 65535)
        (logand (~ (cadr a)) 65535))
)

(defun MC:--sha-shr (a n)
  (cond
    ((= n 0) a)
    ((< n 16)
     (list (logand (lsh (car a) (- n)) 65535)
           (logand (logior (lsh (cadr a) (- n))
                          (lsh (logand (car a) (1- (lsh 1 n))) (- 16 n))) 65535)))
    ((= n 16) (list 0 (car a)))
    (T (list 0 (logand (lsh (car a) (- (+ n -16))) 65535))))
)

(defun MC:--sha-shl (a n)
  (cond
    ((= n 0) a)
    ((< n 16)
     (list (logand (logior (lsh (car a) n)
                          (lsh (cadr a) (- (+ 16 (- n))))) 65535)
           (logand (lsh (cadr a) n) 65535)))
    ((= n 16) (list (cadr a) 0))
    (T (list (logand (lsh (cadr a) (- n 16)) 65535) 0)))
)

(defun MC:--sha-rotr (a n)
  (MC:--sha-xor (MC:--sha-shr a n) (MC:--sha-shl a (- 32 n)))
)

(defun MC:--sha-ch (x y z)
  (MC:--sha-xor (MC:--sha-and x y) (MC:--sha-and (MC:--sha-not x) z))
)

(defun MC:--sha-maj (x y z)
  (MC:--sha-xor (MC:--sha-xor (MC:--sha-and x y) (MC:--sha-and x z))
                (MC:--sha-and y z))
)

(defun MC:--sha-big0 (x)
  (MC:--sha-xor (MC:--sha-xor (MC:--sha-rotr x 2) (MC:--sha-rotr x 13))
                (MC:--sha-rotr x 22))
)

(defun MC:--sha-big1 (x)
  (MC:--sha-xor (MC:--sha-xor (MC:--sha-rotr x 6) (MC:--sha-rotr x 11))
                (MC:--sha-rotr x 25))
)

(defun MC:--sha-small0 (x)
  (MC:--sha-xor (MC:--sha-xor (MC:--sha-rotr x 7) (MC:--sha-rotr x 18))
                (MC:--sha-shr x 3))
)

(defun MC:--sha-small1 (x)
  (MC:--sha-xor (MC:--sha-xor (MC:--sha-rotr x 17) (MC:--sha-rotr x 19))
                (MC:--sha-shr x 10))
)

(defun MC:--sha-constants ()
  (list
    (list 17034 12184) (list 28983 17553) (list 46528 64463) (list 59829 56229)
    (list 14678 49755) (list 23025 4593) (list 37439 33444) (list 43804 24277)
    (list 55303 43672) (list 4739 23297) (list 9265 34238) (list 21772 32195)
    (list 29374 23924) (list 32990 45566) (list 39900 1703) (list 49563 61812)
    (list 58523 27073) (list 61374 18310) (list 4033 40390) (list 9228 41420)
    (list 11753 11375) (list 19060 33962) (list 23728 43484) (list 30457 35034)
    (list 38974 20818) (list 43057 50797) (list 45059 10184) (list 48985 32711)
    (list 50912 3059) (list 54695 37191) (list 1738 25425) (list 5161 10599)
    (list 10167 2693) (list 11803 8504) (list 19756 28156) (list 21304 3347)
    (list 25866 29524) (list 30314 2747) (list 33218 51502) (list 37490 11397)
    (list 41663 59553) (list 43034 26187) (list 49739 35696) (list 51052 20899)
    (list 53650 59417) (list 54937 1572) (list 62478 13701) (list 4202 41072)
    (list 6564 49430) (list 7735 27656) (list 10056 30540) (list 13488 48309)
    (list 14620 3251) (list 20184 43594) (list 23452 51791) (list 26670 28659)
    (list 29839 33518) (list 30885 25455) (list 33992 30740) (list 36039 520)
    (list 37054 65530) (list 42064 27883) (list 48889 41975) (list 50801 30962))
)

(defun MC:--sha-initial ()
  (list (list 27145 58983) (list 47975 44677) (list 15470 62322) (list 42319 62778)
        (list 20750 21119) (list 39685 26764) (list 8067 55723) (list 23520 52505))
)

(defun MC:--sha-hex-digit (n)
  (substr "0123456789abcdef" (1+ n) 1)
)

(defun MC:--sha-hex16 (n)
  (strcat (MC:--sha-hex-digit (fix (/ n 4096)))
          (MC:--sha-hex-digit (rem (fix (/ n 256)) 16))
          (MC:--sha-hex-digit (rem (fix (/ n 16)) 16))
          (MC:--sha-hex-digit (rem n 16)))
)

(defun MC:--sha-hex-word (w)
  (strcat (MC:--sha-hex16 (car w)) (MC:--sha-hex16 (cadr w)))
)

(defun MC:--sha-bytes-ok-p (bytes / ok b)
  (setq ok (MC:--proper-list-p bytes))
  (if ok
    (foreach b bytes
      (if (or (not (eq (type b) 'INT)) (< b 0) (> b 255))
        (setq ok nil))))
  ok
)

(defun MC:--sha-length-bytes (n / high remn lowhi lowlo)
  ;; Encode n*8 as a 64-bit big-endian length without forming an overflowing
  ;; signed integer. The accepted AutoLISP list length is bounded explicitly.
  (setq high (fix (/ n 536870912)))
  (setq remn (rem n 536870912))
  (setq lowhi (fix (/ remn 8192)))
  (setq lowlo (* (rem remn 8192) 8))
  (list 0 0 (fix (/ high 256)) (rem high 256)
        (fix (/ lowhi 256)) (rem lowhi 256)
        (fix (/ lowlo 256)) (rem lowlo 256))
)

(defun MC:--sha-word-from-bytes (bytes pos)
  (list (+ (* 256 (nth pos bytes)) (nth (1+ pos) bytes))
        (+ (* 256 (nth (+ pos 2) bytes)) (nth (+ pos 3) bytes)))
)

(defun MC:--sha-compute (bytes / n padded zeros i j k w h a b c d e f g hh t1 t2
                                  ks nh)
  (setq n (length bytes))
  (if (> n 2147483647)
    (list (cons 'status "error")
          (cons 'error "byte sequence is too large for the AutoLISP length contract"))
    (progn
      (setq zeros (rem (- 119 (rem n 64)) 64))
      (setq padded (append bytes (list 128)))
      (repeat zeros (setq padded (append padded (list 0))))
      (setq padded (append padded (MC:--sha-length-bytes n)))
      (setq h (MC:--sha-initial))
      (setq ks (MC:--sha-constants))
      (setq i 0)
      (while (< i (length padded))
        (setq w nil j 0)
        (while (< j 16)
          (setq w (append w (list (MC:--sha-word-from-bytes padded (+ i (* j 4))))))
          (setq j (1+ j)))
        (setq j 16)
        (while (< j 64)
          (setq w (append w
                    (list (MC:--sha-add4 (MC:--sha-small1 (nth (- j 2) w))
                                         (nth (- j 7) w)
                                         (MC:--sha-small0 (nth (- j 15) w))
                                         (nth (- j 16) w)))))
          (setq j (1+ j)))
        (setq a (nth 0 h) b (nth 1 h) c (nth 2 h) d (nth 3 h)
              e (nth 4 h) f (nth 5 h) g (nth 6 h) hh (nth 7 h))
        (setq j 0)
        (while (< j 64)
          (setq t1 (MC:--sha-add4 hh (MC:--sha-big1 e) (MC:--sha-ch e f g)
                                  (MC:--sha-add2 (nth j ks) (nth j w))))
          (setq t2 (MC:--sha-add2 (MC:--sha-big0 a) (MC:--sha-maj a b c)))
          (setq hh g g f f e e (MC:--sha-add2 d t1) d c c b b a a
                (MC:--sha-add2 t1 t2))
          (setq j (1+ j)))
        (setq h (list (MC:--sha-add2 (nth 0 h) a)
                      (MC:--sha-add2 (nth 1 h) b)
                      (MC:--sha-add2 (nth 2 h) c)
                      (MC:--sha-add2 (nth 3 h) d)
                      (MC:--sha-add2 (nth 4 h) e)
                      (MC:--sha-add2 (nth 5 h) f)
                      (MC:--sha-add2 (nth 6 h) g)
                      (MC:--sha-add2 (nth 7 h) hh)))
        (setq i (+ i 64)))
      (list (cons 'status "ok")
            (cons 'digest (apply 'strcat (mapcar 'MC:--sha-hex-word h))))))
)

(defun MC:--sha256-bytes (bytes / r)
  (if (not (MC:--sha-bytes-ok-p bytes))
    (list (cons 'status "error")
          (cons 'error "expected a proper list of integer byte values 0..255"))
    (progn
      (setq r (vl-catch-all-apply 'MC:--sha-compute (list bytes)))
      (if (vl-catch-all-error-p r)
        (list (cons 'status "error")
              (cons 'error (vl-catch-all-error-message r)))
        r)))
)

;;; Public in-memory computational entry point. It never bootstraps a session,
;;; opens a file or grants any operational authorization.
(defun MC:sha256-bytes (bytes)
  (MC:--sha256-bytes bytes)
)

(defun MC:--sha-range (n / out i)
  (setq out nil i 0)
  (while (< i n) (setq out (cons (rem i 256) out) i (1+ i)))
  (reverse out)
)

(defun MC:sha256-self-test ( / tests invalid results failures test-case bytes r actual expected)
  (setq tests
    (list
      (list "empty" nil "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855")
      (list "abc" '(97 98 99) "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad")
      (list "standard-56" '(97 98 99 100 98 99 100 101 99 100 101 102 100 101 102 103 101 102 103 104 102 103 104 105 103 104 105 106 104 105 106 107 105 106 107 108 106 107 108 109 107 108 109 110 108 109 110 111 109 110 111 112 110 111 112 113) "248d6a61d20638b8e5c026930c3e6039a33ce45964ff2167f6ecedd419db06c1")
      (list "binary-00-80-ff" '(0 128 255) "5240672d7b51756b829ad0ef8d9468b7a078afa2f410484fd3892dab47becb72")
      (list "bytes-64" (MC:--sha-range 64) "fdeab9acf3710362bd2658cdc9a29e8f9c757fcf9811603a8c447cd1d9151108")
      (list "multi-200" (MC:--sha-range 200) "1901da1c9f699b48f6b2636e65cbf73abf99d0441ef67f5c540a42f7051dec6f")))
  (setq tests
    (append tests
      (list
        (list "boundary-55" (MC:--sha-range 55) "463eb28e72f82e0a96c0a4cc53690c571281131f672aa229e0d45ae59b598b59")
        (list "boundary-56" (MC:--sha-range 56) "da2ae4d6b36748f2a318f23e7ab1dfdf45acdc9d049bd80e59de82a60895f562")
        (list "boundary-63" (MC:--sha-range 63) "29af2686fd53374a36b0846694cc342177e428d1647515f078784d69cdb9e488")
        (list "boundary-65" (MC:--sha-range 65) "4bfd2c8b6f1eec7a2afeb48b934ee4b2694182027e6d0fc075074f2fabb31781")
        (list "boundary-127" (MC:--sha-range 127) "92ca0fa6651ee2f97b884b7246a562fa71250fedefe5ebf270d31c546bfea976")
        (list "boundary-128" (MC:--sha-range 128) "471fb943aa23c511f6f72f8d1652d9c880cfa392ad80503120547703e56a2be5"))))
  (setq results nil failures nil)
  (foreach test-case tests
    (setq bytes (cadr test-case) expected (caddr test-case) r (MC:--sha256-bytes bytes)
          actual (if (= (cdr (assoc 'status r)) "ok") (cdr (assoc 'digest r)) nil))
    (setq results (cons (list (cons 'id (car test-case)) (cons 'expected expected)
                              (cons 'actual actual)
                              (cons 'pass (if (equal actual expected) T nil))
                              (cons 'diagnostic (if actual nil (cdr (assoc 'error r))))) results))
    (if (not (equal actual expected)) (setq failures (cons (car test-case) failures))))
  (setq invalid (list (list "reject-negative" (list -1))
                      (list "reject-above-255" (list 256))
                      (list "reject-real" (list 1.0))
                      (list "reject-improper-list" (cons 1 2))))
  (foreach test-case invalid
    (setq r (MC:--sha256-bytes (cadr test-case)) actual (cdr (assoc 'status r)))
    (setq results (cons (list (cons 'id (car test-case)) (cons 'expected "error")
                              (cons 'actual actual)
                              (cons 'pass (if (equal actual "error") T nil))
                              (cons 'diagnostic (cdr (assoc 'error r)))) results))
    (if (not (equal actual "error")) (setq failures (cons (car test-case) failures))))
  (list (cons 'status (if failures "error" "ok"))
        (cons 'tests (reverse results))
        (cons 'errors (reverse failures))
        (cons 'note "in-memory computational self-test only; no operational integrity authorization"))
)

;;; M05 result contract. Operational integrity is never true in this batch.
(defun MC:--integrity-not-run ()
  (list (cons 'status "not_run") (cons 'hash_algorithm "SHA-256")
        (cons 'verification_provenance nil) (cons 'expected_entries nil)
        (cons 'verified_entry_count 0) (cons 'failed_entry_count 0)
        (cons 'entries nil) (cons 'errors nil) (cons 'warnings nil)
        (cons 'integrity_verified nil) (cons 'reference_processing_allowed nil)
        (cons 'reference_data_ready nil) (cons 'conversion_ready nil))
)

(defun MC:--integrity-result (status provenance expected entries verified failed errors warnings)
  (list (cons 'status status) (cons 'hash_algorithm "SHA-256")
        (cons 'verification_provenance provenance) (cons 'expected_entries expected)
        (cons 'verified_entry_count verified) (cons 'failed_entry_count failed)
        (cons 'entries entries) (cons 'errors errors) (cons 'warnings warnings)
        (cons 'integrity_verified nil) (cons 'reference_processing_allowed nil)
        (cons 'reference_data_ready nil) (cons 'conversion_ready nil))
)

(defun MC:--integrity-obs-value (obs key)
  (cdr (assoc key obs))
)

(defun MC:--integrity-decimal-normalize (value / s i out)
  (if (not (MC:--str-p value))
    nil
    (progn
      (setq s (MC:--trim value) i 0 out "")
      (if (or (= s "") (not (MC:--digits-p s)))
        nil
        (progn
          (setq i 1)
          (while (and (< i (strlen s)) (= (substr s i 1) "0"))
            (setq i (1+ i)))
          (setq out (substr s i))
          (if (= out "") "0" out)))))
)

(defun MC:--integrity-file-normalize (value)
  (if (and (MC:--str-p value) (MC:--relfile-ok-p value nil))
    (vl-string-translate "/" "\\" (MC:--lower (MC:--trim value)))
    nil)
)

(defun MC:--integrity-key (record)
  (strcat (MC:--lower (MC:--trim (cdr (assoc 'source_set_id record)))) "|"
          (MC:--lower (MC:--trim (cdr (assoc 'side record)))) "|"
          (MC:--lower (MC:--trim (cdr (assoc 'material_class record)))) "|"
          (MC:--integrity-file-normalize (cdr (assoc 'file record))))
)

(defun MC:--integrity-identity-ok-p (record allow-placeholder / keys side material file size digest k valid)
  (setq keys '(source_set_id side material_class file size_bytes sha256)
        valid (MC:--session-alist-p record))
  (if valid
    (progn
      (foreach k keys (if (null (assoc k record)) (setq valid nil)))
      (if valid
        (progn
          (setq side (cdr (assoc 'side record)) material (cdr (assoc 'material_class record))
                file (cdr (assoc 'file record)) size (cdr (assoc 'size_bytes record))
                digest (cdr (assoc 'sha256 record)))
          (if (and (MC:--str-p (cdr (assoc 'source_set_id record)))
                   (/= (MC:--trim (cdr (assoc 'source_set_id record))) "")
                   (MC:--str-p side)
                   (member (MC:--lower (MC:--trim side)) '("en" "astm" "asme"))
                   (MC:--str-p material)
                   (member (MC:--lower (MC:--trim material)) '("carbon" "stainless"))
                   (setq file (MC:--integrity-file-normalize file))
                   (>= (strlen file) 5)
                   (equal (strcase (substr file (- (strlen file) 3))) ".DWG")
                   (MC:--integrity-decimal-normalize size)
                   (MC:--str-p digest)
                   (if allow-placeholder
                     (or (MC:--sha256-ok-p digest) (equal digest "-"))
                     (and (/= digest "-") (MC:--sha256-ok-p digest))))
            T
            nil))
        nil))
    nil)
)

(defun MC:--integrity-observation-ok-p (observation / allowed status e valid)
  (setq allowed '(source_set_id side material_class file size_bytes sha256 status)
        valid (MC:--session-alist-p observation))
  (if valid
    (progn
      (foreach e observation
        (if (not (member (car e) allowed)) (setq valid nil)))
      (if (and valid (MC:--integrity-identity-ok-p observation nil)
               (assoc 'status observation)
               (MC:--str-p (cdr (assoc 'status observation))))
        (progn
          (setq status (MC:--lower (MC:--trim (cdr (assoc 'status observation)))))
          (member status '("available" "unavailable")))
        nil))
    nil)
)

(defun MC:--integrity-record-set (expected observations provenance / entries errors warnings verified failed
                                  e o matches valid-observations expected-keys observation-keys
                                  sid side material file digest size actual-digest actual-size st diag
                                  size-norm actual-size-norm)
  (setq entries nil errors nil warnings nil verified 0 failed 0 valid-observations nil expected-keys nil)
  (if (not (MC:--proper-list-p expected))
    (setq errors (list "expected manifest records must be a proper list"))
    (foreach e expected
      (if (not (MC:--integrity-identity-ok-p e T))
        (setq errors (cons "manifest expected record is malformed" errors))
        (if (member (MC:--integrity-key e) expected-keys)
          (setq errors (cons (strcat "duplicate expected manifest identity: " (MC:--integrity-key e)) errors))
          (setq expected-keys (cons (MC:--integrity-key e) expected-keys))))))
  (if (not (MC:--proper-list-p observations))
    (setq errors (cons "observations must be a proper list" errors))
    (foreach o observations
      (if (not (MC:--integrity-observation-ok-p o))
        (setq errors (cons "observation is malformed or contains an invalid field" errors))
        (progn
          (setq observation-keys (MC:--integrity-key o))
          (if (member observation-keys (mapcar 'MC:--integrity-key valid-observations))
            (setq errors (cons (strcat "duplicate observation key: " observation-keys) errors))
            (setq valid-observations (cons o valid-observations)))))))
  (setq valid-observations (reverse valid-observations))
  (if (and (null errors) (MC:--proper-list-p expected))
    (foreach e expected
      (setq sid (cdr (assoc 'source_set_id e)) side (cdr (assoc 'side e))
            material (cdr (assoc 'material_class e)) file (cdr (assoc 'file e))
            digest (cdr (assoc 'sha256 e)) size (cdr (assoc 'size_bytes e))
            actual-digest nil actual-size nil size-norm nil actual-size-norm nil
            matches nil st "verified" diag nil)
      (setq size-norm (MC:--integrity-decimal-normalize size))
      (foreach o valid-observations
        (if (equal (MC:--integrity-key e) (MC:--integrity-key o))
          (setq matches (cons o matches))))
      (cond
        ((or (not (MC:--integrity-identity-ok-p e T)) (equal digest "-"))
         (setq st "invalid" diag "manifest identity, size or digest is invalid"))
        ((> (length matches) 1)
         (setq st "invalid" diag "ambiguous supplied observations for manifest entry"))
        ((null matches)
         (setq st "missing" diag "no supplied observation for manifest entry"))
        (T
         (setq o (car matches)
               actual-digest (cdr (assoc 'sha256 o))
               actual-size (cdr (assoc 'size_bytes o))
               actual-size-norm (MC:--integrity-decimal-normalize actual-size))
         (cond
           ((equal (MC:--lower (MC:--trim (cdr (assoc 'status o)))) "unavailable")
            (setq st "unavailable" diag "supplied observation reports unavailable"))
           ((not (MC:--integrity-observation-ok-p o))
            (setq st "invalid" diag "supplied observation is invalid"))
           ((or (null size-norm) (null actual-size-norm))
            (setq st "invalid" diag "file size must be a decimal string"))
           ((not (equal actual-size-norm size-norm))
            (setq st "mismatched" diag "actual file size does not match manifest"))
           ((not (equal actual-digest digest))
            (setq st "mismatched" diag "actual SHA-256 digest does not match manifest")))))
      (if (equal st "verified") (setq verified (1+ verified)) (setq failed (1+ failed)))
      (setq entries (cons (list (cons 'source_set_id sid) (cons 'file file)
                                (cons 'side side) (cons 'material_class material)
                                (cons 'status st) (cons 'expected_sha256 digest)
                                (cons 'actual_sha256 actual-digest)
                                (cons 'expected_size_bytes size-norm)
                                (cons 'actual_size_bytes actual-size-norm)
                                (cons 'diagnostic diag)) entries))
      (if diag (setq errors (cons (strcat file ": " diag) errors)))))
  (foreach o valid-observations
    (if (not (member (MC:--integrity-key o) expected-keys))
      (progn
        (setq failed (1+ failed))
        (setq errors (cons (strcat "unexpected observation: " (MC:--integrity-key o)) errors)))))
  (setq entries (reverse entries) errors (reverse errors))
  (MC:--integrity-result
    (cond ((and (null expected) (null observations)) "not_run")
          ((null errors) "synthetic_test_passed")
          (T "failed"))
    provenance expected entries verified failed errors warnings)
)

(defun MC:--integrity-expected-from-session (sess / cfg sec out r fields)
  (setq cfg (cdr (assoc 'manifest (cdr (assoc 'config sess)))) out nil)
  (setq sec (if cfg (MC:--sect-find (cdr (assoc 'sections cfg)) "files") nil))
  (if sec
    (foreach r (cdr (assoc 'records sec))
      (setq fields (car r))
      (setq out (cons (list (cons 'source_set_id (nth 0 fields))
                           (cons 'side (nth 1 fields))
                           (cons 'material_class (nth 2 fields))
                           (cons 'file (nth 3 fields))
                           (cons 'size_bytes (nth 4 fields))
                           (cons 'modified_utc (nth 5 fields))
                           (cons 'sha256 (nth 6 fields))) out))))
  (reverse out)
)

(defun MC:integrity-result ()
  (if MC:*session* (cdr (assoc 'integrity MC:*session*)) (MC:--integrity-not-run))
)

(defun MC:integrity-verified-p ()
  (if (and MC:*session* (cdr (assoc 'integrity MC:*session*))
           (cdr (assoc 'integrity_verified (cdr (assoc 'integrity MC:*session*))))) T nil)
)

(defun MC:integrity-verify-observations (observations / sess v mres pol caught expected result)
  (setq sess MC:*session*)
  (if sess
    (setq MC:*session* (MC:--assoc-set sess 'integrity (MC:--integrity-not-run))))
  (cond
    ((null sess)
     (setq result (MC:--integrity-result "blocked" nil nil nil 0 0
                                         (list "no active session") nil)))
    ((not (and (equal (cdr (assoc 'session_mode sess)) "SYNTHETIC_TEST")
               (equal (cdr (assoc 'init_outcome sess)) "ok")
               (MC:--required-config-ok-p sess)
               (equal (cdr (assoc 'status sess)) "ok")
               (setq v (cdr (assoc 'validation sess)))
               (equal (cdr (assoc 'status v)) "ok")
               (cdr (assoc 'semantic_ready v))
               (setq pol (cdr (assoc 'path_policy sess)))
               (equal (cdr (assoc 'policy pol)) "CONTRACT_B_STANDARD_USER")
               (equal (cdr (assoc 'workspace_status pol)) "validated")))
     (setq result (MC:--integrity-result "blocked" "SYNTHETIC_IN_MEMORY_OBSERVATIONS" nil nil 0 0
                                         (list "successful synthetic initialization, raw readiness, semantic readiness and Contract B workspace validation are required") nil)))
    (T
     (setq mres (cdr (assoc 'manifest v)))
     (if (or (null mres) (not (equal (cdr (assoc 'status mres)) "ok")))
       (setq result (MC:--integrity-result "blocked" "SYNTHETIC_IN_MEMORY_OBSERVATIONS" nil nil 0 0
                                           (list "M03 manifest validation is not successful") nil))
       (progn
         (setq caught (vl-catch-all-apply 'MC:--integrity-expected-from-session (list sess)))
         (if (vl-catch-all-error-p caught)
           (setq result (MC:--integrity-result "failed" "SYNTHETIC_IN_MEMORY_OBSERVATIONS" nil nil 0 0
                                               (list (strcat "M05 expected-record extraction failed: " (vl-catch-all-error-message caught))) nil))
           (progn
             (setq expected caught)
             (setq caught (vl-catch-all-apply 'MC:--integrity-record-set
                                              (list expected observations "SYNTHETIC_IN_MEMORY_OBSERVATIONS")))
             (if (vl-catch-all-error-p caught)
               (setq result (MC:--integrity-result "failed" "SYNTHETIC_IN_MEMORY_OBSERVATIONS"
                                                   expected nil 0 0
                                                   (list (strcat "M05 observation verification failed: " (vl-catch-all-error-message caught))) nil))
                (setq result caught))))))))
  (if sess (setq MC:*session* (MC:--assoc-set MC:*session* 'integrity result)))
  result
)

(defun MC:integrity-report ( / r lines e)
  (setq r (MC:integrity-result))
  (setq lines (list (strcat "M05 integrity status : " (cdr (assoc 'status r)))
                    (strcat "Provenance : " (if (cdr (assoc 'verification_provenance r))
                                                (cdr (assoc 'verification_provenance r)) "none"))
                    (strcat "Verified entries : " (itoa (cdr (assoc 'verified_entry_count r))))
                    (strcat "Failed entries : " (itoa (cdr (assoc 'failed_entry_count r))))
                    "Operational integrity_verified : no"
                    "Reference processing allowed : no"))
  (foreach e (cdr (assoc 'errors r)) (setq lines (append lines (list (strcat "error: " e)))))
  lines
)

(defun MC:integrity-self-test ( / expected positive negative good bad cases errors result)
  (setq expected
    (list (list (cons 'source_set_id "TEST-SET") (cons 'side "EN")
                (cons 'material_class "carbon") (cons 'file "TEST\\REFERENCE.DWG")
                (cons 'size_bytes "0003") (cons 'modified_utc "2026-01-01T00:00:00Z")
                (cons 'sha256 "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"))))
  (setq positive
    (list (list (cons 'source_set_id "TEST-SET") (cons 'side "en")
                (cons 'material_class "carbon") (cons 'file "test/reference.dwg")
                (cons 'size_bytes "3")
                (cons 'sha256 "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad")
                (cons 'status "available"))))
  (setq negative
    (list (list (cons 'source_set_id "TEST-SET") (cons 'side "EN")
                (cons 'material_class "carbon") (cons 'file "TEST\\REFERENCE.DWG")
                (cons 'size_bytes "3")
                (cons 'sha256 "0000000000000000000000000000000000000000000000000000000000000000")
                (cons 'status "available"))))
  (setq good (MC:--integrity-record-set expected positive "SYNTHETIC_IN_MEMORY_SELF_TEST"))
  (setq bad (MC:--integrity-record-set expected negative "SYNTHETIC_IN_MEMORY_SELF_TEST"))
  (setq errors nil)
  (if (or (not (equal (cdr (assoc 'status good)) "synthetic_test_passed"))
          (/= (cdr (assoc 'verified_entry_count good)) 1)
          (/= (cdr (assoc 'failed_entry_count good)) 0)
          (cdr (assoc 'integrity_verified good))
          (cdr (assoc 'reference_processing_allowed good)))
    (setq errors (cons "positive verification case failed" errors)))
  (if (or (not (equal (cdr (assoc 'status bad)) "failed"))
          (/= (cdr (assoc 'verified_entry_count bad)) 0)
          (/= (cdr (assoc 'failed_entry_count bad)) 1)
          (null (cdr (assoc 'errors bad)))
          (cdr (assoc 'integrity_verified bad))
          (cdr (assoc 'reference_processing_allowed bad)))
    (setq errors (cons "negative verification case failed" errors)))
  (setq cases (list (list (cons 'id "matching") (cons 'result good))
                    (list (cons 'id "tampered_digest") (cons 'result bad))))
  (setq result (list (cons 'status (if errors "error" "ok"))
                     (cons 'cases cases) (cons 'errors (reverse errors))
                     (cons 'integrity_verified nil)
                     (cons 'reference_processing_allowed nil)
                     (cons 'reference_data_ready nil)
                     (cons 'conversion_ready nil)
                     (cons 'note "in-memory computational self-test only; no operational integrity authorization")))
  result
)

;;; Batch 2. Only the closed fixture set below may reach LoadFromFile.
;;; Size and Contract B checks cannot rule out replacement between check
;;; and load, drive substitution, sync or aliases. No physical locality proof.
(defun MC:--binary-fixtures ()
  '(
    ("empty.bin" 0 "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855")
    ("abc.bin" 3 "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad")
    ("binary.bin" 3 "5240672d7b51756b829ad0ef8d9468b7a078afa2f410484fd3892dab47becb72")
    ("boundary56.bin" 56 "da2ae4d6b36748f2a318f23e7ab1dfdf45acdc9d049bd80e59de82a60895f562")
    ("boundary64.bin" 64 "fdeab9acf3710362bd2658cdc9a29e8f9c757fcf9811603a8c447cd1d9151108")
    ("multiblock.bin" 200 "1901da1c9f699b48f6b2636e65cbf73abf99d0441ef67f5c540a42f7051dec6f")
    ("oversized.bin" 4097 "b587fa297299ce9c602e58292b51379402bf7b1074f6b18679c2fb871c917ca8")
  )
)

(defun MC:--binary-ready-p (sess / v)
  (and sess (equal (cdr (assoc 'session_mode sess)) "SYNTHETIC_TEST")
       (equal (cdr (assoc 'init_outcome sess)) "ok")
       (equal (cdr (assoc 'status sess)) "ok")
       (MC:--required-config-ok-p sess)
       (setq v (cdr (assoc 'validation sess)))
       (equal (cdr (assoc 'status v)) "ok")
       (eq (cdr (assoc 'semantic_ready v)) T))
)

(defun MC:--binary-result (status size digest msg)
  (list (cons 'status status) (cons 'size_bytes size) (cons 'digest digest)
        (cons 'errors (if msg (list msg) nil))
        (cons 'integrity_verified nil) (cons 'reference_processing_allowed nil)
        (cons 'reference_data_ready nil) (cons 'conversion_ready nil))
)

;;; Resolve from the active session even for internal calls. Never accept a path.
(defun MC:--binary-path (name / sess root)
  (setq sess MC:*session*)
  (if (and (MC:--str-p name) (assoc name (MC:--binary-fixtures))
           (MC:--binary-ready-p sess)
           (setq root (MC:--path-norm (cdr (assoc 'synthetic_data (cdr (assoc 'paths sess))))))
           (equal root (MC:--path-norm (MC:--path-join (cdr (assoc 'root sess)) "Tests\\Synthetic_Data"))))
    (strcat root "\\integrity_fixtures\\" name))
)

(defun MC:--binary-read (stream name / path size)
  (vlax-put-property stream 'Type 1)
  (vlax-invoke stream 'Open)
  (setq path (MC:--binary-path name))
  (cond
    ((not (and path (setq size (MC:--workspace-authorized-p MC:*session* path 'binary-size))))
     (MC:--binary-result "blocked" nil nil "Fixture missing, metadata unavailable or Contract B denied access"))
    ((> size 4096)
     (MC:--binary-result "oversized" size nil "Fixture exceeds 4096 bytes before load"))
    (T
     (setq size (fix size))
     (vlax-invoke-method stream 'LoadFromFile path)
     (MC:--stream-hash stream size)))
)

;;; Shared only after an authorized, size-bounded LoadFromFile.
(defun MC:--stream-hash (stream size / loaded data bytes hash)
  (setq loaded (vlax-get-property stream 'Size))
  (if (eq (type loaded) 'VARIANT)
    (setq loaded (vl-catch-all-apply 'vlax-variant-value (list loaded))))
  (cond
    ((or (not (numberp loaded)) (/= loaded size))
     (MC:--binary-result "error" size nil "Stream size changed during load"))
    (T
     (if (> size 0)
       (progn
         (setq data (vlax-invoke-method stream 'Read size))
         (if (eq (type data) 'VARIANT) (setq data (vlax-variant-value data)))
         (if (and (eq (type data) 'SAFEARRAY)
                  ;; COM VT_UI1 (17) is an unsigned byte.
                  (= (vlax-safearray-type data) 17)
                  (= (vlax-safearray-get-dim data) 1))
           (setq bytes (vlax-safearray->list data)))))
     (if (and (MC:--sha-bytes-ok-p bytes) (= (length bytes) size))
       (progn
         (setq hash (MC:sha256-bytes bytes))
         (MC:--binary-result (cdr (assoc 'status hash)) size
                            (cdr (assoc 'digest hash)) (cdr (assoc 'error hash))))
       (MC:--binary-result "error" size nil "Invalid byte array or read count"))))
)

(defun MC:--binary-run (name / path stream result)
  (setq path (MC:--binary-path name))
  (if (not (and path (MC:--workspace-authorized-p MC:*session* path 'binary-size)))
    (MC:--binary-result "blocked" nil nil "Invalid session, filename, missing fixture or Contract B denial")
    (progn
      (setq stream (vlax-create-object "ADODB.Stream"))
      (setq result (vl-catch-all-apply 'MC:--binary-read (list stream name)))
      (MC:--stream-finish stream result nil)))
)

(defun MC:--stream-finish (stream result dbx / state closed released cleanup-error)
  (setq state (vl-catch-all-apply 'vlax-get-property (list stream 'State)))
  (if (eq (type state) 'VARIANT)
    (setq state (vl-catch-all-apply 'vlax-variant-value (list state))))
  ;; Only close when the adStateOpen bit is set. Always attempt release.
  (if (and (eq (type state) 'INT) (= 1 (logand state 1)))
    (setq closed (vl-catch-all-apply 'vlax-invoke-method (list stream 'Close))))
  (setq released (vl-catch-all-apply 'vlax-release-object (list stream)))
  (setq cleanup-error
    (cond
      ((not (and (eq (type state) 'INT) (or (= state 0) (= 1 (logand state 1)))))
       "ADODB.Stream state could not be confirmed")
      ((vl-catch-all-error-p closed) "ADODB.Stream close failed")
      ((or (vl-catch-all-error-p released) (and dbx (not (equal released 0))))
       "ADODB.Stream release failed")))
  ;; The public wrapper reports the original exception. Keep structured errors first.
  (cond
    ((null cleanup-error) result)
    (dbx
     (MC:--assoc-set (MC:--dbx-result "cleanup_failed" nil) 'errors
       (append (if (vl-catch-all-error-p result)
                 (list (MC:--exception-message "DWG hashing" result))
                 (cdr (assoc 'errors result)))
               (list cleanup-error))))
    ((vl-catch-all-error-p result) result)
    (T
     (MC:--assoc-set
       (MC:--binary-result "error" (cdr (assoc 'size_bytes result)) nil nil)
       'errors (append (cdr (assoc 'errors result)) (list cleanup-error)))))
)

(defun MC:sha256-synthetic-file (name / result)
  (setq result (vl-catch-all-apply 'MC:--binary-run (list name)))
  (if (vl-catch-all-error-p result)
    (MC:--binary-result "error" nil nil (strcat "Fixture hashing failed: " (vl-catch-all-error-message result)))
    result)
)

(defun MC:binary-self-test ( / item result pass cases failures)
  (foreach item (MC:--binary-fixtures)
    (setq result (MC:sha256-synthetic-file (car item)))
    (setq pass
      (and (equal (cdr (assoc 'size_bytes result)) (cadr item))
           (if (> (cadr item) 4096)
             (and (equal (cdr (assoc 'status result)) "oversized") (null (cdr (assoc 'digest result))))
             (and (equal (cdr (assoc 'status result)) "ok")
                  (equal (cdr (assoc 'digest result)) (caddr item))))))
    (if (not pass) (setq failures (cons (car item) failures)))
    (setq cases (cons (list (cons 'file (car item)) (cons 'pass pass)
                            (cons 'result result)) cases)))
  (cons (cons 'tests (reverse cases))
        (MC:--assoc-set (MC:--binary-result (if failures "error" "ok") nil nil nil)
                        'errors (reverse failures)))
)

;;; ---------------------------------------------------------------------------
;;; M06 - disposable synthetic ObjectDBX access. No editor document, extraction,
;;; writes or operational authorization. The synthetic schema and manifest are
;;; independent of the five initialization fixtures. Never learn a digest here.
;;; ---------------------------------------------------------------------------

(defun MC:--dbx-files ()
  '(("Synthetic_EN_Test.dwg" "syn_en_stainless" "EN")
    ("Synthetic_ASTM_Test.dwg" "syn_astm_stainless" "ASTM"))
)

(defun MC:--dbx-root ( / sess root)
  (setq sess MC:*session*)
  (if (and (MC:--binary-ready-p sess)
           (setq root (MC:--path-norm (cdr (assoc 'synthetic_data (cdr (assoc 'paths sess))))))
           (equal root (MC:--path-norm (MC:--path-join (cdr (assoc 'root sess)) "Tests\\Synthetic_Data")))
           (MC:--workspace-authorized-p sess root 'workspace-root))
    root)
)

(defun MC:--dbx-path (name / root dir)
  (if (and (MC:--str-p name) (assoc name (MC:--dbx-files))
           (setq root (MC:--dbx-root))
           (setq dir (strcat root "\\synthetic_reference_dwgs"))
           (MC:--workspace-authorized-p MC:*session* dir 'reference-dir))
    (strcat dir "\\" (MC:--lower name)))
)

(defun MC:--dbx-result (status msg)
  (list (cons 'status status) (cons 'errors (if msg (list msg) nil))
        (cons 'confidential_production_authorized nil)
        (cons 'integrity_verified nil) (cons 'reference_processing_allowed nil)
        (cons 'reference_data_ready nil) (cons 'conversion_ready nil))
)

;;; Pin both enabled identities to the documented test schema. Reuse M02 for
;;; parsing and M03 for the seven fields, timestamp and set/file consistency.
(defun MC:--dbx-expected (name / root schema manifest sections meta policy files
                          spec sec sets row fields item seen found bad)
  (if (setq root (MC:--dbx-root))
    (progn
      (setq schema (MC:--parse-config-core (strcat root "\\synthetic_reference_schema.txt")
                     "synthetic" nil nil 'dbx-meta MC:*session*)
            manifest (MC:--parse-config-core (strcat root "\\synthetic_reference_manifest.txt")
                       "synthetic" '("files") '(("files" . 7)) 'dbx-meta MC:*session*)
            sections (cdr (assoc 'sections schema))
            policy (MC:--sect-find sections "integrity")
            meta (MC:--sect-find (cdr (assoc 'sections manifest)) "meta")
            files (MC:--sect-find (cdr (assoc 'sections manifest)) "files"))
      (setq bad
        (not (and (equal (cdr (assoc 'status schema)) "ok")
                  (equal (cdr (assoc 'status manifest)) "ok")
                  (null (MC:--semantic-meta-errors schema "schema" "synthetic" '("status")))
                  (null (MC:--semantic-meta-errors manifest "manifest" "synthetic" '("status")))
                  (equal (MC:--sect-val (MC:--sect-find sections "meta") "status") "test_only")
                  (equal (MC:--sect-val meta "status") "test_only")
                  (equal (MC:--sect-val meta "hash_algorithm") "SHA-256")
                  (equal (MC:--sect-val policy "hash_algorithm") "SHA-256")
                  (equal (MC:--sect-val policy "manifest_file") "synthetic_reference_manifest.txt")
                  (equal (MC:--sect-val policy "verify_before_read") "on")
                  (equal (MC:--sect-val policy "on_mismatch") "abort") files)))
      (foreach spec (MC:--dbx-files)
        (setq sec (MC:--sect-find sections (strcat "reference_set:" (cadr spec))))
        (if (and (equal (MC:--sect-val sec "file") (car spec))
                 (equal (MC:--sect-val sec "side") (caddr spec))
                 (equal (MC:--sect-val sec "material_class") "stainless")
                 (equal (MC:--sect-val sec "enabled") "on"))
          (setq sets (cons (list (cadr spec) (caddr spec) "stainless" T) sets))
          (setq bad T)))
      (foreach row (cdr (assoc 'records files))
        (setq fields (car row) item (nth 3 fields))
        (if (or (not (assoc item (MC:--dbx-files))) (member item seen)
                (MC:--manifest-record-errors fields (cadr row) sets sections)
                (equal (nth 6 fields) "-"))
          (setq bad T)
          (progn
            (setq seen (cons item seen))
            (if (equal name item) (setq found fields)))))
      (if (not bad) found)))
)

;;; Separate 256 KiB ceiling for small test drawings only. Batch 2 remains
;;; limited to 4096 bytes. LoadFromFile is not atomic with path or size checks.
(defun MC:--dbx-read (stream name expected / path size)
  (vlax-put-property stream 'Type 1)
  (vlax-invoke stream 'Open)
  (cond
    ((not (and (setq path (MC:--dbx-path name))
               (setq size (MC:--workspace-authorized-p MC:*session* path 'dbx-size))))
     (MC:--binary-result "unauthorized" nil nil "DWG path failed revalidation"))
    ((or (> size 262144) (<= size 0) (/= size (fix size)) (/= size expected))
     (MC:--binary-result "integrity_mismatch" nil nil "DWG size changed before load"))
    (T
     (vlax-invoke-method stream 'LoadFromFile path)
     (MC:--stream-hash stream (fix size))))
)

(defun MC:--dbx-hash (name size / stream result)
  (setq stream (vlax-create-object "ADODB.Stream"))
  (setq result (vl-catch-all-apply 'MC:--dbx-read (list stream name size)))
  (MC:--stream-finish stream result T)
)

;;; Only this function may invoke AxDbDocument.Open. Recompute integrity from
;;; actual bytes on every attempt. No caller-supplied observations or cached pass.
(defun MC:--dbx-open (doc name / path size fields hash opened)
  (cond
    ((not (setq path (MC:--dbx-path name)))
     (MC:--dbx-result "unauthorized" "Invalid name or unauthorized synthetic reference directory"))
    ((not (setq size (MC:--workspace-authorized-p MC:*session* path 'dbx-size)))
     (if (MC:--workspace-authorized-p MC:*session* path 'dbx-missing)
       (MC:--dbx-result "missing_dwg" (strcat "Missing synthetic DWG: " name))
       (MC:--dbx-result "unauthorized" "Contract B denied DWG access or metadata unavailable")))
    ((not (setq fields (MC:--dbx-expected name)))
     (MC:--dbx-result "integrity_unavailable" "Missing, invalid or ambiguous synthetic schema/manifest evidence"))
    ((or (<= size 0) (> size 262144) (/= size (fix size)))
     (MC:--dbx-result "size_rejected" "Synthetic DWG must be 1..262144 bytes"))
    ((not (equal (itoa (fix size)) (MC:--integrity-decimal-normalize (nth 4 fields))))
     (MC:--dbx-result "integrity_mismatch" "DWG size differs from synthetic manifest"))
    ((vl-catch-all-error-p (setq hash (vl-catch-all-apply 'MC:--dbx-hash (list name size))))
     (MC:--dbx-result "integrity_unavailable" (MC:--exception-message "DWG hashing" hash)))
    ((not (equal (cdr (assoc 'status hash)) "ok"))
     (MC:--assoc-set (MC:--dbx-result (cdr (assoc 'status hash)) nil)
                     'errors (cdr (assoc 'errors hash))))
    ((not (equal (cdr (assoc 'digest hash)) (nth 6 fields)))
     (MC:--dbx-result "integrity_mismatch" "DWG SHA-256 differs from synthetic manifest"))
    ((not (and (equal path (MC:--dbx-path name))
               (equal size (MC:--workspace-authorized-p MC:*session* path 'dbx-size))))
     (MC:--dbx-result "unauthorized" "DWG authorization or size changed before ObjectDBX open"))
    ((vl-catch-all-error-p (setq opened (vl-catch-all-apply 'vlax-invoke-method (list doc 'Open path))))
     (MC:--dbx-result "open_failed" (MC:--exception-message "AxDbDocument.Open" opened)))
    (T (MC:--dbx-result "ok" nil)))
)

;;; Use the running host's major version (AutoCAD 2026 = 25). The application
;;; is borrowed. Only the new AxDbDocument is owned and released here.
(defun MC:--dbx-create ( / major)
  (vl-load-com)
  (setq major (atoi (getvar "ACADVER")))
  (if (> major 0)
    (vla-GetInterfaceObject (vlax-get-acad-object)
      (strcat "ObjectDBX.AxDbDocument." (itoa major))))
)

(defun MC:--dbx-run (name)
  (MC:--dbx-run-task name nil)
)

(defun MC:--dbx-run-task (name task / doc result released)
  (cond
    ((not (MC:--dbx-path name))
     (MC:--dbx-result "unauthorized" "Requires an allowlisted filename and validated synthetic session"))
    ((not (MC:--workspace-vla-p (setq doc (vl-catch-all-apply 'MC:--dbx-create nil))))
     (MC:--dbx-result "objectdbx_unavailable" (MC:--exception-message "ObjectDBX creation" doc)))
    (T
     (setq result (vl-catch-all-apply 'MC:--dbx-open (list doc name)))
     (if (and (member task '(inspect extract)) (not (vl-catch-all-error-p result))
              (equal (cdr (assoc 'status result)) "ok"))
       (setq result (vl-catch-all-apply 'MC:--ref-work (list doc name task))))
     ;; Release without Close, Save or SaveAs, including after a failed Open.
     (setq released (vl-catch-all-apply 'vlax-release-object (list doc)))
     (if (vl-catch-all-error-p result)
       (setq result (MC:--dbx-result "error" (MC:--exception-message "Synthetic DWG check" result))))
     (if (or (vl-catch-all-error-p released) (not (equal released 0)))
       (setq result
         (MC:--assoc-set (MC:--dbx-result "cleanup_failed" nil) 'errors
           (append (cdr (assoc 'errors result)) (list "ObjectDBX release did not confirm zero references")))))
     (cons (cons 'objectdbx_available T) result)))
)

;;; Public diagnostic. Accepts a canonical filename only. No live COM object
;;; escapes, and no session readiness or operational authorization is changed.
(defun MC:objectdbx-synthetic-open (name / result)
  (setq result (vl-catch-all-apply 'MC:--dbx-run (list name)))
  (if (vl-catch-all-error-p result)
    (MC:--dbx-result "error" (MC:--exception-message "ObjectDBX diagnostic" result))
    result)
)

;;; M07-R2-R1 separates raw inspection, unapproved region discovery, configured
;;; topology and candidate extraction. Verified reference data remains blocked.
;;; Contract: Tests/Synthetic_Data/M07_Orthogonal_Grid_Contract.md.
(defun MC:--ref-val (record key) (cdr (assoc key record)))

(defun MC:--ref-point-p (p)
  (and (MC:--proper-list-p p) (= (length p) 3)
       (numberp (car p)) (numberp (cadr p)) (numberp (caddr p)))
)

(defun MC:--ref-axis (values / sorted previous bad value)
  (setq sorted (vl-sort values '<))
  (foreach value sorted
    (if (and previous (< (- value previous) 0.000001)) (setq bad T))
    (setq previous value))
  (if (not bad) sorted)
)

;;; M07-R2-R1 geometry uses WCS XY regions. Discovery is never extraction approval.
;;; Each segment is (axis fixed-coordinate start end source-handles).
(defun MC:--grid-region-p (region tolerance / ok value)
  (setq ok (and (MC:--proper-list-p region) (= (length region) 4)
                (numberp tolerance) (>= tolerance 0.000000001) (<= tolerance 1.0)))
  (if ok
    (foreach value region
      (if (not (and (numberp value) (<= (abs value) 1000000000.0))) (setq ok nil))))
  (and ok (> (- (nth 2 region) (car region)) (* 100 tolerance))
          (> (- (nth 3 region) (cadr region)) (* 100 tolerance)))
)

(defun MC:--grid-box-p (box)
  (and (MC:--proper-list-p box) (= (length box) 2)
       (MC:--ref-point-p (car box)) (MC:--ref-point-p (cadr box))
       (<= (caar box) (car (cadr box))) (<= (cadar box) (cadr (cadr box))))
)

(defun MC:--grid-overlap (box region tolerance)
  (and (<= (car box) (+ (nth 2 region) tolerance))
       (>= (nth 2 box) (- (car region) tolerance))
       (<= (cadr box) (+ (nth 3 region) tolerance))
       (>= (nth 3 box) (- (cadr region) tolerance)))
)

(defun MC:--grid-flat-box (box)
  (list (caar box) (cadar box) (car (cadr box)) (cadr (cadr box)))
)

;;; Snap only working XY coordinates to the reviewed perimeter; preserve WCS Z.
(defun MC:--grid-clip-point (point region tolerance / x y)
  (setq x (MC:--grid-snap (car point) (list (car region) (nth 2 region)) tolerance)
        y (MC:--grid-snap (cadr point) (list (cadr region) (nth 3 region)) tolerance))
  (list (if x x (car point)) (if y y (cadr point)) (caddr point))
)

;;; Strict Liang-Barsky intersection after snapping. A point supplies no coverage.
(defun MC:--grid-clip (a b region tolerance / low high delta index p first second valid)
  (setq a (MC:--grid-clip-point a region tolerance)
        b (MC:--grid-clip-point b region tolerance))
  (setq low 0.0 high 1.0 index 0 valid T)
  (repeat 2
    (setq p (nth index a) delta (* 1.0 (- (nth index b) p)))
    (if (= delta 0.0)
      (if (or (< p (nth index region)) (> p (nth (+ index 2) region))) (setq valid nil))
      (progn
        (setq first (/ (- (nth index region) p) delta)
              second (/ (- (nth (+ index 2) region) p) delta)
              low (max low (min first second)) high (min high (max first second)))))
    (setq index (1+ index)))
  (if (and valid (<= low high))
    (list (mapcar '+ a (mapcar '(lambda (x y) (* low (- y x))) a b))
          (mapcar '+ a (mapcar '(lambda (x y) (* high (- y x))) a b))))
)

(defun MC:--grid-axis (values tolerance / ordered anchor previous result bad value)
  (setq ordered (vl-sort values '<))
  (foreach value ordered
    (cond
      ((null anchor) (setq anchor value result (list value)))
      ((<= (- value anchor) tolerance) nil)
      ((<= (- value previous) tolerance) (setq bad T))
      (T (setq anchor value result (cons value result))))
    (setq previous value))
  (if (not bad) (reverse result))
)

(defun MC:--grid-snap (value axis tolerance / found coordinate)
  (foreach coordinate axis
    (if (<= (abs (- value coordinate)) tolerance) (setq found coordinate)))
  found
)

(defun MC:--grid-seg-less (a b)
  (cond
    ((not (eq (car a) (car b))) (eq (car a) 'h))
    ((/= (cadr a) (cadr b)) (< (cadr a) (cadr b)))
    ((/= (nth 2 a) (nth 2 b)) (< (nth 2 a) (nth 2 b)))
    (T (< (nth 3 a) (nth 3 b))))
)

;;; Sort indices rather than segments: vl-sort may remove equal input elements.
(defun MC:--grid-coalesce (segments tolerance / order index last-seg out segment handles)
  (setq index 0)
  (repeat (length segments) (setq order (cons index order) index (1+ index)))
  (setq order (vl-sort order '(lambda (a b)
    (if (MC:--grid-seg-less (nth a segments) (nth b segments)) T
      (if (MC:--grid-seg-less (nth b segments) (nth a segments)) nil (< a b))))))
  (foreach index order
    (setq segment (nth index segments))
    (if (and last-seg (eq (car segment) (car last-seg)) (= (cadr segment) (cadr last-seg))
             (<= (nth 2 segment) (+ (nth 3 last-seg) tolerance)))
      (setq last-seg (list (car segment) (cadr segment) (nth 2 last-seg)
                           (max (nth 3 segment) (nth 3 last-seg))
                           (append (nth 4 last-seg) (nth 4 segment))))
      (progn
        (if last-seg (setq out (cons last-seg out)))
        (setq last-seg segment))))
  (if last-seg (setq out (cons last-seg out)))
  (reverse out)
)

(defun MC:--grid-preprocess (entities region tolerance / segments texts errors warnings ignored selected
                            e kind a b clipped box plane axis fixed low high xs ys normalized segment)
  (if (not (MC:--grid-region-p region tolerance))
    (setq errors (list "invalid_region_or_tolerance"))
    (progn
      (foreach e entities
        (setq kind (MC:--ref-val e 'type))
        (cond
          ((equal kind "AcDbLine")
           (setq a (MC:--ref-val e 'start) b (MC:--ref-val e 'end))
           (cond
             ((not (and (MC:--ref-point-p a) (MC:--ref-point-p b)))
              (setq errors (cons "uncertain_line_placement" errors)))
             ((null (setq clipped (MC:--grid-clip a b region tolerance))) (setq ignored (cons e ignored)))
             (T
              (setq selected (cons e selected))
              (cond
                ((equal a b) (setq warnings (cons "zero_length_line" warnings)))
                ((equal (car clipped) (cadr clipped))
                 (setq warnings (cons "region_boundary_touch" warnings)))
                ((or (> (abs (- (caddr a) (caddr b))) tolerance)
                     (and plane (> (abs (- (caddr a) plane)) tolerance)))
                 (setq errors (cons "noncoplanar_geometry" errors)))
                ((and (> (abs (- (car a) (car b))) tolerance)
                      (> (abs (- (cadr a) (cadr b))) tolerance))
                 (setq errors (cons "diagonal_line_in_region" errors)))
                ((and (<= (abs (- (car a) (car b))) tolerance)
                      (<= (abs (- (cadr a) (cadr b))) tolerance))
                 (setq errors (cons "short_line_below_tolerance" errors)))
                (T
                 (if (not (equal (list a b) clipped))
                   (setq warnings (cons "line_clipped_at_region" warnings)))
                 (setq plane (if plane plane (caddr a))
                       axis (if (<= (abs (- (car a) (car b))) tolerance) 'v 'h)
                       a (car clipped) b (cadr clipped)
                       fixed (if (eq axis 'v) (/ (+ (car a) (car b)) 2.0) (/ (+ (cadr a) (cadr b)) 2.0))
                       low (if (eq axis 'v) (min (cadr a) (cadr b)) (min (car a) (car b)))
                       high (if (eq axis 'v) (max (cadr a) (cadr b)) (max (car a) (car b))))
                 (setq segments (cons (list axis fixed low high (list (MC:--ref-val e 'handle))) segments))
                 (if (eq axis 'v) (setq xs (cons fixed xs)) (setq ys (cons fixed ys))))))))
          (T
           (setq box (MC:--ref-val e 'bounds))
           (cond
             ((not (MC:--grid-box-p box)) (setq errors (cons "uncertain_entity_placement" errors)))
             ((not (MC:--grid-overlap (MC:--grid-flat-box box) region tolerance))
              (setq ignored (cons e ignored)))
             ((member kind '("AcDbText" "AcDbMText"))
              (setq selected (cons e selected) texts (cons e texts)))
             (T (setq selected (cons e selected) errors (cons "unsupported_entity_in_region" errors)))))))
      (foreach e selected
        (if (MC:--ref-val e 'errors)
          (setq errors (cons "selected_entity_inspection_incomplete" errors)))
        (if (not (and (MC:--str-p (MC:--ref-val e 'handle)) (/= (MC:--ref-val e 'handle) "")))
          (setq errors (cons "missing_source_handle" errors))))
      (setq xs (MC:--grid-axis (append xs (list (car region) (nth 2 region))) tolerance)
            ys (MC:--grid-axis (append ys (list (cadr region) (nth 3 region))) tolerance))
      (if (or (null xs) (null ys))
        (setq errors (cons "ambiguous_coordinate_cluster" errors))
        (progn
          (foreach segment segments
            (setq normalized
              (cons (list (car segment) (MC:--grid-snap (cadr segment) (if (eq (car segment) 'v) xs ys) tolerance)
                          (nth 2 segment) (nth 3 segment) (nth 4 segment)) normalized)))
          (setq normalized (MC:--grid-coalesce normalized tolerance))
          (if (< (length normalized) (length segments))
            (setq warnings (cons "duplicate_or_collinear_segments_coalesced" warnings)))))))
  (list (cons 'segments normalized) (cons 'source_boundary_count (length segments))
        (cons 'texts (reverse texts)) (cons 'source_entities (reverse selected))
        (cons 'ignored_count (length ignored)) (cons 'plane plane)
        (cons 'x_boundaries xs) (cons 'y_boundaries (reverse ys))
        (cons 'errors (reverse errors)) (cons 'warnings (reverse warnings)))
)

;;; Coverage distinguishes a complete divider (1), no divider (0), and damage (-1).
(defun MC:--grid-cover (segments axis fixed low high tolerance / segment full partial)
  (foreach segment segments
    (if (and (eq (car segment) axis) (<= (abs (- (cadr segment) fixed)) tolerance))
      (cond
        ((and (<= (nth 2 segment) (+ low tolerance)) (>= (nth 3 segment) (- high tolerance)))
         (setq full T))
        ((and (< (nth 2 segment) (- high tolerance)) (> (nth 3 segment) (+ low tolerance)))
         (setq partial T)))))
  (cond (full 1) (partial -1) (T 0))
)

(defun MC:--grid-union (groups a b / group merged out)
  (foreach group groups
    (if (or (member a group) (member b group)) (setq merged (append merged group))
      (setq out (cons group out))))
  (cons merged (reverse out))
)

(defun MC:--grid-spans-p (spans / ok span value)
  (setq ok (and (MC:--proper-list-p spans) (<= (length spans) 256)))
  (if ok
    (foreach span spans
      (if (not (and (MC:--proper-list-p span) (= (length span) 4))) (setq ok nil)
        (progn
          (foreach value span
            (if (not (and (eq (type value) 'INT) (> value 0) (<= value 64))) (setq ok nil)))
          (if (and ok (or (> (car span) (nth 2 span)) (> (cadr span) (nth 3 span))
                          (and (= (car span) (nth 2 span)) (= (cadr span) (nth 3 span)))))
            (setq ok nil))))))
  ok
)

(defun MC:--grid-open-edge-check (segments side xs ys tolerance
                                  / edge top bottom segment top-end bottom-end top-full bottom-full observed)
  (setq edge (if (eq side 'left) (car xs) (last xs))
        top (car ys) bottom (last ys))
  (foreach segment segments
    (if (and (eq (car segment) 'h)
             (or (<= (abs (- (cadr segment) top)) tolerance)
                 (<= (abs (- (cadr segment) bottom)) tolerance)))
      (progn
        (setq observed (if (eq side 'left) (nth 2 segment) (nth 3 segment)))
        (if (<= (abs (- (cadr segment) top)) tolerance)
          (progn
            (setq top-end observed)
            (if (and (<= (abs (- observed edge)) tolerance)
                     (<= (nth 2 segment) (+ (car xs) tolerance))
                     (>= (nth 3 segment) (- (last xs) tolerance)))
              (setq top-full T)))
          (progn
            (setq bottom-end observed)
            (if (and (<= (abs (- observed edge)) tolerance)
                     (<= (nth 2 segment) (+ (car xs) tolerance))
                     (>= (nth 3 segment) (- (last xs) tolerance)))
              (setq bottom-full T)))))))
  ;; A partial physical side may be supplemented by a declared virtual edge.
  ;; It remains separately recorded as LINE provenance. Internal dividers
  ;; still require complete coverage and are never repaired by this policy.
  (list (cons 'valid (and top-full bottom-full))
        (cons 'side side) (cons 'expected edge) (cons 'top_measured top-end)
        (cons 'bottom_measured bottom-end)
        (cons 'vertical_coverage (MC:--grid-cover segments 'v edge bottom top tolerance)))
)

(defun MC:--grid-edge-error (evidence / measured)
  (strcat "invalid_virtual_" (vl-symbol-name (MC:--ref-val evidence 'side))
          "_boundary: expected_x="
          (rtos (MC:--ref-val evidence 'expected) 2 6)
          " top_endpoint_x="
          (if (numberp (setq measured (MC:--ref-val evidence 'top_measured)))
            (rtos measured 2 6) "missing")
          " bottom_endpoint_x="
          (if (numberp (setq measured (MC:--ref-val evidence 'bottom_measured)))
            (rtos measured 2 6) "missing")
          " vertical_coverage="
          (itoa (MC:--ref-val evidence 'vertical_coverage)))
)

(defun MC:--grid-edge-handles (segments edge low high tolerance / segment handles)
  (foreach segment segments
    (if (and (eq (car segment) 'v)
             (<= (abs (- (cadr segment) edge)) tolerance)
             (< (nth 2 segment) (- high tolerance))
             (> (nth 3 segment) (+ low tolerance)))
      (setq handles (append handles (nth 4 segment)))))
  handles
)

(defun MC:--grid-topology (prep spans tolerance perimeter / xs ys segments nr nc groups r c id cover errors
                          component rr cc r0 r1 c0 c1 span cells declared merged boundary-count segment
                          open-left open-right virtual left-evidence right-evidence)
  (setq xs (MC:--ref-val prep 'x_boundaries) ys (MC:--ref-val prep 'y_boundaries)
        segments (MC:--ref-val prep 'segments) nr (1- (length ys)) nc (1- (length xs)))
  (setq open-left (member perimeter '("open_left" "open_both"))
        open-right (member perimeter '("open_right" "open_both")))
  (if (or (< nr 1) (< nc 1) (> nr 64) (> nc 64) (> (* nr nc) 1024)
          (not (member perimeter '("closed" "open_left" "open_right" "open_both")))
          (not (MC:--grid-spans-p spans)))
    (setq errors (list "invalid_topology_dimensions_or_spans"))
    (progn
      (if open-left
        (progn
          (setq left-evidence (MC:--grid-open-edge-check segments 'left xs ys tolerance))
          (if (not (MC:--ref-val left-evidence 'valid))
            (setq errors (cons (MC:--grid-edge-error left-evidence) errors)))))
      (if open-right
        (progn
          (setq right-evidence (MC:--grid-open-edge-check segments 'right xs ys tolerance))
          (if (not (MC:--ref-val right-evidence 'valid))
            (setq errors (cons (MC:--grid-edge-error right-evidence) errors)))))
      (setq r 0)
      (repeat nr
        (setq c 0)
        (repeat nc (setq groups (cons (list (+ (* r nc) c)) groups) c (1+ c)))
        (setq r (1+ r)))
      (setq r 0)
      (repeat nr
        (setq c 0)
        (repeat (1+ nc)
          (setq cover (MC:--grid-cover segments 'v (nth c xs) (nth (1+ r) ys) (nth r ys) tolerance))
          (cond
            ((or (= c 0) (= c nc))
             (if (and (/= cover 1)
                      (or (and (= c 0) open-left) (and (= c nc) open-right))
                      (MC:--ref-val (if (= c 0) left-evidence right-evidence) 'valid))
               (setq virtual (cons (list (if (= c 0) 'left 'right) (1+ r)
                                         (nth c xs) (nth (1+ r) ys) (nth r ys)
                                         'region_derived_no_line_handle
                                         (cons 'physical_coverage cover)
                                         (cons 'physical_handles
                                           (MC:--grid-edge-handles segments (nth c xs)
                                                                  (nth (1+ r) ys) (nth r ys) tolerance))) virtual))
               (if (/= cover 1) (setq errors (cons "damaged_outer_boundary" errors)))))
            ((= cover -1) (setq errors (cons "partial_internal_boundary" errors)))
            ((= cover 0) (setq groups (MC:--grid-union groups (+ (* r nc) (1- c)) (+ (* r nc) c)))))
          (setq c (1+ c)))
        (setq r (1+ r)))
      (setq r 0)
      (repeat (1+ nr)
        (setq c 0)
        (repeat nc
          (setq cover (MC:--grid-cover segments 'h (nth r ys) (nth c xs) (nth (1+ c) xs) tolerance))
          (cond
            ((or (= r 0) (= r nr)) (if (/= cover 1) (setq errors (cons "damaged_outer_boundary" errors))))
            ((= cover -1) (setq errors (cons "partial_internal_boundary" errors)))
            ((= cover 0) (setq groups (MC:--grid-union groups (+ (* (1- r) nc) c) (+ (* r nc) c)))))
          (setq c (1+ c)))
        (setq r (1+ r)))
      (foreach component groups
        (setq r0 nr r1 0 c0 nc c1 0)
        (foreach id component
          (setq rr (fix (/ id nc)) cc (rem id nc)
                r0 (min r0 rr) r1 (max r1 rr) c0 (min c0 cc) c1 (max c1 cc)))
        (setq span (list (1+ r0) (1+ c0) (1+ r1) (1+ c1))
              merged (> (length component) 1))
        (if (/= (length component) (* (1+ (- r1 r0)) (1+ (- c1 c0))))
          (setq errors (cons "nonrectangular_connected_cell" errors)))
        (if merged
          (progn
            (if (member span spans) (setq declared (cons span declared))
              (setq errors (cons "uncertain_merge_requires_declared_span" errors)))
            (foreach id component
              (setq rr (fix (/ id nc)) cc (rem id nc))
              (if (and (< cc c1) (/= 0 (MC:--grid-cover segments 'v (nth (1+ cc) xs) (nth (1+ rr) ys) (nth rr ys) tolerance)))
                (setq errors (cons "boundary_inside_merged_component" errors)))
              (if (and (< rr r1) (/= 0 (MC:--grid-cover segments 'h (nth (1+ rr) ys) (nth cc xs) (nth (1+ cc) xs) tolerance)))
                (setq errors (cons "boundary_inside_merged_component" errors))))))
        (setq cells
          (cons (list (cons 'row (1+ r0)) (cons 'column (1+ c0))
                      (cons 'row_end (1+ r1)) (cons 'column_end (1+ c1))
                      (cons 'row_span (1+ (- r1 r0))) (cons 'column_span (1+ (- c1 c0)))
                      (cons 'merged merged) (cons 'span span)
                      (cons 'merge_approved (if (and merged (member span spans)) T nil))
                      (cons 'bounds (list (nth c0 xs) (nth (1+ r1) ys) (nth (1+ c1) xs) (nth r0 ys)))) cells)))
      (foreach span spans
        (if (or (not (member span declared)) (> (length (vl-remove-if-not '(lambda (x) (equal x span)) spans)) 1))
          (setq errors (cons "declared_merge_does_not_match_topology" errors))))))
  (list (cons 'virtual_edges (reverse virtual))
        (cons 'actual_edges
          (list (cons 'top (= 1 (MC:--grid-cover segments 'h (car ys) (car xs) (last xs) tolerance)))
                (cons 'bottom (= 1 (MC:--grid-cover segments 'h (last ys) (car xs) (last xs) tolerance)))
                (cons 'left (= 1 (MC:--grid-cover segments 'v (car xs) (last ys) (car ys) tolerance)))
                (cons 'right (= 1 (MC:--grid-cover segments 'v (last xs) (last ys) (car ys) tolerance)))))
        (cons 'candidate_merge_spans (reverse (vl-remove-if-not '(lambda (x) (MC:--ref-val x 'merged)) cells)))
        (cons 'cells (vl-sort cells '(lambda (a b)
         (if (= (MC:--ref-val a 'row) (MC:--ref-val b 'row))
           (< (MC:--ref-val a 'column) (MC:--ref-val b 'column))
           (< (MC:--ref-val a 'row) (MC:--ref-val b 'row))))))
        (cons 'rows nr) (cons 'columns nc)
        (cons 'errors (reverse errors)))
)


(defun MC:--grid-point-in (point bounds tolerance)
  (and (MC:--ref-point-p point)
       (>= (car point) (- (car bounds) tolerance)) (<= (car point) (+ (nth 2 bounds) tolerance))
       (>= (cadr point) (- (cadr bounds) tolerance)) (<= (cadr point) (+ (nth 3 bounds) tolerance)))
)

(defun MC:--grid-text-anchor (entity / alignment kind)
  (setq kind (MC:--ref-val entity 'type) alignment (MC:--ref-val entity 'alignment))
  (cond
    ((equal kind "AcDbMText")
     (if (member (MC:--ref-val entity 'attachment) '(1 2 3 4 5 6 7 8 9))
       (MC:--ref-val entity 'insertion)))
    ((and (eq (type alignment) 'INT) (>= alignment 0) (<= alignment 14))
     (if (= alignment 0) (MC:--ref-val entity 'insertion) (MC:--ref-val entity 'alignment_point))))
)

(defun MC:--grid-text-less (a b)
  (> (cadr (cadr (MC:--ref-val a 'bounds))) (cadr (cadr (MC:--ref-val b 'bounds))))
)

(defun MC:--grid-populate (cells texts plane tolerance policy / entity text box anchor rot normal hits cell bound
                          errors warnings populated fragments ordered index order values value previous raw conflict nearby details prior)
  (foreach entity texts
    (setq prior errors nearby nil text (MC:--ref-val entity 'raw_text) box (MC:--ref-val entity 'bounds)
          anchor (MC:--grid-text-anchor entity) rot (MC:--ref-val entity 'rotation)
          normal (MC:--ref-val entity 'normal) hits nil)
    (cond
      ((and (MC:--str-p text) (= (MC:--trim text) ""))
       (setq warnings (cons "empty_text_ignored" warnings)))
      ((or (not (numberp rot)) (> (abs rot) 0.000001)
           (not (equal normal '(0.0 0.0 1.0) 0.000001)))
       (setq errors (cons "unsupported_text_rotation_or_normal" errors)))
      ((not (and (MC:--str-p text) (MC:--grid-box-p box) (MC:--ref-point-p anchor)
                 (numberp plane) (<= (abs (- (caddr (car box)) plane)) tolerance)
                 (<= (abs (- (caddr (cadr box)) plane)) tolerance)
                 (<= (abs (- (caddr anchor) plane)) tolerance)))
       (setq errors (cons "uncertain_text_placement" errors)))
      (T
       (foreach cell cells
         (setq bound (MC:--ref-val cell 'bounds))
         (if (and (> (caar box) (+ (car bound) tolerance)) (< (car (cadr box)) (- (nth 2 bound) tolerance))
                  (> (cadar box) (+ (cadr bound) tolerance)) (< (cadr (cadr box)) (- (nth 3 bound) tolerance))
                  (or (MC:--grid-point-in anchor bound tolerance)
                      (and (equal (MC:--ref-val entity 'type) "AcDbText")
                           (not (member (MC:--ref-val entity 'alignment) '(3 5)))
                           (member (substr text 1 1) '(" " "\t"))
                           (<= (car anchor) (caar box))
                           (> (cadr anchor) (+ (cadr bound) tolerance))
                           (< (cadr anchor) (- (nth 3 bound) tolerance))))
                  (if (member (MC:--ref-val entity 'alignment) '(3 5))
                    (MC:--grid-point-in (MC:--ref-val entity 'insertion) bound tolerance) T))
           (setq hits (cons (MC:--ref-val cell 'span) hits))))
       (if (= (length hits) 1)
         (setq fragments (cons (list (car hits) entity) fragments))
         (setq errors (cons "text_crosses_boundary_or_uncertain_association" errors)))))
    (if (not (eq prior errors))
      (progn
        (if (MC:--grid-box-p box)
          (foreach cell cells
            (if (MC:--grid-overlap (MC:--grid-flat-box box) (MC:--ref-val cell 'bounds) tolerance)
              (setq nearby (cons (MC:--ref-val cell 'span) nearby)))))
        (setq details (cons (list (cons 'reason (car errors)) (cons 'handle (MC:--ref-val entity 'handle))
                                  (cons 'raw_text text) (cons 'bounds box)
                                  (cons 'nearby_spans (reverse nearby))) details)))))
  (foreach cell cells
    (setq hits nil values nil raw nil conflict nil)
    (foreach entity fragments
      (if (equal (car entity) (MC:--ref-val cell 'span)) (setq hits (cons (cadr entity) hits))))
    (foreach entity hits
      (setq text (MC:--ref-val entity 'raw_text))
      (if (not (member text values)) (setq values (cons text values))))
    (cond
      ((null hits) (setq warnings (cons "empty_cell" warnings)))
      ((= (length values) 1)
       (setq raw (car values))
       (if (> (length hits) 1) (setq warnings (cons "duplicate_text_same_value" warnings))))
      ((equal policy "lines")
       (setq index 0 order nil previous nil raw "")
       (repeat (length hits) (setq order (cons index order) index (1+ index)))
       (setq order (vl-sort order '(lambda (a b)
         (if (MC:--grid-text-less (nth a hits) (nth b hits)) T
           (if (MC:--grid-text-less (nth b hits) (nth a hits)) nil (< a b))))))
       (foreach index order
         (setq entity (nth index hits) box (MC:--ref-val entity 'bounds))
         (if (and previous (>= (+ (cadr (cadr box)) tolerance) (cadar previous)))
           (setq conflict T))
         (setq raw (strcat raw (if (= raw "") "" "\n") (MC:--ref-val entity 'raw_text))
               previous box))
       (if conflict (setq raw nil errors (cons "conflicting_or_overlapping_cell_text" errors))))
      (T (setq errors (cons "conflicting_cell_text" errors))))
    (setq populated (cons (append cell (list (cons 'raw_text raw) (cons 'texts hits)
                                             (cons 'raw_fragments (mapcar '(lambda (x) (MC:--ref-val x 'raw_text)) hits))))
                          populated)))
  (list (cons 'unassociated_text (reverse details)) (cons 'cells (reverse populated)) (cons 'errors (reverse errors)) (cons 'warnings (reverse warnings)))
)

(defun MC:--grid-build (entities region tolerance spans policy)
  (MC:--grid-build-policy entities region tolerance spans policy "closed")
)

(defun MC:--grid-build-policy (entities region tolerance spans policy perimeter / prep topology population errors)
  (setq prep (MC:--grid-preprocess entities region tolerance)
        errors (MC:--ref-val prep 'errors))
  (if (not (member policy '("single" "lines"))) (setq errors (cons "invalid_text_policy" errors)))
  (if (null errors)
    (progn
      (setq topology (MC:--grid-topology prep spans tolerance perimeter)
            errors (MC:--ref-val topology 'errors))
      (setq population (MC:--grid-populate (MC:--ref-val topology 'cells) (MC:--ref-val prep 'texts)
                                           (MC:--ref-val prep 'plane) tolerance policy))
      (setq errors (append errors (MC:--ref-val population 'errors)))))
  (list (cons 'status (if errors "uncertain" "candidate"))
        (cons 'region region) (cons 'tolerance tolerance)
        (cons 'rows (MC:--ref-val topology 'rows)) (cons 'columns (MC:--ref-val topology 'columns))
        (cons 'cells (MC:--ref-val population 'cells))
        (cons 'unassociated_text (MC:--ref-val population 'unassociated_text))
        (cons 'perimeter_policy perimeter)
        (cons 'actual_edges (MC:--ref-val topology 'actual_edges))
        (cons 'virtual_edges (MC:--ref-val topology 'virtual_edges))
        (cons 'candidate_merge_spans
          (mapcar '(lambda (x) (MC:--ref-val x 'span))
                  (MC:--ref-val topology 'candidate_merge_spans)))
        (cons 'boundary_count (length (MC:--ref-val prep 'segments)))
        (cons 'source_boundary_count (MC:--ref-val prep 'source_boundary_count))
        (cons 'boundaries (MC:--ref-val prep 'segments))
        (cons 'x_boundaries (MC:--ref-val prep 'x_boundaries)) (cons 'y_boundaries (MC:--ref-val prep 'y_boundaries))
        (cons 'errors errors) (cons 'warnings (append (MC:--ref-val prep 'warnings) (MC:--ref-val population 'warnings)))
        (cons 'ignored_count (MC:--ref-val prep 'ignored_count))
        (cons 'verified nil))
)

;;; Compatibility inspection helper. It never discovers and approves a region.
(defun MC:--ref-grid (entities)
  (list (cons 'status "not_configured") (cons 'candidate_regions (MC:--grid-discover entities))
        (cons 'cells nil) (cons 'errors nil) (cons 'verified nil))
)

(defun MC:--grid-touch (a b tolerance / aa ab ba bb)
  (setq aa (MC:--ref-val a 'start) ab (MC:--ref-val a 'end)
        ba (MC:--ref-val b 'start) bb (MC:--ref-val b 'end))
  (and (<= (abs (- (caddr aa) (caddr ba))) tolerance)
       (MC:--grid-overlap (list (min (car aa) (car ab)) (min (cadr aa) (cadr ab))
                                (max (car aa) (car ab)) (max (cadr aa) (cadr ab)))
                         (list (min (car ba) (car bb)) (min (cadr ba) (cadr bb))
                               (max (car ba) (car bb)) (max (cadr ba) (cadr bb))) tolerance))
)

(defun MC:--grid-discover (entities / groups group e a b joined keep connected other candidates
                          xmin ymin xmax ymax h v handles)
  (foreach e entities
    (setq a (MC:--ref-val e 'start) b (MC:--ref-val e 'end))
    (if (and (equal (MC:--ref-val e 'type) "AcDbLine")
             (MC:--ref-point-p a) (MC:--ref-point-p b) (not (equal a b))
             (equal (caddr a) (caddr b) 0.000001)
             (or (equal (car a) (car b) 0.000001) (equal (cadr a) (cadr b) 0.000001)))
      (progn
        (setq joined (list e) keep nil)
        (foreach group groups
          (setq connected nil)
          (foreach other group (if (MC:--grid-touch e other 0.000001) (setq connected T)))
          (if connected (setq joined (append joined group)) (setq keep (cons group keep))))
        (setq groups (cons joined (reverse keep))))))
  (foreach group groups
    (setq xmin nil ymin nil xmax nil ymax nil h 0 v 0 handles nil)
    (foreach e group
      (setq a (MC:--ref-val e 'start) b (MC:--ref-val e 'end)
            xmin (min (if xmin xmin (car a)) (car a) (car b))
            xmax (max (if xmax xmax (car a)) (car a) (car b))
            ymin (min (if ymin ymin (cadr a)) (cadr a) (cadr b))
            ymax (max (if ymax ymax (cadr a)) (cadr a) (cadr b)))
      (if (equal (car a) (car b) 0.000001) (setq v (1+ v)) (setq h (1+ h)))
      (setq handles (cons (MC:--ref-val e 'handle) handles)))
    (if (and (>= h 2) (>= v 2) (< xmin xmax) (< ymin ymax))
      (setq candidates (cons (list (cons 'region (list xmin ymin xmax ymax))
                                   (cons 'source_handles (reverse handles))
                                   (cons 'status "candidate_only") (cons 'approved nil)) candidates))))
  (reverse candidates)
)

;;; Offline region preview only. No drawing reads, hashing or extraction approval.
(defun MC:reference-reconstruct (inspection layout region tolerance / group selected)
  (if (assoc 'inspection inspection) (setq inspection (MC:--ref-val inspection 'inspection)))
  (foreach group (MC:--ref-val inspection 'layouts)
    (if (equal layout (MC:--ref-val group 'layout)) (setq selected (cons group selected))))
  (if (= (length selected) 1)
    (MC:--grid-build (MC:--ref-val (car selected) 'entities) region tolerance nil "single")
    (list (cons 'status "invalid_layout") (cons 'errors (list "require_one_explicit_layout")) (cons 'verified nil)))
)

;;; Inspection preview with an explicit perimeter policy. It grants no approval.
(defun MC:reference-reconstruct-open (inspection layout region tolerance perimeter / group selected)
  (if (assoc 'inspection inspection) (setq inspection (MC:--ref-val inspection 'inspection)))
  (foreach group (MC:--ref-val inspection 'layouts)
    (if (equal layout (MC:--ref-val group 'layout)) (setq selected (cons group selected))))
  (if (= (length selected) 1)
    (cons (cons 'layout layout)
          (MC:--grid-build-policy (MC:--ref-val (car selected) 'entities)
                                  region tolerance nil "single" perimeter))
    (list (cons 'status "invalid_layout") (cons 'errors (list "require_one_explicit_layout"))
          (cons 'verified nil)))
)


;;; Strict decimal text parser; no READ, exponent notation or evaluated forms.
(defun MC:--grid-number (text / body parts number)
  (if (and (MC:--str-p text) (> (strlen text) 0) (<= (strlen text) 24))
    (progn
      (setq body text)
      (if (= (substr body 1 1) "-") (setq body (substr body 2)))
      (setq parts (MC:--split body "."))
      (if (and (<= (length parts) 2) (MC:--digits-p (car parts))
               (if (= (length parts) 2) (MC:--digits-p (cadr parts)) T))
        (progn
          (setq number (atof text))
          (if (<= (abs number) 1000000000.0) number)))))
)

(defun MC:--grid-number-list (text integers / result part value ok)
  (setq ok (and (MC:--str-p text) (> (strlen text) 0) (<= (strlen text) 1024)))
  (if ok
    (foreach part (MC:--split text ",")
      (setq part (MC:--trim part)
            value (if integers (MC:--int-in-p part 1 64) (MC:--grid-number part)))
      (if (null value) (setq ok nil) (setq result (cons value result)))))
  (if ok (reverse result))
)

(defun MC:--grid-config (schema sid / sections spec columns headers region tolerance spans text part span
                        errors row-start row-end header policy designation-policy merge-policy mapping kv field
                        numbers labels used n group-count count index group cols seen span-key perimeter title-policy
                        blank-policy group-policy multiple-policy continuation)
  (setq sections (cdr (assoc 'sections schema))
        spec (MC:--sect-find sections (strcat "reference_set:" sid))
        columns (MC:--sect-find sections (strcat "columns:" sid))
        headers (MC:--sect-find sections (strcat "grid_headers:" sid)))
  (if (not (and (equal (cdr (assoc 'status schema)) "ok")
                (equal (MC:--sect-val (MC:--sect-find sections "meta") "format_version") "1")
                (equal (MC:--sect-val (MC:--sect-find sections "meta") "data_class") "synthetic")
                (equal (MC:--sect-val (MC:--sect-find sections "meta") "status") "test_only")
                (equal (MC:--sect-val spec "table_source") "orthogonal_grid")
                (equal (MC:--sect-val spec "enabled") "on")))
    (setq errors (cons "invalid_synthetic_grid_schema" errors)))
  (foreach kv (MC:--ref-val spec 'kv)
    (if (not (member (car kv) '("side" "material_class" "file" "enabled" "layout" "table_source"
                               "header_row" "data_start_row" "data_end_row"
                               "grid_region" "grid_tolerance" "grid_merges" "grid_text_policy"
                               "grid_designation_policy" "grid_merge_policy" "grid_perimeter"
                               "grid_title_row" "grid_blank_rows" "grid_empty_groups"
                               "grid_multiple_material" "grid_parent_continuation")))
      (setq errors (cons (strcat "unknown_or_native_grid_key: " (car kv)) errors))))
  (setq text (MC:--sect-val spec "layout"))
  (if (not (and (MC:--str-p text) (/= (MC:--trim text) "")
                (not (vl-string-search "*" text)) (not (vl-string-search "?" text))))
    (setq errors (cons "grid_requires_explicit_layout" errors)))
  (setq region (MC:--grid-number-list (MC:--sect-val spec "grid_region") nil)
        tolerance (MC:--grid-number (MC:--sect-val spec "grid_tolerance"))
        header (MC:--int-in-p (MC:--sect-val spec "header_row") 1 64)
        row-start (MC:--int-in-p (MC:--sect-val spec "data_start_row") 1 64)
        row-end (MC:--sect-val spec "data_end_row")
        row-end (if (equal row-end "auto") 'auto (MC:--int-in-p row-end 1 64))
        policy (MC:--sect-val spec "grid_text_policy")
        designation-policy (MC:--sect-val spec "grid_designation_policy")
        merge-policy (MC:--sect-val spec "grid_merge_policy")
        perimeter (MC:--sect-val spec "grid_perimeter")
        title-policy (MC:--sect-val spec "grid_title_row")
        blank-policy (MC:--sect-val spec "grid_blank_rows")
        group-policy (MC:--sect-val spec "grid_empty_groups")
        multiple-policy (MC:--sect-val spec "grid_multiple_material"))
  (if (null perimeter) (setq perimeter "closed"))
  (if (null title-policy) (setq title-policy "exclude"))
  (if (null blank-policy) (setq blank-policy "reject"))
  (if (null group-policy) (setq group-policy "reject"))
  (if (null multiple-policy) (setq multiple-policy "reject"))
  (if (not (member perimeter '("closed" "open_left" "open_right" "open_both")))
    (setq errors (cons "invalid_grid_perimeter" errors)))
  (if (not (member title-policy '("exclude" "include")))
    (setq errors (cons "invalid_grid_title_row" errors)))
  (if (and (equal title-policy "include") (or (null header) (< header 2)))
    (setq errors (cons "included_title_requires_later_header" errors)))
  (if (not (member blank-policy '("reject" "skip"))) (setq errors (cons "invalid_grid_blank_rows" errors)))
  (if (not (member group-policy '("reject" "skip"))) (setq errors (cons "invalid_grid_empty_groups" errors)))
  (if (not (member multiple-policy '("reject" "raw_fragments")))
    (setq errors (cons "invalid_grid_multiple_material" errors)))
  (if (and (equal multiple-policy "raw_fragments") (not (equal policy "lines")))
    (setq errors (cons "raw_fragments_requires_lines_text_policy" errors)))
  (if (not (MC:--grid-region-p region tolerance)) (setq errors (cons "invalid_region_or_tolerance" errors)))
  (if (not (and header row-start row-end (< header row-start)
                (or (eq row-end 'auto) (<= row-start row-end))))
    (setq errors (cons "invalid_grid_row_selection" errors)))
  (if (not (member policy '("single" "lines"))) (setq errors (cons "invalid_grid_text_policy" errors)))
  (if (not (member designation-policy '("fictional_test" "raw_candidate")))
    (setq errors (cons "grid_designation_policy_requires_explicit_choice" errors)))
  (if (not (member merge-policy '("reject" "anchor_once")))
    (setq errors (cons "invalid_grid_merge_policy" errors)))
  (setq text (MC:--sect-val spec "grid_merges"))
  (if (not (equal text "none"))
    (if (and (MC:--str-p text) (> (strlen text) 0) (<= (strlen text) 4096))
      (foreach part (MC:--split text ";")
        (setq span (MC:--grid-number-list (MC:--trim part) T))
        (if (or (not (MC:--grid-spans-p (list span))) (member span spans))
          (setq errors (cons "invalid_or_duplicate_merge_span" errors))
          (setq spans (cons span spans))))
      (setq errors (cons "grid_merges_must_be_explicit" errors))))
  (if (not (MC:--grid-spans-p spans)) (setq errors (cons "invalid_merge_span_list" errors)))
  (if (not (equal (MC:--sect-val columns "column_mode") "index"))
    (setq errors (cons "grid_requires_explicit_column_indices" errors)))
  (foreach kv (MC:--ref-val columns 'kv)
    (setq field (car kv))
    (if (not (equal field "column_mode"))
      (progn
        (setq numbers (MC:--grid-number-list (cadr kv) T))
        (if (not (or (member field '("designation" "description" "uns" "cross_ref")) (MC:--extra-field-p field)))
          (setq errors (cons "invalid_grid_field_name" errors)))
        (if (not (and numbers (<= (length numbers) 16)))
          (setq errors (cons "invalid_grid_column_list" errors)))
        (if (null group-count) (setq group-count (length numbers)))
        (if (/= group-count (length numbers)) (setq errors (cons "inconsistent_repeated_column_groups" errors)))
        (foreach n numbers
          (if (member n used) (setq errors (cons "duplicate_mapped_column" errors)))
          (setq used (cons n used)))
        (setq text (MC:--sect-val headers field))
        (if (not (and (MC:--str-p text) (/= (MC:--trim text) "")))
          (setq errors (cons (strcat "missing_expected_header: " field) errors)))
        (setq mapping (cons (cons field numbers) mapping)))))
  (if (null (assoc "designation" mapping)) (setq errors (cons "missing_designation_mapping" errors)))
  (foreach kv (MC:--ref-val headers 'kv)
    (if (not (assoc (car kv) mapping)) (setq errors (cons "unmapped_expected_header" errors))))
  (if (and (null errors) group-count (> group-count 0))
    (progn
      (setq index 0 seen nil)
      (repeat group-count
        (setq cols nil)
        (foreach kv mapping (setq cols (cons (nth index (cdr kv)) cols)))
        (if (and seen (<= (apply 'min cols) seen))
          (setq errors (cons "overlapping_or_unordered_column_groups" errors)))
        (setq seen (apply 'max cols) index (1+ index)))))
  (setq text (MC:--sect-val spec "grid_parent_continuation"))
  (if text
    (progn
      (setq continuation (MC:--grid-number-list text T))
      (if (/= (length continuation) 6)
        (setq errors (cons "invalid_parent_continuation_declaration" errors)))))
  (list (cons 'errors (reverse errors)) (cons 'region region) (cons 'tolerance tolerance)
        (cons 'layout (MC:--sect-val spec "layout")) (cons 'spans (reverse spans))
        (cons 'text_policy policy) (cons 'merge_policy merge-policy) (cons 'designation_policy designation-policy)
        (cons 'perimeter perimeter) (cons 'title_policy title-policy)
        (cons 'blank_policy blank-policy) (cons 'group_policy group-policy)
        (cons 'multiple_policy multiple-policy)
        (cons 'header header) (cons 'data_start row-start) (cons 'data_end row-end)
        (cons 'mapping (reverse mapping)) (cons 'headers (MC:--ref-val headers 'kv))
        (cons 'group_count group-count) (cons 'source_set_id sid) (cons 'continuation continuation)
        (cons 'schema_side (MC:--sect-val spec "side")) (cons 'schema_material_class (MC:--sect-val spec "material_class")))
)

(defun MC:--grid-cell-at (cells row column / cell found)
  (foreach cell cells
    (if (and (<= (MC:--ref-val cell 'row) row) (>= (MC:--ref-val cell 'row_end) row)
             (<= (MC:--ref-val cell 'column) column) (>= (MC:--ref-val cell 'column_end) column))
      (setq found (cons cell found))))
  (if (= (length found) 1) (car found))
)

(defun MC:--grid-field-end (cells header field column / cell)
  (setq cell (MC:--grid-cell-at cells header column))
  (if (and (equal field "extra_item") (MC:--ref-val cell 'merge_approved)
           (= column (MC:--ref-val cell 'column))
           (= header (MC:--ref-val cell 'row)) (= header (MC:--ref-val cell 'row_end)))
    (MC:--ref-val cell 'column_end) column))

(defun MC:--grid-group-empty-p (cells mapping row group header / kv cell empty col last-col)
  (setq empty T)
  (foreach kv mapping
    (setq col (nth group (cdr kv)) last-col (MC:--grid-field-end cells header (car kv) col))
    (while (<= col last-col)
      (setq cell (MC:--grid-cell-at cells row col) col (1+ col))
      (if (MC:--ref-val cell 'texts) (setq empty nil))))
  empty
)

(defun MC:--grid-row-empty-p (cells mapping row count header / group empty)
  (setq group 0 empty T)
  (repeat count
    (if (not (MC:--grid-group-empty-p cells mapping row group header)) (setq empty nil))
    (setq group (1+ group)))
  empty
)

(defun MC:--grid-component-context (items material first last start end / item span ms populated left right ls rs
                                     reason category path kind sequential cursor)
  (setq ms (MC:--ref-val material 'span) category "ambiguous_component_hierarchy"
        cursor (car ms) sequential T)
  (foreach item items
    (setq span (MC:--ref-val item 'span))
    (if (or (< (cadr span) first) (> (nth 3 span) last)
            (< (car span) start) (> (nth 2 span) end))
      (setq reason "ITEM extends outside the mapped group or data rows"
            category "item_span_crosses_record_range"))
    (if (MC:--ref-val item 'raw_text)
      (progn
        (setq populated (cons item populated))
        (if (not (and (= (cadr span) first) (= (nth 3 span) last)
                      (= (car span) cursor) (<= (nth 2 span) (nth 2 ms))))
          (setq sequential nil))
        (setq cursor (1+ (nth 2 span))))))
  (setq populated (reverse populated) left (car populated) right (cadr populated)
        ls (MC:--ref-val left 'span) rs (MC:--ref-val right 'span))
  (cond
    (reason nil)
    ((null left) nil)
    ((and right sequential (= cursor (1+ (nth 2 ms))))
     (setq kind "row_local_observations"))
    ((or (> (car ls) (car ms)) (< (nth 2 ls) (nth 2 ms)))
     (setq category "item_span_crosses_record_range" reason "ITEM only partially covers the material rows"))
    ((/= (cadr ls) first)
     (setq reason "Populated subcomponent has no enclosing ITEM at the group anchor"))
    ((null right)
     (setq kind (if (or (< (car ls) (car ms)) (> (nth 2 ls) (nth 2 ms)))
                  "shared_standalone" "standalone")
           path (list (MC:--ref-val left 'raw_text))))
    ((or (cddr populated) (/= (cadr rs) (1+ (nth 3 ls))))
     (setq reason "Competing or nonadjacent populated ITEM cells"))
    ((or (< (car rs) (car ls)) (> (nth 2 rs) (nth 2 ls))
         (> (car rs) (car ms)) (< (nth 2 rs) (nth 2 ms)))
     (setq reason "Child rows must enclose the material and lie within the parent rows"))
    (T (setq kind (if (or (< (car rs) (car ms)) (> (nth 2 rs) (nth 2 ms)))
                    "shared_child" "parent_child")
             path (list (MC:--ref-val left 'raw_text) (MC:--ref-val right 'raw_text)))))
  (list (cons 'reason reason) (cons 'category category) (cons 'kind kind) (cons 'path path)
        (cons 'parent (if (member kind '("parent_child" "shared_child")) left))
        (cons 'child (if (member kind '("parent_child" "shared_child")) right))
        (cons 'standalone (if (= (length populated) 1) left))))
 
(defun MC:--grid-continuation (decl grid config start end / group span stop first last cells source row col cell
                                child material material-col reason)
  ;; One declaration belongs to the selected reference_set and its configured layout.
  (setq group (car decl) span (list (nth 1 decl) (nth 2 decl) (nth 3 decl) (nth 4 decl))
        stop (nth 5 decl) cells (MC:--ref-val grid 'cells)
        first (nth (1- group) (cdr (assoc "extra_item" (MC:--ref-val config 'mapping))))
        material-col (nth (1- group) (cdr (assoc "designation" (MC:--ref-val config 'mapping)))))
  (cond
    ((not (and (MC:--ref-val config 'source_set_id)
               (equal (MC:--ref-val grid 'layout) (MC:--ref-val config 'layout))))
     (setq reason "continuation_reference_set_or_layout_mismatch"))
    ((not (and first material-col (= first (cadr span))))
     (setq reason "continuation_group_anchor_mismatch"))
    ((not (and (<= start (car span)) (<= (car span) (nth 2 span))
               (< (nth 2 span) stop) (<= stop end)))
     (setq reason "invalid_continuation_row_coverage"))
    (T
      (setq last (MC:--grid-field-end cells (MC:--ref-val config 'header) "extra_item" first)
            source (MC:--grid-cell-at cells (car span) first))
      (if (not (and (equal (MC:--ref-val source 'span) span) (MC:--ref-val source 'raw_text)
                    (< (nth 3 span) last)))
        (setq reason "invalid_continuation_physical_parent"))
      (setq row (car span))
      (while (and (null reason) (<= row stop))
        (setq child (MC:--grid-cell-at cells row (1+ (nth 3 span)))
              material (MC:--grid-cell-at cells row material-col))
        (if (not (and (equal (MC:--ref-val child 'span) (list row (1+ (nth 3 span)) row last))
                      (MC:--ref-val child 'raw_text)
                      (equal (MC:--ref-val material 'span) (list row material-col row material-col))
                      (MC:--ref-val material 'raw_text)))
          (setq reason "continuation_requires_distinct_child_and_material_per_row"))
        (if (> row (nth 2 span))
          (progn
            (setq col first)
            (while (and (null reason) (<= col (nth 3 span)))
              (setq cell (MC:--grid-cell-at cells row col))
              (if (not (and cell (null (MC:--ref-val cell 'texts))
                            (> (MC:--ref-val cell 'row) (nth 2 span))
                            (<= (MC:--ref-val cell 'row_end) stop)
                            (>= (MC:--ref-val cell 'column) first)
                            (<= (MC:--ref-val cell 'column_end) (nth 3 span))))
                (setq reason "competing_or_unresolved_continuation_parent"))
              (setq col (1+ col)))))
        (setq row (1+ row)))))
  (list (cons 'reason reason) (cons 'source_set_id (MC:--ref-val config 'source_set_id))
        (cons 'layout (MC:--ref-val config 'layout)) (cons 'group group) (cons 'physical_span span)
        (cons 'logical_rows (list (car span) stop)) (cons 'raw_text (MC:--ref-val source 'raw_text))
        (cons 'raw_fragments (MC:--ref-val source 'raw_fragments))
        (cons 'handles (mapcar '(lambda (x) (MC:--ref-val x 'handle)) (MC:--ref-val source 'texts)))))

(defun MC:--grid-records (grid config filename / cells mapping count end start header errors warnings kv cols column cell expected
                           r group material designation prefix records observations values rr seen other
                           fields key entry row-end material-col group-columns col last-col anchor mapped parent child standalone items context details approved logical item)
  (setq cells (MC:--ref-val grid 'cells) mapping (MC:--ref-val config 'mapping)
        count (MC:--ref-val config 'group_count) header (MC:--ref-val config 'header)
        start (MC:--ref-val config 'data_start) end (MC:--ref-val config 'data_end)
        end (if (eq end 'auto) (MC:--ref-val grid 'rows) end))
  (if (not (and (equal (MC:--ref-val grid 'status) "candidate")
                (null (MC:--ref-val config 'errors)) end (<= start end) (<= end (MC:--ref-val grid 'rows))))
    (setq errors (list "unavailable_grid_or_invalid_data_range"))
    (progn
      (if (equal (MC:--ref-val config 'title_policy) "include")
        (progn
          (setq cell (MC:--grid-cell-at cells 1 1))
          (if (not (and cell
                        (= (MC:--ref-val cell 'column_end) (MC:--ref-val grid 'columns))
                        (MC:--ref-val cell 'merge_approved)
                        (MC:--str-p (MC:--ref-val cell 'raw_text))
                        (/= (MC:--trim (MC:--ref-val cell 'raw_text)) "")))
            (setq errors (cons "included_title_requires_declared_full_width_cell" errors)))))
      (foreach kv mapping
        (setq expected (cadr (assoc (car kv) (MC:--ref-val config 'headers))))
        (foreach column (cdr kv)
          (setq cell (MC:--grid-cell-at cells header column))
          (if (not (and cell (or (not (MC:--ref-val cell 'merged))
                        (and (> (MC:--grid-field-end cells header (car kv) column) column)
                             (member (MC:--ref-val cell 'span) (MC:--ref-val config 'spans))
                             (equal (MC:--ref-val cell 'raw_text) expected)))
                        (MC:--str-p (MC:--ref-val cell 'raw_text))
                        (equal (MC:--trim (MC:--ref-val cell 'raw_text)) expected)))
            (setq errors (cons "schema_mismatch_header_or_column" errors)))
          (setq last-col (MC:--grid-field-end cells header (car kv) column))
          (foreach mapped mapping
            (foreach col (cdr mapped)
              (if (and (> col column) (<= col last-col))
                (setq errors (cons "item_header_overlaps_mapped_column" errors)))))))
      (if (and (null errors) (MC:--ref-val config 'continuation))
        (progn
          (setq approved (MC:--grid-continuation (MC:--ref-val config 'continuation) grid config start end))
          (if (MC:--ref-val approved 'reason)
            (setq errors (cons (MC:--ref-val approved 'reason) errors)
                  details (list (cons (cons 'file filename) approved))))))
      (if (null errors)
        (progn
          (setq r start prefix (strcat "TEST-" (MC:--ref-val config 'schema_side) "-"))
          (while (<= r end)
            (setq group 0)
            (repeat count
              (setq material-col (nth group (cdr (assoc "designation" mapping)))
                    material (MC:--grid-cell-at cells r material-col)
                    designation (MC:--ref-val material 'raw_text))
              (cond
                ((and (MC:--grid-row-empty-p cells mapping r count header)
                      (equal (MC:--ref-val config 'blank_policy) "skip")) nil)
                ((and (MC:--grid-group-empty-p cells mapping r group header)
                      (equal (MC:--ref-val config 'group_policy) "skip")) nil)
                ((not (and (MC:--str-p designation) (/= (MC:--trim designation) "")))
                 (setq errors (cons "empty_material_cell" errors)))
                ((and (> (length (MC:--ref-val material 'raw_fragments)) 1)
                      (not (equal (MC:--ref-val config 'multiple_policy) "raw_fragments")))
                 (setq errors (cons "multiple_material_requires_raw_fragments_policy" errors)))
                ((and (MC:--ref-val material 'merged) (equal (MC:--ref-val config 'merge_policy) "reject"))
                 (setq errors (cons "merged_material_requires_anchor_once_policy" errors)))
                ((or (< (MC:--ref-val material 'row) start) (> (MC:--ref-val material 'row_end) end))
                 (setq errors (cons "material_span_crosses_data_range" errors)))
                ((and (equal (MC:--ref-val config 'designation_policy) "fictional_test")
                      (not (and (> (strlen designation) (strlen prefix)) (equal (substr designation 1 (strlen prefix)) prefix))))
                 (setq errors (cons "schema_mismatch_fictional_designation" errors)))
                ((= r (MC:--ref-val material 'row))
                 (setq observations nil)
                 (foreach kv mapping
                   (setq anchor (nth group (cdr kv)) last-col (MC:--grid-field-end cells header (car kv) anchor)
                         values nil seen nil rr r)
                   (while (<= rr (MC:--ref-val material 'row_end))
                     (setq column anchor)
                     (while (<= column last-col)
                       (setq cell (MC:--grid-cell-at cells rr column))
                     (if (null cell) (setq errors (cons "unresolved_mapped_cell" errors))
                       (progn
                         (if (and (not (equal (car kv) "designation"))
                                  (equal (MC:--ref-val cell 'span) (MC:--ref-val material 'span)))
                           (setq errors (cons "material_span_covers_another_field" errors)))
                         (if (not (member (MC:--ref-val cell 'span) seen))
                           (progn
                             (setq values (cons (list (cons 'span (MC:--ref-val cell 'span))
                                                      (cons 'raw_text (MC:--ref-val cell 'raw_text))
                                                      (cons 'raw_fragments (MC:--ref-val cell 'raw_fragments))
                                                      (cons 'texts (MC:--ref-val cell 'texts))
                                                      (cons 'handles (mapcar '(lambda (x) (MC:--ref-val x 'handle)) (MC:--ref-val cell 'texts)))) values))
                             (setq seen (cons (MC:--ref-val cell 'span) seen))))))
                       (setq column (1+ column)))
                     (setq rr (1+ rr)))
                   (setq observations (cons (cons (car kv) (reverse values)) observations)))
                 (foreach other (cdr (assoc "designation" mapping))
                   (if (and (/= other material-col) (<= (MC:--ref-val material 'column) other)
                            (>= (MC:--ref-val material 'column_end) other))
                     (setq errors (cons "merged_material_crosses_repeated_groups" errors))))
                 (setq items (cdr (assoc "extra_item" observations))
                       anchor (nth group (cdr (assoc "extra_item" mapping)))
                       context (if anchor (MC:--grid-component-context items material anchor
                                 (MC:--grid-field-end cells header "extra_item" anchor) start end))
                       parent (MC:--ref-val context 'parent) child (MC:--ref-val context 'child)
                       standalone (MC:--ref-val context 'standalone))
                 (setq logical (if (and approved (= (1+ group) (MC:--ref-val approved 'group))
                                        (<= (car (MC:--ref-val approved 'logical_rows)) r)
                                        (<= r (cadr (MC:--ref-val approved 'logical_rows)))) approved))
                 (if logical
                   (progn
                     (setq parent logical child nil standalone nil)
                     (foreach item items
                       (if (= (cadr (MC:--ref-val item 'span)) (1+ (nth 3 (MC:--ref-val logical 'physical_span))))
                         (setq child item)))
                     (setq context (list (cons 'kind "parent_child")
                                         (cons 'path (list (MC:--ref-val parent 'raw_text)
                                                           (MC:--ref-val child 'raw_text)))))))
                 (if (MC:--ref-val context 'reason)
                   (progn
                     (setq errors (cons (MC:--ref-val context 'category) errors))
                     (setq details (cons (list (cons 'category (car errors)) (cons 'reason (MC:--ref-val context 'reason))
                       (cons 'file filename) (cons 'layout (MC:--ref-val config 'layout)) (cons 'group (1+ group))
                       (cons 'material_row r) (cons 'material_span (MC:--ref-val material 'span))
                       (cons 'material_fragments (MC:--ref-val material 'raw_fragments))
                       (cons 'material_handles (MC:--ref-val (car (cdr (assoc "designation" observations))) 'handles))
                       (cons 'items (mapcar '(lambda (x) (list (assoc 'span x) (assoc 'raw_fragments x)
                                                              (assoc 'handles x))) items))) details))))
                 (setq records (cons (list (cons 'parent_component (MC:--ref-val parent 'raw_text))
                                           (cons 'child_component (MC:--ref-val child 'raw_text))
                                           (cons 'standalone_source_handles (MC:--ref-val standalone 'handles))
                                           (cons 'logical_parent_continuation logical)
                                           (cons 'component_kind (MC:--ref-val context 'kind))
                                           (cons 'component_path (MC:--ref-val context 'path))
                                           (cons 'parent_source_handles (MC:--ref-val parent 'handles))
                                           (cons 'child_source_handles (MC:--ref-val child 'handles))
                                           (cons 'material_source_handles
                                             (mapcar '(lambda (x) (MC:--ref-val x 'handle)) (MC:--ref-val material 'texts)))
                                           (cons 'file filename) (cons 'layout (MC:--ref-val config 'layout))
                                           (cons 'group (1+ group)) (cons 'span (MC:--ref-val material 'span))
                                           (cons 'raw_designation
                                             (if (> (length (MC:--ref-val material 'raw_fragments)) 1)
                                               nil designation))
                                           (cons 'raw_material_observations
                                             (MC:--ref-val material 'raw_fragments))
                                           (cons 'field_observations (reverse observations))
                                           (cons 'source_set_id (MC:--ref-val config 'source_set_id))
                                           (cons 'schema_declared_side (MC:--ref-val config 'schema_side))
                                           (cons 'schema_declared_material_class (MC:--ref-val config 'schema_material_class))
                                           (cons 'side nil) (cons 'material_class nil)
                                           (cons 'verified nil)) records))))
              (setq group (1+ group)))
            (setq r (1+ r)))))))
  (list (cons 'hierarchy_diagnostics (reverse details)) (cons 'candidate_records (if errors nil (reverse records)))
        (cons 'errors (reverse errors)) (cons 'verified nil))
)

;;; Owned child COM objects are registered immediately, then released in reverse
;;; order even after inspection fails. Dynamic locals belong to --ref-inspect-doc.
(defun MC:--ref-own (object)
  (if (MC:--workspace-vla-p object)
    (setq MC:--ref-owned (cons object MC:--ref-owned)))
  object
)

(defun MC:--ref-data (value)
  (if (eq (type value) 'VARIANT) (setq value (vlax-variant-value value)))
  (if (eq (type value) 'SAFEARRAY) (setq value (vlax-safearray->list value)))
  value
)

(defun MC:--ref-property (object property / result)
  (setq result (vl-catch-all-apply 'vlax-get-property (list object property)))
  (if (vl-catch-all-error-p result)
    (progn
      (setq MC:--ref-errors (cons (MC:--exception-message (strcat "property " (vl-symbol-name property)) result) MC:--ref-errors))
      nil)
    (MC:--ref-data result))
)

(defun MC:--ref-bounds (object / lo hi)
  (vla-GetBoundingBox object 'lo 'hi)
  (list (MC:--ref-data lo) (MC:--ref-data hi))
)

(defun MC:--ref-merged (object row column / top bottom left right merged)
  (setq merged (vlax-invoke-method object 'IsMergedCell row column 'top 'bottom 'left 'right))
  (list (cons 'merged (not (equal (MC:--ref-data merged) :vlax-false)))
        (cons 'range (list top bottom left right)))
)

(defun MC:--ref-entity-core (object layout / kind out property pair bounds rows columns row column cells value merge)
  (setq kind (MC:--ref-property object 'ObjectName)
        out (list (cons 'type kind) (cons 'layout layout)
                  (cons 'handle (MC:--ref-property object 'Handle))
                  (cons 'layer (MC:--ref-property object 'Layer))))
  (cond
    ((equal kind "AcDbLine")
     (setq out (append out (list (cons 'start (MC:--ref-property object 'StartPoint))
                                 (cons 'end (MC:--ref-property object 'EndPoint))))))
    ((member kind '("AcDbText" "AcDbMText"))
     (foreach pair '((raw_text TextString) (insertion InsertionPoint) (rotation Rotation)
                    (height Height) (normal Normal))
       (setq out (cons (cons (car pair) (MC:--ref-property object (cadr pair))) out)))
     (if (equal kind "AcDbText")
       (setq out (append out (list (cons 'alignment (MC:--ref-property object 'Alignment))
                                   (cons 'alignment_point (MC:--ref-property object 'TextAlignmentPoint)))))
       (setq out (cons (cons 'attachment (MC:--ref-property object 'AttachmentPoint)) out)))
     (setq bounds (vl-catch-all-apply 'MC:--ref-bounds (list object)))
     (if (vl-catch-all-error-p bounds)
       (setq MC:--ref-errors (cons (MC:--exception-message "text bounding box" bounds) MC:--ref-errors))
       (setq out (cons (cons 'bounds bounds) out))))
    ((equal kind "AcDbTable")
     (setq rows (MC:--ref-property object 'Rows) columns (MC:--ref-property object 'Columns))
     (setq out (append out (list (cons 'rows rows) (cons 'columns columns))))
     (if (and (eq (type rows) 'INT) (eq (type columns) 'INT) (> rows 0) (> columns 0)
              (<= (* rows columns) 10000))
       (progn
         (setq row 0)
         (while (< row rows)
           (setq column 0)
           (while (< column columns)
             (setq value (vl-catch-all-apply 'vlax-invoke-method (list object 'GetText row column))
                   merge (vl-catch-all-apply 'MC:--ref-merged (list object row column)))
             (if (vl-catch-all-error-p value)
               (progn (setq MC:--ref-errors (cons (MC:--exception-message "table GetText" value) MC:--ref-errors))
                      (setq value nil)))
             (if (vl-catch-all-error-p merge)
               (progn (setq MC:--ref-errors (cons (MC:--exception-message "table IsMergedCell" merge) MC:--ref-errors))
                      (setq merge (list (cons 'merged 'unknown)))))
             (setq cells (cons (append (list (cons 'row (1+ row)) (cons 'column (1+ column))
                                              (cons 'raw_text (MC:--ref-data value))) merge) cells))
             (setq column (1+ column)))
           (setq row (1+ row)))
         (setq out (cons (cons 'cells (reverse cells)) out)))
       (setq MC:--ref-errors (cons "invalid_or_excessive_table_dimensions" MC:--ref-errors)))))
  out
)

(defun MC:--ref-scan (doc / layouts count index layout block entity objects object-index name entities groups grid group-errors)
  (setq layouts (MC:--ref-own (vla-get-Layouts doc))
        count (vla-get-Count layouts) index 0)
  (if (> count 100) (setq MC:--ref-errors (cons "layout_limit_exceeded" MC:--ref-errors)))
  (while (and (< index count) (< index 100))
    (setq layout (MC:--ref-own (vla-Item layouts index))
          name (vla-get-Name layout)
          block (MC:--ref-own (vla-get-Block layout))
          objects (vla-get-Count block) object-index 0 entities nil group-errors nil)
    (if (> objects 2000) (setq group-errors (list "entity_limit_exceeded")))
    (while (and (< object-index objects) (< object-index 2000))
      (setq entity (MC:--ref-own (vla-Item block object-index)))
      (setq entities (cons (MC:--ref-entity entity name) entities))
      (setq object-index (1+ object-index)))
    (setq entities (reverse entities))
    (setq grid (MC:--ref-grid entities))
    (setq groups (cons (list (cons 'layout name) (cons 'entities entities) (cons 'reconstruction grid) (cons 'errors group-errors)) groups))
    (setq index (1+ index)))
  (reverse groups)
)

(defun MC:--ref-inspect-doc (doc name / MC:--ref-owned MC:--ref-errors groups released object result)
  (setq groups (vl-catch-all-apply 'MC:--ref-scan (list doc)))
  (foreach object MC:--ref-owned
    (setq released (vl-catch-all-apply 'vlax-release-object (list object)))
    (if (vl-catch-all-error-p released)
      (setq MC:--ref-errors (cons (MC:--exception-message "inspection COM release" released) MC:--ref-errors))))
  (if (vl-catch-all-error-p groups)
    (progn
      (setq MC:--ref-errors (cons (MC:--exception-message "drawing inspection" groups) MC:--ref-errors))
      (setq groups nil)))
  (setq result (MC:--dbx-result (if MC:--ref-errors "inspection_incomplete" "ok") nil))
  (append (list (cons 'file name) (cons 'layouts groups)
                (cons 'inspection_only T) (cons 'extraction_verified nil))
          (MC:--assoc-set result 'errors (reverse MC:--ref-errors)))
)

(defun MC:--ref-cell (table row column / cell found)
  (foreach cell (MC:--ref-val table 'cells)
    (if (and (= row (MC:--ref-val cell 'row)) (= column (MC:--ref-val cell 'column)))
      (setq found cell)))
  found
)

(defun MC:--ref-map-table (table spec columns filename sid / errors header start end count mode kv field value
                            number matches cell mapping row fields records designation prefix)
  (setq count (MC:--ref-val table 'rows)
        header (MC:--int-value (MC:--sect-val spec "header_row"))
        start (MC:--int-value (MC:--sect-val spec "data_start_row"))
        end (MC:--sect-val spec "data_end_row")
        end (if (equal end "auto") count (MC:--int-value end))
        mode (MC:--sect-val columns "column_mode"))
  (if (not (and (member mode '("index" "header")) header start end
                (> header 0) (< header start) (<= start end) (<= end count)))
    (setq errors (list "schema_mismatch: invalid row range or column mode")))
  (foreach kv (cdr (assoc 'kv columns))
    (setq field (car kv) value (cadr kv) number nil matches nil)
    (if (not (equal field "column_mode"))
      (progn
        (cond
          ((equal mode "index") (setq number (MC:--int-value value)))
          ((and header (equal mode "header"))
           (foreach cell (MC:--ref-val table 'cells)
             (if (and (= (MC:--ref-val cell 'row) header)
                      (equal (MC:--ref-val cell 'raw_text) value))
               (setq matches (cons (MC:--ref-val cell 'column) matches))))
           (if (= (length matches) 1) (setq number (car matches)))))
        (if (and number (> number 0) (<= number (MC:--ref-val table 'columns)))
          (setq mapping (cons (cons field number) mapping))
          (setq errors (cons (strcat "schema_mismatch: unresolved column " field) errors))))))
  (if (null (assoc "designation" mapping))
    (setq errors (cons "schema_mismatch: designation mapping missing" errors)))
  (if (null errors)
    (progn
      (setq row start prefix (strcat "TEST-" (MC:--sect-val spec "side") "-"))
      (while (<= row end)
        (setq fields nil)
        (foreach kv mapping
          (setq cell (MC:--ref-cell table row (cdr kv)))
          (if (or (null cell) (MC:--ref-val cell 'merged)
                  (not (MC:--str-p (MC:--ref-val cell 'raw_text))))
            (setq errors (cons "schema_mismatch: merged, unavailable or uncertain cell" errors)))
          (setq fields (cons (cons (car kv) (MC:--ref-val cell 'raw_text)) fields)))
        (setq designation (cdr (assoc "designation" fields)))
        ;; Existing synthetic documentation permits TEST-EN/TEST-ASTM identities.
        ;; Realistic material names remain in inspection, without a guessed class.
        (if (not (and (MC:--str-p designation) (> (strlen designation) (strlen prefix))
                      (equal (substr designation 1 (strlen prefix)) prefix)))
          (setq errors (cons "schema_mismatch: designation differs from documented fictional TEST identities" errors)))
        (setq records
          (cons (list (cons 'fields (reverse fields)) (cons 'raw_designation designation)
                      (cons 'file filename) (cons 'layout (MC:--ref-val table 'layout))
                      (cons 'handle (MC:--ref-val table 'handle)) (cons 'row row)
                      (cons 'column_mapping mapping) (cons 'source_set_id sid)
                      (cons 'schema_side (MC:--sect-val spec "side"))
                      (cons 'schema_material_class (MC:--sect-val spec "material_class"))
                      (cons 'material_class nil) (cons 'material_class_verified nil)) records))
        (setq row (1+ row)))))
  (list (cons 'errors (reverse errors)) (cons 'records (if (null errors) (reverse records) nil)))
)

(defun MC:--ref-extract-native (inspection filename schema / root sid spec columns layouts group entity candidates
                              index title cell match result errors kv)
  (setq sid (cadr (assoc filename (MC:--dbx-files)))
        spec (MC:--sect-find (cdr (assoc 'sections schema)) (strcat "reference_set:" sid))
        columns (MC:--sect-find (cdr (assoc 'sections schema)) (strcat "columns:" sid)))
  (if (not (equal (cdr (assoc 'status schema)) "ok"))
    (setq errors (list "schema_unavailable")))
  (foreach kv (MC:--ref-val spec 'kv)
    (if (equal (vl-string-search "grid_" (car kv)) 0)
      (setq errors (cons "native_schema_contains_grid_keys" errors))))
  (foreach group (MC:--ref-val inspection 'layouts)
    (setq index 0)
    (if (member (MC:--sect-val spec "layout") (list "*" (MC:--ref-val group 'layout)))
      (foreach entity (MC:--ref-val group 'entities)
        (if (equal (MC:--ref-val entity 'type) "AcDbTable")
          (progn
            (setq index (1+ index) title "" match nil)
            (foreach cell (MC:--ref-val entity 'cells)
              (if (and (= (MC:--ref-val cell 'row) 1) (MC:--str-p (MC:--ref-val cell 'raw_text)))
                (setq title (strcat title " " (MC:--ref-val cell 'raw_text)))))
            (cond
              ((equal (MC:--sect-val spec "table_select") "index")
               (setq match (equal index (MC:--int-value (MC:--sect-val spec "table_index")))))
              ((and (equal (MC:--sect-val spec "table_select") "title_contains")
                    (MC:--sect-val spec "table_match") (/= (MC:--sect-val spec "table_match") ""))
               (setq match (vl-string-search (MC:--sect-val spec "table_match") title))))
            (if match
              (progn
                (setq errors (append errors (MC:--ref-val entity 'errors) (MC:--ref-val group 'errors)))
                (setq candidates (cons entity candidates)))))))))
  (if (/= (length candidates) 1)
    (setq errors (cons "schema_mismatch: require exactly one selected native table; LINE/TEXT extraction requires an explicit schema extension" errors)))
  (if (and (null errors) (equal (MC:--ref-val inspection 'status) "ok"))
    (progn
      (setq result (MC:--ref-map-table (car candidates) spec columns filename sid))
      (setq errors (MC:--ref-val result 'errors)))
    (setq errors (append errors (MC:--ref-val inspection 'errors))))
  (append (list (cons 'inspection inspection)
                (cons 'records (if (null errors) (MC:--ref-val result 'records)))
                (cons 'extraction_verified (if (null errors) T nil)))
          (MC:--assoc-set (MC:--dbx-result (if errors "schema_mismatch" "ok") nil) 'errors errors))
)

;;; Resolve only the selected layout. Raw inspection and discovery remain available
;;; even when schema selection, topology or material-column validation fails.
(defun MC:--ref-extract-data (inspection filename / root schema sid spec source config group selected grid mapped errors result)
  (setq root (MC:--dbx-root)
        schema (MC:--parse-config-core (strcat root "\\synthetic_reference_schema.txt")
                  "synthetic" nil nil 'dbx-meta MC:*session*)
        sid (cadr (assoc filename (MC:--dbx-files)))
        spec (MC:--sect-find (cdr (assoc 'sections schema)) (strcat "reference_set:" sid))
        source (MC:--sect-val spec "table_source"))
  (cond
    ((or (null source) (equal source "native_table"))
     (setq result (MC:--ref-extract-native inspection filename schema))
     (setq result (MC:--assoc-set result 'candidate_records (MC:--ref-val result 'records)))
     (setq result (MC:--assoc-set result 'extraction_verified nil))
     result)
    ((not (equal source "orthogonal_grid"))
     (cons (cons 'inspection inspection) (MC:--dbx-result "schema_mismatch" "invalid_table_source")))
    (T
     (setq config (MC:--grid-config schema sid) errors (MC:--ref-val config 'errors))
     (foreach group (MC:--ref-val inspection 'layouts)
       (if (equal (MC:--ref-val group 'layout) (MC:--ref-val config 'layout))
         (setq selected (cons group selected))))
     (if (/= (length selected) 1) (setq errors (cons "selected_layout_missing_or_ambiguous" errors)))
     (setq errors (append errors (MC:--ref-val (car selected) 'errors)))
     (if (null errors)
       (progn
         (setq grid (MC:--grid-build-policy (MC:--ref-val (car selected) 'entities)
                       (MC:--ref-val config 'region) (MC:--ref-val config 'tolerance)
                       (MC:--ref-val config 'spans) (MC:--ref-val config 'text_policy)
                       (MC:--ref-val config 'perimeter)))
         (setq grid (cons (cons 'layout (MC:--ref-val config 'layout)) grid)
               errors (MC:--ref-val grid 'errors))
         (if (null errors)
           (progn
             (setq mapped (MC:--grid-records grid config filename))
             (setq errors (MC:--ref-val mapped 'errors))))))
     (append (list (cons 'inspection inspection) (cons 'grid_configuration config)
                   (cons 'reconstruction grid)
                   (cons 'hierarchy_diagnostics (MC:--ref-val mapped 'hierarchy_diagnostics))
                   (cons 'candidate_records (if errors nil (MC:--ref-val mapped 'candidate_records)))
                   (cons 'extraction_verified nil))
             (MC:--assoc-set (MC:--dbx-result (if errors "schema_mismatch" "candidate") nil)
                             'errors errors))))
)

;;; Each entity owns its property diagnostics. Unrelated layout entities cannot
;;; invalidate an independently selected region solely through missing properties.
(defun MC:--ref-entity (object layout / MC:--ref-errors result bounds)
  (setq result (vl-catch-all-apply 'MC:--ref-entity-core (list object layout)))
  (if (vl-catch-all-error-p result)
    (progn
      (setq MC:--ref-errors (cons (MC:--exception-message "entity inspection" result) MC:--ref-errors))
      (setq result (list (cons 'layout layout) (cons 'type (MC:--ref-property object 'ObjectName))
                         (cons 'handle (MC:--ref-property object 'Handle))))))
  (if (and (not (equal (MC:--ref-val result 'type) "AcDbLine")) (null (assoc 'bounds result)))
    (progn
      (setq bounds (vl-catch-all-apply 'MC:--ref-bounds (list object)))
      (if (vl-catch-all-error-p bounds)
        (setq MC:--ref-errors (cons (MC:--exception-message "entity bounding box" bounds) MC:--ref-errors))
        (setq result (cons (cons 'bounds bounds) result)))))
  (cons (cons 'errors (reverse MC:--ref-errors)) result)
)

(defun MC:--ref-counts (values / result value old)
  (foreach value values
    (setq old (assoc value result))
    (setq result (MC:--assoc-set result value (if old (1+ (cdr old)) 1))))
  result
)

(defun MC:--ref-error-counts (errors / categories error)
  (foreach error errors
    (if (MC:--str-p error) (setq categories (cons (car (MC:--split error ":")) categories))))
  (MC:--ref-counts (reverse categories))
)

;;; Pure compact rendering of a stored result. No session bootstrap or COM calls.
(defun MC:reference-test-summary (test-result / tests item inspection group layouts entities grid
                                    cells merged cell errors summaries entity candidate)
  (setq tests (if (assoc 'tests test-result) (MC:--ref-val test-result 'tests) (list test-result)))
  (foreach item tests
    (setq inspection (if (assoc 'inspection item) (MC:--ref-val item 'inspection) item)
          layouts nil)
    (foreach group (MC:--ref-val inspection 'layouts)
      (setq entities (MC:--ref-val group 'entities) errors (MC:--ref-val group 'errors)
            grid (MC:--ref-val item 'reconstruction) merged 0)
      (if (not (equal (MC:--ref-val grid 'layout) (MC:--ref-val group 'layout))) (setq grid nil))
      (if (null grid) (setq grid (MC:--ref-val group 'reconstruction)))
      (setq cells (MC:--ref-val grid 'cells))
      (foreach cell cells (if (MC:--ref-val cell 'merged) (setq merged (1+ merged))))
      (foreach entity entities (setq errors (append errors (MC:--ref-val entity 'errors))))
      (setq layouts
        (cons (list (cons 'layout (MC:--ref-val group 'layout))
                    (cons 'entity_count (length entities))
                    (cons 'entity_counts (MC:--ref-counts (mapcar '(lambda (x) (MC:--ref-val x 'type)) entities)))
                    (cons 'candidate_regions (mapcar '(lambda (x) (MC:--ref-val x 'region))
                                                      (MC:--ref-val (MC:--ref-val group 'reconstruction) 'candidate_regions)))
                    (cons 'reconstruction_status (MC:--ref-val grid 'status))
                    (cons 'configured_region (MC:--ref-val grid 'region))
                    (cons 'boundary_count (MC:--ref-val grid 'boundary_count))
                    (cons 'source_boundary_count (MC:--ref-val grid 'source_boundary_count))
                    (cons 'cell_count (length cells)) (cons 'merged_cell_count merged)
                    (cons 'error_counts (MC:--ref-error-counts (append errors (MC:--ref-val grid 'errors))))
                    (cons 'warning_counts (MC:--ref-error-counts (MC:--ref-val grid 'warnings)))) layouts)))
    (setq summaries
      (cons (list (cons 'file (MC:--ref-val item 'file))
                  (cons 'objectdbx_available (MC:--ref-val item 'objectdbx_available))
                  (cons 'layouts (reverse layouts))
                  (cons 'extraction_status (MC:--ref-val item 'status))
                  (cons 'hierarchy_diagnostics (MC:--ref-val item 'hierarchy_diagnostics))
                  (cons 'candidate_record_count (length (MC:--ref-val item 'candidate_records)))
                  (cons 'error_counts (MC:--ref-error-counts (MC:--ref-val item 'errors)))
                  (cons 'extraction_verified (MC:--ref-val item 'extraction_verified))
                  (cons 'confidential_production_authorized (MC:--ref-val item 'confidential_production_authorized))
                  (cons 'integrity_verified (MC:--ref-val item 'integrity_verified))
                  (cons 'reference_processing_allowed (MC:--ref-val item 'reference_processing_allowed))
                  (cons 'reference_data_ready (MC:--ref-val item 'reference_data_ready))
                  (cons 'conversion_ready (MC:--ref-val item 'conversion_ready))) summaries)))
  (list (cons 'status (MC:--ref-val test-result 'status)) (cons 'files (reverse summaries))
        (cons 'confidential_production_authorized (MC:--ref-val test-result 'confidential_production_authorized))
        (cons 'integrity_verified (MC:--ref-val test-result 'integrity_verified))
        (cons 'reference_processing_allowed (MC:--ref-val test-result 'reference_processing_allowed))
        (cons 'reference_data_ready (MC:--ref-val test-result 'reference_data_ready))
        (cons 'conversion_ready (MC:--ref-val test-result 'conversion_ready)))
)

;;; Horizontal lines directly above a reviewed rectangle are title candidates.
;;; Their coordinates remain suggestions; no line is promoted to an approved edge.
(defun MC:--grid-title-lines (inspection layout region tolerance / group entity a b candidates)
  (if (MC:--grid-region-p region tolerance)
    (foreach group (MC:--ref-val inspection 'layouts)
      (if (equal (MC:--ref-val group 'layout) layout)
        (foreach entity (MC:--ref-val group 'entities)
          (setq a (MC:--ref-val entity 'start) b (MC:--ref-val entity 'end))
          (if (and (equal (MC:--ref-val entity 'type) "AcDbLine")
                   (MC:--ref-point-p a) (MC:--ref-point-p b)
                   (<= (abs (- (cadr a) (cadr b))) tolerance)
                   (> (cadr a) (+ (nth 3 region) tolerance))
                   (<= (abs (- (min (car a) (car b)) (car region))) tolerance)
                   (<= (abs (- (max (car a) (car b)) (nth 2 region))) tolerance))
            (setq candidates (cons (list (cons 'y (cadr a))
                                         (cons 'handle (MC:--ref-val entity 'handle))
                                         (cons 'approved nil)) candidates)))))))
  (reverse candidates)
)

;;; Review a stored inspection, preview or extraction result. No COM or files.
(defun MC:reference-grid-review (stored / inspection grid config group layouts item cells cell observations
                                     blank-rows blank-groups row count errors conflicts top header)
  (setq inspection (if (assoc 'inspection stored) (MC:--ref-val stored 'inspection) stored)
        grid (if (assoc 'reconstruction stored) (MC:--ref-val stored 'reconstruction) stored)
        config (MC:--ref-val stored 'grid_configuration)
        cells (MC:--ref-val grid 'cells)
        count (MC:--ref-val config 'group_count))
  (foreach group (MC:--ref-val inspection 'layouts)
    (setq layouts (cons (MC:--ref-val group 'layout) layouts)))
  (foreach cell cells
    (if (< (length observations) 512)
      (setq observations
        (cons (list (cons 'span (MC:--ref-val cell 'span))
                    (cons 'raw_text (MC:--ref-val cell 'raw_text))
                    (cons 'fragments (MC:--ref-val cell 'raw_fragments))
                    (cons 'handles (mapcar '(lambda (e) (MC:--ref-val e 'handle))
                                           (MC:--ref-val cell 'texts))))
              observations)))
    (if (and (<= (MC:--ref-val cell 'row) 2) (MC:--str-p (MC:--ref-val cell 'raw_text)))
      (setq top (cons (list (MC:--ref-val cell 'row) (MC:--ref-val cell 'column)
                             (MC:--ref-val cell 'raw_text)) top))))
  (if (and count (MC:--ref-val config 'mapping))
    (progn
      (setq row 1)
      (repeat (MC:--ref-val grid 'rows)
        (if (MC:--grid-row-empty-p cells (MC:--ref-val config 'mapping) row count (MC:--ref-val config 'header))
          (setq blank-rows (cons row blank-rows)))
        (setq item 0)
        (repeat count
          (if (MC:--grid-group-empty-p cells (MC:--ref-val config 'mapping) row item (MC:--ref-val config 'header))
            (setq blank-groups (cons (list row (1+ item)) blank-groups)))
          (setq item (1+ item)))
        (setq row (1+ row)))))
  ;; Extraction copies reconstruction errors into the stored result. Count
  ;; that copied list once while retaining repeated cell diagnostics in grid.
  (setq errors (MC:--ref-val grid 'errors))
  (foreach item (MC:--ref-val stored 'errors)
    (if (not (member item (MC:--ref-val grid 'errors)))
      (setq errors (append errors (list item)))))
  (foreach item errors
    (if (and (MC:--str-p item)
             (or (vl-string-search "conflict" item) (vl-string-search "overlap" item)
                 (vl-string-search "uncertain" item)))
      (setq conflicts (cons item conflicts))))
  (list (cons 'filename (MC:--ref-val inspection 'file))
        (cons 'layout (MC:--ref-val grid 'layout))
        (cons 'layout_names (reverse layouts))
        (cons 'candidate_rectangle (MC:--ref-val grid 'region))
        (cons 'discovered_rectangles
          (mapcar '(lambda (x) (MC:--ref-val x 'region))
            (MC:--ref-val
              (MC:--ref-val (car (vl-remove-if-not
                '(lambda (x) (equal (MC:--ref-val x 'layout) (MC:--ref-val grid 'layout)))
                (MC:--ref-val inspection 'layouts))) 'reconstruction)
              'candidate_regions)))
        (cons 'actual_perimeter (MC:--ref-val grid 'actual_edges))
        (cons 'virtual_perimeter (MC:--ref-val grid 'virtual_edges))
        (cons 'x_boundaries (MC:--ref-val grid 'x_boundaries))
        (cons 'y_boundaries (MC:--ref-val grid 'y_boundaries))
        (cons 'title_header_candidates (reverse top))
        (cons 'title_top_line_candidates
          (MC:--grid-title-lines inspection (MC:--ref-val grid 'layout)
                                  (MC:--ref-val grid 'region)
                                  (MC:--ref-val grid 'tolerance)))
        (cons 'configured_title_policy (MC:--ref-val config 'title_policy))
        (cons 'configured_header_row (MC:--ref-val config 'header))
        (cons 'candidate_merge_spans (MC:--ref-val grid 'candidate_merge_spans))
        (cons 'cell_observations (reverse observations))
        (cons 'unassociated_text (MC:--ref-val grid 'unassociated_text))
        (cons 'blank_rows (reverse blank-rows))
        (cons 'blank_groups (reverse blank-groups))
        (cons 'conflicting_text_categories (reverse conflicts))
        (cons 'error_counts (MC:--ref-error-counts errors))
        (cons 'warning_counts (MC:--ref-error-counts (MC:--ref-val grid 'warnings)))
        (cons 'integrity_verified nil) (cons 'reference_processing_allowed nil)
        (cons 'reference_data_ready nil) (cons 'conversion_ready nil))
)

(defun MC:--ref-work (doc name task / inspection)
  (setq inspection (MC:--ref-inspect-doc doc name))
  (if (equal (MC:--ref-val inspection 'status) "ok")
    (if (eq task 'extract) (MC:--ref-extract-data inspection name) inspection)
    inspection)
)

(defun MC:reference-inspect (name / result)
  (setq result (vl-catch-all-apply 'MC:--dbx-run-task (list name 'inspect)))
  (if (vl-catch-all-error-p result)
    (MC:--dbx-result "error" (MC:--exception-message "M07 inspection" result)) result)
)

(defun MC:reference-extract (name / result)
  (setq result (vl-catch-all-apply 'MC:--dbx-run-task (list name 'extract)))
  (if (vl-catch-all-error-p result)
    (MC:--dbx-result "error" (MC:--exception-message "M07 extraction" result)) result)
)

;;; One native invocation opens each file once, captures inspection and attempts
;;; configured extraction. A schema_mismatch is an actionable diagnostic.
(defun MC:reference-self-test ( / spec result results errors)
  (foreach spec (MC:--dbx-files)
    (setq result (MC:reference-extract (car spec)))
    (setq results (cons (cons (cons 'file (car spec)) result) results))
    (if (not (member (MC:--ref-val result 'status) '("ok" "candidate")))
      (setq errors (cons (strcat (car spec) ": " (MC:--ref-val result 'status)) errors))))
  (cons (cons 'tests (reverse results))
        (MC:--assoc-set (MC:--dbx-result (if errors "diagnostic" "ok") nil) 'errors (reverse errors)))
)

;;; M08 - in-memory synthetic comparison. No session mutation or I/O.
(defun MC:--m08-settings (/ key section entry result ok)
  (setq ok (MC:--binary-ready-p MC:*session*))
  (foreach key '("uppercase" "trim" "collapse_whitespace" "unify_separators" "fullwidth_to_ascii"
                 "boundary_aware" "longest_match_first" "require_unique_counterpart")
    (setq section (if (member key '("boundary_aware" "longest_match_first" "require_unique_counterpart"))
                    "matching/" "normalization/")
          entry (MC:--settings-get MC:*session* (strcat section key)))
    (if (not (and (member (MC:--ref-val entry 'status) '("ok" "warning"))
                  (member (MC:--ref-val entry 'value) '("on" "off")))) (setq ok nil))
    (setq result (cons (cons key (equal (MC:--ref-val entry 'value) "on")) result)))
  (if (and ok (MC:--ref-val result "require_unique_counterpart")) result))

(defun MC:--m08-key (raw opts / code out space prev invalid)
  (if (MC:--str-p raw)
    (progn
      (foreach code (vl-string->list raw)
        (if (MC:--ref-val opts "fullwidth_to_ascii")
          (cond ((= code 12288) (setq code 32))
                ((and (>= code 65281) (<= code 65374)) (setq code (- code 65248)))))
        ;; Only typographical hyphens. Keep slash, plus, dot and grade suffixes.
        (if (and (MC:--ref-val opts "unify_separators") (member code '(8208 8209))) (setq code 45))
        (setq space (member code '(9 10 13 32)))
        (if (and (< code 32) (not space)) (setq invalid T))
        (if (not (and space prev (MC:--ref-val opts "collapse_whitespace")))
          (setq out (cons (if (and space (MC:--ref-val opts "collapse_whitespace")) 32 code) out)))
        (setq prev space))
      (if (and out (not invalid))
        (progn
          (setq out (vl-list->string (reverse out)))
          (if (MC:--ref-val opts "trim") (setq out (MC:--trim out)))
          (if (not (member (MC:--trim out) '("" "-")))
            (if (MC:--ref-val opts "uppercase") (strcase out) out)))))))

(defun MC:--m08-normalize (record opts / values path observations val)
  (setq values (if (assoc 'raw_material_observations record) (MC:--ref-val record 'raw_material_observations)
                 (list (MC:--ref-val record 'raw_designation))))
  (if (not (MC:--proper-list-p values)) (setq values (list nil)))
  (foreach val values
    (setq observations (cons (list (cons 'raw val) (cons 'key (MC:--m08-key val opts))) observations)))
  (if (MC:--string-list-p (MC:--ref-val record 'component_path))
    (foreach val (MC:--ref-val record 'component_path) (setq path (cons (MC:--m08-key val opts) path))))
  (list (cons 'record record) (cons 'component_keys (reverse path)) (cons 'observations (reverse observations))))

(defun MC:--m08-field (record field / cells)
  (if (equal field "designation") (MC:--ref-val record 'raw_designation)
    (progn
      (setq cells (MC:--ref-val (MC:--ref-val record 'field_observations) field))
      (if (and (= (length cells) 1) (= (length (MC:--ref-val (car cells) 'raw_fragments)) 1))
        (car (MC:--ref-val (car cells) 'raw_fragments))))))

(defun MC:--m08-eligible (norm sets side / rec spec obs)
  (setq rec (MC:--ref-val norm 'record) spec (assoc (MC:--ref-val rec 'source_set_id) sets)
        obs (MC:--ref-val norm 'observations))
  (and (eq (MC:--ref-val rec 'verified) T) (cadddr spec)
       (equal side (cadr spec)) (equal side (MC:--ref-val rec 'side))
       (member (caddr spec) '("carbon" "stainless")) (equal (caddr spec) (MC:--ref-val rec 'material_class))
       (= (length obs) 1) (MC:--ref-val (car obs) 'key)
       (equal (MC:--ref-val (car obs) 'raw) (MC:--ref-val rec 'raw_designation))))

(defun MC:--m08-match (src pool sets joins sides opts / rec sid join fset tset ff tf swap key dst dr evidence
                          errors dup status applicable target-key src-key selected other conflicts missing)
  (setq rec (MC:--ref-val src 'record) sid (MC:--ref-val rec 'source_set_id)
        src-key (MC:--ref-val (car (MC:--ref-val src 'observations)) 'key))
  (if (not (MC:--m08-eligible src sets (car sides)))
    (setq errors (list "unverified_or_ineligible_source"))
    (progn
      (foreach dst pool
        (if (and (MC:--m08-eligible dst sets (car sides))
                 (equal sid (MC:--ref-val (MC:--ref-val dst 'record) 'source_set_id))
                 (equal src-key (MC:--ref-val (car (MC:--ref-val dst 'observations)) 'key)))
          (setq dup (cons dst dup))))
      (foreach join joins
        (setq fset (MC:--lower (MC:--trim (MC:--sect-val join "from_set")))
              tset (MC:--lower (MC:--trim (MC:--sect-val join "to_set")))
              ff (MC:--sect-val join "from_field") tf (MC:--sect-val join "to_field"))
        (if (equal sid tset)
          (setq swap fset fset tset tset swap swap ff ff tf tf swap))
        (if (and (equal sid fset) (equal (cadr (assoc tset sets)) (cadr sides)))
          (progn
            (setq applicable T key (MC:--m08-key (MC:--m08-field rec ff) opts))
            (if (null key) (setq errors (cons "missing_source_join_field" errors))
              (foreach dst pool
                (setq dr (MC:--ref-val dst 'record))
                (if (and (equal tset (MC:--ref-val dr 'source_set_id))
                         (MC:--m08-eligible dst sets (cadr sides))
                         (equal (MC:--ref-val dr 'material_class) (MC:--ref-val rec 'material_class)))
                  (progn
                    (setq target-key (MC:--m08-key (MC:--m08-field dr tf) opts))
                    (if (null target-key) (setq missing T))
                    (if (equal key target-key)
                      (setq evidence (cons (list (cons 'counterpart dst) (cons 'join (MC:--ref-val join 'name))
                                                 (cons 'source_field ff) (cons 'target_field tf)
                                                 (cons 'comparison_key key)) evidence))))))))))
      (if (null applicable) (setq errors (cons "no_configured_directional_join" errors)))))
  ;; A join on another field can select one of two records bearing the same
  ;; target designation. That identity remains ambiguous even with one field hit.
  (if (= (length evidence) 1)
    (progn
      (setq selected (MC:--ref-val (car evidence) 'counterpart))
      (foreach other pool
        (if (and (MC:--m08-eligible other sets (cadr sides))
                 (equal (MC:--ref-val (MC:--ref-val selected 'record) 'source_set_id)
                        (MC:--ref-val (MC:--ref-val other 'record) 'source_set_id))
                 (equal (MC:--ref-val (car (MC:--ref-val selected 'observations)) 'key)
                        (MC:--ref-val (car (MC:--ref-val other 'observations)) 'key)))
          (setq conflicts (cons other conflicts))))))
  (if (and missing (null evidence)) (setq errors (cons "missing_target_join_field" errors)))
  (setq status (cond ((or (> (length evidence) 1) (> (length dup) 1) (> (length conflicts) 1)) "AMBIGUOUS")
                     ((and evidence (null errors)) "AUTO") (T "UNMATCHED")))
  (list (cons 'source src) (cons 'status status)
        (cons 'duplicate_sources (if (> (length dup) 1) (reverse dup)))
        (cons 'duplicate_targets (if (> (length conflicts) 1) (reverse conflicts))) (cons 'evidence (reverse evidence))
        (cons 'diagnostics (cond ((equal status "AMBIGUOUS") (cons "duplicate_or_conflicting_evidence" errors))
                                 (errors (reverse errors)) ((null evidence) '("no_eligible_counterpart"))))))

(defun MC:--m08-run (records schema direction opts / sides sets sections joins s id norms n rows errors)
  (setq sides (cdr (assoc direction '(("EN_TO_ASTM" "EN" "ASTM") ("EN_TO_ASME" "EN" "ASME")
                                      ("ASTM_TO_EN" "ASTM" "EN") ("ASME_TO_EN" "ASME" "EN"))))
        sections (MC:--ref-val schema 'sections))
  (if (not (and opts sides (MC:--proper-list-p records))) (setq errors '("invalid_settings_direction_or_records")))
  (if schema
    (progn
      (if (not (and (equal (MC:--ref-val schema 'status) "ok")
                    (equal (MC:--sect-val (MC:--sect-find sections "meta") "data_class") "synthetic")
                    (equal (MC:--sect-val (MC:--sect-find sections "meta") "status") "test_only")))
        (setq errors (cons "invalid_synthetic_schema" errors)))
      (foreach s (MC:--sect-prefixed sections "reference_set:")
        (setq id (substr (MC:--ref-val s 'name) 15))
        (if (assoc id sets) (setq errors (cons "duplicate_reference_set" errors)))
        (setq sets (cons (list id (MC:--sect-val s "side") (MC:--sect-val s "material_class")
                              (equal (MC:--sect-val s "enabled") "on")) sets)))
      (foreach s (MC:--sect-prefixed sections "join:")
        (setq errors (append errors (MC:--schema-join-errors s (substr (MC:--ref-val s 'name) 6) sets sections)))
        (if (equal (MC:--sect-val s "enabled") "on") (setq joins (cons s joins))))))
  (if (null errors)
    (progn
      (foreach n records (setq norms (cons (MC:--m08-normalize n opts) norms)))
      (setq norms (reverse norms) joins (reverse joins))
      (foreach n norms
        (if (or (null (MC:--ref-val (MC:--ref-val n 'record) 'side))
                (equal (car sides) (MC:--ref-val (MC:--ref-val n 'record) 'side)))
          (setq rows (cons (MC:--m08-match n norms sets joins sides opts) rows))))))
  (list (cons 'status (if errors "error" "ok")) (cons 'direction direction)
        (cons 'normalized_records norms) (cons 'matches (reverse rows)) (cons 'errors errors)
        (cons 'integrity_verified nil) (cons 'reference_processing_allowed nil)
        (cons 'reference_data_ready nil) (cons 'conversion_ready nil)))

;;; schema is the caller's validated, parsed synthetic schema; nil means no joins.
(defun MC:automatic-match (records schema direction / result)
  (setq result (vl-catch-all-apply 'MC:--m08-run (list records schema direction (MC:--m08-settings))))
  (if (vl-catch-all-error-p result)
    (list (cons 'status "error") (cons 'errors (list (MC:--exception-message "M08" result)))
          (cons 'conversion_ready nil)) result))

;;; Text discovery is separate from whole-field equality. Return offsets in normalized
;;; text; longest-first suppresses shorter keys at the same start, never selects a grade.
(defun MC:--m08-word (ch / n)
  (and (/= ch "") (setq n (ascii ch))
       (or (and (>= n 48) (<= n 57)) (and (>= n 65) (<= n 90))
           (and (>= n 97) (<= n 122)) (= n 95) (> n 127))))

(defun MC:--m08-find (raw keys opts / txt pos key size best hits here)
  (setq txt (MC:--m08-key raw opts) pos 1)
  (if txt
    (repeat (strlen txt)
      (setq here nil best 0)
      (foreach key keys
        (setq key (MC:--m08-key key opts))
        (if (and key (equal key (substr txt pos (strlen key)))
                 (or (not (MC:--ref-val opts "boundary_aware"))
                     (and (or (= pos 1) (not (MC:--m08-word (substr txt (1- pos) 1))))
                          (not (MC:--m08-word (substr txt (+ pos (strlen key)) 1))))))
          (progn
            (setq size (strlen key))
            (if (and (MC:--ref-val opts "longest_match_first") (> size best)) (setq here nil))
            (if (or (not (MC:--ref-val opts "longest_match_first")) (>= size best))
              (setq here (cons (list pos key) here)))
            (setq best (max best size)))))
      (setq hits (append hits (reverse here)) pos (1+ pos))))
  hits)

(defun MC:comparison-occurrences (raw keys / opts)
  (if (and (setq opts (MC:--m08-settings)) (MC:--string-list-p keys)) (MC:--m08-find raw keys opts)))

;;; Compact evaluation of an existing M07 run. No drawing access or rehashing.
(defun MC:comparison-summary (stored / file records run norm total auto row)
  (foreach file (MC:--ref-val stored 'tests)
    (setq records (append records (MC:--ref-val file 'candidate_records))))
  (setq run (MC:automatic-match records nil (MC:--ref-val (MC:--settings-get MC:*session* "conversion/default_direction") 'value))
        total 0 auto 0)
  (foreach norm (MC:--ref-val run 'normalized_records)
    (setq total (+ total (length (MC:--ref-val norm 'observations)))))
  (foreach row (MC:--ref-val run 'matches)
    (if (equal (MC:--ref-val row 'status) "AUTO") (setq auto (1+ auto))))
  (list (cons 'status (if (and (equal (MC:--ref-val stored 'status) "ok")
                               (MC:--ref-val stored 'tests)) (MC:--ref-val run 'status) "error"))
        (cons 'candidates (length records)) (cons 'observations total)
        (cons 'automatic auto)
        (cons 'errors (append (MC:--ref-val run 'errors)
                        (if (not (and (equal (MC:--ref-val stored 'status) "ok") (MC:--ref-val stored 'tests)))
                          '("missing_or_failed_M07_result"))))
        (cons 'conversion_ready nil)))

;;; M09 - synthetic, in-memory only. Raw rows retain M02's (fields line) shape.
(defun MC:--m09-pairs (rows sets opts override / row fields line id ids errors active en us side pair prior collisions)
  (foreach row rows
    (if (not (and (MC:--proper-list-p row) (= (length row) 2)
                  (eq (type (cadr row)) 'INT) (> (cadr row) 0)
                  (MC:--string-list-p (car row)) (= (length (car row)) 10)))
      (setq errors (cons "malformed_ten_field_pair_or_line" errors))
      (progn
        (setq fields (car row) line (cadr row) id (car fields)
              errors (append errors (MC:--pair-record-errors fields line sets override)))
        (foreach pair fields
          (if (vl-string-search "|" pair) (setq errors (cons "embedded_pair_delimiter" errors))))
        (if (member id ids) (setq errors (cons (strcat "duplicate_pair_id: " id) errors)))
        (setq ids (cons id ids))
        (if (equal (nth 4 fields) "active")
          (progn
            (setq en (MC:--m08-key (nth 1 fields) opts) us (MC:--m08-key (nth 2 fields) opts)
                  side (cadr (assoc (MC:--lower (nth 6 fields)) sets)))
            (if (or (null en) (null us) (equal en us))
              (setq errors (cons (strcat "invalid_normalized_pair: " id) errors)))
            (foreach prior active
              (if (and (equal (nth 3 prior) (nth 3 fields)) (equal (nth 4 prior) side)
                       (or (equal en (nth 1 prior)) (equal us (nth 2 prior))))
                (setq collisions (cons (list (if (and (equal en (nth 1 prior)) (equal us (nth 2 prior)))
                                             "duplicate_active_mapping" "conflicting_active_mapping")
                                             (car prior) id) collisions))))
            (setq active (cons (list id en us (nth 3 fields) side
                                     (MC:--lower (nth 5 fields)) (MC:--lower (nth 6 fields)) row) active)))))))
  (list (cons 'active (reverse active)) (cons 'pair_diagnostics (reverse collisions)) (cons 'errors errors)))

(defun MC:--m09-fallback (sections src dst / join a b ok)
  (setq ok T)
  (foreach join (MC:--sect-prefixed sections "join:")
    (setq a (MC:--lower (MC:--trim (MC:--sect-val join "from_set")))
          b (MC:--lower (MC:--trim (MC:--sect-val join "to_set"))))
    (if (and (equal (MC:--sect-val join "enabled") "on")
             (or (and (equal a src) (or (equal dst "-") (equal b dst))) (and (equal b src) (or (equal dst "-") (equal a dst))))
             (not (equal (MC:--sect-val join "allow_manual_fallback") "on")))
      (setq ok nil)))
  ok)

(defun MC:--m09-merge-row (auto pool pairs sets sections direction override / src rec forward side us-side cls sid key
                           p q src-set dst-set dst-side dst-key norm record hits manual conflict errors status
                           free item original automatic same applicable sibling sources)
  (setq original (MC:--ref-val auto 'status) status original src (MC:--ref-val auto 'source)
        rec (MC:--ref-val src 'record) sid (MC:--ref-val rec 'source_set_id)
        forward (member direction '("EN_TO_ASTM" "EN_TO_ASME"))
        us-side (if (member direction '("EN_TO_ASTM" "ASTM_TO_EN")) "ASTM" "ASME")
        side (if forward "EN" us-side) dst-side (if forward us-side "EN")
        cls (MC:--ref-val rec 'material_class) key (MC:--ref-val (car (MC:--ref-val src 'observations)) 'key))
  (if (MC:--m08-eligible src sets side)
    (foreach p pairs
      (setq src-set (if forward (nth 5 p) (nth 6 p)) dst-set (if forward (nth 6 p) (nth 5 p))
            dst-key (if forward (nth 2 p) (nth 1 p)))
      (if (and (equal cls (nth 3 p)) (equal us-side (nth 4 p))
               (equal key (if forward (nth 1 p) (nth 2 p)))
               (or (equal src-set sid) (equal src-set "-")))
        (progn
          ;; M03 flags collisions at either endpoint within class and US standard,
          ;; including conflicts in the direction opposite the current lookup.
          (foreach q pairs
            (if (and (not (equal (car p) (car q))) (equal cls (nth 3 q)) (equal us-side (nth 4 q))
                     (or (equal (nth 1 p) (nth 1 q)) (equal (nth 2 p) (nth 2 q))))
              (setq conflict T sibling (cons (nth 7 q) sibling))))
          (setq hits nil sources nil)
          (foreach norm pool
            (setq record (MC:--ref-val norm 'record))
            (if (and (equal src-set "-") (MC:--m08-eligible norm sets side)
                     (equal cls (MC:--ref-val record 'material_class))
                     (equal key (MC:--ref-val (car (MC:--ref-val norm 'observations)) 'key)))
              (setq sources (cons norm sources)))
            (if (and (MC:--m08-eligible norm sets dst-side)
                     (equal cls (MC:--ref-val record 'material_class))
                     (or (equal dst-set "-") (equal dst-set (MC:--ref-val record 'source_set_id)))
                     (equal dst-key (MC:--ref-val (car (MC:--ref-val norm 'observations)) 'key)))
              (setq hits (cons norm hits))))
          (setq free (or (null hits) (equal src-set "-") (equal dst-set "-"))
                applicable T)
          (cond ((or (> (length hits) 1) (> (length sources) 1)) (setq conflict T applicable nil))
                ((and free (not override)) (setq applicable nil errors (cons "counterpart_not_in_reference_records" errors)))
                ((and (equal original "UNMATCHED")
                      (not (MC:--m09-fallback sections sid
                        (if (and (equal dst-set "-") hits)
                          (MC:--ref-val (MC:--ref-val (car hits) 'record) 'source_set_id) dst-set))))
                 (setq applicable nil errors (cons "manual_fallback_disabled" errors))))
          (setq item (list (cons 'pair_id (car p)) (cons 'raw_pair (nth 7 p))
                           (cons 'counterpart_key dst-key) (cons 'counterparts (reverse hits))
                           (cons 'raw_counterpart (nth (if forward 2 1) (car (nth 7 p))))
                           (cons 'free_text_override (and free override)) (cons 'eligible applicable)))
          (setq manual (cons item manual))))))
  (cond
    ((or conflict (> (length manual) 1)) (setq status "AMBIGUOUS" errors (cons "duplicate_or_conflicting_manual_evidence" errors)))
    ((equal original "AMBIGUOUS") (setq errors (cons "automatic_ambiguity_retained" errors)))
    ((and manual (equal original "AUTO"))
     (setq automatic (MC:--ref-val (car (MC:--ref-val auto 'evidence)) 'counterpart)
           same (equal (list automatic) (MC:--ref-val (car manual) 'counterparts)))
     (if (not same) (setq status "AMBIGUOUS" errors (cons "auto_manual_conflict" errors))))
    ((and manual (MC:--ref-val (car manual) 'eligible)) (setq status "MANUAL")))
  (list (cons 'status status) (cons 'automatic auto) (cons 'manual (reverse manual))
        (cons 'related_pairs (reverse sibling)) (cons 'diagnostics (reverse errors))
        (cons 'warnings (if (and manual (MC:--ref-val (car manual) 'free_text_override)) '("explicit_free_text_override")))))

(defun MC:--m09-result (automatic matches errors)
  (list (cons 'status (if errors "error" "ok")) (cons 'automatic automatic)
        (cons 'matches matches) (cons 'errors errors) (cons 'integrity_verified nil)
        (cons 'reference_processing_allowed nil) (cons 'reference_data_ready nil) (cons 'conversion_ready nil)))

(defun MC:--m09-run (automatic rows schema opts / sections policy enabled override sets checked errors normalized
                     direction replay row matches)
  (setq sections (MC:--ref-val schema 'sections) policy (MC:--sect-find sections "manual_pairing")
        enabled (MC:--sect-val policy "enabled") override (MC:--sect-val policy "allow_free_text_override")
        normalized (MC:--ref-val automatic 'normalized_records) direction (MC:--ref-val automatic 'direction))
  (if (not (and opts (equal (MC:--ref-val automatic 'status) "ok")
                (MC:--proper-list-p rows) (member enabled '("on" "off"))
                (member override '("on" "off")) (equal (MC:--sect-val policy "conflict_policy") "flag")))
    (setq errors '("invalid_manual_policy_inputs_or_settings"))
    (progn
      ;; M08 results do not store their settings/schema. Bind incoming evidence
      ;; to the current synthetic context by replaying only the in-memory join.
      (setq replay (MC:--m08-run (mapcar '(lambda (x) (MC:--ref-val x 'record)) normalized)
                                 schema direction opts))
      (if (not (equal automatic replay)) (setq errors '("stale_or_inconsistent_automatic_result")))
      (setq sets (MC:--set-lookup schema) override (equal override "on")
            checked (MC:--m09-pairs rows sets opts override) errors (append errors (MC:--ref-val checked 'errors)))))
  (if (null errors)
    (foreach row (MC:--ref-val automatic 'matches)
      (setq matches (cons (MC:--m09-merge-row row normalized
                            (if (equal enabled "on") (MC:--ref-val checked 'active))
                            sets sections direction override) matches))))
  (cons (cons 'pair_diagnostics (MC:--ref-val checked 'pair_diagnostics))
        (MC:--m09-result automatic (reverse matches) errors)))

(defun MC:manual-merge (automatic rows schema / opts k setting result)
  (setq opts (MC:--m08-settings))
  (foreach k '("matching/allow_ambiguous_autoconvert" "matching/allow_unmatched_autoconvert")
    (setq setting (MC:--settings-get MC:*session* k))
    (if (not (and (member (MC:--ref-val setting 'status) '("ok" "warning"))
                  (equal (MC:--ref-val setting 'value) "off"))) (setq opts nil)))
  (setq result (vl-catch-all-apply 'MC:--m09-run (list automatic rows schema opts)))
  (if (vl-catch-all-error-p result)
    (MC:--m09-result automatic nil (list (MC:--exception-message "M09" result))) result))

;;; Compact native regression: explicitly fictional records only.
(defun MC:--m09-test-case (tag / us usid override direction en dst alt schema sections cols mp join records fields
                           rows automatic result row status expected pass checks original)
  (setq us (if (member tag '("EN_TO_ASME" "ASME_TO_EN")) "ASME" "ASTM") usid (MC:--lower us)
        direction (if (member tag '("ASTM_TO_EN" "ASME_TO_EN" "EN_TO_ASME")) tag "EN_TO_ASTM")
        override (if (member tag '("override" "unresolved_standard")) "on" "off")
        cols '(("column_mode" "index") ("designation" "1") ("cross_ref" "2"))
        mp (list '(name . "manual_pairing") (cons 'kv (list '("enabled" "on") '("conflict_policy" "flag")
                                                            (list "allow_free_text_override" override))))
        sections (list '((name . "meta") (kv ("data_class" "synthetic") ("status" "test_only")))
                       '((name . "reference_set:en") (kv ("enabled" "on") ("side" "EN") ("material_class" "carbon")))
                       (list (cons 'name (strcat "reference_set:" usid))
                             (cons 'kv (list '("enabled" "on") (list "side" us) '("material_class" "carbon"))))
                       (list '(name . "columns:en") (cons 'kv cols))
                       (list (cons 'name (strcat "columns:" usid)) (cons 'kv cols)) mp))
  (setq join (list '(name . "join:test")
               (cons 'kv (list '("order" "1") '("enabled" "on") '("strategy" "explicit_cross_reference")
                               '("from_set" "en") '("from_field" "cross_ref") (list "to_set" usid)
                               '("to_field" "designation") '("require_unique" "on")
                               '("material_class_must_match" "on")
                               (list "allow_manual_fallback" (if (equal tag "fallback_off") "off" "on"))))))
  (setq schema (list '(status . "ok") (cons 'sections (cons join sections)))
        en '((raw_designation . "TEST-E") (raw_material_observations "TEST-E")
             (verified . T) (source_set_id . "en") (side . "EN") (material_class . "carbon"))
        dst (list '(raw_designation . "TEST-A") '(raw_material_observations "TEST-A") '(verified . T)
                  (cons 'source_set_id usid) (cons 'side us) '(material_class . "carbon"))
        alt (MC:--assoc-set (MC:--assoc-set dst 'raw_designation "TEST-B") 'raw_material_observations '("TEST-B")))
  (if (member tag '("agree" "disagree" "ambiguous_auto"))
    (setq en (cons '(field_observations ("cross_ref" ((raw_fragments "TEST-A")))) en)))
  (if (equal tag "unverified") (setq en (MC:--assoc-set en 'verified nil)))
  (setq records (list en dst alt))
  (if (equal tag "ambiguous_auto") (setq records (cons dst records)))
  (if (equal tag "standard_mismatch") (setq records (list en (MC:--assoc-set dst 'side "ASME"))))
  (setq fields (list "MP-TEST-1" "TEST-E"
                     (cond ((equal tag "disagree") "TEST-B") ((member tag '("override" "override_off")) "TEST-FREE") (T "TEST-A"))
                     (if (equal tag "wrong_class") "stainless" "carbon")
                     (if (equal tag "disabled") "disabled" "active")
                     (cond ((equal tag "missing_set") "unknown") ((equal tag "wrong_side") usid)
                           ((equal tag "override") "-") (T "en"))
                     (if (equal tag "unresolved_standard") "-" usid)
                     "2026-01-01 00:00:00" "2026-01-01 00:00:00" "fictional")
        rows (list (list fields 1)))
  (cond ((equal tag "duplicate_id") (setq rows (cons (list fields 2) rows)))
        ((equal tag "conflict") (setq rows (cons (list (cons "MP-TEST-2" (cdr (subst "TEST-B" "TEST-A" fields))) 2) rows)))
        ((equal tag "malformed") (setq rows (list (list (cdr fields) 1)))))
  (setq automatic (MC:automatic-match records schema direction)
        original (vl-prin1-to-string (list automatic rows records))
        result (MC:manual-merge automatic rows schema)
        row (car (MC:--ref-val result 'matches))
        status (if (equal (MC:--ref-val result 'status) "error") "error" (MC:--ref-val row 'status))
        expected (cond ((member tag '("missing_set" "wrong_side" "wrong_class" "unresolved_standard" "duplicate_id" "malformed")) "error")
                       ((member tag '("conflict" "disagree" "ambiguous_auto")) "AMBIGUOUS")
                       ((member tag '("disabled" "override_off" "unverified" "standard_mismatch" "fallback_off")) "UNMATCHED")
                       ((equal tag "agree") "AUTO") (T "MANUAL")))
  (setq pass (and (equal status expected) (equal (MC:--ref-val automatic 'status) "ok")
                  (equal original (vl-prin1-to-string (list automatic rows records)))
                  (equal automatic (MC:--ref-val result 'automatic))
                  (if (member status '("MANUAL" "AUTO"))
                    (and (equal (MC:--ref-val (car (MC:--ref-val row 'manual)) 'pair_id) "MP-TEST-1")
                         (equal (MC:--ref-val row 'automatic) (car (MC:--ref-val automatic 'matches)))) T)
                  (if (equal tag "override") (member "explicit_free_text_override" (MC:--ref-val row 'warnings)) T)))
  (foreach checks '(integrity_verified reference_processing_allowed reference_data_ready conversion_ready)
    (if (not (equal (assoc checks result) (cons checks nil))) (setq pass nil)))
  (list tag expected status (if pass 'PASS 'FAIL)))

(defun MC:manual-self-test (/ tag cases)
  (foreach tag '("EN_TO_ASTM" "EN_TO_ASME" "ASTM_TO_EN" "ASME_TO_EN" "disabled" "duplicate_id"
                 "conflict" "agree" "disagree" "ambiguous_auto" "missing_set" "wrong_side" "wrong_class"
                 "standard_mismatch" "override" "override_off" "unresolved_standard" "malformed"
                 "unverified" "fallback_off")
    (setq cases (cons (MC:--m09-test-case tag) cases)))
  (reverse cases))

;;; M10: classification of supplied observations. No object discovery or I/O.
;;; Glob matching is anchored; only * and ? have special meaning.
(defun MC:--m10-glob (value pattern / i j n m star retry ok ch)
  (setq i 1 j 1 n (strlen value) m (strlen pattern) ok T)
  (while (and ok (<= i n))
    (setq ch (substr pattern j 1))
    (cond ((equal ch "*") (setq star j retry i j (1+ j)))
          ((or (equal ch "?") (equal ch (substr value i 1))) (setq i (1+ i) j (1+ j)))
          (star (setq retry (1+ retry) i retry j (1+ star)))
          (T (setq ok nil))))
  (while (and (<= j m) (equal (substr pattern j 1) "*")) (setq j (1+ j)))
  (and ok (> j m)))

(defun MC:--m10-test-pattern (value pattern mode / v p)
  (setq v (strcase value) p (strcase pattern))
  (cond ((equal mode "exact") (equal v p))
        ((equal mode "prefix") (equal (substr v 1 (strlen p)) p))
        ((equal mode "contains") (numberp (vl-string-search p v)))
        ((equal mode "wildcard") (MC:--m10-glob v p))))

;;; String-keyed input maps are single-valued, with case-insensitive keys.
(defun MC:--m10-map-ok (entries / ok entry keys key)
  (setq ok (MC:--proper-list-p entries))
  (if ok
    (foreach entry entries
      (if (and (not (atom entry)) (MC:--str-p (car entry)) (MC:--str-p (cdr entry))
               (/= (MC:--trim (car entry)) "") (not (member (setq key (strcase (car entry))) keys)))
        (setq keys (cons key keys)) (setq ok nil))))
  ok)

(defun MC:--m10-get (entries key / entry value)
  (foreach entry entries
    (if (equal (strcase key) (strcase (car entry))) (setq value (cdr entry))))
  value)

(defun MC:--m10-hit (obs rule aliases schema / source field value category pattern mode alias keywords matched sid sections)
  (setq source (MC:--sect-val rule "source") category (MC:--sect-val rule "category")
        pattern (MC:--sect-val rule "pattern") mode (MC:--sect-val rule "match_type"))
  (cond
    ((equal source "layer") (setq value (MC:--ref-val obs 'layer)))
    ((equal source "block_name") (setq value (MC:--ref-val obs 'block_name)))
    ((equal source "block_attribute")
     (setq field (MC:--sect-val rule "attribute_tag") value (MC:--m10-get (MC:--ref-val obs 'attributes) field)))
    ((equal source "table_description")
     (setq field (MC:--sect-val rule "field") sid (MC:--ref-val obs 'source_set_id)
           sections (MC:--ref-val schema 'sections))
     (if (null field) (setq field "description"))
     (if (and (MC:--str-p sid)
              (equal (MC:--sect-val (MC:--sect-find sections (strcat "reference_set:" sid)) "enabled") "on")
              (MC:--field-declared-p (MC:--columns-sec sections sid) field))
       (setq value (MC:--m10-get (MC:--ref-val obs 'table_fields) field)))))
  (if (and value (/= (MC:--trim value) ""))
    (cond ((MC:--m10-test-pattern value pattern mode) (setq matched pattern))
          ((equal source "table_description")
           (setq keywords (MC:--sect-val aliases (MC:--lower category)))
           (if keywords
             (foreach alias (MC:--split keywords ",")
               (setq alias (MC:--trim alias))
               (if (and (null matched) (MC:--m10-test-pattern value alias mode))
                 (setq matched alias)))))))
  (if matched
    (list (cons 'rule_id (substr (MC:--ref-val rule 'name) 6))
          (cons 'priority (MC:--int-value (MC:--sect-val rule "priority")))
          (cons 'category category) (cons 'source source) (cons 'field field)
          (cons 'raw_value value) (cons 'match_type mode) (cons 'pattern pattern)
          (cons 'matched_pattern matched) (cons 'rule_line (MC:--ref-val rule 'line)))))

(defun MC:--m10-result (obs category id reason evidence errors)
  (list (cons 'observation obs) (cons 'category category) (cons 'rule_id id) (cons 'reason reason)
        (cons 'evidence evidence) (cons 'diagnostics errors) (cons 'integrity_verified nil)
        (cons 'reference_processing_allowed nil) (cons 'reference_data_ready nil) (cons 'conversion_ready nil)))

(defun MC:--m10-classify (obs cfg schema / sections aliases rule hit hits best tie priority category groups group conflicts)
  (if (not (and (or (null obs) (MC:--session-alist-p obs))
                (or (null (MC:--ref-val obs 'layer)) (MC:--str-p (MC:--ref-val obs 'layer)))
                (or (null (MC:--ref-val obs 'block_name)) (MC:--str-p (MC:--ref-val obs 'block_name)))
                (or (null (MC:--ref-val obs 'source_set_id)) (MC:--str-p (MC:--ref-val obs 'source_set_id)))
                (MC:--m10-map-ok (MC:--ref-val obs 'attributes)) (MC:--m10-map-ok (MC:--ref-val obs 'table_fields))))
    (MC:--m10-result obs "UNCLASSIFIED" nil "malformed_observation" nil '("invalid_or_duplicate_observation_field"))
    (progn
      (setq sections (MC:--ref-val cfg 'sections) aliases (MC:--sect-find sections "category_aliases"))
      (foreach rule (MC:--sect-prefixed sections "rule:")
        (if (and (equal (MC:--sect-val rule "enabled") "on") (setq hit (MC:--m10-hit obs rule aliases schema)))
          (progn
            (setq priority (MC:--ref-val hit 'priority) category (MC:--ref-val hit 'category)
                  hits (cons hit hits) group (assoc priority groups))
            (cond ((null group) (setq groups (cons (cons priority category) groups)))
                  ((and (not (equal (cdr group) category)) (not (member priority conflicts)))
                   (setq conflicts (cons priority conflicts))))
            (if (or (null best) (< priority (MC:--ref-val best 'priority))) (setq best hit)))))
      (cond (conflicts (MC:--m10-result obs "UNCLASSIFIED" nil "equal_priority_conflict" (reverse hits)
                                        (list (cons 'conflicting_priorities (reverse conflicts)))))
            (best (MC:--m10-result obs (MC:--ref-val best 'category) (MC:--ref-val best 'rule_id)
                                   "matched" (reverse hits) nil))
            (T (MC:--m10-result obs "UNCLASSIFIED" nil "no_matching_rule" nil nil))))))

;;; Public entry uses only the M03-validated rules and schema in the current session.
(defun MC:component-classify (observation / result)
  (if (MC:--binary-ready-p MC:*session*)
    (progn
      (setq result (vl-catch-all-apply 'MC:--m10-classify
                     (list observation (MC:--session-cfg MC:*session* 'component_rules)
                                       (MC:--session-cfg MC:*session* 'schema))))
      (if (vl-catch-all-error-p result)
        (MC:--m10-result observation "UNCLASSIFIED" nil "classification_error" nil
                         (list (MC:--exception-message "M10" result))) result))
    (MC:--m10-result observation "UNCLASSIFIED" nil "synthetic_session_required" nil nil)))

;;; The native diagnostic supplies invented observations and rules in memory.
(defun MC:component-self-test (/ specs spec rule rules cfg schema cases test obs result repeat-result hit pass out gate)
  (setq specs '(("syn_r001" "on" "210" "layer" "wildcard" "TEST-*-PLATE*" "PLATES")
                ("syn_r002" "on" "310" "block_name" "prefix" "TEST-FLANGE-" "FLANGES")
                ("syn_r003" "on" "410" "block_attribute" "wildcard" "PIPE*" "PIPES_BARS")
                ("syn_r004" "on" "110" "table_description" "contains" "TEST-*-PLATE*" "PLATES")
                ("syn_c001" "on" "250" "layer" "wildcard" "TEST-CONFLICT-*" "FLANGES")
                ("syn_c002" "on" "250" "layer" "wildcard" "TEST-CONFLICT-*" "FASTENERS")
                ("fit" "on" "-1" "layer" "exact" "TEST.?#" "FITTINGS")
                ("bolt" "on" "5" "table_description" "exact" "TEST-BOLT" "FASTENERS")
                ("agree" "on" "210" "layer" "exact" "TEST-A-PLATE" "PLATES")
                ("off" "off" "-2" "layer" "exact" "OFF" "PLATES")
                ("literal" "on" "100" "layer" "wildcard" "A[1],#?" "FITTINGS")))
  (foreach spec specs
    (setq rule (mapcar '(lambda (k v) (list k v))
                 '("enabled" "priority" "source" "match_type" "pattern" "category") (cdr spec)))
    (if (equal (car spec) "syn_r003") (setq rule (cons '("attribute_tag" "TESTTYPE") rule)))
    (setq rules (cons (list (cons 'name (strcat "rule:" (car spec))) (cons 'kv rule)) rules)))
  (setq cfg (list (cons 'sections (cons '((name . "category_aliases") (kv ("fasteners" "TEST-STUD,TEST-NUT")))
                                       (reverse rules))))
        schema '((sections ((name . "reference_set:test") (kv ("enabled" "on")))
                           ((name . "columns:test") (kv ("description" "1"))))))
  ;; name, observation, expected category, expected ID, reason, evidence count
  (setq cases
    '(("agreement" ((layer . "test-a-plate")) "PLATES" "syn_r001" "matched" 2)
      ("priority" ((layer . "TEST-B-PLATE") (block_name . "TEST-FLANGE-X")) "PLATES" "syn_r001" "matched" 2)
      ("block" ((block_name . "test-flange-X")) "FLANGES" "syn_r002" "matched" 1)
      ("tag" ((attributes ("testtype" . "pipe-X"))) "PIPES_BARS" "syn_r003" "matched" 1)
      ("wrong_tag" ((attributes ("OTHER" . "PIPE-X"))) "UNCLASSIFIED" nil "no_matching_rule" 0)
      ("contains" ((source_set_id . "test") (table_fields ("description" . "a TEST-*-PLATE* b"))) "PLATES" "syn_r004" "matched" 1)
      ("literal_contains" ((source_set_id . "test") (table_fields ("description" . "TEST-X-PLATE"))) "UNCLASSIFIED" nil "no_matching_rule" 0)
      ("alias" ((source_set_id . "test") (table_fields ("description" . "Test-Nut"))) "FASTENERS" "bolt" "matched" 1)
      ("alias_scope" ((layer . "TEST-NUT")) "UNCLASSIFIED" nil "no_matching_rule" 0)
      ("missing_set" ((table_fields ("description" . "TEST-BOLT"))) "UNCLASSIFIED" nil "no_matching_rule" 0)
      ("punctuation" ((layer . "TEST.?#")) "FITTINGS" "fit" "matched" 1)
      ("glob" ((layer . "A[1],#Q")) "FITTINGS" "literal" "matched" 1)
      ("conflict" ((layer . "TEST-CONFLICT-X")) "UNCLASSIFIED" nil "equal_priority_conflict" 2)
      ("disabled" ((layer . "OFF")) "UNCLASSIFIED" nil "no_matching_rule" 0)
      ("missing" nil "UNCLASSIFIED" nil "no_matching_rule" 0)
      ("malformed" ((layer . 7)) "UNCLASSIFIED" nil "malformed_observation" 0)
      ("duplicate_tag" ((attributes ("tag" . "X") ("TAG" . "Y"))) "UNCLASSIFIED" nil "malformed_observation" 0)
      ("context" ((parent_component . "TEST-BOLT") (child_component . "TEST-NUT") (match_status . "MANUAL"))
       "UNCLASSIFIED" nil "no_matching_rule" 0)))
  (foreach test cases
    (setq obs (cadr test) result (MC:--m10-classify obs cfg schema)
          repeat-result (MC:--m10-classify obs cfg schema)
          pass (and (equal result repeat-result) (equal obs (MC:--ref-val result 'observation))
                    (equal (nth 2 test) (MC:--ref-val result 'category))
                    (equal (nth 3 test) (MC:--ref-val result 'rule_id))
                    (equal (nth 4 test) (MC:--ref-val result 'reason))
                    (= (nth 5 test) (length (MC:--ref-val result 'evidence)))))
    (foreach gate '(integrity_verified reference_processing_allowed reference_data_ready conversion_ready)
      (if (not (equal (assoc gate result) (cons gate nil))) (setq pass nil)))
    (setq out (cons (list (car test) (if pass 'PASS 'FAIL)) out)))
  (reverse out))

;;; M11 - read-only discovery. Approval is an exact, independently supplied
;;; synthetic working path for ONE synchronous call; nothing is cached.
(defun MC:--m11-active-id (approved / path token)
  (if (and (= 1 (getvar "DWGTITLED"))
           (setq path (MC:--workspace-lexical-check (strcat (getvar "DWGPREFIX") (getvar "DWGNAME"))))
           (equal path approved) (setq token (tblobjname "LAYER" "0")))
    (list path token)))

(defun MC:--m11-note (level reason handle layout detail)
  (setq MC:--m11-notes (cons (list (cons 'level level) (cons 'reason reason)
                                   (cons 'handle handle) (cons 'layout layout) (cons 'detail detail)) MC:--m11-notes))
  (if (eq level 'error) (setq MC:--m11-incomplete T)))

(defun MC:--m11-emit (kind handle layer raw extra / rec)
  (cond ((not (and (MC:--str-p handle) (/= handle "") (MC:--str-p layer) (/= layer "") (MC:--str-p raw)))
         (MC:--m11-note 'error "missing_identity_or_text" handle MC:--m11-layout kind))
        ((equal (MC:--trim raw) "") (MC:--m11-note 'skip "empty_text" handle MC:--m11-layout extra))
        (T (setq rec (append (list (cons 'entity_type kind) (cons 'handle handle) (cons 'layer layer)
                                   (cons 'document MC:--m11-id) (cons 'layout MC:--m11-layout)
                                   (cons 'raw_text raw)) extra)
                 MC:--m11-rows (cons rec MC:--m11-rows)))))

;;; ActiveX exposes IsEmpty, GetCellType, GetContentType and GetTextString.
;;; It exposes no content-count method. Index 1 probing is diagnostic only:
;;; ActiveX error does not reliably distinguish one content from call failure.
;;; GetText returns the display text. ActiveX does not expose a content count,
;;; so candidate discovery explicitly leaves write eligibility unresolved.
(defun MC:--m11-table (obj handle layer / nr nc r c merged top bottom left right empty cell-type content-type text)
  (setq nr (vla-get-Rows obj) nc (vla-get-Columns obj) r 0)
  (repeat nr
    (setq c 0)
    (repeat nc
      (setq top nil bottom nil left nil right nil)
      (setq merged (vl-catch-all-apply 'vlax-invoke-method
                       (list obj 'IsMergedCell r c 'top 'bottom 'left 'right)))
      (cond
        ((vl-catch-all-error-p merged)
         (MC:--m11-note 'error "table_merge_query_failed" handle MC:--m11-layout
                        (list (list r c) (vl-catch-all-error-message merged))))
        ((eq merged :vlax-false) (setq top r bottom r left c right c))
        ((not (and (eq merged :vlax-true) (eq (type top) 'INT) (eq (type bottom) 'INT)
                   (eq (type left) 'INT) (eq (type right) 'INT)
                   (<= 0 top r bottom) (< bottom nr) (<= 0 left c right) (< right nc)))
         (MC:--m11-note 'error "invalid_merge_range" handle MC:--m11-layout (list r c))))
      (if (and (equal top r) (equal left c))
        (progn
          (setq empty (vl-catch-all-apply 'vlax-invoke-method (list obj 'IsEmpty r c)))
          (cond
            ((vl-catch-all-error-p empty)
             (MC:--m11-note 'error "table_empty_query_failed" handle MC:--m11-layout
                            (list (list r c) (vl-catch-all-error-message empty))))
            ((eq empty :vlax-true)
             (MC:--m11-note 'skip "empty_cell" handle MC:--m11-layout (list r c)))
            ((not (eq empty :vlax-false))
             (MC:--m11-note 'error "invalid_empty_result" handle MC:--m11-layout (list r c)))
            (T
             (setq cell-type (vl-catch-all-apply 'vlax-invoke-method (list obj 'GetCellType r c))
                   content-type (vl-catch-all-apply 'vlax-invoke-method (list obj 'GetContentType r c)))
             (cond
               ((or (vl-catch-all-error-p cell-type) (vl-catch-all-error-p content-type))
                (MC:--m11-note 'error "table_type_query_failed" handle MC:--m11-layout
                  (list (list r c) (if (vl-catch-all-error-p cell-type)
                    (vl-catch-all-error-message cell-type) (vl-catch-all-error-message content-type)))))
               ((or (/= cell-type 1) (/= content-type 1))
                (MC:--m11-note 'skip "non_text_or_non_value_cell" handle MC:--m11-layout
                               (list (list r c) cell-type content-type)))
               (T
                (setq text (vl-catch-all-apply 'vlax-invoke-method (list obj 'GetText r c)))
                (if (vl-catch-all-error-p text)
                  (MC:--m11-note 'error "table_text_query_failed" handle MC:--m11-layout
                    (list (list r c) (vl-catch-all-error-message text)))
                  (progn
                    (setq text (MC:--ref-data text))
                    (MC:--m11-note 'warning "content_multiplicity_unverified" handle MC:--m11-layout
                      (list (list r c) "GetText candidate only; write eligibility is not established"))
                    (MC:--m11-emit "TABLE" handle layer text
                      (list (cons 'row r) (cons 'column c)
                            (cons 'cell_range (list top left bottom right))
                            (cons 'content_type content-type)
                            (cons 'content_multiplicity_verified nil)
                            (cons 'write_eligible nil)
                            (cons 'diagnostic "content_multiplicity_unverified"))))))))))
      )
      (setq c (1+ c)))
    (setq r (1+ r)))
)

(defun MC:--m11-own-list (objects / obj)
  (foreach obj objects (setq MC:--m11-owned (cons obj MC:--m11-owned)))
  objects)

(defun MC:--m11-insert (obj handle / name attrs constants a tag raw entries tags duplicate entry)
  (if (and (equal MC:--m11-attributes "on") (eq (vla-get-HasAttributes obj) :vlax-true))
    (progn
      (setq name (vla-get-EffectiveName obj)
            constants (MC:--m11-own-list (vlax-invoke obj 'GetConstantAttributes)))
      (if constants (MC:--m11-note 'skip (if (equal MC:--m11-constants "on") "constant_attributes_skipped"
                                          "constant_attributes_not_editable")
                      handle MC:--m11-layout (length constants)))
      (setq attrs (MC:--m11-own-list (vlax-invoke obj 'GetAttributes)))
      (foreach a attrs
        (if (or (vlax-erased-p a) (not (eq (vla-get-Constant a) :vlax-false)))
          (MC:--m11-note 'skip "noneditable_attribute" handle MC:--m11-layout nil)
          (progn
            (setq tag (vla-get-TagString a)
                  raw (if (eq (vla-get-MTextAttribute a) :vlax-true)
                        (vla-get-MTextAttributeContent a) (vla-get-TextString a)))
            (if (or (= tag "") (assoc (strcase tag) tags)) (setq duplicate T))
            (setq tags (cons (cons (strcase tag) raw) tags)
                  entries (cons (list (vla-get-Handle a) (vla-get-Layer a) raw tag) entries)))))
      (if duplicate (MC:--m11-note 'error "ambiguous_attribute_tags" handle MC:--m11-layout nil)
        (foreach entry (reverse entries)
          (MC:--m11-emit "ATTRIB" (car entry) (cadr entry) (nth 2 entry)
            (list (cons 'owner_insert_handle handle) (cons 'block_name name)
                  (cons 'attribute_tag (nth 3 entry)) (cons 'attributes tags))))))))

(defun MC:--m11-entity (ename / data owner layout handle layer kind obj part chunks block flags)
  (setq data (entget ename) handle (cdr (assoc 5 data)) kind (cdr (assoc 0 data))
        layer (cdr (assoc 8 data)) MC:--m11-layout (cdr (assoc 410 data)))
  (cond
    ((null data) (MC:--m11-note 'error "erased_or_unavailable" nil nil nil))
    ((not (and MC:--m11-layout (assoc 330 data)
               (setq owner (entget (cdr (assoc 330 data))))
               (equal (cdr (assoc 0 owner)) "BLOCK_RECORD") (assoc 340 owner)
               (setq layout (entget (cdr (assoc 340 owner))))
               (equal (cdr (assoc 0 layout)) "LAYOUT")
               (equal (strcase MC:--m11-layout) (strcase (cdr (assoc 1 (member '(100 . "AcDbLayout") layout))))) ))
     (MC:--m11-note 'skip "outside_layout_or_unresolved_owner" handle MC:--m11-layout kind))
    ((equal kind "TEXT") (MC:--m11-emit kind handle layer (cdr (assoc 1 data)) nil))
    ((equal kind "MTEXT")
     (if (not (assoc 1 data)) (MC:--m11-note 'error "missing_mtext_content" handle MC:--m11-layout nil)
       (progn
         (setq chunks "")
         (foreach part data (if (= (car part) 3) (setq chunks (strcat chunks (cdr part)))))
         (MC:--m11-emit kind handle layer (strcat chunks (cdr (assoc 1 data))) nil))))
    ((and (equal kind "INSERT")
          (not (and (setq block (tblsearch "BLOCK" (cdr (assoc 2 data))))
                    (eq (type (setq flags (cdr (assoc 70 block)))) 'INT)
                    (= 0 (logand flags 28)))))
     (MC:--m11-note 'skip "external_or_unresolved_insert" handle MC:--m11-layout nil))
    ((member kind '("ACAD_TABLE" "INSERT"))
     (setq obj (vlax-ename->vla-object ename) MC:--m11-owned (cons obj MC:--m11-owned))
     (if (vlax-erased-p obj) (MC:--m11-note 'error "erased_object" handle MC:--m11-layout nil)
       (if (equal kind "INSERT") (MC:--m11-insert obj handle) (MC:--m11-table obj handle layer))))
    (T (MC:--m11-note 'skip "unsupported_entity" handle MC:--m11-layout kind))))

(defun MC:--m11-one (ename / MC:--m11-owned MC:--m11-layout MC:--m11-rows caught obj released)
  (setq caught (vl-catch-all-apply 'MC:--m11-entity (list ename)))
  (if (vl-catch-all-error-p caught)
    (progn (setq MC:--m11-rows nil)
           (MC:--m11-note 'error "entity_read_failure" nil MC:--m11-layout (vl-catch-all-error-message caught))))
  (foreach obj MC:--m11-owned
    (setq released (vl-catch-all-apply 'vlax-release-object (list obj)))
    (if (vl-catch-all-error-p released)
      (progn (setq MC:--m11-rows nil)
             (MC:--m11-note 'error "release_failure" nil MC:--m11-layout (vl-catch-all-error-message released)))))
  (reverse MC:--m11-rows))

(defun MC:--m11-setting (key / e)
  (setq e (MC:--settings-get MC:*session* key))
  (if (member (MC:--ref-val e 'status) '("ok" "warning")) (MC:--ref-val e 'value)))

(defun MC:--m11-file-ok (path / fso file attr released ok obj)
  (setq fso (vl-catch-all-apply 'vlax-create-object (list "Scripting.FileSystemObject")))
  (if (MC:--workspace-vla-p fso)
    (progn
      (setq file (vl-catch-all-apply 'vlax-invoke-method (list fso 'GetFile path)))
      (if (MC:--workspace-vla-p file)
        (progn
          (setq attr (vl-catch-all-apply 'vlax-get-property (list file 'Attributes)))
          (if (eq (type attr) 'VARIANT) (setq attr (vl-catch-all-apply 'vlax-variant-value (list attr))))
          (setq ok (and (eq (type attr) 'INT) (>= attr 0) (= 0 (logand attr 1024))))))))
  (foreach obj (list file fso)
    (if (MC:--workspace-vla-p obj)
      (progn (setq released (vl-catch-all-apply 'vlax-release-object (list obj)))
             (if (vl-catch-all-error-p released) (setq ok nil)))))
  ok)

(defun MC:--m11-run (approved scope selection / root path MC:--m11-id MC:--m11-attributes MC:--m11-constants
                       MC:--m11-notes MC:--m11-incomplete set index row rows reason seen ename)
  (setq root (MC:--dbx-root))
  (cond
    ((null root) (setq reason "synthetic_session_required"))
    ((not (and (setq path (MC:--workspace-lexical-check approved))
               (equal path (MC:--path-join root "working_drawings\\m11_discovery_test.dwg"))
               (equal (MC:--lower (vl-string-translate "/" "\\" approved)) path)))
     (setq reason "explicit_synthetic_working_path_required"))
    ((not (and (setq MC:--m11-id (MC:--m11-active-id path)) (equal path (car MC:--m11-id))))
     (setq reason "wrong_active_document"))
    ((not (and (MC:--workspace-drive-check path) (MC:--workspace-ancestor-check path) (MC:--m11-file-ok path)))
     (setq reason "working_path_rejected"))
    (T
     (if (null scope) (setq scope (MC:--m11-setting "conversion/default_scope")))
     (setq MC:--m11-attributes (MC:--m11-setting "attributes/process_individual_attributes")
           MC:--m11-constants (MC:--m11-setting "attributes/skip_constant_attributes"))
     (cond
       ((not (and (member MC:--m11-attributes '("on" "off")) (member MC:--m11-constants '("on" "off"))))
        (setq reason "invalid_attribute_settings"))
       ((equal scope "SELECTED_OBJECTS")
        (if (or (null selection) (eq (type selection) 'PICKSET)) (setq set selection)
          (setq reason "invalid_selection")))
       ((and (equal scope "ENTIRE_DRAWING") (null selection))
        (if (equal MC:--m11-id (MC:--m11-active-id path)) (setq set (ssget "_X" '((410 . "*"))))
          (setq reason "active_document_changed")))
       (T (setq reason "invalid_scope_or_selection")))
     (setq index 0)
     (while (and (null reason) set (< index (sslength set)))
       (if (not (equal MC:--m11-id (MC:--m11-active-id path))) (setq reason "active_document_changed")
         (progn
           (setq ename (ssname set (float index)))
           (if (not (member ename seen))
             (progn (setq seen (cons ename seen))
                    (foreach row (MC:--m11-one ename) (setq rows (cons row rows)))))))
       (setq index (1+ index)))
     (if (not (equal MC:--m11-id (MC:--m11-active-id path))) (setq reason "active_document_changed"))))
  (list (cons 'status (cond (reason "blocked") (MC:--m11-incomplete "incomplete") (T "ok")))
        (cons 'document MC:--m11-id) (cons 'scope scope) (cons 'observations (if (null reason) (reverse rows)))
        (cons 'diagnostics (if reason (list (list (cons 'reason reason))) (reverse MC:--m11-notes)))
        (cons 'confidential_production_authorized nil) (cons 'integrity_verified nil) (cons 'reference_processing_allowed nil)
        (cons 'reference_data_ready nil) (cons 'conversion_ready nil)))

(defun MC:discover-active (approved-working-path scope selection / result)
  (setq result (vl-catch-all-apply 'MC:--m11-run (list approved-working-path scope selection)))
  (if (vl-catch-all-error-p result)
    (list (cons 'status "error") (cons 'diagnostics (list (list (cons 'reason "discovery_exception")
                 (cons 'detail (vl-catch-all-error-message result))))) (cons 'observations nil)
          (cons 'confidential_production_authorized nil) (cons 'integrity_verified nil) (cons 'reference_processing_allowed nil)
          (cons 'reference_data_ready nil) (cons 'conversion_ready nil)) result))

;;; Native fixture diagnostic; selects one already discovered entity in memory.
(defun MC:discovery-self-test (approved / run before checks rows row raw kind plain rich attr cell saved selected
                                      denied gate forbidden constants empty unsupported table-blocked table-count diag table-row)
  (setq before (getvar "DBMOD") run (MC:discover-active approved "ENTIRE_DRAWING" nil)
        rows (MC:--ref-val run 'observations) cell 0)
  (foreach row rows
    (setq raw (MC:--ref-val row 'raw_text) kind (MC:--ref-val row 'entity_type))
    (cond ((and (equal kind "TEXT") (equal raw "M11-TEXT")) (setq plain row))
          ((and (equal kind "MTEXT") (vl-string-search "M11-FIRST" raw)
                (vl-string-search "\\P" raw) (vl-string-search "M11-LAST" raw)) (setq rich T))
          ((and (equal kind "ATTRIB") (equal raw "M11-EDIT")
                (equal (MC:--ref-val row 'attribute_tag) "M11TAG")
                (not (equal (MC:--ref-val row 'handle) (MC:--ref-val row 'owner_insert_handle)))
                (MC:--ref-val row 'owner_insert_handle)
                (equal (MC:--ref-val row 'attributes) '(("M11TAG" . "M11-EDIT")))) (setq attr T))
          ((and (equal kind "TABLE") (equal raw "M11-MERGED")
                (setq saved (MC:--ref-val row 'cell_range)) (< (cadr saved) (nth 3 saved))
                (equal (assoc 'content_multiplicity_verified row) '(content_multiplicity_verified))
                (equal (assoc 'write_eligible row) '(write_eligible))
                (equal (MC:--ref-val row 'diagnostic) "content_multiplicity_unverified"))
           (setq cell (1+ cell) table-row row)))
    (if (member raw '("M11-STATIC" "M11-CONSTANT")) (setq forbidden T)))
  (foreach row (MC:--ref-val run 'diagnostics)
    (setq raw (MC:--ref-val row 'reason))
    (cond ((equal raw "constant_attributes_skipped") (setq constants T))
          ((member raw '("empty_text" "empty_cell")) (setq empty T))
          ((equal raw "unsupported_entity") (setq unsupported T))
          ((equal raw "content_multiplicity_unverified")
           (setq table-blocked T)
           (if (and (MC:--str-p (MC:--ref-val row 'handle))
                    (equal (MC:--ref-val row 'handle) (MC:--ref-val table-row 'handle))
                    (equal (car (MC:--ref-val row 'detail))
                           (list (MC:--ref-val table-row 'row) (MC:--ref-val table-row 'column))))
             (setq diag T)))))
  (if (and plain (equal (MC:--ref-val run 'document) (MC:--m11-active-id (car (MC:--ref-val run 'document)))))
    (setq selected (MC:discover-active approved "SELECTED_OBJECTS"
                     (ssadd (handent (MC:--ref-val plain 'handle))))))
  (setq denied (MC:discover-active nil "ENTIRE_DRAWING" nil)
        checks (list (list 'discovery (equal (MC:--ref-val run 'status) "ok"))
                     (list 'text (if plain T)) (list 'mtext rich) (list 'editable_attribute attr)
                     (list 'constant_excluded (and constants (not forbidden)))
                     (list 'merged_candidate_once (and (= cell 1) table-row))
                     (list 'multiplicity_unverified (and table-blocked diag))
                     (list 'empty_cell empty) (list 'unsupported unsupported)
                     (list 'selected_text (and plain (equal (MC:--ref-val selected 'observations) (list plain))))
                     (list 'approval_required (equal (MC:--ref-val denied 'status) "blocked"))
                     (list 'dbmod_preserved (= before (getvar "DBMOD")))))
  (foreach gate '(confidential_production_authorized integrity_verified reference_processing_allowed reference_data_ready conversion_ready)
    (setq checks (cons (list gate (equal (assoc gate run) (cons gate nil))) checks)))
  (mapcar '(lambda (x) (list (car x) (if (cadr x) 'PASS 'FAIL))) checks))

;;; M12 - synthetic preview only. Positions are zero-based RAW string offsets.
(defun MC:--m12-view (raw / i ch out ok)
  (setq i 1 ok T out "")
  (if (not (MC:--str-p raw)) (setq ok nil)
    (while (and ok (<= i (strlen raw)))
      (setq ch (substr raw i 1))
      (cond ((equal ch "\\")
             (if (equal (substr raw i 2) "\\P") (setq out (strcat out "  ") i (1+ i))
               (setq ok nil)))
            ((member ch '("{" "}" "%")) (setq ok nil))
            (T (setq out (strcat out ch))))
      (setq i (1+ i))))
  (if ok out))

(defun MC:--m12-source (match)
  (MC:--ref-val (MC:--ref-val (MC:--ref-val match 'automatic) 'source) 'record))

(defun MC:--m12-target (match / item rec)
  (cond
    ((equal (MC:--ref-val match 'status) "AUTO")
     (setq item (car (MC:--ref-val (MC:--ref-val match 'automatic) 'evidence))
           rec (MC:--ref-val (MC:--ref-val item 'counterpart) 'record)))
    ((and (equal (MC:--ref-val match 'status) "MANUAL") (= (length (MC:--ref-val match 'manual)) 1))
     (setq item (car (MC:--ref-val match 'manual)))
     (if (and (MC:--ref-val item 'eligible) (not (MC:--ref-val item 'free_text_override))
              (= (length (MC:--ref-val item 'counterparts)) 1))
       (setq rec (MC:--ref-val (car (MC:--ref-val item 'counterparts)) 'record)))))
  (if (eq (MC:--ref-val rec 'verified) T) (MC:--ref-val rec 'raw_designation)))

(defun MC:--m12-spans (view matches opts / match raw start pos found hits keys normalized before after)
  (foreach match matches
    (setq raw (MC:--ref-val (MC:--m12-source match) 'raw_designation) start 0)
    (if (and (MC:--str-p raw) (> (strlen raw) 0))
      (progn
        (if (not (member raw keys)) (setq keys (cons raw keys)))
        (while (setq pos (vl-string-search raw view start))
          (setq before (if (= pos 0) "" (substr view pos 1))
                after (substr view (+ pos (strlen raw) 1) 1))
          (if (and (or (not (MC:--ref-val opts "boundary_aware"))
                       (and (not (MC:--m08-word before)) (not (MC:--m08-word after))))
                   (not (member before '("+" "/" "-" "." "_")))
                   (not (member after '("+" "/" "-" "." "_"))))
            (setq hits (cons (list pos (strlen raw) match) hits)))
          (setq start (1+ pos))))))
  ;; Discovery of a normalized-only spelling blocks the complete observation.
  ;; Only compare occurrence counts here; normalized offsets are never reused.
  (setq normalized (MC:--m08-find view keys opts))
  (list (cons 'hits (reverse hits))
        (cons 'normalized_count (length normalized))))

(defun MC:--m12-identity (obs doc / kind)
  (setq kind (if (MC:--session-alist-p obs) (MC:--ref-val obs 'entity_type)))
  (and (MC:--session-alist-p obs) (equal doc (MC:--ref-val obs 'document))
       (MC:--str-p (MC:--ref-val obs 'handle)) (/= (MC:--ref-val obs 'handle) "")
       (MC:--str-p (MC:--ref-val obs 'layout)) (/= (MC:--ref-val obs 'layout) "")
       (MC:--str-p (MC:--ref-val obs 'layer)) (MC:--str-p (MC:--ref-val obs 'raw_text))
       (member kind '("TEXT" "MTEXT" "ATTRIB" "TABLE"))
       (if (equal kind "ATTRIB")
         (and (MC:--str-p (MC:--ref-val obs 'owner_insert_handle))
              (/= (MC:--ref-val obs 'owner_insert_handle) "") (MC:--str-p (MC:--ref-val obs 'attribute_tag))
              (/= (MC:--ref-val obs 'attribute_tag) "")
              (not (equal (MC:--ref-val obs 'handle) (MC:--ref-val obs 'owner_insert_handle)))
              (MC:--m10-map-ok (MC:--ref-val obs 'attributes))
              (equal (MC:--m10-get (MC:--ref-val obs 'attributes) (MC:--ref-val obs 'attribute_tag))
                     (MC:--ref-val obs 'raw_text))) T)))

(defun MC:--m12-preview (obs doc matches rules schema opts direction mat-filter cat-filter / raw view analysis hits hit other
                           kept order index ordered previous reason proposed cursor target src classification category cls
                           evidence field fields field-text co categories classes match)
  (setq raw (if (MC:--session-alist-p obs) (MC:--ref-val obs 'raw_text)))
  (cond
    ((not (MC:--m12-identity obs doc)) (setq reason "stale_malformed_or_unsupported_observation"))
    ((and (equal (MC:--ref-val obs 'entity_type) "TABLE")
          (not (and (eq (MC:--ref-val obs 'content_multiplicity_verified) T)
                    (eq (MC:--ref-val obs 'write_eligible) T))))
     (setq reason "table_write_eligibility_unverified"))
    ((null (setq view (MC:--m12-view raw))) (setq reason "unsupported_formatting"))
    (T
     (setq analysis (MC:--m12-spans view matches opts) hits (MC:--ref-val analysis 'hits))
     (foreach hit hits
       (setq previous nil)
       (if (MC:--ref-val opts "longest_match_first")
         (foreach other hits
           (if (and (= (car hit) (car other)) (< (cadr hit) (cadr other))) (setq previous T))))
       (if (not previous) (setq kept (cons hit kept))))
     (cond ((null hits) (setq reason (if (> (MC:--ref-val analysis 'normalized_count) 0) "raw_span_unresolved" "unmatched")))
           ((/= (length kept) (MC:--ref-val analysis 'normalized_count)) (setq reason "uncertain_or_duplicate_occurrences")))
     ;; Sort indices, keeping duplicate evidence for explicit overlap rejection.
     (setq index 0)
     (repeat (length kept) (setq order (cons index order) index (1+ index)))
     (setq order (vl-sort order '(lambda (a b)
       (if (= (car (nth a kept)) (car (nth b kept))) (< a b)
         (< (car (nth a kept)) (car (nth b kept)))))))
     (foreach index order (setq ordered (cons (nth index kept) ordered)))
     (setq ordered (reverse ordered) cursor 0 proposed "")
     (foreach hit ordered
       (setq match (nth 2 hit) src (MC:--m12-source match) target (MC:--m12-target match)
             cls (MC:--ref-val src 'material_class) fields nil)
       (foreach field (MC:--ref-val src 'field_observations)
         (if (= (length (cdr field)) 1)
           (progn
             (setq field-text (MC:--ref-val (cadr field) 'raw_text))
             (if (and (not (MC:--str-p field-text))
                      (= (length (MC:--ref-val (cadr field) 'raw_fragments)) 1))
               (setq field-text (car (MC:--ref-val (cadr field) 'raw_fragments))))
             (if (MC:--str-p field-text) (setq fields (cons (cons (car field) field-text) fields))))))
       (setq co (MC:--assoc-set (MC:--assoc-set obs 'source_set_id (MC:--ref-val src 'source_set_id))
                                'table_fields fields)
             classification (MC:--m10-classify co rules schema)
             category (MC:--ref-val classification 'category)
             categories (cons category categories) classes (cons cls classes)
             evidence (cons (list (cons 'raw_start (car hit)) (cons 'raw_length (cadr hit))
                                   (cons 'matching match) (cons 'classification classification)
                                   (cons 'replacement target)) evidence))
       (cond ((< (car hit) cursor) (setq reason "overlapping_occurrences"))
             ((not (equal (substr raw (1+ (car hit)) (cadr hit)) (MC:--ref-val src 'raw_designation)))
              (setq reason "raw_span_unresolved"))
             ((not (eq (MC:--ref-val src 'verified) T)) (setq reason "unverified_source"))
             ((not (member (MC:--ref-val match 'status) '("AUTO" "MANUAL"))) (setq reason "ambiguous_or_unmatched"))
             ((not (and (MC:--str-p target) (> (strlen target) 0)
                        (equal target (MC:--m12-view target)))) (setq reason "counterpart_requires_review"))
             ((equal category "UNCLASSIFIED") (setq reason "unclassified_requires_explicit_review"))
             ((not (member cls '("carbon" "stainless"))) (setq reason "unknown_material_class"))
             ((and (/= mat-filter "ALL") (/= mat-filter (strcase cls))) (setq reason "material_filter"))
             ((and (/= cat-filter "ALL") (/= cat-filter category)) (setq reason "component_filter")))
       (if (and (null reason) (>= (car hit) cursor))
         (setq proposed (strcat proposed (if (> (car hit) cursor) (substr raw (1+ cursor) (- (car hit) cursor)) "") target)))
       (if (and (> (car hit) cursor)
                (or (vl-string-search "+" (substr view (1+ cursor) (- (car hit) cursor)))
                    (vl-string-search "/" (substr view (1+ cursor) (- (car hit) cursor)))))
         (setq reason "compound_context_unresolved"))
       (setq cursor (+ (car hit) (cadr hit))))
     (if (or (vl-string-search "+" (substr view (1+ cursor)))
             (vl-string-search "/" (substr view (1+ cursor))))
       (setq reason "compound_context_unresolved"))
     (if (null reason) (setq proposed (strcat proposed (substr raw (1+ cursor)))))))
  (list (cons 'observation obs) (cons 'original_raw_text raw) (cons 'proposed_text (if (null reason) proposed))
        (cons 'component_categories (reverse categories)) (cons 'material_classes (reverse classes))
        (cons 'direction direction) (cons 'eligibility (if reason "blocked" "preview_only"))
        (cons 'reason reason) (cons 'occurrences (reverse evidence))
        (cons 'write_eligible nil) (cons 'execution_authorized nil)))

(defun MC:--m12-plan (scan records schema pairs rules opts direction mat-filter cat-filter / automatic merged errors previews obs ids id doc)
  (setq doc (MC:--ref-val scan 'document))
  (if (not (and opts (equal (MC:--ref-val scan 'status) "ok") doc
                (member (MC:--ref-val scan 'scope) '("ENTIRE_DRAWING" "SELECTED_OBJECTS"))
                (MC:--proper-list-p (MC:--ref-val scan 'observations))
                (member mat-filter '("ALL" "CARBON" "STAINLESS"))
                (member cat-filter '("ALL" "PLATES" "FLANGES" "FASTENERS" "PIPES_BARS" "FITTINGS"))))
    (setq errors '("invalid_scan_settings_or_filters"))
    (progn
      (setq automatic (MC:--m08-run records schema direction opts)
            merged (MC:--m09-run automatic pairs schema opts))
      (if (not (equal (MC:--ref-val merged 'status) "ok")) (setq errors (MC:--ref-val merged 'errors)))
      (foreach obs (MC:--ref-val scan 'observations)
        (if (not (MC:--session-alist-p obs)) (setq errors (cons "malformed_observation" errors)))
        (setq id (if (MC:--session-alist-p obs)
                   (list (MC:--ref-val obs 'handle) (MC:--ref-val obs 'row) (MC:--ref-val obs 'column))))
        (if (member id ids) (setq errors (cons "duplicate_observation_identity" errors)))
        (setq ids (cons id ids)))))
  (if (null errors)
    (foreach obs (MC:--ref-val scan 'observations)
      (setq previews (cons (MC:--m12-preview obs doc (MC:--ref-val merged 'matches) rules schema opts
                                            direction mat-filter cat-filter) previews))))
  (list (cons 'status (if errors "error" "preview")) (cons 'document doc) (cons 'scope (MC:--ref-val scan 'scope))
        (cons 'direction direction) (cons 'preview (reverse previews)) (cons 'errors errors)
        (cons 'matching merged) (cons 'discovery scan)
        (cons 'confidential_production_authorized nil) (cons 'integrity_verified nil)
        (cons 'reference_processing_allowed nil) (cons 'reference_data_ready nil)
        (cons 'conversion_ready nil) (cons 'execution_authorized nil)))

;;; Fresh M11 observation and end-of-plan document check. No stale scan input API.
(defun MC:conversion-plan (approved scope selection records schema pairs / scan result opts setting)
  (setq scan (MC:discover-active approved scope selection) opts (MC:--m08-settings))
  (foreach setting '("matching/allow_ambiguous_autoconvert" "matching/allow_unmatched_autoconvert")
    (if (not (equal (MC:--m11-setting setting) "off")) (setq opts nil)))
  (setq result (vl-catch-all-apply 'MC:--m12-plan
    (list scan records schema pairs (MC:--session-cfg MC:*session* 'component_rules) opts
          (MC:--m11-setting "conversion/default_direction") (MC:--m11-setting "conversion/default_material_category")
          (MC:--m11-setting "conversion/default_component_category"))))
  (if (vl-catch-all-error-p result)
    (setq result (list '(status . "error") (cons 'errors (list (MC:--exception-message "M12" result)))
                       '(preview) (cons 'discovery scan) '(confidential_production_authorized)
                       '(integrity_verified) '(reference_processing_allowed) '(reference_data_ready)
                       '(conversion_ready) '(execution_authorized))))
  (if (equal (MC:--ref-val scan 'status) "ok")
    (progn
      (setq setting (vl-catch-all-apply 'MC:--m11-active-id (list (car (MC:--ref-val scan 'document)))))
      (if (or (vl-catch-all-error-p setting) (null setting)
              (not (equal (MC:--ref-val scan 'document) setting)))
        (setq result (MC:--assoc-set (MC:--assoc-set (MC:--assoc-set result 'status "error") 'preview nil)
                      'errors (cons "active_document_changed_or_unavailable" (MC:--ref-val result 'errors)))))))
  result)


;;; Deterministic in-memory integration fixtures; no session bootstrap or drawing access.
(defun MC:--m12-test-case (tag / us usid direction en dst alt schema sections cols join records pairs opts rules
                               obs scan result preview expected actual raw target mf cf original gate pass field)
  (setq us (if (member tag '("EN_TO_ASME" "ASME_TO_EN")) "ASME" "ASTM")
        usid (MC:--lower us)
        direction (if (member tag '("EN_TO_ASME" "ASTM_TO_EN" "ASME_TO_EN")) tag "EN_TO_ASTM")
        cols '(("column_mode" "index") ("designation" "1") ("cross_ref" "2"))
        sections (list '((name . "meta") (kv ("data_class" "synthetic") ("status" "test_only")))
                       '((name . "reference_set:en") (kv ("enabled" "on") ("side" "EN") ("material_class" "carbon")))
                       (list (cons 'name (strcat "reference_set:" usid))
                             (cons 'kv (list '("enabled" "on") (list "side" us) '("material_class" "carbon"))))
                       (list '(name . "columns:en") (cons 'kv cols))
                       (list (cons 'name (strcat "columns:" usid)) (cons 'kv cols))
                       '((name . "manual_pairing") (kv ("enabled" "on") ("allow_free_text_override" "off")
                                                     ("conflict_policy" "flag"))))
        join (list '(name . "join:test")
                   (cons 'kv (list '("order" "1") '("enabled" "on") '("strategy" "explicit_cross_reference")
                                   '("from_set" "en") '("from_field" "cross_ref") (list "to_set" usid)
                                   '("to_field" "designation") '("require_unique" "on")
                                   '("material_class_must_match" "on") '("allow_manual_fallback" "on"))))
        schema (list '(status . "ok") (cons 'sections (cons join sections)))
        en '((raw_designation . "TEST-E") (raw_material_observations "TEST-E")
             (verified . T) (source_set_id . "en") (side . "EN") (material_class . "carbon")
             (field_observations ("cross_ref" ((raw_fragments "TEST-A")))))
        dst (list '(raw_designation . "TEST-A") '(raw_material_observations "TEST-A") '(verified . T)
                  (cons 'source_set_id usid) (cons 'side us) '(material_class . "carbon"))
        alt (MC:--assoc-set (MC:--assoc-set dst 'raw_designation "TEST-B") 'raw_material_observations '("TEST-B"))
        opts '(("uppercase" . T) ("trim" . T) ("collapse_whitespace" . T) ("unify_separators" . T)
               ("fullwidth_to_ascii" . T) ("boundary_aware" . T) ("longest_match_first" . T)
               ("require_unique_counterpart" . T))
        rules '((sections ((name . "rule:test") (kv ("enabled" "on") ("priority" "1") ("source" "layer")
                                                  ("match_type" "exact") ("pattern" "TEST-PLATE") ("category" "PLATES")))))
        raw (if (member direction '("ASTM_TO_EN" "ASME_TO_EN")) "TEST-A" "TEST-E")
        target (if (equal raw "TEST-A") "TEST-E" "TEST-A")
        mf "ALL" cf "ALL" expected target)
  (if (equal tag "manual") (setq en (MC:--assoc-set en 'field_observations nil)))
  (if (member tag '("manual" "agree" "conflict"))
    (setq pairs (list (list (list "MP-TEST-1" "TEST-E" (if (equal tag "conflict") "TEST-B" "TEST-A")
                                 "carbon" "active" "en" usid "2026-01-01 00:00:00" "2026-01-01 00:00:00" "fictional") 1))))
  (setq records (list en dst alt))
  (cond
    ((equal tag "unmatched") (setq records (list en) expected "ambiguous_or_unmatched"))
    ((equal tag "ambiguous") (setq records (cons dst records) expected "ambiguous_or_unmatched"))
    ((equal tag "conflict") (setq expected "ambiguous_or_unmatched"))
    ((equal tag "unverified") (setq records (cons (MC:--assoc-set en 'verified nil) (cdr records)) expected "unverified_source"))
    ((equal tag "material_filter") (setq mf "STAINLESS" expected "material_filter"))
    ((equal tag "component_filter") (setq cf "FLANGES" expected "component_filter"))
    ((equal tag "multiple") (setq raw "TEST-E; TEST-E" expected "TEST-A; TEST-A"))
    ((equal tag "offset") (setq raw "  TEST-E  " expected "  TEST-A  "))
    ((equal tag "normalized_only") (setq raw "test-e" expected "raw_span_unresolved"))
    ((equal tag "mixed_spelling") (setq raw "TEST-E test-e" expected "uncertain_or_duplicate_occurrences"))
    ((equal tag "mtext") (setq raw "TEST-E\\PTEST-E" expected "TEST-A\\PTEST-A"))
    ((equal tag "formatting") (setq raw "{\\C1;TEST-E}" expected "unsupported_formatting"))
    ((equal tag "format_span")
     (setq raw "TEST-E\\PTEST-X" expected "raw_span_unresolved"
           records (list (MC:--assoc-set (MC:--assoc-set en 'raw_designation "TEST-E  TEST-X")
                                         'raw_material_observations '("TEST-E  TEST-X")) dst alt)))
    ((equal tag "compound") (setq raw "TEST-E + TEST-UNKNOWN" expected "compound_context_unresolved"))
    ((equal tag "prefix") (setq raw "TEST-E123" expected "unmatched"))
    ((equal tag "overlap")
     (setq raw "TEST-E TEST-X" expected "overlapping_occurrences"
           records (append records
             (list (MC:--assoc-set (MC:--assoc-set en 'raw_designation "TEST-E TEST-X")
                                     'raw_material_observations '("TEST-E TEST-X"))
                   (MC:--assoc-set (MC:--assoc-set en 'raw_designation "TEST-X")
                                     'raw_material_observations '("TEST-X"))))))
    ((equal tag "blank") (setq raw "" expected "unmatched")))
  (setq obs (list '(entity_type . "TEXT") '(handle . "TEST-1") '(layer . "TEST-PLATE")
                  '(layout . "Model") '(document "TEST-DOCUMENT" "TEST-TOKEN") (cons 'raw_text raw)))
  (cond
    ((member tag '("mtext" "formatting" "format_span")) (setq obs (MC:--assoc-set obs 'entity_type "MTEXT")))
    ((equal tag "attribute")
     (setq obs (append (list '(owner_insert_handle . "TEST-OWNER") '(attribute_tag . "MATERIAL")
                            '(block_name . "TEST-BLOCK") (list 'attributes (cons "MATERIAL" raw)))
                      (MC:--assoc-set obs 'entity_type "ATTRIB"))))
    ((equal tag "bad_attribute") (setq obs (MC:--assoc-set obs 'entity_type "ATTRIB") expected "stale_malformed_or_unsupported_observation"))
    ((equal tag "table") (setq obs (append '((row . 2) (column . 0) (cell_range 2 0 3 0)
                                           (content_multiplicity_verified) (write_eligible))
                                          (MC:--assoc-set obs 'entity_type "TABLE"))
                              expected "table_write_eligibility_unverified"))
    ((equal tag "unclassified") (setq obs (MC:--assoc-set obs 'layer "TEST-UNKNOWN") expected "unclassified_requires_explicit_review"))
    ((equal tag "stale") (setq obs (MC:--assoc-set obs 'document '("OTHER" "TOKEN")) expected "stale_malformed_or_unsupported_observation"))
    ((equal tag "malformed") (setq obs 'bad expected "malformed_observation"))
    ((equal tag "unsupported") (setq obs (MC:--assoc-set obs 'entity_type "INSERT") expected "stale_malformed_or_unsupported_observation")))
  (setq scan (list '(status . "ok") '(document "TEST-DOCUMENT" "TEST-TOKEN")
                   (cons 'scope (if (equal tag "selected") "SELECTED_OBJECTS" "ENTIRE_DRAWING"))
                   (cons 'observations (if (equal tag "duplicate_identity") (list obs obs) (list obs)))))
  (if (equal tag "duplicate_identity") (setq expected "duplicate_observation_identity"))
  (if (equal tag "incomplete") (setq scan (MC:--assoc-set scan 'status "incomplete") expected "invalid_scan_settings_or_filters"))
  (setq original (vl-prin1-to-string (list scan records schema pairs rules opts))
        result (MC:--m12-plan scan records schema pairs rules opts direction mf cf)
        preview (car (MC:--ref-val result 'preview))
        actual (cond ((MC:--ref-val result 'errors) (car (MC:--ref-val result 'errors)))
                     ((MC:--ref-val preview 'reason) (MC:--ref-val preview 'reason))
                     (T (MC:--ref-val preview 'proposed_text)))
        pass (and (equal actual expected)
                  (equal original (vl-prin1-to-string (list scan records schema pairs rules opts)))
                  (if preview (and (equal obs (MC:--ref-val preview 'observation))
                                   (equal raw (MC:--ref-val preview 'original_raw_text))
                                   (null (MC:--ref-val preview 'write_eligible))) T)))
  (if (member tag '("manual" "agree"))
    (if (not (equal (MC:--ref-val (MC:--ref-val (car (MC:--ref-val preview 'occurrences)) 'matching) 'status)
                    (if (equal tag "manual") "MANUAL" "AUTO"))) (setq pass nil)))
  (foreach gate '(confidential_production_authorized integrity_verified reference_processing_allowed
                  reference_data_ready conversion_ready execution_authorized)
    (if (not (equal (assoc gate result) (cons gate nil))) (setq pass nil)))
  (list tag expected actual (if pass 'PASS 'FAIL)))

(defun MC:planning-self-test (/ tag results)
  (foreach tag '("EN_TO_ASTM" "EN_TO_ASME" "ASTM_TO_EN" "ASME_TO_EN" "manual" "agree" "conflict"
                 "unmatched" "ambiguous" "unverified" "material_filter" "component_filter"
                 "multiple" "offset" "normalized_only" "mixed_spelling" "mtext" "formatting" "format_span"
                 "compound" "prefix" "overlap" "blank" "attribute" "bad_attribute" "table"
                 "unclassified" "stale" "malformed" "unsupported" "selected" "duplicate_identity" "incomplete")
    (setq results (cons (MC:--m12-test-case tag) results)))
  (reverse results))



;;; M13 - synthetic review receipts only; never writer/execution authorization.
(defun MC:--m13-domains ()
  '(("direction" "EN_TO_ASTM" "ASTM_TO_EN" "EN_TO_ASME" "ASME_TO_EN")
    ("material" "STAINLESS" "CARBON" "ALL")
    ("component" "PLATES" "FLANGES" "FASTENERS" "PIPES_BARS" "FITTINGS" "ALL")
    ("scope" "ENTIRE_DRAWING" "SELECTED_OBJECTS")
    ("mode" "REVIEW_ALL" "REVIEW_INDIVIDUALLY")))

(defun MC:--m13-options-p (options / domain ok)
  (setq ok (and (MC:--m10-map-ok options) (= (length options) 5)))
  (foreach domain (if ok (MC:--m13-domains))
    (if (not (member (MC:--ref-val options (car domain)) (cdr domain))) (setq ok nil)))
  ok)

(defun MC:--m13-defaults ()
  (list (cons "direction" (MC:--m11-setting "conversion/default_direction"))
        (cons "material" (MC:--m11-setting "conversion/default_material_category"))
        (cons "component" (MC:--m11-setting "conversion/default_component_category"))
        (cons "scope" (MC:--m11-setting "conversion/default_scope"))
        (cons "mode" (cond ((equal (MC:--m11-setting "conversion/default_mode") "CONVERT_ALL") "REVIEW_ALL")
                           ((equal (MC:--m11-setting "conversion/default_mode") "REVIEW_INDIVIDUALLY") "REVIEW_INDIVIDUALLY")))))

(defun MC:--m13-safe-p (plan / gate ok)
  (setq ok (and (MC:--session-alist-p plan) (equal (MC:--ref-val plan 'status) "preview")
                (null (MC:--ref-val plan 'errors))))
  (foreach gate (if ok '(confidential_production_authorized integrity_verified reference_processing_allowed
                  reference_data_ready conversion_ready execution_authorized))
    (if (not (equal (assoc gate plan) (cons gate nil))) (setq ok nil)))
  ok)

(defun MC:--m13-eligible-p (row / occurrence ok)
  (setq ok (and (MC:--session-alist-p row)
                (equal (MC:--ref-val row 'eligibility) "preview_only")
                (null (MC:--ref-val row 'reason))
                (MC:--str-p (MC:--ref-val row 'proposed_text))
                (> (strlen (MC:--ref-val row 'proposed_text)) 0)
                (MC:--str-p (MC:--ref-val row 'original_raw_text))
                (member (MC:--ref-val (MC:--ref-val row 'observation) 'entity_type) '("TEXT" "MTEXT" "ATTRIB"))
                (MC:--proper-list-p (MC:--ref-val row 'occurrences))
                (MC:--ref-val row 'occurrences)
                (null (MC:--ref-val row 'write_eligible))
                (null (MC:--ref-val row 'execution_authorized))))
  (foreach occurrence (if ok (MC:--ref-val row 'occurrences))
    (if (not (and (member (MC:--ref-val (MC:--ref-val occurrence 'matching) 'status) '("AUTO" "MANUAL"))
                  (eq (MC:--ref-val (MC:--m12-source (MC:--ref-val occurrence 'matching)) 'verified) T)
                  (MC:--m12-target (MC:--ref-val occurrence 'matching))
                  (member (MC:--ref-val (MC:--ref-val occurrence 'classification) 'category)
                          '("PLATES" "FLANGES" "FASTENERS" "PIPES_BARS" "FITTINGS"))))
      (setq ok nil)))
  (if ok T))

(defun MC:--m13-result (status plan options decisions error / index accepted item)
  (setq index 0)
  (foreach item decisions
    (if (equal item "accept") (setq accepted (cons index accepted)))
    (setq index (1+ index)))
  (list (cons 'status status) (cons 'plan plan) (cons 'options options)
        (cons 'snapshot (vl-prin1-to-string (list plan options)))
        (cons 'decisions decisions) (cons 'errors (if error (list error)))
        (cons 'accepted_indices (if (equal status "reviewed") (reverse accepted)))
        (cons 'synthetic_review_approved (if (and (equal status "reviewed") accepted) T))
        '(confidential_production_authorized) '(integrity_verified) '(reference_processing_allowed)
        '(reference_data_ready) '(conversion_ready) '(execution_authorized)))

(defun MC:--m13-new (plan options / row decisions)
  (if (and (MC:--m13-safe-p plan) (MC:--m13-options-p options)
           (equal (MC:--ref-val plan 'direction) (MC:--ref-val options "direction"))
           (equal (MC:--ref-val plan 'scope) (MC:--ref-val options "scope"))
           (MC:--proper-list-p (MC:--ref-val plan 'preview)))
    (progn
      (foreach row (MC:--ref-val plan 'preview) (setq decisions (cons "pending" decisions)))
      (MC:--m13-result "reviewing" plan options decisions nil))
    (MC:--m13-result "invalidated" nil options nil "invalid_plan_or_options")))

;;; Exact serialization is an equality snapshot, NOT a cryptographic signature.
(defun MC:--m13-transition (state plan options action index / rows decisions result n item eligible invalid)
  (setq rows (MC:--ref-val plan 'preview) decisions (MC:--ref-val state 'decisions))
  (cond
    ((equal action "cancel") (MC:--m13-result "cancelled" nil options nil nil))
    ((not (and (equal (MC:--ref-val state 'status) "reviewing")
                (MC:--m13-safe-p plan) (MC:--m13-options-p options)
                (equal (MC:--ref-val state 'snapshot) (vl-prin1-to-string (list plan options)))
                (MC:--proper-list-p decisions) (= (length decisions) (length rows))))
     (MC:--m13-result "invalidated" nil options nil "stale_or_modified_plan_or_options"))
    ((member action '("accept" "skip"))
     (if (not (and (eq (type index) 'INT) (>= index 0) (< index (length rows))
                   (or (equal action "skip") (MC:--m13-eligible-p (nth index rows)))))
       (MC:--m13-result "reviewing" plan options decisions "proposal_not_eligible")
       (progn
         (setq n 0)
         (foreach item decisions
           (setq result (cons (if (= n index) action item) result) n (1+ n)))
         (MC:--m13-result "reviewing" plan options (reverse result) nil))))
    ((and (equal action "all") (equal (MC:--ref-val options "mode") "REVIEW_ALL"))
     (foreach item rows (setq result (cons (if (MC:--m13-eligible-p item) "accept" "skip") result)))
     (MC:--m13-result "reviewing" plan options (reverse result) nil))
    ((equal action "finish")
     (setq n 0)
     (foreach item decisions
       (if (or (not (member item '("accept" "skip")))
               (and (equal item "accept") (not (MC:--m13-eligible-p (nth n rows))))) (setq invalid T))
       (setq n (1+ n)))
     (if invalid (MC:--m13-result "reviewing" plan options decisions "review_each_proposal_or_skip")
       (MC:--m13-result (if rows "reviewed" "empty") plan options decisions nil)))
    (T (MC:--m13-result "reviewing" plan options decisions "invalid_review_action"))))

;;; Display is derived from the actual M12 row; full untruncated values stay in plan.
(defun MC:--m13-detail (row / lines hit source observation)
  (setq observation (MC:--ref-val row 'observation)
        lines (list
          (strcat "Object: " (vl-prin1-to-string (list (MC:--ref-val observation 'entity_type)
                      (MC:--ref-val observation 'handle) (MC:--ref-val observation 'layout))))
          (strcat "Original: " (vl-prin1-to-string (MC:--ref-val row 'original_raw_text)))
          (strcat "Proposed: " (vl-prin1-to-string (MC:--ref-val row 'proposed_text)))
          (strcat "Component: " (vl-prin1-to-string (MC:--ref-val row 'component_categories)))
          (strcat "Material class: " (vl-prin1-to-string (MC:--ref-val row 'material_classes)))
          (strcat "Eligibility: " (vl-prin1-to-string (MC:--ref-val row 'eligibility)))
          (strcat "Reason: " (vl-prin1-to-string (MC:--ref-val row 'reason)))))
  (foreach hit (MC:--ref-val row 'occurrences)
    (setq source (MC:--m12-source (MC:--ref-val hit 'matching))
          lines (append lines
             (list (strcat "Match: " (vl-prin1-to-string (MC:--ref-val (MC:--ref-val hit 'matching) 'status)))
                   (strcat "Component path: " (vl-prin1-to-string (MC:--ref-val source 'component_path)))
                   (strcat "Parent: " (vl-prin1-to-string (MC:--ref-val source 'parent_component)))
                   (strcat "Child: " (vl-prin1-to-string (MC:--ref-val source 'child_component)))
                   (strcat "Match diagnostics: " (vl-prin1-to-string (MC:--ref-val (MC:--ref-val hit 'matching) 'diagnostics)))
                   (strcat "Warnings: " (vl-prin1-to-string (MC:--ref-val (MC:--ref-val hit 'matching) 'warnings)))))))
  lines)

(defun MC:--m13-populate (key values / value)
  (start_list key)
  (foreach value values (add_list value))
  (end_list))

(defun MC:--m13-show (/ rows row count selected decisions reviewing good blocked accepted skipped item)
  (setq rows (MC:--ref-val MC:--ui-plan 'preview) good 0 blocked 0 accepted 0 skipped 0
        count (length rows)
        selected (and rows (eq (type MC:--ui-index) 'INT)
                      (>= MC:--ui-index 0) (< MC:--ui-index count))
        ;; Native AutoLISP rejects (nth 0 nil); no proposal is selected yet.
        row (if selected (nth MC:--ui-index rows))
        decisions (MC:--ref-val MC:--ui-state 'decisions)
        reviewing (and (equal (MC:--ref-val MC:--ui-state 'status) "reviewing")
                       (MC:--proper-list-p decisions) (= (length decisions) count)))
  (foreach item rows (if (MC:--m13-eligible-p item) (setq good (1+ good)) (setq blocked (1+ blocked))))
  (foreach item decisions
    (cond ((equal item "accept") (setq accepted (1+ accepted))) ((equal item "skip") (setq skipped (1+ skipped)))))
  (set_tile "counts" (strcat "Total " (itoa (length rows)) " | Eligible " (itoa good) " | Blocked " (itoa blocked)
                             " | Accepted " (itoa accepted) " | Skipped " (itoa skipped)))
  (MC:--m13-populate "details" (MC:--m13-wrap (if row (MC:--m13-detail row) '("Build a preview to inspect proposals."))))
  (mode_tile "accept_one" (if (and reviewing row (MC:--m13-eligible-p row)) 0 1))
  (mode_tile "skip_one" (if (and reviewing row) 0 1))
  (mode_tile "previous" (if (and selected (> MC:--ui-index 0)) 0 1))
  (mode_tile "next" (if (and selected (< MC:--ui-index (1- count))) 0 1))
  (mode_tile "accept_all" (if (and reviewing (> good 0)
                                  (equal (MC:--ref-val MC:--ui-options "mode") "REVIEW_ALL")) 0 1))
  (mode_tile "finish" (if (and reviewing rows) 0 1)))

(defun MC:--m13-read-options (/ domain value index options ok)
  (setq ok T)
  (foreach domain (MC:--m13-domains)
    (setq value (get_tile (car domain)))
    (if (and (MC:--str-p value) (MC:--digits-p value)
             (<= (strlen value) 2) (< (setq index (atoi value)) (length (cdr domain))))
      (setq options (cons (cons (car domain) (nth index (cdr domain))) options))
      (setq ok nil)))
  (if ok (reverse options)))

;;; All action expressions are fixed strings. Callback failures cancel the review.
(defun MC:--m13-event (action value)
  (cond
    ((equal action "select")
     (if (and (MC:--digits-p value) (< (strlen value) 9)
              (< (atoi value) (length (MC:--ref-val MC:--ui-plan 'preview))))
       (setq MC:--ui-index (atoi value)))
     (MC:--m13-show))
    ((equal action "options")
     (setq MC:--ui-options (MC:--m13-read-options) MC:--ui-plan nil MC:--ui-state nil MC:--ui-index 0)
     (if MC:--ui-options (done_dialog 10)
       (progn (setq MC:--ui-error "invalid_dialog_options") (done_dialog 0))))
    (T (done_dialog (atoi action)))))

(defun MC:--m13-action (action value / caught)
  (setq caught (vl-catch-all-apply 'MC:--m13-event (list action value)))
  (if (vl-catch-all-error-p caught)
    (progn (setq MC:--ui-error (MC:--exception-message "M13 callback" caught)) (done_dialog 0))))

(defun MC:--m13-build (approved selection records schema pairs options / scan opts key result identity)
  (setq opts (MC:--m08-settings))
  (foreach key '("matching/allow_ambiguous_autoconvert" "matching/allow_unmatched_autoconvert")
    (if (not (equal (MC:--m11-setting key) "off")) (setq opts nil)))
  (if (not (and opts (MC:--m13-options-p options)))
    (MC:--m13-result "error" nil options nil "invalid_session_or_options")
    (progn
      (setq scan (MC:discover-active approved (MC:--ref-val options "scope") selection)
            result (MC:--m12-plan scan records schema pairs (MC:--session-cfg MC:*session* 'component_rules) opts
                       (MC:--ref-val options "direction") (MC:--ref-val options "material") (MC:--ref-val options "component")))
      (if (equal (MC:--ref-val result 'status) "preview")
        (progn
          (setq identity (MC:--m11-active-id (car (MC:--ref-val result 'document))))
          (if (not (and identity (equal identity (MC:--ref-val result 'document))))
            (setq result (MC:--m13-result "error" nil options nil "active_document_changed")))))
      result)))

(defun MC:--m13-loop (id approved records schema pairs / MC:--ui-options MC:--ui-plan MC:--ui-state MC:--ui-index
                     MC:--ui-error code domain labels values index item rows selection check fresh result running)
  (setq MC:--ui-options (MC:--m13-defaults) MC:--ui-index 0 running T)
  (if (not (MC:--m13-options-p MC:--ui-options)) (setq running nil MC:--ui-error "invalid_initial_options"))
  (while running
    (if (not (new_dialog "MC_Main" id)) (setq running nil MC:--ui-error "new_dialog_failed")
      (progn
        (setq labels '(("EN to ASTM" "ASTM to EN" "EN to ASME" "ASME to EN")
                       ("Stainless steel" "Carbon steel" "All")
                       ("Plates" "Flanges" "Fasteners (nuts and bolts)" "Pipes and bars" "Fittings" "All")
                       ("Entire drawing" "Selected objects") ("Review all proposals" "Review individually"))
              index 0)
        (foreach domain (MC:--m13-domains)
          (MC:--m13-populate (car domain) (nth index labels))
          (setq values (cdr domain))
          (set_tile (car domain) (itoa (- (length values) (length (member (MC:--ref-val MC:--ui-options (car domain)) values)))))
          (action_tile (car domain) "(MC:--m13-action \"options\" $value)")
          (setq index (1+ index)))
        (setq rows nil index 0)
        (foreach item (MC:--ref-val MC:--ui-plan 'preview)
          (setq rows (cons (strcat (itoa (1+ index)) " | "
                            (vl-princ-to-string (MC:--ref-val (MC:--ref-val item 'observation) 'handle)) " | "
                            (vl-princ-to-string (MC:--ref-val item 'eligibility)) " | "
                            (vl-princ-to-string (nth index (MC:--ref-val MC:--ui-state 'decisions)))) rows)
                index (1+ index)))
        (MC:--m13-populate "proposals" (reverse rows))
        (if rows (set_tile "proposals" (itoa MC:--ui-index)))
        (set_tile "message" (if MC:--ui-error MC:--ui-error
                            (if (MC:--ref-val MC:--ui-state 'errors)
                              (vl-princ-to-string (MC:--ref-val MC:--ui-state 'errors)) "Synthetic review only. No drawing changes.")))
        (action_tile "proposals" "(MC:--m13-action \"select\" $value)")
        (action_tile "preview" "(MC:--m13-action \"2\" \"\")")
        (action_tile "accept_one" "(MC:--m13-action \"3\" \"\")")
        (action_tile "skip_one" "(MC:--m13-action \"4\" \"\")")
        (action_tile "previous" "(MC:--m13-action \"5\" \"\")")
        (action_tile "next" "(MC:--m13-action \"6\" \"\")")
        (action_tile "finish" "(MC:--m13-action \"7\" \"\")")
        (action_tile "accept_all" "(MC:--m13-action \"8\" \"\")")
        (action_tile "cancel" "(MC:--m13-action \"0\" \"\")")
        (MC:--m13-show)
        (setq code (start_dialog))
        (cond
          ((= code 0) (setq running nil result (MC:--m13-result "cancelled" nil MC:--ui-options nil MC:--ui-error)))
          ((= code 10) (setq selection nil))
          ((= code 2)
           (setq MC:--ui-plan nil MC:--ui-state nil MC:--ui-index 0 MC:--ui-error nil selection nil)
           ;; M11 validates the approved document before interactive selection.
           (setq check (MC:discover-active approved "SELECTED_OBJECTS" nil))
           (if (not (equal (MC:--ref-val check 'status) "ok"))
             (setq MC:--ui-error (vl-princ-to-string (MC:--ref-val check 'diagnostics)))
             (progn
               (if (equal (MC:--ref-val MC:--ui-options "scope") "SELECTED_OBJECTS") (setq selection (ssget)))
               (setq fresh (MC:--m13-build approved selection records schema pairs MC:--ui-options))
               (if (MC:--m13-safe-p fresh)
                 (setq MC:--ui-plan fresh MC:--ui-state (MC:--m13-new fresh MC:--ui-options))
                 (setq MC:--ui-error (vl-princ-to-string (MC:--ref-val fresh 'errors)))))))
          ((member code '(3 4 8))
           (setq MC:--ui-state (MC:--m13-transition MC:--ui-state MC:--ui-plan MC:--ui-options
                                  (cond ((= code 3) "accept") ((= code 4) "skip") (T "all")) MC:--ui-index)))
          ((= code 5) (setq MC:--ui-index (max 0 (1- MC:--ui-index))))
          ((= code 6) (setq MC:--ui-index (max 0 (min (1+ MC:--ui-index) (1- (length (MC:--ref-val MC:--ui-plan 'preview)))))))
          ((= code 7)
           ;; Re-read through M11/M12 before issuing a receipt, never through writers.
           (setq fresh (MC:--m13-build approved selection records schema pairs MC:--ui-options)
                 MC:--ui-state (MC:--m13-transition MC:--ui-state fresh MC:--ui-options "finish" 0))
           (if (member (MC:--ref-val MC:--ui-state 'status) '("reviewed" "empty"))
             (setq result MC:--ui-state running nil)
             (if (equal (MC:--ref-val MC:--ui-state 'status) "invalidated")
               (setq MC:--ui-plan nil MC:--ui-error "Plan changed. Build a new preview."))))
          (T (setq MC:--ui-error "unexpected_dialog_result" running nil))))))
  (if result result (MC:--m13-result "error" nil MC:--ui-options nil MC:--ui-error)))

(defun MC:review-conversion (approved records schema pairs / id result cleanup path)
  (if (not (MC:--binary-ready-p MC:*session*))
    (MC:--m13-result "blocked" nil nil nil "synthetic_session_required")
    (progn
      (setq path (MC:--ref-val (MC:--ref-val MC:*session* 'paths) 'dcl)
            id (vl-catch-all-apply 'load_dialog (list path)))
      (if (or (vl-catch-all-error-p id) (not (eq (type id) 'INT)) (< id 0))
        (MC:--m13-result "error" nil nil nil "dcl_load_failed")
        (progn
          (setq result (vl-catch-all-apply 'MC:--m13-loop (list id approved records schema pairs))
                cleanup (vl-catch-all-apply 'unload_dialog (list id)))
          (cond ((vl-catch-all-error-p cleanup) (MC:--m13-result "error" nil nil nil "dcl_cleanup_failed"))
                ((vl-catch-all-error-p result)
                 (MC:--m13-result "error" nil nil nil (MC:--exception-message "M13 review" result)))
                (T result)))))))


;;; Validity means an exact synthetic review receipt, never operational permission.
(defun MC:review-valid-p (receipt plan options / checked)
  (if (and (MC:--session-alist-p receipt) (equal (MC:--ref-val receipt 'status) "reviewed"))
    (progn
      (setq checked (vl-catch-all-apply 'MC:--m13-transition
                      (list (MC:--assoc-set receipt 'status "reviewing") plan options "finish" 0)))
      (if (and (not (vl-catch-all-error-p checked)) (equal checked receipt)) T))))

(defun MC:--m13-wrap (lines / line result)
  (foreach line lines
    (while (> (strlen line) 96)
      (setq result (cons (substr line 1 96) result) line (strcat "  " (substr line 97))))
    (setq result (cons line result)))
  (reverse result))


;;; Fictional in-memory integration only. Never used as the GUI's data source.
(defun MC:--m13-test-plan (direction / us id cols schema source target records rules opts scan)
  (setq us (if (member direction '("EN_TO_ASME" "ASME_TO_EN")) "ASME" "ASTM") id (MC:--lower us)
        cols '(("column_mode" "index") ("designation" "1") ("cross_ref" "2"))
        schema (list '(status . "ok")
          (cons 'sections
            (list '((name . "meta") (kv ("data_class" "synthetic") ("status" "test_only")))
                  '((name . "reference_set:en") (kv ("enabled" "on") ("side" "EN") ("material_class" "carbon")))
                  (list (cons 'name (strcat "reference_set:" id))
                        (cons 'kv (list '("enabled" "on") (list "side" us) '("material_class" "carbon"))))
                  (list '(name . "columns:en") (cons 'kv cols))
                  (list (cons 'name (strcat "columns:" id)) (cons 'kv cols))
                  '((name . "manual_pairing") (kv ("enabled" "on") ("allow_free_text_override" "off") ("conflict_policy" "flag")))
                  (list '(name . "join:test")
                    (cons 'kv (list '("order" "1") '("enabled" "on") '("strategy" "explicit_cross_reference")
                                    '("from_set" "en") '("from_field" "cross_ref") (list "to_set" id)
                                    '("to_field" "designation") '("require_unique" "on")
                                    '("material_class_must_match" "on") '("allow_manual_fallback" "on")))))))
        source '((raw_designation . "TEST-E") (raw_material_observations "TEST-E") (verified . T)
                 (source_set_id . "en") (side . "EN") (material_class . "carbon")
                 (component_path "TEST-PARENT" "TEST-CHILD") (parent_component . "TEST-PARENT") (child_component . "TEST-CHILD")
                 (field_observations ("cross_ref" ((raw_fragments "TEST-US")))))
        target (list '(raw_designation . "TEST-US") '(raw_material_observations "TEST-US") '(verified . T)
                     (cons 'source_set_id id) (cons 'side us) '(material_class . "carbon"))
        records (list source target)
        rules '((sections ((name . "rule:test") (kv ("enabled" "on") ("priority" "1") ("source" "layer")
                                                  ("match_type" "exact") ("pattern" "TEST-PLATE") ("category" "PLATES")))))
        opts '(("uppercase" . T) ("trim" . T) ("collapse_whitespace" . T) ("unify_separators" . T)
               ("fullwidth_to_ascii" . T) ("boundary_aware" . T) ("longest_match_first" . T) ("require_unique_counterpart" . T))
        scan (list '(status . "ok") '(document "TEST-DOCUMENT" "TEST-TOKEN") '(scope . "ENTIRE_DRAWING")
                   (list 'observations
                     (list '(entity_type . "TEXT") '(handle . "TEST-1") '(layout . "Model") '(layer . "TEST-PLATE")
                           '(document "TEST-DOCUMENT" "TEST-TOKEN")
                           (cons 'raw_text (if (member direction '("ASTM_TO_EN" "ASME_TO_EN")) "TEST-US" "TEST-E"))))))
  (MC:--m12-plan scan records schema nil rules opts direction "ALL" "ALL"))

(defun MC:review-self-test (/ cases direction plan options state accepted finished changed blocked row decision result gate original)
  (setq options '(("direction" . "EN_TO_ASTM") ("material" . "ALL") ("component" . "ALL")
                  ("scope" . "ENTIRE_DRAWING") ("mode" . "REVIEW_ALL")))
  (foreach direction '("EN_TO_ASTM" "ASTM_TO_EN" "EN_TO_ASME" "ASME_TO_EN")
    (setq plan (MC:--m13-test-plan direction) options (MC:--assoc-set options "direction" direction)
          state (MC:--m13-new plan options)
          accepted (MC:--m13-transition state plan options "accept" 0)
          finished (MC:--m13-transition accepted plan options "finish" 0))
    (setq cases (cons (list direction (and (MC:review-valid-p finished plan options)
                                         (MC:--ref-val finished 'synthetic_review_approved))) cases)))
  (setq plan (MC:--m13-test-plan "EN_TO_ASTM") options (MC:--assoc-set options "direction" "EN_TO_ASTM")
        state (MC:--m13-new plan options) original (vl-prin1-to-string (list plan options state))
        accepted (MC:--m13-transition state plan options "accept" 0)
        finished (MC:--m13-transition accepted plan options "finish" 0)
        row (car (MC:--ref-val plan 'preview)))
  (setq cases (cons (list "INVALID_OPTION" (not (MC:--m13-options-p (MC:--assoc-set options "direction" "BAD")))) cases))
  (foreach direction '("STAINLESS" "CARBON" "ALL")
    (setq cases (cons (list (strcat "MATERIAL_" direction) (MC:--m13-options-p (MC:--assoc-set options "material" direction))) cases)))
  (foreach direction '("PLATES" "FLANGES" "FASTENERS" "PIPES_BARS" "FITTINGS" "ALL")
    (setq cases (cons (list (strcat "COMPONENT_" direction) (MC:--m13-options-p (MC:--assoc-set options "component" direction))) cases)))
  (setq cases (cons (list "DETAIL_RAW_AND_CONTEXT"
    (and (member "Original: \"TEST-E\"" (MC:--m13-detail row))
         (member "Proposed: \"TEST-US\"" (MC:--m13-detail row))
         (member "Parent: \"TEST-PARENT\"" (MC:--m13-detail row))
         (member "Match: \"AUTO\"" (MC:--m13-detail row)))) cases))
  (setq result (MC:--m13-transition state plan options "skip" 0)
        result (MC:--m13-transition result plan options "finish" 0))
  (setq cases (cons (list "SKIP" (and (equal (MC:--ref-val result 'status) "reviewed")
                                    (null (MC:--ref-val result 'synthetic_review_approved)))) cases))
  (setq result (MC:--m13-transition accepted plan options "cancel" 0))
  (setq cases (cons (list "CANCEL_CLEARS" (and (equal (MC:--ref-val result 'status) "cancelled")
                    (null (MC:--ref-val result 'accepted_indices)) (null (MC:--ref-val result 'decisions)))) cases))
  (setq changed (MC:--assoc-set plan 'preview (list (MC:--assoc-set row 'proposed_text "TEST-TAMPERED")))
        result (MC:--m13-transition accepted changed options "finish" 0))
  (setq cases (cons (list "MODIFIED_PLAN" (and (equal (MC:--ref-val result 'status) "invalidated")
                                             (not (MC:review-valid-p finished changed options)))) cases))
  (setq result (MC:--m13-transition accepted plan (MC:--assoc-set options "scope" "SELECTED_OBJECTS") "finish" 0))
  (setq cases (cons (list "OPTIONS_INVALIDATE" (equal (MC:--ref-val result 'status) "invalidated")) cases))
  (setq changed (MC:--assoc-set plan 'document '("OTHER" "TOKEN"))
        result (MC:--m13-transition accepted changed options "finish" 0))
  (setq cases (cons (list "STALE_DOCUMENT" (equal (MC:--ref-val result 'status) "invalidated")) cases))
  (setq blocked (MC:--assoc-set plan 'preview (list (MC:--assoc-set row 'eligibility "blocked")))
        result (MC:--m13-transition (MC:--m13-new blocked options) blocked options "accept" 0))
  (setq cases (cons (list "BLOCKED_REJECTED" (equal (MC:--ref-val result 'errors) '("proposal_not_eligible"))) cases))
  (setq result (MC:--m13-transition state plan options "accept" 9))
  (setq cases (cons (list "INVALID_INDEX" (equal (MC:--ref-val result 'errors) '("proposal_not_eligible"))) cases))
  (setq result (MC:--m13-transition state plan options "all" 0)
        result (MC:--m13-transition result plan options "finish" 0))
  (setq cases (cons (list "ALL_ELIGIBLE" (MC:review-valid-p result plan options)) cases))
  (setq changed (MC:--assoc-set options "mode" "REVIEW_INDIVIDUALLY")
        result (MC:--m13-transition (MC:--m13-new plan changed) plan changed "all" 0))
  (setq cases (cons (list "INDIVIDUAL_NO_BULK" (equal (MC:--ref-val result 'errors) '("invalid_review_action"))) cases))
  (setq changed (MC:--assoc-set plan 'preview nil)
        result (MC:--m13-transition (MC:--m13-new changed options) changed options "finish" 0))
  (setq cases (cons (list "EMPTY" (and (equal (MC:--ref-val result 'status) "empty")
                                      (null (MC:--ref-val result 'synthetic_review_approved)))) cases))
  (setq result (MC:--m13-transition state plan options "finish" 0))
  (setq cases (cons (list "PENDING_NOT_APPROVED" (null (MC:--ref-val result 'synthetic_review_approved))) cases))
  (setq cases (cons (list "INVALID_FILTERS"
    (and (not (MC:--m13-options-p (MC:--assoc-set options "material" "UNKNOWN")))
         (not (MC:--m13-options-p (MC:--assoc-set options "component" "UNCLASSIFIED"))))) cases))
  (setq cases (cons (list "MALFORMED_OPTIONS" (not (MC:--m13-options-p 'bad))) cases))
  (setq cases (cons (list "TABLE_NEVER_ACCEPTED"
    (not (MC:--m13-eligible-p (MC:--assoc-set row 'observation
             (MC:--assoc-set (MC:--ref-val row 'observation) 'entity_type "TABLE"))))) cases))
  (setq changed (car (MC:--ref-val row 'occurrences)))
  (setq changed (MC:--assoc-set changed 'matching (MC:--assoc-set (MC:--ref-val changed 'matching) 'status "AMBIGUOUS")))
  (setq cases (cons (list "AMBIGUOUS_NEVER_ACCEPTED"
    (not (MC:--m13-eligible-p (MC:--assoc-set row 'occurrences (list changed))))) cases))
  (setq result (MC:--m13-transition (MC:--m13-new blocked options) blocked options "all" 0)
        result (MC:--m13-transition result blocked options "finish" 0))
  (setq cases (cons (list "ALL_BLOCKED_SKIPPED" (and (equal (MC:--ref-val result 'decisions) '("skip"))
                    (null (MC:--ref-val result 'synthetic_review_approved)))) cases))
  (setq cases (cons (list "TAMPERED_RECEIPT_REJECTED"
    (not (MC:review-valid-p (MC:--assoc-set finished 'decisions '("skip")) plan options))) cases))
  (setq cases (cons (list "INPUT_PRESERVED" (equal original (vl-prin1-to-string (list plan options state)))) cases))
  (foreach gate '(confidential_production_authorized integrity_verified reference_processing_allowed
                  reference_data_ready conversion_ready execution_authorized)
    (setq cases (cons (list (strcat "GATE_" (vl-princ-to-string gate)) (equal (assoc gate finished) (cons gate nil))) cases)))
  (mapcar '(lambda (x) (list (car x) (if (cadr x) 'PASS 'FAIL))) (reverse cases)))


(defun MC:objectdbx-self-test ( / item result cases failures)
  (foreach item (MC:--dbx-files)
    (setq result (MC:objectdbx-synthetic-open (car item)))
    (setq cases (cons (cons (cons 'file (car item)) result) cases))
    (if (not (equal (cdr (assoc 'status result)) "ok"))
      (setq failures (cons (strcat (car item) ": " (cdr (assoc 'status result))) failures))))
  (cons (cons 'tests (reverse cases))
        (MC:--assoc-set (MC:--dbx-result (if failures "failed" "ok") nil)
                        'errors (reverse failures)))
)

;;; ---------------------------------------------------------------------------
;;; SECTION 3E - Contract B standard-user synthetic workspace validation
;;; ---------------------------------------------------------------------------
;;; Synthetic-test-only path policy using documented Visual LISP COM calls to
;;; Scripting.FileSystemObject. No registry, shell, DLL, network or elevation.
;;; SUCCESS IS NOT PROOF OF PHYSICAL LOCALITY. Known residual limitations:
;;; SUBST drives appear as fixed drives; reparse tag/target cannot be read;
;;; resolution may occur before inspection; TOCTOU cannot be eliminated.

(defun MC:--workspace-vla-p (obj)
  (and obj (not (vl-catch-all-error-p obj)) (eq (type obj) 'VLA-OBJECT))
)

(defun MC:--workspace-com-ok-p (obj)
  (and obj (not (vl-catch-all-error-p obj)))
)

(defun MC:--workspace-release (objs / o)
  (foreach o objs
    (if (MC:--workspace-vla-p o)
      (vl-catch-all-apply 'vlax-release-object (list o))))
  T
)

;;; Lexical validation BEFORE any normalization. Rejects relative/drive-relative
;;; paths, UNC/device paths, traversal/dot segments, ADS, wildcards, invalid
;;; characters and reserved names. Returns the single validated canonical
;;; representation (lowercase, normalized separators) or nil.
(defun MC:--workspace-lexical-check (path / c tail)
  (if (and (MC:--str-p path)
           (>= (strlen path) 4)
           (= (substr path 2 1) ":")
           (or (= (substr path 3 1) "\\") (= (substr path 3 1) "/")))
    (progn
      (setq c (ascii (MC:--lower (substr path 1 1))))
      (if (and (>= c 97) (<= c 122))
        (progn
          (setq tail (substr path 4))
          (if (or (= (substr tail (strlen tail)) "\\")
                  (= (substr tail (strlen tail)) "/"))
            (setq tail (substr tail 1 (1- (strlen tail)))))
          (if (and (> (strlen tail) 0) (MC:--relfile-ok-p tail nil))
            (MC:--path-norm path)
            nil))
        nil))
    nil)
)

;;; Lexical project root from the explicit loading contract only (no probes).
(defun MC:--explicit-root-lexical ( / lp pr)
  (setq lp *MC:load-path*)
  (setq pr *MC:project-root*)
  (cond
    ((and (MC:--str-p lp) (/= (MC:--trim lp) ""))
     (if (MC:--workspace-lexical-check lp)
       (vl-filename-directory lp)
       nil))
    ((and (MC:--str-p pr) (/= (MC:--trim pr) ""))
     (if (MC:--workspace-lexical-check pr)
       (MC:--trim pr)
       nil))
    (T nil))
)

;;; FSO DriveType must be exactly 2 (Fixed). Any error rejects.
(defun MC:--workspace-drive-check (path / fso drv dt res c lc)
  (setq res nil)
  (if (and (MC:--str-p path)
           (>= (strlen path) 3)
           (= (substr path 2 1) ":"))
    (progn
      (setq c (ascii (MC:--lower (substr path 1 1))))
      (if (and (>= c 97) (<= c 122))
        (progn
          (setq lc (vl-catch-all-apply 'vl-load-com nil))
          (if (not (vl-catch-all-error-p lc))
            (progn
              (setq fso (vl-catch-all-apply 'vlax-create-object (list "Scripting.FileSystemObject")))
              (if (MC:--workspace-vla-p fso)
                (progn
                  (setq drv (vl-catch-all-apply 'vlax-invoke-method (list fso 'GetDrive (substr path 1 2))))
                  (if (MC:--workspace-vla-p drv)
                    (progn
                      (setq dt (vl-catch-all-apply 'vlax-get-property (list drv 'DriveType)))
                      (if (and (MC:--workspace-com-ok-p dt) (eq (type dt) 'INT) (eq dt 2))
                        (setq res T)))
                    nil))
                nil)
              (MC:--workspace-release (list drv fso)))))))
    nil)
  res
)

;;; Top-down inspection of drive root and every ancestor directory;
;;; Alias/reparse bit 1024 is rejected. Stops immediately on failure.
(defun MC:--workspace-ancestor-check (path / fso segs cur s f attr ok objs norm prefixes lc)
  (setq ok nil)
  (setq norm (MC:--path-norm path))
  (if norm
    (progn
      (setq lc (vl-catch-all-apply 'vl-load-com nil))
      (if (not (vl-catch-all-error-p lc))
        (progn
          (setq fso (vl-catch-all-apply 'vlax-create-object (list "Scripting.FileSystemObject")))
          (if (MC:--workspace-vla-p fso)
            (progn
              (setq ok T)
              (setq segs (MC:--split (substr norm 4) "\\"))
              (setq segs (reverse (cdr (reverse segs))))
              (setq cur (strcat (substr norm 1 2) "\\"))
              (setq prefixes (list cur))
              (foreach s segs
                (setq cur (strcat cur s "\\"))
                (setq prefixes (cons cur prefixes)))
              (setq prefixes (reverse prefixes))
              (foreach cur prefixes
                (if ok
                  (progn
                    (setq f (vl-catch-all-apply 'vlax-invoke-method (list fso 'GetFolder cur)))
                    (if (not (MC:--workspace-vla-p f))
                      (setq ok nil)
                      (progn
                        (setq objs (cons f objs))
                        (setq attr (vl-catch-all-apply 'vlax-get-property (list f 'Attributes)))
                        (if (or (not (MC:--workspace-com-ok-p attr))
                                (not (eq (type attr) 'INT))
                                (< attr 0))
                          (setq ok nil)
                          (if (/= 0 (logand attr 1024)) (setq ok nil))))))))))
          (MC:--workspace-release objs)
          (MC:--workspace-release (list fso))))))
  (if ok T nil)
)

;;; Exact canonical validation-fixture filenames (only these five allowed).
(defun MC:--synthetic-config-filename (name)
  (if (member name '("runtime_settings.txt"
                     "reference_schema.txt"
                     "manual_pairs.txt"
                     "component_rules.txt"
                     "reference_manifest.txt"))
    name
    nil)
)

(defun MC:--workspace-purpose-check (sess path purpose / root norm name fixroot)
  (setq root (MC:--path-norm (cdr (assoc 'synthetic_data (cdr (assoc 'paths sess))))))
  (setq fixroot (if root (strcat root "\\validation_fixtures") nil))
  (setq norm (MC:--path-norm path))
  (if (and norm root)
    (cond
      ((eq purpose 'workspace-root) (equal norm root))
      ((eq purpose 'reference-dir)
       (equal norm (strcat root "\\synthetic_reference_dwgs")))
      ((eq purpose 'validation-dir)
       (equal norm fixroot))
      ((member purpose '(dbx-meta dbx-size dbx-missing))
       (and (equal sess MC:*session*) (MC:--binary-ready-p sess)
            (equal root (MC:--path-norm (MC:--path-join (cdr (assoc 'root sess)) "Tests\\Synthetic_Data")))
            (equal path norm)
            (if (eq purpose 'dbx-meta)
              (or (equal norm (strcat root "\\synthetic_reference_schema.txt"))
                  (equal norm (strcat root "\\synthetic_reference_manifest.txt")))
              (progn
                (setq fixroot (strcat root "\\synthetic_reference_dwgs\\"))
                (and (> (strlen norm) (strlen fixroot))
                     (equal (substr norm 1 (strlen fixroot)) fixroot)
                     (member (substr norm (1+ (strlen fixroot)))
                             (mapcar '(lambda (row) (MC:--lower (car row))) (MC:--dbx-files))))))))
      ((eq purpose 'binary-size)
       (setq fixroot (strcat root "\\integrity_fixtures\\"))
       (and (equal sess MC:*session*) (MC:--binary-ready-p sess)
            (equal path norm) (> (strlen norm) (strlen fixroot))
            (equal (substr norm 1 (strlen fixroot)) fixroot)
            (assoc (substr norm (1+ (strlen fixroot))) (MC:--binary-fixtures))
            T))
      ((eq purpose 'config)
       (progn
         (setq name (vl-string-subst "" (strcat fixroot "\\") norm))
         (if (and (> (strlen norm) (+ (strlen fixroot) 1))
                  (equal (substr norm 1 (+ (strlen fixroot) 1)) (strcat fixroot "\\"))
                  (not (vl-string-search "\\" name 0))
                  (member name '("runtime_settings.txt"
                                 "reference_schema.txt"
                                 "manual_pairs.txt"
                                 "component_rules.txt"
                                 "reference_manifest.txt")))
           T nil)))
      (T nil))
    nil)
)

;;; Binary-size and dbx-size return the checked file size (zero is truthy), or nil.
;;; All existing purposes retain their boolean contract.
(defun MC:--workspace-path-check (sess path purpose / norm tail fso obj attr ok objs lc)
  (setq ok nil)
  (setq norm (MC:--workspace-lexical-check path))
  (if (and norm (MC:--workspace-purpose-check sess path purpose))
    (progn
      (setq tail (substr norm 4))
      (if (and (or (= tail "") (MC:--relfile-ok-p tail nil))
               (MC:--workspace-drive-check norm)
               (MC:--workspace-ancestor-check norm))
        (progn
          (setq lc (vl-catch-all-apply 'vl-load-com nil))
          (if (not (vl-catch-all-error-p lc))
            (progn
              (setq fso (vl-catch-all-apply 'vlax-create-object (list "Scripting.FileSystemObject")))
              (if (MC:--workspace-vla-p fso)
                (progn
                  (cond
                    ((eq purpose 'dbx-missing)
                     (setq attr (vl-catch-all-apply 'vlax-invoke-method (list fso 'FileExists norm)))
                     (if (eq (type attr) 'VARIANT)
                       (setq attr (vl-catch-all-apply 'vlax-variant-value (list attr))))
                     (setq ok (equal attr :vlax-false)))
                    ((member purpose '(config binary-size dbx-meta dbx-size))
                     (setq obj (vl-catch-all-apply 'vlax-invoke-method (list fso 'GetFile norm))))
                    (T (setq obj (vl-catch-all-apply 'vlax-invoke-method (list fso 'GetFolder norm)))))
                  (if (MC:--workspace-vla-p obj)
                    (progn
                      (setq objs (cons obj objs))
                      (setq attr (vl-catch-all-apply 'vlax-get-property (list obj 'Attributes)))
                      (if (and (MC:--workspace-com-ok-p attr)
                               (eq (type attr) 'INT)
                               (>= attr 0)
                               (= 0 (logand attr 1024)))
                        (if (member purpose '(binary-size dbx-size))
                          (progn
                            (setq attr (vl-catch-all-apply 'vlax-get-property (list obj 'Size)))
                            (if (eq (type attr) 'VARIANT)
                              (setq attr (vl-catch-all-apply 'vlax-variant-value (list attr))))
                            (if (and (numberp attr) (>= attr 0)
                                     (or (> attr 4096) (= attr (fix attr))))
                              (setq ok attr)))
                          (setq ok T)))))
                  (MC:--workspace-release objs)
                  (MC:--workspace-release (list fso))))))))))
  ok
)

;;; Fresh blocked SYNTHETIC_TEST session (no configuration, no authorization).
(defun MC:--synthetic-blocked-session ( / s)
  (setq s (MC:--new-session))
  (setq s (MC:--assoc-set s 'status "error"))
  (setq s (MC:--assoc-set s 'session_mode "SYNTHETIC_TEST"))
  (setq s (MC:--assoc-set s 'init_outcome "blocked"))
  (setq s (MC:--assoc-set s 'init_reason nil))
  (setq s (MC:--assoc-set s 'config nil))
  (setq s (MC:--assoc-set s 'path_policy
    (list (cons 'mode "SYNTHETIC_TEST")
          (cons 'policy "CONTRACT_B_STANDARD_USER")
          (cons 'workspace_status "denied")
          (cons 'reason "initialization not completed")
          (cons 'physical_locality_verified nil)
          (cons 'confidential_production_authorized nil))))
  s
)

;;; Isolated synthetic configuration access gate. Candidate reads are allowed
;;; only while init_outcome is "initializing" (restricted to the five exact
;;; Validation_Fixtures files) or after successful init ("ok").
(defun MC:--synthetic-config-access-p (sess path / pol)
  (if (and sess
           (equal (cdr (assoc 'session_mode sess)) "SYNTHETIC_TEST")
           (setq pol (cdr (assoc 'path_policy sess)))
           (equal (cdr (assoc 'policy pol)) "CONTRACT_B_STANDARD_USER")
           (equal (cdr (assoc 'workspace_status pol)) "validated")
           (member (cdr (assoc 'init_outcome sess)) '("initializing" "ok"))
           (member (cdr (assoc 'status sess)) '("synthetic_workspace_ready" "ok"))
           (MC:--workspace-purpose-check sess path 'config)
           (MC:--workspace-path-check sess path 'config))
    T nil)
)

;;; True only in explicitly selected SYNTHETIC_TEST mode with validated
;;; Contract B policy, completed initialization and a valid purpose path.
(defun MC:--workspace-authorized-p (sess path purpose / pol)
  (if (and sess
           (equal (cdr (assoc 'session_mode sess)) "SYNTHETIC_TEST")
           (setq pol (cdr (assoc 'path_policy sess)))
           (equal (cdr (assoc 'policy pol)) "CONTRACT_B_STANDARD_USER")
           (equal (cdr (assoc 'workspace_status pol)) "validated")
           (equal (cdr (assoc 'init_outcome sess)) "ok")
           (member (cdr (assoc 'status sess)) '("synthetic_workspace_ready" "ok")))
    (MC:--workspace-path-check sess path purpose)
    nil)
)

(defun MC:--path-policy-default ()
  (list (cons 'mode "PRODUCTION")
        (cons 'policy "E9_HKLM_EXACT_PATH")
        (cons 'workspace_status "not_applicable")
        (cons 'reason nil)
        (cons 'physical_locality_verified nil)
        (cons 'confidential_production_authorized nil))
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
    (cons 'session_mode "PRODUCTION")
    (cons 'init_outcome "not_applicable")
    (cons 'init_reason nil)
    (cons 'synthetic_provenance nil)
    (cons 'path_policy (MC:--path-policy-default))
    (cons 'validation (MC:--validation-state "not_run"))
    (cons 'integrity (MC:--integrity-not-run))
    (cons 'reference_data_ready nil)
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

(defun MC:--load-raw-config ( / paths cfg synth fname cpath)
  (setq paths (cdr (assoc 'paths MC:*session*)))
  (setq synth (and MC:*session* (equal (cdr (assoc 'session_mode MC:*session*)) "SYNTHETIC_TEST")))
  (foreach spec (MC:--config-file-specs)
    (if synth
      (progn
        (setq fname (MC:--synthetic-config-filename (cadr spec)))
        (setq cpath (if fname
                      (MC:--path-join (strcat (cdr (assoc 'synthetic_data paths)) "Validation_Fixtures") fname)
                      nil))
        (if (not cpath)
          (setq cfg (list (cons 'path cpath)
                          (cons 'status "error")
                          (cons 'errors (list "Contract B: synthetic configuration filename not authorized"))
                          (cons 'warnings nil)
                          (cons 'sections nil)))
          (setq cfg (MC:--parse-config-file-synthetic cpath (caddr spec) (cadddr spec) (car (cddddr spec)) MC:*session*))))
      (setq cfg (MC:--parse-config-file
                  (MC:--path-join (cdr (assoc 'database paths)) (cadr spec))
                  (caddr spec)
                  (cadddr spec)
                  (car (cddddr spec)))))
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

;;; Load the five canonical Validation_Fixtures configs into a candidate
;;; synthetic session using the authorized synthetic parser route only.
(defun MC:--load-synthetic-raw (sess / paths cfg cpath spec out)
  (setq paths (cdr (assoc 'paths sess)))
  (setq out sess)
  (foreach spec (MC:--config-file-specs)
    (setq cpath (MC:--path-join (strcat (cdr (assoc 'synthetic_data paths)) "Validation_Fixtures") (cadr spec)))
    (setq cfg (MC:--parse-config-file-synthetic cpath (caddr spec) (cadddr spec) (car (cddddr spec)) out))
    (setq out (MC:--assoc-set out 'config
                (cons (cons (car spec) cfg) (cdr (assoc 'config out))))))
  out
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

;;; Require a nonempty, proper association list with unique symbol keys.
;;; Check the spine before using assoc on supplied session/config data.
(defun MC:--session-alist-p (items / ok item keys)
  (setq ok (not (atom items)))
  (while (and ok items)
    (setq ok (and (not (atom items))
                  (not (atom (setq item (car items))))
                  (eq (type (car item)) 'SYM)
                  (not (member (car item) keys))))
    (if ok (setq keys (cons (car item) keys) items (cdr items))))
  ok
)

;;; Check proper list spines before length, foreach or positional access.
(defun MC:--proper-list-p (v)
  (while (not (atom v)) (setq v (cdr v)))
  (null v)
)

(defun MC:--string-list-p (v / item ok)
  (setq ok (MC:--proper-list-p v))
  (if ok (foreach item v (if (not (MC:--str-p item)) (setq ok nil))))
  ok
)

(defun MC:--source-line-p (v)
  (and (eq (type v) 'INT) (> v 0))
)

(defun MC:--raw-section-ok-p (sec spec / name kv records count item seen ok)
  (setq ok (and (MC:--session-alist-p sec)
                (MC:--str-p (setq name (cdr (assoc 'name sec))))
                (/= name "") (= name (MC:--lower name))
                (MC:--source-line-p (cdr (assoc 'line sec)))
                (assoc 'kv sec) (assoc 'records sec)
                (MC:--proper-list-p (setq kv (cdr (assoc 'kv sec))))
                (MC:--proper-list-p (setq records (cdr (assoc 'records sec))))))
  (if ok
    (progn
      (setq count (cdr (assoc name (nth 4 spec))))
      (if (if count kv records) (setq ok nil))
      (foreach item kv
        (setq ok (and ok (MC:--proper-list-p item) (= (length item) 3)
                      (MC:--str-p (car item)) (MC:--key-name-valid-p (car item))
                      (not (member (car item) seen)) (MC:--str-p (cadr item))
                      (MC:--source-line-p (caddr item))))
        (if ok (setq seen (cons (car item) seen))))
      (foreach item records
        (setq ok (and ok (MC:--proper-list-p item) (= (length item) 2)
                      (MC:--string-list-p (car item)) (= (length (car item)) count)
                      (MC:--source-line-p (cadr item)))))))
  ok
)

(defun MC:--raw-payload-ok-p (entry spec / sections sec seen name ok)
  (setq ok (and (MC:--session-alist-p entry)
                (equal (cdr (assoc 'status entry)) "ok")
                (MC:--str-p (cdr (assoc 'path entry)))
                (assoc 'errors entry) (null (cdr (assoc 'errors entry)))
                (assoc 'warnings entry) (MC:--string-list-p (cdr (assoc 'warnings entry)))
                (assoc 'sections entry)
                (MC:--proper-list-p (setq sections (cdr (assoc 'sections entry))))))
  (if ok
    (foreach sec sections
      (setq ok (and ok (MC:--raw-section-ok-p sec spec)
                    (not (member (setq name (cdr (assoc 'name sec))) seen))))
      (if ok (setq seen (cons name seen)))))
  ok
)

;;; Inspect only supplied M02 entries. Never bootstrap or depend on M03.
(defun MC:--required-config-ok-p (sess / ok cfg spec)
  (setq ok (and (MC:--session-alist-p sess)
                (MC:--session-alist-p (setq cfg (cdr (assoc 'config sess))))))
  (foreach spec (MC:--config-file-specs)
    (if ok
      (setq ok (MC:--raw-payload-ok-p (cdr (assoc (car spec) cfg)) spec))))
  ok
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
  (if (and MC:*session* (equal (cdr (assoc 'session_mode MC:*session*)) "SYNTHETIC_TEST"))
    nil
    (progn
      (setq ov (getenv "MC_REFERENCE_OVERRIDE"))
      (if (and ov (eq (type ov) 'STR) (/= (MC:--trim ov) "")) (MC:--trim ov) nil)))
)

(defun MC:--validate-reference-folder (folder / f)
  (if (and MC:*session* (equal (cdr (assoc 'session_mode MC:*session*)) "SYNTHETIC_TEST"))
    (if (MC:--workspace-authorized-p MC:*session* folder 'reference-dir)
      (cons (MC:--dir-with-sep (MC:--trim folder)) nil)
      (cons nil "Reference folder is not an authorized Contract B synthetic workspace path."))
    (if (MC:--approved-path-p folder)
      (progn
        (setq f (MC:--dir-with-sep (MC:--trim folder)))
        (if (MC:--dir-exists-p f)
          (cons f nil)
          (cons nil (strcat "reference folder is not an existing folder: " folder))))
      (cons nil "Reference folder is invalid or lacks local path approval.")))
)

(defun MC:--select-reference-folder (default / ov suggestion res input ovp rootn)
  (if (and MC:*session* (equal (cdr (assoc 'session_mode MC:*session*)) "SYNTHETIC_TEST"))
    (MC:--validate-reference-folder
      (strcat (cdr (assoc 'synthetic_data (cdr (assoc 'paths MC:*session*))))
              "Synthetic_Reference_DWGs\\"))
    (progn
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
  (setq input (vl-catch-all-apply 'getstring (list T (strcat "\nReference folder [default: " suggestion "] (Cancel): "))))
  (cond
    ((vl-catch-all-error-p input) (cons nil "reference folder selection interrupted"))
    ((null input) (MC:--validate-reference-folder suggestion))
    ((= (MC:--lower (MC:--trim input)) "cancel")
     (cons nil "reference folder selection cancelled"))
    ((= (MC:--trim input) "")
     (MC:--validate-reference-folder suggestion))
    (T
     ;; getstring can double typed backslashes. Decode that representation
     ;; only after a drive prefix; the resulting path still needs approval.
     (if (and (> (strlen input) 3) (= (substr input 2 3) ":\\\\"))
       (setq input (MC:--join-strings (MC:--split input "\\\\") "\\")))
     (MC:--validate-reference-folder input)))
  )
)
)

;;; Build an explicit initialization diagnostic for an unexpected exception.
;;; The operation name is retained so callers do not lose the failure boundary.
(defun MC:--exception-message (operation caught)
  (strcat operation ": "
          (if (vl-catch-all-error-p caught)
            (vl-catch-all-error-message caught)
            "unexpected exception"))
)

;;; Semantic exceptions are distinct from ordinary validation errors. Preserve
;;; M02 raw readiness while exposing an explicit failed semantic result.
(defun MC:--semantic-exception-result (message / res)
  (setq res (MC:--validation-state "error"))
  (setq res (MC:--assoc-set res 'm03_status "error"))
  (setq res (MC:--assoc-set res 'errors (list message)))
  (setq res (MC:--assoc-set res 'warnings nil))
  (setq res (MC:--assoc-set res 'note "unexpected exception during semantic validation; operational authorization remains denied"))
  res
)

;;; Return a structured failed session after an unexpected initialization
;;; exception. Raw M02 readiness is evaluated independently and is not cleared
;;; merely because a later operation failed. Authorization is always cleared.
(defun MC:--failed-initialization (sess operation caught / msg rawok pol)
  (setq msg (MC:--exception-message operation caught))
  (setq rawok (and (MC:--session-alist-p sess)
                   (MC:--required-config-ok-p sess)))
  (setq sess (MC:--assoc-set sess 'status (if rawok "ok" "error")))
  (setq sess (MC:--assoc-set sess 'init_outcome "failed"))
  (setq sess (MC:--assoc-set sess 'init_reason msg))
  (setq sess (MC:--assoc-set sess 'validation (MC:--semantic-exception-result msg)))
  (setq pol (cdr (assoc 'path_policy sess)))
  (if (null pol) (setq pol (MC:--path-policy-default)))
  (setq pol (MC:--assoc-set pol 'physical_locality_verified nil))
  (setq pol (MC:--assoc-set pol 'confidential_production_authorized nil))
  (if (equal (cdr (assoc 'session_mode sess)) "SYNTHETIC_TEST")
    (setq pol (MC:--assoc-set pol 'workspace_status "denied")))
  (setq sess (MC:--assoc-set sess 'path_policy pol))
  sess
)

(defun MC:--bootstrap ( / rres root msg res folder fails caught)
  (setq MC:*session* (MC:--new-session))
  (setq caught (vl-catch-all-apply 'MC:--discover-root nil))
  (if (vl-catch-all-error-p caught)
    (progn
      (setq MC:*session* (MC:--failed-initialization MC:*session* "M01 root discovery" caught))
      (MC:--log-event "error" "M01" (cdr (assoc 'init_reason MC:*session*)) nil))
    (progn
      (setq rres caught)
      (setq root (car rres))
      (setq msg (cdr rres))
      (if (null root)
        (progn
          (MC:--log-event "error" "M01"
            (if (and msg (/= msg "")) msg "Project root could not be resolved.") nil))
        (progn
          (setq caught (vl-catch-all-apply 'MC:--build-paths (list root)))
          (if (vl-catch-all-error-p caught)
            (progn
              (setq MC:*session* (MC:--failed-initialization MC:*session* "M01 path construction" caught))
              (MC:--log-event "error" "M01" (cdr (assoc 'init_reason MC:*session*)) nil))
            (progn
              (setq MC:*session* (MC:--assoc-set MC:*session* 'root root))
              (setq MC:*session* (MC:--assoc-set MC:*session* 'paths caught))
              (MC:--log-event "info" "M01" (strcat "Project root resolved: " root) nil)
              (setq caught (vl-catch-all-apply 'MC:--select-reference-folder
                              (list (cdr (assoc 'reference_folder_default (cdr (assoc 'paths MC:*session*)))))))
              (if (vl-catch-all-error-p caught)
                (progn
                  (setq MC:*session* (MC:--failed-initialization MC:*session* "M01 reference-folder selection" caught))
                  (MC:--log-event "error" "M01" (cdr (assoc 'init_reason MC:*session*)) nil))
                (progn
                  (setq res caught)
                  (if (null (car res))
                    (progn
                      ;; Cancellation remains a normal, non-exceptional result.
                      (MC:--log-event "error" "M01" (cdr res) nil))
                    (progn
                      (setq folder (car res))
                      (setq MC:*session* (MC:--assoc-set MC:*session* 'reference_folder folder))
                      (MC:--log-event "info" "M01" (strcat "Reference folder selected: " folder) nil)
                      (setq caught (vl-catch-all-apply 'MC:--load-raw-config nil))
                      (if (vl-catch-all-error-p caught)
                        (progn
                          (setq MC:*session* (MC:--failed-initialization MC:*session* "M02 raw configuration loading" caught))
                          (MC:--log-event "error" "M02" (cdr (assoc 'init_reason MC:*session*)) nil))
                        (progn
                          (setq fails (MC:--required-config-failures MC:*session*))
                          (if (and (null fails) (not (MC:--required-config-ok-p MC:*session*)))
                            (setq fails (list "Malformed M02 configuration payload.")))
                          (if fails
                            (progn
                              (MC:--log-event "error" "M01"
                                (strcat "Required configuration invalid: " (MC:--join-strings fails "; ")) nil)
                              (setq MC:*session* (MC:--assoc-set MC:*session* 'status "error")))
                            (progn
                              ;; Raw readiness is independent of semantic validation.
                              (setq MC:*session* (MC:--assoc-set MC:*session* 'status "ok"))
                              (setq caught (vl-catch-all-apply 'MC:--validate-session-config (list MC:*session*)))
                              (if (vl-catch-all-error-p caught)
                                (progn
                                  (setq MC:*session* (MC:--failed-initialization MC:*session* "M03/M04 semantic validation" caught))
                                   (MC:--log-event "error" "M03" (cdr (assoc 'init_reason MC:*session*)) nil)))))))))))))))))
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
  (if (and (MC:--required-config-ok-p MC:*session*)
           (equal (cdr (assoc 'status MC:*session*)) "ok"))
    T nil)
)

;;; Session mode: PRODUCTION (default) or SYNTHETIC_TEST. Never persists
;;; across reset/reload and never authorizes confidential production access.
(defun MC:session-mode ()
  (if (null MC:*session*) (MC:--bootstrap))
  (cdr (assoc 'session_mode MC:*session*))
)

(defun MC:session-path-policy ()
  (if (null MC:*session*) (MC:--bootstrap))
  (cdr (assoc 'path_policy MC:*session*))
)

;;; Explicit user selection of SYNTHETIC_TEST mode via independent standard-user
;;; initialization (no MC:session / production bootstrap, no HKLM).
;;; Returns T on success, nil on failure/cancellation. Failure diagnostics are
;;; stored in the fresh blocked session's path_policy reason field.
(defun MC:enter-synthetic-test-mode (workspace / root cand wnorm refdir fixdir msg val rawok spec e r1 r2 caught)
  (setq MC:*session* (MC:--synthetic-blocked-session))
  (setq msg nil)
  (setq caught (vl-catch-all-apply 'MC:--explicit-root-lexical nil))
  (if (vl-catch-all-error-p caught)
    (setq msg (MC:--exception-message "M01 synthetic root discovery" caught))
    (setq root caught))
  (setq cand (MC:--new-session))
  (if (null root)
    (if msg msg
      (setq msg "Project root not set by explicit loading contract (*MC:load-path* or *MC:project-root*)"))
    (progn
      (setq caught (vl-catch-all-apply 'MC:--workspace-lexical-check (list workspace)))
      (if (vl-catch-all-error-p caught)
        (setq msg (MC:--exception-message "M01 synthetic workspace lexical check" caught))
        (setq wnorm caught))
      (if (null wnorm)
        (if msg msg
          (setq msg "Workspace path is lexically invalid: absolute drive path required; traversal, wildcards, ADS, device/reserved names rejected"))
        (progn
          (setq caught (vl-catch-all-apply 'MC:--dir-with-sep (list root)))
          (if (vl-catch-all-error-p caught)
            (setq msg (MC:--exception-message "M01 synthetic root path normalization" caught))
            (progn
              (setq cand (MC:--assoc-set cand 'root caught))
              (setq caught (vl-catch-all-apply 'MC:--build-paths (list caught)))
              (if (vl-catch-all-error-p caught)
                (setq msg (MC:--exception-message "M01 synthetic path construction" caught))
                (setq cand (MC:--assoc-set cand 'paths caught)))))
          (if (null msg)
            (progn
              (setq caught
                (vl-catch-all-apply 'MC:--path-norm
                  (list (cdr (assoc 'synthetic_data (cdr (assoc 'paths cand)))))))
              (if (vl-catch-all-error-p caught)
                (setq msg (MC:--exception-message "M01 synthetic workspace path normalization" caught))
                (if (not (equal wnorm caught))
                  (setq msg "Workspace must be the exact Tests\\Synthetic_Data folder of this project")
                  (progn
              (setq caught (vl-catch-all-apply 'MC:--workspace-path-check (list cand workspace 'workspace-root)))
              (if (vl-catch-all-error-p caught)
                (setq msg (MC:--exception-message "M01 Contract B workspace check" caught))
                (if (not caught)
                  (setq msg "Workspace failed Contract B validation: fixed drive required; reparse/alias entries and COM failures reject")
                  (progn
                    (setq refdir (strcat (cdr (assoc 'synthetic_data (cdr (assoc 'paths cand)))) "Synthetic_Reference_DWGs\\"))
                    (setq fixdir (strcat (cdr (assoc 'synthetic_data (cdr (assoc 'paths cand)))) "Validation_Fixtures\\"))
                    (setq caught (vl-catch-all-apply 'MC:--workspace-path-check (list cand refdir 'reference-dir)))
                    (if (vl-catch-all-error-p caught)
                      (setq msg (MC:--exception-message "M01 Contract B synthetic reference check" caught))
                      (if (not caught)
                        (setq msg "Synthetic reference folder or Validation_Fixtures directory failed Contract B validation")
                        (progn
                          (setq caught (vl-catch-all-apply 'MC:--workspace-path-check (list cand fixdir 'validation-dir)))
                          (if (vl-catch-all-error-p caught)
                            (setq msg (MC:--exception-message "M01 Contract B validation-fixture check" caught))
                            (if (not caught)
                              (setq msg "Synthetic reference folder or Validation_Fixtures directory failed Contract B validation"))))))))))))
          (if (null msg)
            (progn
                    (setq cand (MC:--assoc-set cand 'session_mode "SYNTHETIC_TEST"))
                    (setq cand (MC:--assoc-set cand 'path_policy
                      (list (cons 'mode "SYNTHETIC_TEST")
                            (cons 'policy "CONTRACT_B_STANDARD_USER")
                            (cons 'workspace_status "validated")
                            (cons 'reason nil)
                            (cons 'physical_locality_verified nil)
                            (cons 'confidential_production_authorized nil))))
                    (setq cand (MC:--assoc-set cand 'reference_folder refdir))
                    (setq cand (MC:--assoc-set cand 'status "synthetic_workspace_ready"))
                    (setq cand (MC:--assoc-set cand 'init_outcome "initializing"))
                    (setq r1 (vl-catch-all-apply 'MC:--load-synthetic-raw (list cand)))
                    (if (vl-catch-all-error-p r1)
                      (progn
                        (setq msg (strcat "Initialization error during fixture loading: " (vl-catch-all-error-message r1)))
                        (setq val nil)
                        (setq rawok nil))
                      (progn
                        (setq cand r1)
                        ;; Capture M02 readiness before semantic validation.
                        (setq rawok (MC:--required-config-ok-p cand))
                        (setq r2 (vl-catch-all-apply 'MC:--validate-configs (list cand)))
                        (if (vl-catch-all-error-p r2)
                          (progn
                            (setq msg (MC:--exception-message "M03/M04 synthetic semantic validation" r2))
                            (setq val (MC:--semantic-exception-result msg)))
                          (progn
                            (setq val r2)))))
                    (setq cand (MC:--assoc-set cand 'validation val))
                    (setq cand (MC:--assoc-set cand 'status (if rawok "ok" "error")))
                    (setq cand (MC:--assoc-set cand 'synthetic_provenance
                      (list (cons 'kind "VALIDATION_FIXTURES")
                            (cons 'workspace wnorm)
                            (cons 'fixtures (MC:--path-norm fixdir))
                            (cons 'production_authorization nil)
                            (cons 'raw_ok (if rawok T nil))
                            (cons 'semantic_ready (cdr (assoc 'semantic_ready val))))))
                    (if (and (null msg) (not (and rawok (equal (cdr (assoc 'status val)) "ok"))))
                      (setq msg (if (not rawok)
                                  "Synthetic validation fixtures failed M02 raw parsing"
                                  "Synthetic validation fixtures failed semantic validation")))))))))))
  (if (null msg)
    (progn
      (setq cand (MC:--assoc-set cand 'init_outcome "ok"))
      (setq cand (MC:--assoc-set cand 'init_reason nil))
      (setq MC:*session* cand)
      (foreach spec (MC:--config-file-specs)
        (setq val (cdr (assoc (car spec) (cdr (assoc 'config cand)))))
        (foreach e (cdr (assoc 'errors val))
          (MC:--log-event "error" "M02" (strcat (cadr spec) ": " e) (car spec)))
        (foreach e (cdr (assoc 'warnings val))
          (MC:--log-event "warning" "M02" (strcat (cadr spec) ": " e) (car spec))))
      T)
    (progn
      (setq cand (MC:--assoc-set cand 'status (if rawok "ok" "error")))
      (setq cand (MC:--assoc-set cand 'init_outcome "failed"))
      (setq cand (MC:--assoc-set cand 'init_reason msg))
      (setq cand (MC:--assoc-set cand 'session_mode "SYNTHETIC_TEST"))
      (setq cand (MC:--assoc-set cand 'path_policy
        (list (cons 'mode "SYNTHETIC_TEST")
              (cons 'policy "CONTRACT_B_STANDARD_USER")
              (cons 'workspace_status
                    (if (and (cdr (assoc 'path_policy cand))
                             (equal (cdr (assoc 'workspace_status (cdr (assoc 'path_policy cand)))) "validated"))
                      "validated"
                      "failed"))
              (cons 'reason msg)
              (cons 'physical_locality_verified nil)
              (cons 'confidential_production_authorized nil))))
      (setq MC:*session* cand)
      (foreach spec (MC:--config-file-specs)
        (setq val (cdr (assoc (car spec) (cdr (assoc 'config cand)))))
        (foreach e (cdr (assoc 'errors val))
          (MC:--log-event "error" "M02" (strcat (cadr spec) ": " e) (car spec)))
        (foreach e (cdr (assoc 'warnings val))
          (MC:--log-event "warning" "M02" (strcat (cadr spec) ": " e) (car spec))))
      nil))
)
;;; M03 semantic validation results and report (stored separately from M02).
(defun MC:validation-result ( / sess)
  (setq sess (MC:session))
  (if (MC:--required-config-ok-p sess)
    (cdr (assoc 'validation sess))
    (MC:--validation-state "not_run"))
)

;;; True only when M03 semantic validation passed (M03-only meaning).
(defun MC:semantic-config-valid-p ( / res)
  (setq res (MC:validation-result))
  (if res
    (if (equal (cdr (assoc 'm03_status res)) "ok") T nil)
    nil)
)

;;; Complete semantic readiness: valid raw prerequisites, M03 ok, M04 ok,
;;; consistency ok and no unresolved mandatory runtime preference.
(defun MC:semantic-ready-p ( / sess res)
  (setq sess (MC:session))
  (if (and (MC:--required-config-ok-p sess)
           (equal (cdr (assoc 'status sess)) "ok"))
    (progn
      (setq res (cdr (assoc 'validation sess)))
      (if (and res (equal (cdr (assoc 'status res)) "ok"))
        (if (cdr (assoc 'semantic_ready res)) T nil)
        nil))
    nil)
)

;;; Internal accessor: reads stored runtime result; never bootstraps.
;;; Returns nil unless raw prerequisites are valid and raw session status is
;;; ok, so stale/forced data is not exposed after reset or failed reload.
(defun MC:--settings-get (sess key / res m04 ent e val-ok)
  (setq val-ok (and (MC:--required-config-ok-p sess)
                    (equal (cdr (assoc 'status sess)) "ok")))
  (setq ent nil)
  (if val-ok
    (progn
      (setq res (cdr (assoc 'validation sess)))
      (setq m04 (if res (cdr (assoc 'm04 res)) nil))
      (if m04
        (foreach e (cdr (assoc 'settings m04))
          (if (equal (cdr (assoc 'key e)) key) (setq ent e))))))
  ent
)

;;; Public accessor for the runtime validation result (nil when not run or
;;; when raw prerequisites/status are not valid). Forced-safe and unresolved
;;; entries remain inspectable when raw readiness is valid.
(defun MC:settings-result ( / sess res)
  (setq sess (MC:session))
  (if (and (MC:--required-config-ok-p sess)
           (equal (cdr (assoc 'status sess)) "ok"))
    (progn
      (setq res (cdr (assoc 'validation sess)))
      (if res (cdr (assoc 'm04 res)) nil))
    nil)
)

;;; Public setting accessor by canonical "section/key" string.
;;; Returns the effective-setting entry alist or nil when missing/not run.
;;; source = configured | default | forced_safe | forced_canonical | unresolved
;;; status = ok | warning | error | unresolved; forced-safe is never proof of
;;; configuration validity and never operation authorization.
(defun MC:setting-get (key / sess)
  (setq sess (MC:session))
  (MC:--settings-get sess key)
)

;;; Stage 3.4: binary reference access, operational integrity verification and
;;; conversion remain unavailable and unauthorized, so conversion readiness is
;;; always nil.
(defun MC:conversion-ready-p ()
  nil
)

(defun MC:validation-report ( / res lines r m e v)
  (setq res (MC:validation-result))
  (setq lines nil)
  (if (or (null res) (equal (cdr (assoc 'status res)) "not_run"))
    (setq lines (list "Validation : not run (raw configuration prerequisites not satisfied)"))
    (progn
      (setq lines
        (list (strcat "Combined validation : " (cdr (assoc 'status res)))
              (strcat "M03 semantic validation : " (cdr (assoc 'm03_status res)))
              (strcat "M04 runtime validation : " (cdr (assoc 'm04_status res)))))
      (foreach m '(schema pairs rules manifest)
        (setq r (cdr (assoc m res)))
        (if r
          (progn
            (setq lines (cons (strcat "  " (vl-symbol-name m) " : " (cdr (assoc 'status r))
                                      " (errors " (itoa (length (cdr (assoc 'errors r))))
                                      ", warnings " (itoa (length (cdr (assoc 'warnings r)))) ")")
                              lines))
            (foreach e (cdr (assoc 'errors r))
              (setq lines (cons (strcat "    error: " e) lines)))
            (foreach e (cdr (assoc 'warnings r))
              (setq lines (cons (strcat "    warning: " e) lines))))))
      (setq r (cdr (assoc 'm04 res)))
      (if r
        (progn
          (foreach e (cdr (assoc 'errors r))
            (setq lines (cons (strcat "    M04 error: " e) lines)))
          (foreach e (cdr (assoc 'warnings r))
            (setq lines (cons (strcat "    M04 warning: " e) lines)))
          (foreach e (cdr (assoc 'unresolved r))
            (setq lines (cons (strcat "    unresolved mandatory preference: " e) lines)))))
      (setq r (cdr (assoc 'consistency res)))
      (if r
        (progn
          (setq lines (cons (strcat "Cross-file consistency : " (cdr (assoc 'status r))) lines))
          (foreach e (cdr (assoc 'errors r))
            (setq lines (cons (strcat "    consistency error: " e) lines)))))
      (setq lines (cons (strcat "Complete semantic readiness : " (if (cdr (assoc 'semantic_ready res)) "yes" "no")) lines))
      (setq lines (cons (strcat "Production schema configured : " (if (cdr (assoc 'schema_configured res)) "yes" "no")) lines))
      (setq lines (cons (strcat "Reference processing allowed : " (if (cdr (assoc 'reference_processing_allowed res)) "yes" "no")) lines))
      (setq lines (cons (strcat "Reference data ready : " (if (cdr (assoc 'reference_data_ready res)) "yes" "no")) lines))
      (setq lines (cons (strcat "Integrity verified : " (if (cdr (assoc 'integrity_verified res)) "yes" "no")) lines))
      (setq lines (cons (strcat "Conversion ready : " (if (cdr (assoc 'conversion_ready res)) "yes" "no")) lines))
      (setq lines (reverse lines))))
  lines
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
                            " - Stage 3.4 M13 synthetic preview and review")
                    lines))
  (setq lines (cons (strcat "Project root : "
                            (if (cdr (assoc 'root sess))
                              (cdr (assoc 'root sess))
                              "<not resolved>"))
                    lines))
  (setq lines (cons (strcat "Raw session status : "
                            (if (cdr (assoc 'status sess)) (cdr (assoc 'status sess)) "unknown"))
                    lines))
  (setq lines (cons (strcat "Reference folder : "
                            (if (cdr (assoc 'reference_folder sess))
                              (cdr (assoc 'reference_folder sess))
                              "<not selected>"))
                    lines))
  (setq lines (cons (strcat "Session mode : "
                            (if (cdr (assoc 'session_mode sess))
                              (cdr (assoc 'session_mode sess))
                              "PRODUCTION"))
                    lines))
  (setq lines (cons (strcat "Path policy : "
                            (if (cdr (assoc 'path_policy sess))
                              (cdr (assoc 'policy (cdr (assoc 'path_policy sess))))
                              "unknown"))
                    lines))
  (setq lines (cons (strcat "Workspace status : "
                            (if (cdr (assoc 'path_policy sess))
                              (cdr (assoc 'workspace_status (cdr (assoc 'path_policy sess))))
                              "unknown"))
                    lines))
  (setq lines (cons (strcat "Synthetic provenance : "
                            (if (cdr (assoc 'synthetic_provenance sess))
                              (cdr (assoc 'kind (cdr (assoc 'synthetic_provenance sess))))
                              "none"))
                    lines))
  (setq lines (cons (strcat "Semantic validation : "
                            (if (cdr (assoc 'validation sess))
                              (cdr (assoc 'status (cdr (assoc 'validation sess))))
                              "not_run"))
                    lines))
  (setq lines (cons (strcat "Semantic ready : "
                            (if (and (cdr (assoc 'validation sess))
                                     (cdr (assoc 'semantic_ready (cdr (assoc 'validation sess)))))
                              "yes" "no"))
                    lines))
  (setq lines (cons (strcat "Schema configured : "
                            (if (and (cdr (assoc 'validation sess))
                                     (cdr (assoc 'schema_configured (cdr (assoc 'validation sess)))))
                              "yes" "no"))
                    lines))
  (setq lines (cons (strcat "Initialization outcome : "
                            (if (cdr (assoc 'init_outcome sess))
                              (cdr (assoc 'init_outcome sess))
                              "not_applicable"))
                    lines))
  (setq lines (cons (strcat "Initialization reason : "
                            (if (cdr (assoc 'init_reason sess))
                              (cdr (assoc 'init_reason sess))
                              "none"))
                    lines))
  (setq lines (cons (strcat "Raw configuration ready : "
                            (if (and (MC:--required-config-ok-p sess)
                                     (equal (cdr (assoc 'status sess)) "ok"))
                              "yes" "no"))
                    lines))
  (setq lines (cons (strcat "Workspace authorized : "
                            (if (and (equal (cdr (assoc 'session_mode sess)) "SYNTHETIC_TEST")
                                     (cdr (assoc 'path_policy sess))
                                     (equal (cdr (assoc 'workspace_status (cdr (assoc 'path_policy sess)))) "validated")
                                     (equal (cdr (assoc 'init_outcome sess)) "ok"))
                              "yes" "no"))
                    lines))
  (setq lines (cons (strcat "Physical locality verified : "
                            (if (and (cdr (assoc 'path_policy sess))
                                     (cdr (assoc 'physical_locality_verified (cdr (assoc 'path_policy sess)))))
                              "yes" "no"))
                    lines))
  (setq lines (cons (strcat "Confidential production authorized : "
                            (if (and (cdr (assoc 'path_policy sess))
                                     (cdr (assoc 'confidential_production_authorized (cdr (assoc 'path_policy sess)))))
                              "yes" "no"))
                    lines))
  (setq lines (cons "Operational authorization : none (reference processing and conversion blocked)" lines))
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

(princ "\nMaterial_Converter Stage 3.4 (M13 synthetic preview and review) loaded. Command: MC")
(princ)
