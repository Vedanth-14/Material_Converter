================================================================================
 Tests/Synthetic_Data/  -  SYNTHETIC TEST DATA AREA
================================================================================
!!! WARNING !!!
ALL DATA IN THIS FOLDER IS FAKE. Designations starting with "TEST-EN-" and
"TEST-ASTM-" are invented test strings, NOT engineering materials and NOT
material equivalencies. Never use them for real work, never copy them into
Database/, and never present them as genuine material data.

PURPOSE
  To develop and test the application WITHOUT the confidential office
  reference DWGs. Everything here is small, disposable and removable.

THIS ENTIRE FOLDER MAY BE DELETED BEFORE PRODUCTION USE without affecting the
application. Production configuration lives ONLY in Database/.

CONTENTS
  README.txt                          This file
  synthetic_reference_schema.txt      Test schema (data_class = synthetic)
  synthetic_manual_pairs.txt          Test manual pairs (MANUAL provenance)
  synthetic_component_rules.txt       Test component rules
  synthetic_reference_records.txt     Text mock of extracted reference records
                                      (used until synthetic DWGs exist)
  synthetic_reference_manifest.txt    Test SHA-256 baselines (empty)
  Synthetic_Reference_DWGs/           EMPTY - synthetic DWGs generated in
                                      Stage 3/4 are written here
  (test run output goes to Tests/Test_Reports/, never to Reports/)

DESIGNATIONS USED
  TEST-EN-001   paired to TEST-ASTM-001 by an automatic cross-reference key
  TEST-EN-002   NO cross-reference key   -> manual pairing (TEST-ASTM-002)
  TEST-EN-003   cross-reference key, but the counterpart appears twice
                -> AMBIGUOUS, must not be converted
  TEST-EN-004   no counterpart at all    -> UNMATCHED, must not be converted
  TEST-ASTM-003 appears twice in the ASTM data -> duplicate key test

RULES FOR SYNTHETIC FILES
  M11 active working-drawing discovery:
  - (MC:discover-active approved-working-path scope selection) requires an
    initialized synthetic session. Supplying the independently known absolute
    path is explicit, per-call approval for the nonconfidential working DWG.
    The sole allowed path relative to Tests/Synthetic_Data is
    Working_Drawings/M11_Discovery_Test.dwg. Create it yourself from a blank
    drawing. Never put office/reference content there. No file is opened.
  - Scope is "ENTIRE_DRAWING", "SELECTED_OBJECTS", or nil for the resolved
    M04 default. Supply nil for the entire drawing or a caller-created pickset
    for selected top-level layout entities. Selected scope plus nil is empty.
    Select the INSERT for its editable attributes. No block definition or
    external reference is traversed. Constant attributes are never editable.
  - Result fields include status, document identity, scope, observations and
    diagnostics. A changed document discards the scan. An entity read or COM
    release failure produces incomplete status. Inspect diagnostics before
    consuming results. No M10 classification or M12 planning occurs.
  - Observations preserve raw text, handle, layout and layer. TABLE indices
    and inclusive cell_range (top,left,bottom,right) are zero-based. Merged
    cells are inspected only at their top-left anchor. ATTRIB observations carry
    their own handle and layer plus owner_insert_handle, block_name, attribute_tag
    and the owning insert's editable attributes map. Table cells in a working
    drawing are not assumed to be matched reference-schema fields.
  - ActiveX does not expose a table content count. M11 checks IsEmpty,
    GetCellType and GetContentType, then reads candidate display text with GetText.
    A nonempty text/value cell is returned with content_multiplicity_verified=nil,
    write_eligible=nil and diagnostic=content_multiplicity_unverified. The warning
    includes TABLE handle and zero-based (row,column). Candidate discovery never
    establishes that a cell is safe to modify. M12/M14/M15 must refuse to modify
    any TABLE cell whose content multiplicity remains unverified.
  - Focused native probe after selecting the approved synthetic TABLE:
    `(setq m11table (vlax-ename->vla-object (car (entsel "\\nSelect synthetic TABLE: "))))`
    then evaluate `(list (vlax-invoke-method m11table 'IsEmpty 0 0)
    (vlax-invoke-method m11table 'GetCellType 0 0)
    (vlax-invoke-method m11table 'GetContentType 0 0)
    (vlax-invoke-method m11table 'GetText 0 0))`.
  - (MC:discovery-self-test approved-working-path) checks an operator-created
    fixture and returns compact PASS/FAIL rows. Use one TEXT M11-TEXT; a single
    MTEXT with paragraphs M11-FIRST and M11-LAST; a native TABLE with two
    horizontally merged cells containing M11-MERGED and another empty cell;
    a LINE; and one inserted local block containing static TEXT M11-STATIC,
    editable attribute M11TAG=M11-EDIT and a constant attribute M11-CONSTANT.
    Save before testing. Use the default on/on attribute settings.
    Identity and reparse checks do not prove physical locality or atomicity.

  M10 in-memory classifier (M11 discovery integration contract):
  - (MC:component-classify observation) consumes an alist and the current
    initialized synthetic session's M03-validated component rules and schema.
    It does not discover drawing entities. The shipped validation fixture has
    no active rules, so its ordinary classification result is UNCLASSIFIED.
  - Optional symbol keys layer and block_name contain strings. attributes is
    a map of tag/value string pairs, e.g. (attributes ("TESTTYPE" . "PIPE1")).
    Supply source_set_id and table_fields only from the matched reference row.
    table_fields uses the same map shape, keyed by schema field. A missing
    value, disabled set or undeclared field supplies no match. Duplicate map
    keys (case insensitive) and malformed values invalidate the observation.
  - Parent/child, source handles and other provenance stay in observation.
    They never substitute for the specified field or attribute tag. Component
    context is not a description alias. M03 currently has no schema storage
    for a field named component.
  - Rule comparisons always ignore case. contains, prefix and exact treat
    punctuation literally; only wildcard interprets * and ?. An enabled
    table_description rule may also match its category's configured aliases
    using its own field, match type and priority. Material comparison switches
    and the preview's include_unclassified setting do not change classification.
  - The result contains observation, category, rule_id, reason, evidence,
    diagnostics and nil operational gates. Evidence is in rule-file order.
    Lowest numeric priority wins; agreeing winners select the first ID and
    retain every hit. A conflicting same-priority group yields UNCLASSIFIED
    and lists the affected priority; the evidence identifies its rule IDs.
  - (MC:component-self-test) exercises fictional rules entirely in memory.

  M09 manual pairing (synthetic, in memory):
  - (MC:manual-merge automatic rows schema) takes the original M08 result,
    the raw M02 [pairs] records (each is a list of ten strings followed by
    its line number, i.e. (fields line)), and the parsed synthetic schema.
    It checks M04 safety settings and replays the in-memory automatic join
    to detect stale evidence. Invalid input returns errors and no merged rows.
  - Each merged row retains its automatic row separately from manual evidence,
    including pair IDs, original rows, target records and explicit override
    warnings. Agreement retains AUTO with both sources of evidence. Conflicts
    return AMBIGUOUS. File-wide duplicate/conflict pairs are listed separately.
    A disabled pair supplies no evidence. A missing eligible target requires
    explicit override permission; an unresolved ASTM/ASME reference is rejected.
    Every source must still satisfy M08 eligibility. No session gates change.
  - (MC:manual-self-test) returns (case expected actual PASS/FAIL) rows for
    in-memory TEST records using the initialized synthetic session settings.

  M08 in-memory interfaces (implementation contract):
  - (MC:automatic-match records schema direction) requires an initialized
    synthetic session and uses its eight effective M04 comparison settings.
    Supply M07-shaped source and counterpart records together, and the parsed,
    validated synthetic schema for those records. nil schema means no joins.
    For fictional positive tests explicitly supply verified, individually
    identified records. Never mark inspection records verified to obtain AUTO.
  - normalized_records preserves each input record, its ordered component_keys,
    and a raw/key pair for each material observation. Blank or unsupported
    values have nil keys. Typography normalization maps fullwidth ASCII forms
    and ideographic space when enabled. Separator unification maps Unicode
    hyphen and nonbreaking hyphen to ASCII hyphen. Compound punctuation stays.
    Fullwidth processing requires a Unicode-capable AutoLISP runtime.
  - matches contains source-side and unidentified records. A single-valued
    designation and configured join fields must agree by whole-key equality.
    Reverse directions exchange join endpoints. Evidence includes the original
    counterpart, both field names, the join ID and comparison key. Duplicate
    evidence remains ambiguous. AUTO is a synthetic result only.
  - (MC:comparison-occurrences raw keys) locates text for inspection. Results
    are (one-based normalized position, normalized key) pairs. Boundary checks
    exclude adjacent word characters; longest-first retains maximal keys at a
    shared start. These occurrences never supply counterpart evidence.
  - (MC:comparison-summary stored-M07-self-test-result) counts records,
    observations and AUTO results without reading the drawings again.

  - Every file must declare  data_class = synthetic  in its [meta] section.
  - Same format version and same field names as production files
    (format_version = 1). Only the data values differ.
  - The application refuses to load synthetic files as production files and
    vice versa.
================================================================================

M12 SYNTHETIC CONVERSION PLANNING (implementation interface)
----------------------------------------------------------
  (MC:conversion-plan approved-working-path scope selection records schema pairs)

  This read-only entry obtains a fresh M11 discovery result. Approval is the
  same exact synthetic working-drawing path required by MC:discover-active;
  a synthetic reference session does not approve the active drawing. Scope is
  nil (resolved default), "ENTIRE_DRAWING" or "SELECTED_OBJECTS"; selection has
  M11's existing contract. A failed/incomplete scan produces no proposals.
  The document identity is checked again after planning; a changed/unavailable
  identity discards the preview. No stored discovery snapshot is accepted by
  this public interface, and no approval or plan is cached in the session.

  records and schema use the existing M08 input contract: original reference
  observations and their validated synthetic schema. pairs uses M09's raw
  (ten-field-list line-number) records. Matching is recomputed via M08 and
  M09, including duplicate/conflict checks. M10 uses the session's validated
  component rules. No reference record is promoted to verified by M12.
  Actual mixed-standard M07 inspection candidates therefore remain ineligible.

  M04 supplies conversion/default_direction, default_material_category,
  default_component_category and the eight M08 settings. M11 applies default
  scope and attribute settings. Unclassified observations always require
  explicit review; include_unclassified alone cannot grant permission.
  Free-text manual overrides are retained in evidence but require review,
  since this planner requires a verified counterpart record.

  Result: status ("preview" or "error"), document, scope, direction, preview,
  errors, matching (complete M09/M08 evidence), discovery (original M11 result).
  Exception results retain errors/discovery and an empty preview.
  Each preview entry includes the original observation and original_raw_text,
  proposed_text (nil if blocked), component_categories, material_classes,
  direction, eligibility ("preview_only" or "blocked"), reason, occurrences.
  Occurrences preserve matching/classification evidence and use zero-based
  RAW string raw_start/raw_length values. Attribute handle, owner INSERT and
  tag, TABLE range and all input provenance remain in observation.

  Normalization supports comparison only. Replacement spans must be literal
  matches against the original text, with applicable boundary/longest rules.
  Normalized-only or uncertain occurrences block the whole observation.
  Overlaps and duplicate occurrence evidence block the whole observation.
  TEXT plain content and MTEXT plain content with paragraph controls (\\P)
  are supported: controls and surrounding raw characters remain unchanged.
  A span crossing a paragraph control is rejected even if the working view
  resembles a literal match. Other backslash controls, braces and percent
  escapes require review.
  Unmatched compound separators outside approved spans also require review.
  No prefix similarity or engineering equivalence is introduced.

  TABLE multiplicity/write eligibility must be verified; current M11 TABLE
  candidates are explicitly blocked with table_write_eligibility_unverified.
  No M12 result establishes TABLE write eligibility. All plans and individual
  previews have write/execution authorization nil. All operational integrity,
  reference processing, reference data and conversion gates remain nil.
  A preview is only a snapshot, not permission or an executable transaction.
  Future execution modules would require fresh identity/content checks and
  separate authorization; those modules are not implemented here.

  (MC:planning-self-test) runs 33 fictional TEST-* cases entirely in memory,
  using actual M08/M09/M10 functions and M12 planning. No session initialization,
  discovery, file access, or drawing mutation occurs. It returns rows:
  (case-name expected actual PASS/FAIL).
  Compact native command:
  (progn (foreach r (MC:planning-self-test) (princ "\n") (prin1 r)) (princ))

M13 PREVIEW, REVIEW AND SYNTHETIC RECEIPTS
---------------------------------------
  Public interfaces:
  (MC:review-conversion approved-working-path records schema pairs)
  (MC:review-valid-p receipt exact-plan exact-options)
  (MC:review-self-test)

  review-conversion opens MC_Main in Material_Converter.dcl using the current
  synthetic session's project DCL path. Its inputs are the same original
  reference records, validated schema and raw manual pairs used by M12.
  It never substitutes the fictional self-test fixtures into graphical review.
  It uses M11's exact approved working-drawing policy; a reference session
  alone cannot authorize discovery. Selected-object prompting occurs only
  after M11 validates the working document. Canceling selection never falls
  back to the entire drawing.

  Options are per-invocation string-key pairs:
    direction: EN_TO_ASTM | ASTM_TO_EN | EN_TO_ASME | ASME_TO_EN
    material: STAINLESS | CARBON | ALL
    component: PLATES | FLANGES | FASTENERS | PIPES_BARS | FITTINGS | ALL
    scope: ENTIRE_DRAWING | SELECTED_OBJECTS
    mode: REVIEW_ALL | REVIEW_INDIVIDUALLY
  Initial values come from the resolved M04 conversion settings. Existing
  CONVERT_ALL maps to REVIEW_ALL for review purposes only. No runtime setting,
  schema or session approval is modified. All five options are validated.

  Build / refresh preview calls existing M11 discovery and M12 planning with
  the chosen options and existing M08 matching settings, M09 pair input and
  session M10 rules. Preview and detail lists show actual M12 values,
  eligibility, source context, AUTO/MANUAL provenance, diagnostics and counts.
  Detail text is escaped and wrapped for display; original values stay intact
  in the plan. No hardcoded drawing data is used.

  Accept proposal / Skip proposal change only that row's synthetic decision.
  Previous / Next move the selection without deciding. Review-all mode also
  offers Accept all eligible; blocked rows are skipped, never accepted.
  Individual mode disables bulk acceptance. Finish requires every row to be
  accepted or skipped. TABLE rows remain blocked, including their existing
  unverified content-multiplicity limitation. Unclassified, unmatched,
  ambiguous and unsupported rows have no UI override.
  Options changes and refresh clear the previous plan and all decisions.

  Finish rebuilds the plan through M11/M12 before issuing a receipt. The full
  plan and options must equal the reviewed snapshot exactly. Changed document,
  observations, evidence or options invalidate decisions and require a fresh
  preview. A serialized equality snapshot is NOT a cryptographic signature,
  tamper-resistant credential, or writer authorization. A receipt is historical
  synthetic evidence only; it cannot make a later drawing snapshot current.

  Receipt fields: status, plan, options, snapshot, decisions, errors,
  accepted_indices (zero-based), synthetic_review_approved and nil operational
  gates. Status may be reviewed, reviewing, empty, cancelled, invalidated,
  blocked or error. Only reviewed receipts can contain accepted_indices;
  synthetic_review_approved is T only when at least one eligible row was
  accepted. All-skipped and empty reviews grant nothing. Cancel and exceptions
  clear decisions/approval. DCL unload failure also discards any approval.
  No receipt is cached in the session, so reset cannot retain an approval there.

  review-valid-p checks exact plan/options equality, current eligibility and
  the complete decision/receipt structure. It performs no drawing reads and
  must not be mistaken for live drawing validation or execution authorization.
  All operational gates, including conversion_ready and execution_authorized,
  remain nil in every receipt. No M14 or M15 functionality exists.

  Native in-memory regression (39 case rows):
  ((lambda (/ row)
     (foreach row (MC:review-self-test) (princ "\n") (prin1 row))
     (princ)))

  Graphical smoke test: reload the LISP, initialize the accepted synthetic
  session, and open the authorized disposable M11_Discovery_Test.dwg. Call:
  (setq review (MC:review-conversion
    "E:/vedanth/PI-TEST/LISP/Material_Converter/Tests/Synthetic_Data/Working_Drawings/M11_Discovery_Test.dwg"
    nil (MC:--session-cfg MC:*session* 'schema) nil))
  This deliberately supplies no reference records or manual pairs; actual
  drawing observations display blocked/unmatched rather than invented matches.
  For eligible review, replace those two nil arguments with your existing
  accepted M12 reference-record list and raw pair rows. Never mark real-looking
  M07 candidates verified to enable acceptance. The existing schema must still
  be appropriate for the supplied records.

  Native UI checks: Build preview; inspect counts/details; change an option and
  verify decisions clear; try Previous/Next and Skip; verify blocked Accept is
  disabled; Cancel and verify nil approval. Check DBMOD before/after. Native
  DCL appearance, selection interaction and real loading/cleanup must be tested
  in AutoCAD; development DCL simulations are not native verification.
