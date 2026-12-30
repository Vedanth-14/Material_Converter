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
    GetCellType and GetContentType, reads content index 0, then probes index 1
    for diagnostics. A failing index-1 call cannot reliably distinguish one
    content from a COM call failure, so M11 reports content_multiplicity_unverified
    and blocks that cell. A successful index-1 read reports multiple_cell_contents.
    Both diagnostics include TABLE handle and zero-based (row,column). This
    preserves the single-content acceptance gate until a native diagnostic
    establishes a reliable count method.
  - Focused native probe after selecting the approved synthetic TABLE:
    `(setq m11table (vlax-ename->vla-object (car (entsel "\\nSelect synthetic TABLE: "))))`
    then evaluate `(list (vlax-invoke-method m11table 'IsEmpty 0 0)
    (vlax-invoke-method m11table 'GetCellType 0 0)
    (vlax-invoke-method m11table 'GetContentType 0 0)
    (vlax-invoke-method m11table 'GetTextString 0 0 0)
    (vl-catch-all-apply 'vlax-invoke-method (list m11table 'GetTextString 0 0 1)))`.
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
