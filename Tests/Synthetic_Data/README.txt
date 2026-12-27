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
  - Every file must declare  data_class = synthetic  in its [meta] section.
  - Same format version and same field names as production files
    (format_version = 1). Only the data values differ.
  - The application refuses to load synthetic files as production files and
    vice versa.
================================================================================
