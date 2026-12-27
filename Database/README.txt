================================================================================
 Database/  -  PRODUCTION DATA AREA
================================================================================
This folder is for PRODUCTION configuration and the user's confidential
reference DWGs. No synthetic test data is stored here.

CONTENTS
--------
  README.txt                This file
  reference_schema.txt      How to find and read the reference DWGs, and which
                            fields form automatic join keys. NO material data.
                            Shipped status: UNCONFIGURED template.
  manual_pairs.txt          User-approved EN <-> ASTM designation pairs.
                            Shipped: empty. Reused on every conversion.
  component_rules.txt       Component-identification rules.
                            Shipped: no active rules -> everything UNCLASSIFIED.
  runtime_settings.txt      Per-machine runtime settings and UI defaults.
                            Not required to be transferred between computers.
  reference_manifest.txt    SHA-256 baselines used to verify that reference
                            DWGs were not modified. Shipped: empty.
  Reference_DWGs/           EMPTY folder. Add the confidential reference DWGs
                            here on the office computer (or browse to any
                            other local folder from the dialog).

PRODUCTION vs SYNTHETIC
-----------------------
  - Production files live ONLY here, in Database/.
  - Synthetic test files live ONLY in Tests/Synthetic_Data/.
  - Every data file declares data_class in its [meta] section:
        production  -> may be used for real conversions
        synthetic   -> may be used ONLY in test runs
        runtime     -> runtime_settings.txt (machine-local)
  - The application refuses to mix them and reports the mismatch.
  - Never copy a TEST-* pair into manual_pairs.txt for production use.

COMMON TEXT-FILE CONVENTIONS (all configuration files)
------------------------------------------------------
  1. Plain text. 7-bit ASCII is recommended. UTF-8 without BOM is tolerated.
     A BOM must not be present.
  2. Line endings: CRLF or LF are both accepted.
  3. Comment line: first non-blank character is '#'. Inline comments are NOT
     supported - a '#' inside a value is literal data.
  4. Blank lines are ignored.
  5. Section header: [section_name] on a line by itself, case-insensitive.
  6. Key/value line inside a section:  key = value
     Keys are case-insensitive; surrounding blanks are trimmed.
     Keys appearing before the first section are ignored with a warning.
  7. Booleans: exactly  on  or  off.
  8. Numbers: decimal integers. Row and column numbers are 1-based.
  9. Record lines (pipe separated, in record sections only): fields are
     trimmed; a '|' is forbidden inside a value. The number of fields must
     match the documented record format exactly.
 10. Unknown keys are ignored with a warning in the session log.
 11. Invalid values reject that entry (never silently corrected) and are
     reported in the session log.
 12. Never store machine-specific absolute paths in shipped files. Only
     runtime_settings.txt may hold paths selected by the user at run time.
================================================================================
