================================================================================
 MATERIAL STANDARD CONVERTER  -  Material_Converter
 Portable AutoCAD 2026 application (AutoLISP + DCL)
================================================================================

 STAGE STATUS : Stage 2 complete  -  project folder structure + documented
                configuration file formats (this delivery)
 CODE STATUS  : No AutoLISP or DCL code has been written yet.
                Material_Converter.lsp and Material_Converter.dcl are
                comment-only placeholders and contain NO executable code.
 TEST STATUS  : NOTHING has been tested inside AutoCAD. All code delivered in
                later stages is untested until it is run in AutoCAD 2026.
 DATA STATUS  : This project contains NO engineering material equivalencies
                and NO confidential data. All example data is synthetic
                (TEST-* designations) and is NOT valid engineering data.

--------------------------------------------------------------------------------
1. WHAT THIS APPLICATION WILL DO
--------------------------------------------------------------------------------
Convert material designations in an AutoCAD drawing between European (EN)
standards and American (ASTM / ASME) standards, in both directions, using
reference information that the user supplies in the Database folder.

The application never invents a material equivalence. A conversion is proposed
only when the relationship is established from the user's reference data
(automatic key join) or explicitly approved by the user (manual pairing).
Unmatched, ambiguous or unclassified items are reported, never silently
converted.

--------------------------------------------------------------------------------
2. FOLDER LAYOUT
--------------------------------------------------------------------------------
Material_Converter/
|
|-- Material_Converter.lsp      Main AutoLISP file (placeholder until Stage 3+)
|-- Material_Converter.dcl      DCL dialog definition (placeholder until Stage 5)
|-- README.txt                  This file
|
|-- Database/                   PRODUCTION data area (no synthetic data here)
|   |-- README.txt              Explains the production/synthetic separation
|   |-- reference_schema.txt    Describes WHERE reference data is and HOW to read it
|   |-- manual_pairs.txt        User-approved EN <-> ASTM pairs (starts empty)
|   |-- component_rules.txt     Component-identification rules (user maintained)
|   |-- runtime_settings.txt    Per-machine runtime settings (not transferred)
|   |-- reference_manifest.txt  SHA-256 integrity baselines for reference DWGs
|   |-- Reference_DWGs/         EMPTY - your confidential reference DWGs go here
|
|-- Tests/                      SYNTHETIC test area (removable before production)
|   |-- Synthetic_Data/
|   |   |-- README.txt
|   |   |-- synthetic_reference_schema.txt
|   |   |-- synthetic_manual_pairs.txt
|   |   |-- synthetic_component_rules.txt
|   |   |-- synthetic_reference_records.txt
|   |   |-- synthetic_reference_manifest.txt
|   |   |-- Synthetic_Reference_DWGs/   EMPTY - generated synthetic DWGs go here
|   |-- Test_Reports/           Output of test runs (synthetic runs only)
|
|-- Reports/                    Output of production runs (reports, logs,
|                               optional recovery journal)
|
--------------------------------------------------------------------------------
3. PRODUCTION vs SYNTHETIC DATA - STRICT SEPARATION
--------------------------------------------------------------------------------
PRODUCTION files live ONLY in Database/.
SYNTHETIC files live ONLY in Tests/Synthetic_Data/ and are written ONLY to
Tests/Test_Reports/.

Rules enforced by design:
  - Every data file carries a "data_class" key in its [meta] section:
    production | synthetic | runtime.
  - The application refuses to load a synthetic file as a production file and
    vice versa, and reports the mismatch.
  - Synthetic designations always start with "TEST-" and are fake.
  - Before production use, the whole Tests/Synthetic_Data folder may be deleted
    without affecting the application.
  - Synthetic data is NEVER presented as a genuine engineering equivalent.

--------------------------------------------------------------------------------
4. INSTALLATION AND CONFIGURATION ON AUTOCAD 2026
--------------------------------------------------------------------------------
(To be finalised in Stage 11. Preliminary instructions below.)

  1. Copy the whole Material_Converter folder to the target computer. No
     installation program is required and no registry entries are used.
  2. In AutoCAD 2026, add the project folder to:
       - Options > Files > Trusted Locations  (required if SECURELOAD blocks
         loading the LISP file)
       - Options > Files > Support File Search Path  (so the .dcl file can be
         found by name)
     The TRUSTEDPATHS system variable can also be used.
  3. Load Material_Converter.lsp with APPLOAD or (load "Material_Converter").
  4. The command name will be published in Stage 5 (planned: MC).
  5. Browse to the reference DWG folder or file from the dialog. No path is
     stored in the code.

--------------------------------------------------------------------------------
5. PORTABILITY - NO HARDCODED PATHS
--------------------------------------------------------------------------------
  - No personal or office computer path appears anywhere in the application
    code or in the shipped configuration templates.
  - At load time the application resolves the project root RELATIVE TO THE
    LOADED LISP FILE (planned mechanism: capture the directory of the loaded
    file, then derive Database/, Reports/ and Tests/ from it). The exact
    implementation is written and tested in Stage 3.
  - All shipped configuration values use paths relative to the project root.
  - Only runtime_settings.txt may contain machine-local absolute paths that
    the user selects at run time; that file is not required to be transferred
    and is recreated with defaults if missing.
  - Development location on the personal laptop:
        E:\vedanth\PI-TEST\LISP\Material_Converter\
    This path must never appear in the application code.

--------------------------------------------------------------------------------
6. CONFIGURATION FILES - QUICK REFERENCE
--------------------------------------------------------------------------------
  reference_schema.txt   Where the reference DWGs are, which layout/table to
                         read, which column is which field, and which fields
                         form automatic join keys. Contains NO material data.
                         Shipped: template, status = unconfigured.
  manual_pairs.txt       User-approved EN <-> ASTM designation pairs, with
                         provenance MANUAL. Starts empty. Reused on every run.
  component_rules.txt    Rules that classify objects as PLATES / FLANGES /
                         FASTENERS / PIPES_BARS / FITTINGS. Default result is
                         UNCLASSIFIED.
  runtime_settings.txt   UI defaults, matching/normalisation switches, report
                         options, integrity policy. Machine-local.
  reference_manifest.txt SHA-256 baselines of the reference DWGs, used to
                         verify that reference files were not modified.

  Full field-by-field documentation is in the header of each file.

--------------------------------------------------------------------------------
7. SAFETY RULES CARRIED INTO EVERY LATER STAGE
--------------------------------------------------------------------------------
  - Preview before modification; nothing is written until a complete plan
    exists and is accepted.
  - Unmatched / ambiguous / conflicting items are never converted.
  - Component category is never guessed: default is UNCLASSIFIED.
  - "Include Unclassified Objects" is OFF by default and requires explicit
    confirmation when enabled; unclassified objects are always identified in
    the preview and in the report.
  - Individual block attributes are processed by default. Static TEXT/MTEXT
    inside shared block definitions is NOT modified unless the user explicitly
    enables that separate optional operation and approves it.
  - Reference DWGs are never written to: no Save / SaveAs is ever called on a
    reference database. SHA-256 integrity verification is used where available
    (size and timestamp alone are recorded for information only and are NOT
    treated as cryptographic proof).
  - Rollback: session-scoped original-value backups + AutoCAD UNDO group
    around the apply step + automatic restoration on error. In-memory backups
    do not survive closing the application or AutoCAD; an opt-in recovery
    journal is planned for Stage 10 and is never auto-replayed.
  - No internet access, no external transmission of any kind.
  - No unrelated drawing objects are modified.

--------------------------------------------------------------------------------
8. ROADMAP
--------------------------------------------------------------------------------
  Stage 1  Architecture and feasibility ......................... FINAL
  Stage 2  Project folder structure and file formats ............. THIS DELIVERY
  Stage 3  Reference DWG reader (ObjectDBX) + Table Inspector + integrity
  Stage 4  Extraction with synthetic data
  Stage 5  DCL main dialog
  Stage 6  Component classification and filtering
  Stage 7  Bidirectional matching + manual pairing
  Stage 8  Writers for TABLE / TEXT / MTEXT / ATTRIB
  Stage 9  Convert All + Review Individually
  Stage 10 Preview, reports, rollback, recovery journal
  Stage 11 Portable package, final README, office integration test

================================================================================
 End of README.txt  -  Stage 2 skeleton. No code, no material data.
================================================================================
