# =============================================================================
# Material_Converter  -  Tests/Synthetic_Data/Validation_Fixtures/README.txt
# -----------------------------------------------------------------------------
# TEST-ONLY, NONCONFIDENTIAL VALIDATION FIXTURES
#
# PURPOSE
#   Minimal positive-baseline configuration set used only to exercise the
#   existing M02 raw parser, M03 semantic validators and M04 runtime settings
#   resolver under standard-user Contract B workspace testing.
#
# CONTENTS
#   runtime_settings.txt     Safe defaults; all 11 sections, 44 keys.
#   reference_schema.txt     Unconfigured template; no reference sets, no joins.
#   manual_pairs.txt         Empty pair list; no material mappings.
#   component_rules.txt      Empty rule set; UNCLASSIFIED fallback only.
#   reference_manifest.txt   Empty manifest; no reference records or hashes.
#
# PRODUCTION-FORMAT METADATA
#   The four production-format fixtures declare data_class = production
#   EXCLUSIVELY for compatibility with the existing strict M02/M03 validators
#   (they require data_class = production). This metadata does NOT establish
#   production authorization, does NOT make the fixtures production data, and
#   must never be copied into Database/.
#
# SAFETY STATEMENTS
#   - No real material designations, equivalencies or mappings are present.
#   - No reference records, reference DWGs, hashes, sizes or timestamps are
#     present or fabricated.
#   - No reference DWG is opened, read, written or verified by these fixtures.
#   - Integrity verification is NOT performed and remains unverified.
#   - Conversion is NOT authorized; all downstream operational gates remain nil.
#   - The original Tests/Synthetic_Data synthetic_* fixtures remain separate
#     and unchanged for future M18 synthetic reference handling.
#
# CONTRACT B LIMITATIONS (unchanged)
#   Contract B is synthetic-testing-only standard-user workspace validation.
#   SUBST drives, cloud-backed/redirected folders, pre-inspection path
#   resolution and TOCTOU replacement are NOT eliminated. Lexical or COM
#   validation success is NOT proof of physical locality. Physical locality
#   verification and confidential production authorization remain nil.
# =============================================================================
