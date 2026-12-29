# M07-R1 synthetic orthogonal-grid contract

This extension applies only to the two allowlisted synthetic DWGs and to
Tests/Synthetic_Data/synthetic_reference_schema.txt. M06 still validates their
measured manifests and SHA-256 digests before opening them. Production schema
validation, access policies and measured manifests are unchanged.

No office coordinates or new configuration were installed by this batch.
Editing the synthetic schema with reviewed values is the operator's explicit
configuration approval. Discovery never writes or approves a configuration.

## Stages and native workflow

1. Raw inspection preserves all inspected entities, including unsupported types.
2. Discovery reports separate connected orthogonal-line region candidates per
   layout. These are unapproved suggestions and may contain incomplete tables.
3. Reconstruction uses an explicitly configured layout, region and tolerance.
4. Extraction returns candidate records with raw values and provenance.
5. Verified reference data and all operational authorization remain disabled.

After loading the updated LISP and establishing the synthetic session, run:

~~~lisp
(progn (setq MC:M07-test (MC:reference-self-test)) (princ))
(MC:reference-test-summary MC:M07-test)
~~~

The summary reads only the stored result. It does not reopen or hash drawings.
It includes layout/entity counts, candidate rectangles, configured reconstruction
counts, extraction status, error/warning categories and operational gates.
Counts within each layout and within each file describe their own scope.

For a focused raw inspection, suppress its large return value similarly:

~~~lisp
(progn
  (setq MC:M07-inspection (MC:reference-inspect "Synthetic_EN_Test.dwg"))
  (princ))
(MC:reference-test-summary MC:M07-inspection)
~~~

MC:reference-reconstruct accepts four arguments: the stored inspection (or a
stored extraction result), exact layout name, a four-number rectangle list, and
numeric tolerance. This offline preview never approves merged spans or grants
extraction permission. Copy coordinates only after reviewing actual candidates.

## Synthetic schema extension

Existing schemas without table_source retain native AcDbTable behavior.
An explicit table_source = native_table has the same meaning.
Native table column_mode = index and column_mode = header remain supported.
The original fictional TEST identity checks remain in the native-table path.

For a configured grid, modify the relevant existing reference_set section.
Preserve its file, enabled, side and material_class access metadata required by
M06. These fixture labels are retained only as provenance. Candidate records
do not acquire a material class or designation side from those labels.

| Key | Required value or format |
| --- | --- |
| table_source | orthogonal_grid |
| layout | One exact existing layout name; no * or ? |
| grid_region | xmin,ymin,xmax,ymax in WCS drawing units |
| grid_tolerance | Positive decimal drawing-unit tolerance |
| header_row | One 1-based row counted from the top |
| data_start_row | First data row, strictly after header_row |
| data_end_row | Last data row, or auto |
| grid_merges | none, or semicolon-separated r1,c1,r2,c2 spans |
| grid_text_policy | single or lines |
| grid_designation_policy | fictional_test or raw_candidate |
| grid_merge_policy | reject or anchor_once |

Remove native selection keys table_select, table_match and table_index when
configuring orthogonal_grid. Unknown reference-set grid keys are errors.

Numbers use ordinary signed decimal notation with digits before a decimal
point and digits after it when present. Exponents, evaluated expressions,
units and thousands separators are rejected. Coordinates must be within
plus/minus 1,000,000,000. Tolerance must be between 0.000000001 and 1 inclusive.
Both rectangle dimensions must exceed 100 times the tolerance.

The grid must contain at most 64 rows and 64 columns, and at most 1,024 atomic
row/column locations. Row and column indices are 1-based, top-to-bottom and
left-to-right. There may be at most 256 declared merged spans.

Every perimeter edge must have actual line coverage. Clipping at the region
boundary never invents an outer table border. Region selection should follow
the real perimeter. A line crossing the selected rectangle is clipped and
reported. Unrelated entities with known bounds wholly outside it are ignored.
An entity whose placement cannot be established remains an explicit error.

### Explicit column mappings and repeated groups

Use the existing columns:<source_set_id> section with column_mode = index.
The allowed fields remain designation, description, uns, cross_ref and extra_*.
A grid designation field is required.

For repeated column groups, each field contains the same number of
comma-separated absolute column indices, one per group, ordered left-to-right.
At most 16 groups are supported. Every mapped column must be unique.
The corresponding grid_headers:<source_set_id> section supplies an exact,
case-sensitive expected header string for each mapped field. Leading/trailing
cell whitespace is ignored only for header comparison. Raw strings are retained.

The following is a format illustration for a hypothetical six-column grid.
It does not configure or describe the office drawings.

~~~ini
[columns:<source_set_id>]
column_mode = index
extra_item = 1,4
designation = 2,5
extra_cert = 3,6

[grid_headers:<source_set_id>]
extra_item = ITEM
designation = MATERIAL
extra_cert = CERT
~~~

The exact existing source-set identifier must replace the placeholder.
Header row, data rows and all column indices require review against the drawing.
Merged or ambiguous mapped header cells are rejected.

fictional_test retains the documented TEST-EN-/TEST-ASTM- identity restriction.
raw_candidate explicitly permits preserving other raw designation strings as
synthetic candidate data. It performs no engineering validation, classification,
standard equivalence inference or ASTM/ASME substitution.

### Boundary topology and merged cells

Reversed and duplicate boundaries are deduplicated. Collinear intervals may be
joined when they overlap or their gap is within the approved tolerance. Source
handles remain attached to the resulting interval. A normalization diagnostic
records segment coalescing. Zero-length lines receive a diagnostic and provide
no boundary. Short nonzero lines below tolerance, diagonal lines intersecting
the region, noncoplanar geometry and unsupported entities inside it block
candidate extraction.

Cells follow actual divider coverage and connectivity. Partial divider damage,
nonrectangular connected components and internal walls in a merged component
are errors. Missing dividers produce uncertain merged candidates unless their
exact rectangular spans match grid_merges. An explicit span must match the
observed topology. A declaration cannot override a present boundary or patch a
damaged divider. Duplicate and unmatched declarations are rejected.

reject prevents extracting merged material cells. anchor_once permits one
candidate for a declared material span, at its first data row, retaining all
field observations over that span. The material must remain wholly within the
selected data rows and must not cover another mapped field or repeated group's
material column. There is no replication policy. A merged designation is never
copied into multiple records.

### Text association and empty cells

Raw TEXT/MTEXT strings, fragments, handles, layers and coordinates remain in
inspection. Strings are not stripped of MTEXT formatting codes or translated.
TEXT alignment determines whether insertion or alignment coordinates apply.
Aligned/fit TEXT additionally requires a valid insertion point. MTEXT requires
a supported attachment point. Bounding boxes, anchor points, normal, rotation
and common drawing plane must agree with the cell association.

Only horizontal text with a +Z normal is supported. Rotation tolerance is
0.000001 radians. Text bounds must lie strictly inside one reconstructed cell
with the configured coordinate margin. Crossing/touching a boundary or
uncertain placement blocks extraction. Empty strings or whitespace-only text
do not populate cells, but their original inspection records remain available.

single permits one distinct raw value per cell. Identical repeated values are
reported and retain all handles. Conflicting values block extraction.
lines explicitly permits separate, vertically nonoverlapping text fragments,
ordered top-to-bottom and joined with newline characters. Original fragments
remain separately available. Overlap or uncertain fragment ordering blocks it.

Empty cells remain in topology. Empty mapped material cells block candidate
record output. Empty other fields remain explicit empty observations.
Any extraction error suppresses the candidate record collection for that
configured region; inspection and reconstruction remain available.

## Result and safety contract

Grid extraction returns status candidate only when configuration, topology,
headers, data range and text association pass. candidate_records contain:

- raw_designation, file, layout, group and material span;
- field_observations containing each source cell span, raw text, fragments
  and text handles;
- source_set_id and separately named schema_declared_* provenance;
- side = nil, material_class = nil and verified = nil.

Native-table results retain their records field and additionally expose
candidate_records. extraction_verified remains nil in the public extraction
result. Operational integrity, reference processing, reference data readiness,
conversion readiness and confidential production authorization remain nil.

The reader still uses the protected M06 lifecycle and its size/access limits.
There are no drawing writes or saves. Child COM cleanup remains protected.
Physical locality, aliases/cloud synchronization and TOCTOU risks remain
unresolved. Candidate-region discovery is intentionally conservative and may
miss disconnected or damaged outlines; an operator can configure a reviewed
rectangle explicitly.

## Approval and native acceptance still required

Review candidate regions and headers on the office computer, then approve the
layout, rectangle, tolerance, row/column mappings, merge declarations and text
policies before editing the synthetic schema. The shipped fictional schema has
not been changed. It will continue reporting schema_mismatch for LINE/TEXT
drawings until a compatible configuration is supplied.

This batch does not claim native AutoCAD regression success. Development tests
execute parsed AutoLISP bodies in a development evaluator. They do not certify
AutoCAD COM behavior or the office drawing contents.
