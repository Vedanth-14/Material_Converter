# M07-R2 synthetic orthogonal-grid contract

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

MC:reference-reconstruct-open accepts five arguments: stored inspection,
layout, region list, tolerance, and perimeter policy. The result is a preview
only. Store it separately and pass the stored inspection or reconstruction to
MC:reference-grid-review for compact cell and perimeter review.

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
| grid_perimeter | closed (default), open_left, open_right, open_both |
| grid_title_row | exclude (default) or include |
| grid_blank_rows | reject (default) or skip |
| grid_empty_groups | reject (default) or skip |
| grid_multiple_material | reject (default) or raw_fragments |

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

The default closed policy requires actual coverage on all four edges. A
declared open left or right edge permits a virtual perimeter only if both
full-width top and bottom horizontal lines terminate at the reviewed region
X coordinate and no vertical line occupies that edge. Virtual edges are
labeled region_derived_no_line_handle. Short physical segments on a declared
open side are retained as physical_handles with their measured coverage.
They may be supplemented by the reviewed virtual edge when both horizontal
endpoint predicates pass. Top and bottom always require actual coverage.
An undeclared or partially present edge under the closed policy remains
damaged. An invalid open edge reports expected X, measured top and bottom
endpoint X, and vertical coverage. Clipping never creates a physical LINE.
Unrelated entities outside the region are
ignored, while uncertain placement inside it remains an error.

grid_title_row = include uses a region with the title row, requires
header_row of at least 2, and requires a declared full-width merged title cell
with nonempty text at row 1. With exclude, the region starts at the header top.
Full-width horizontal lines above that region appear as unapproved title
candidates in MC:reference-grid-review. The operator reviews both region
coordinates and row indices before configuring extraction.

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
Only `extra_item` may map a merged header. Declare its exact horizontal span in
`grid_merges`, map its leftmost column, and match the raw header exactly. The
span must occupy only the header row and contain no other mapped column.
Every ITEM subcell in that width and the anchored material's row range
contributes once, including its span, raw fragments, handles and text entities.
A populated ITEM at the group anchor can stand alone or cover several material
records. Each material anchor emits once. If an adjacent populated ITEM lies
to its right, the left cell supplies parent context and the right cell supplies
the child. The child's row span must contain the material rows and fit inside
the parent's rows. Either identity can therefore be shared. Merge declarations
still apply. A populated child to the right of an empty anchor produces an
incomplete-hierarchy diagnostic. No association crosses a physical row boundary
by carrying a previous label forward.

An operator may explicitly declare one logical parent continuation per synthetic
orthogonal-grid reference set. The optional `grid_parent_continuation` value is
six comma-separated, 1-based integers: group, physical top row, left column,
physical bottom row, right column, logical bottom row. Coverage starts at the
physical top row. The reference-set section selects the source and its configured
layout. For the confirmed Model-layout EN example, add this key to the existing
`[reference_set:syn_en_stainless]` section:

```ini
grid_parent_continuation = 2,5,5,5,6,6
```

Every covered row requires one populated row-local child occupying the remainder
of the ITEM width and one row-local material cell. In the extension rows, cells
under the physical parent's columns must be empty and contained in the extension.
A failed declaration blocks extraction. Each affected candidate stores its
declaration context, physical parent span, logical rows, fragments and handles
in `logical_parent_continuation`; its original field observations remain physical.

Candidate records expose parent_component, child_component, component_path
and separate parent_source_handles, child_source_handles and material_source_handles.
A standalone ITEM has a one-element path, standalone_source_handles and empty
parent and child fields. component_kind distinguishes standalone, shared_standalone,
parent_child, shared_child and row_local_observations. The last case preserves a
complete sequence of distinct full-width ITEM cells under one merged material
anchor without assigning it a single component path. Multiple lines from one
cell remain its raw observations. No line-by-line material pairing is implied.
MC:reference-test-summary exposes hierarchy_diagnostics for each stored file,
including the rejection reason, material and ITEM spans, fragments and handles.
No component label carries over from a previous row or group.

For horizontal TEXT starting with whitespace, the visible bounding box may
establish placement when it lies strictly inside one cell and the anchor is
to its left within the same row. Aligned and fit modes retain their endpoint
checks. Stored text includes its original whitespace.

For the reported EN geometry the proposed index lists for `extra_item`,
`designation` and `extra_cert` are respectively `1,5`, `3,8`, `4,9`.
For the ASTM-named geometry they are `1,5`, `3,7`, `4,8`.
Both use exact headers `ITEM`, `MATERIAL`, `CERT.`. Review all spans
independently. In a separately reviewed synthetic inspection schema omit
both the fictional cross_ref column and the entire `[join:syn_en_to_astm]`
section. M03 checks field references even in disabled joins. Keep the
inspection schema test_only and retain the original fictional matching fixtures.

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

grid_blank_rows = skip omits a row only when every mapped field in both groups
is empty. grid_empty_groups = skip omits one fully empty repeated group.
A populated ITEM with an empty MATERIAL remains empty_material_cell.
Local ITEM subdivisions remain in atomic topology. Only explicitly declared
rectangular spans may join cells, and anchor_once emits a merged material
candidate at its anchor row.

grid_multiple_material = raw_fragments requires grid_text_policy = lines and
permits multiple associated text fragments placed without overlap.
raw_designation is then nil and raw_material_observations retains the original
fragments. No string is split into inferred designations or equivalencies.
Ambiguous text placement still blocks candidate extraction.

MC:reference-grid-review reads a stored inspection or reconstruction result.
It reports actual and virtual perimeter edges, coordinates, candidate merged
spans, compact raw cell observations, blank rows/groups and error counts.
It performs no drawing access.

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
