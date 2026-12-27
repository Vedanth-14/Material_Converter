================================================================================
 Database/Reference_DWGs/  -  EMPTY  -  for your confidential reference DWGs
================================================================================
This folder is intentionally EMPTY in the shipped project.

WHAT GOES HERE
  Your confidential reference DWGs, for example (names are only placeholders,
  you choose the real file names on the office computer):
      EN Carbon Steel reference DWG
      EN Stainless Steel reference DWG
      ASME/ASTM Carbon Steel reference DWG
      ASME/ASTM Stainless Steel reference DWG

  They contain native AutoCAD TABLE objects. No reference DWG is required
  during development: the project is built and tested with synthetic data in
  Tests/Synthetic_Data/ only.

HOW THEY ARE USED
  - The application reads them through ObjectDBX (read-only by policy: no
    Save / SaveAs is ever called on a reference database).
  - The user browses to this folder (or any other local folder) from the
    dialog. No path is hardcoded in the application.
  - File names are mapped to reference sets in Database/reference_schema.txt.
  - SHA-256 baselines are stored in Database/reference_manifest.txt.

NEVER PUT IN THIS FOLDER
  - Synthetic TEST-* data (that belongs in Tests/Synthetic_Data/).
  - Any file you are not prepared to have read by AutoCAD's DBX engine.

NOTE
  You may keep the DWGs in a different local folder if you prefer; this folder
  is simply the default location. The folder must exist in the package so the
  structure is identical on every computer.
================================================================================
