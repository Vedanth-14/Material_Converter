// M13 synthetic preview and review. No conversion/execution controls.
MC_Main : dialog {
  label = "Material Standard Converter - Synthetic Review";
  : boxed_column {
    label = "Plan options";
    : row {
      : popup_list { key = "direction"; label = "Direction"; width = 28; }
      : popup_list { key = "material"; label = "Material class"; width = 24; }
      : popup_list { key = "component"; label = "Component category"; width = 34; }
    }
    : row {
      : popup_list { key = "scope"; label = "Drawing scope"; width = 40; }
      : popup_list { key = "mode"; label = "Review mode"; width = 46; }
    }
  }
  : row {
    : button { key = "preview"; label = "Build / refresh preview"; is_default = true; width = 26; fixed_width = true; }
    : text { label = "Option changes clear the preview and all review decisions."; }
  }
  : boxed_column {
    label = "Proposals - number | handle | eligibility | decision";
    : text { key = "counts"; width = 100; }
    : list_box { key = "proposals"; width = 100; height = 6; fixed_width_font = true; }
  }
  : boxed_column {
    label = "Selected proposal - original values and matching evidence";
    : list_box { key = "details"; width = 100; height = 11; fixed_width_font = true; }
  }
  : text { key = "message"; width = 100; }
  : row {
    : button { key = "previous"; label = "< Previous"; }
    : button { key = "next"; label = "Next >"; }
    : button { key = "accept_one"; label = "Accept proposal"; }
    : button { key = "skip_one"; label = "Skip proposal"; }
    : button { key = "accept_all"; label = "Accept all eligible"; }
  }
  : row {
    : text { label = "Synthetic decisions only. No drawing will be modified."; }
    : button { key = "finish"; label = "Finish review"; width = 18; fixed_width = true; }
    : button { key = "cancel"; label = "Cancel"; is_cancel = true; width = 12; fixed_width = true; }
  }
}
