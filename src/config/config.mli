type plugin_config = {
  enabled : bool;
  severity_override : Warnings.severity option;
  custom_rules : (string * string) list;
}

type output_format =
  | Text
  | JSON
  | HTML
  | XML
  | JUnit

type config = {
  config_file : string option;
  output_format : output_format;
  severity_threshold : Warnings.severity;
  color_output : bool;
  plugins : (string * plugin_config) list;
  enable_dependency_checks : bool;
  enable_conflict_checks : bool;
  custom_dependency_rules : string list;
  verbose : bool;
  show_skipped : bool;
  output_file : string option;
  include_patterns : string list;
  exclude_patterns : string list;
  focus_servers : string list;
  generate_tests : bool;
  test_timeout : int;
  validate_restart : bool;
}

val default_plugin_config : plugin_config
val default_config : config
