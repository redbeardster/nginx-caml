open Ast
open Warnings

type plugin_config = {
  enabled : bool;
  severity_override : severity option;
  custom_rules : (string * string) list;
}

type output_format =
  | Text
  | JSON
  | HTML
  | XML
  | JUnit

type config = {
  (* Основные настройки *)
  config_file : string option;
  output_format : output_format;
  severity_threshold : severity;
  color_output : bool;

  (* Настройки плагинов *)
  plugins : (string * plugin_config) list;

  (* Настройки зависимостей *)
  enable_dependency_checks : bool;
  enable_conflict_checks : bool;
  custom_dependency_rules : string list;

  (* Настройки вывода *)
  verbose : bool;
  show_skipped : bool;
  output_file : string option;

  (* Фильтры *)
  include_patterns : string list;
  exclude_patterns : string list;
  focus_servers : string list;

  (* Настройки тестирования *)
  generate_tests : bool;
  test_timeout : int;
  validate_restart : bool;
}

let default_plugin_config = {
  enabled = true;
  severity_override = None;
  custom_rules = [];
}

let default_config = {
  config_file = None;
  output_format = Text;
  severity_threshold = LOW;
  color_output = true;
  plugins = [];
  enable_dependency_checks = true;
  enable_conflict_checks = true;
  custom_dependency_rules = [];
  verbose = false;
  show_skipped = false;
  output_file = None;
  include_patterns = [];
  exclude_patterns = [];
  focus_servers = [];
  generate_tests = false;
  test_timeout = 10;
  validate_restart = true;
}
