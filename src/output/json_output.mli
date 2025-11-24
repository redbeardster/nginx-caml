type json_report

val generate_json_report :
  ?duration:float ->
  ?nginx_version:string ->
  Ast.nginx_config ->
  Warnings.warning list ->
  string list ->
  json_report

val output_json_report : ?pretty:bool -> json_report -> string
val save_json_report : string -> json_report -> unit
