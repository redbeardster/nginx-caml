type runtime_config

val create_runtime_config : Config.config -> runtime_config
val get_plugin_config : runtime_config -> string -> Config.plugin_config
val filter_warnings : runtime_config -> Warnings.warning list -> Warnings.warning list
val apply_server_focus : runtime_config -> Ast.nginx_config -> Ast.nginx_config
val create_auditor_config : runtime_config -> Auditor.auditor
