open Config

type runtime_config = {
  base_config : config;
  enabled_plugins : (string * plugin_config) list;
  disabled_plugins : string list;
  effective_severity : Warnings.severity;
}

let create_runtime_config user_config =
  let enabled_plugins =
    List.filter (fun (name, plugin_cfg) -> plugin_cfg.enabled) user_config.plugins
  in

  let disabled_plugins =
    List.filter_map (fun (name, plugin_cfg) ->
      if not plugin_cfg.enabled then Some name else None
    ) user_config.plugins
  in

  let effective_severity = user_config.severity_threshold in

  {
    base_config = user_config;
    enabled_plugins = enabled_plugins;
    disabled_plugins = disabled_plugins;
    effective_severity = effective_severity;
  }

let get_plugin_config runtime_config plugin_name =
  match List.assoc_opt plugin_name runtime_config.enabled_plugins with
  | Some cfg -> cfg
  | None -> default_plugin_config

let should_include_warning runtime_config warning =
  let severity_ok = warning.severity >= runtime_config.effective_severity in

  let plugin_ok =
    match List.assoc_opt warning.name runtime_config.enabled_plugins with
    | Some plugin_cfg ->
        (match plugin_cfg.severity_override with
         | Some min_severity -> warning.severity >= min_severity
         | None -> true)
    | None -> true
  in

  let location_ok =
    match warning.directive with
    | Some dir ->
        let file_matches =
          if runtime_config.base_config.include_patterns = [] then true
          else
            List.exists (fun pattern ->
              Str.string_match (Str.regexp pattern) dir.file 0
            ) runtime_config.base_config.include_patterns
        in

        let file_excluded =
          List.exists (fun pattern ->
            Str.string_match (Str.regexp pattern) dir.file 0
          ) runtime_config.base_config.exclude_patterns
        in

        file_matches && not file_excluded
    | None -> true
  in

  severity_ok && plugin_ok && location_ok

let filter_warnings runtime_config warnings =
  List.filter (should_include_warning runtime_config) warnings

let apply_server_focus runtime_config (nginx_config : Ast.nginx_config) =
  if runtime_config.base_config.focus_servers = [] then
    nginx_config
  else
    let filtered_servers =
      List.filter (fun server ->
        let server_name =
          match server.server_config with
          | Ast.Simple directives ->
              List.find_opt (fun d -> d.name = "server_name") directives
              |> Option.map (fun d ->
                  match d.args with
                  | [Ast.String s] -> s
                  | _ -> ""
                )
              |> Option.value ~default:""
          | _ -> ""
        in
        List.mem server_name runtime_config.base_config.focus_servers
      ) nginx_config.servers
    in
    { nginx_config with servers = filtered_servers }

let create_auditor_config runtime_config =
  Auditor.create
    ~disabled:runtime_config.disabled_plugins
    ~severity:runtime_config.effective_severity
    ~check_deps:runtime_config.base_config.enable_dependency_checks
    ~check_conflicts:runtime_config.base_config.enable_conflict_checks
    ()
