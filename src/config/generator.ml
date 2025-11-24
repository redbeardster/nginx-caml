open Config

let generate_default_config () =
  let plugins = [
    ("add_header_parsing", default_plugin_config);
    ("host_spoofing", default_plugin_config);
    ("ssl_stapling", default_plugin_config);
    ("ssi", default_plugin_config);
    ("method_override", default_plugin_config);
    ("referrer_policy", default_plugin_config);
    ("valid_referers", default_plugin_config);
    ("http_splitting", default_plugin_config);
    ("add_header_redefinition", default_plugin_config);
  ] in

  { default_config with plugins = plugins }

let save_config config filename =
  let open Yojson.Basic in

  let plugin_to_json (name, plugin_cfg) =
    let fields = [
      ("enabled", `Bool plugin_cfg.enabled);
    ] in
    let fields = match plugin_cfg.severity_override with
      | Some severity ->
          let severity_str = match severity with
            | Warnings.LOW -> "low" | Warnings.MEDIUM -> "medium" | Warnings.HIGH -> "high" | Warnings.CRITICAL -> "critical"
          in
          ("severity", `String severity_str) :: fields
      | None -> fields
    in
    let fields = if plugin_cfg.custom_rules <> [] then
        ("custom_rules", `Assoc (List.map (fun (k, v) -> (k, `String v)) plugin_cfg.custom_rules)) :: fields
      else fields
    in
    `Assoc fields
  in

  let json = `Assoc [
    ("output_format", `String (match config.output_format with
      | Text -> "text" | JSON -> "json" | HTML -> "html" | XML -> "xml" | JUnit -> "junit"));
    ("severity_threshold", `String (match config.severity_threshold with
      | Warnings.LOW -> "low" | Warnings.MEDIUM -> "medium" | Warnings.HIGH -> "high" | Warnings.CRITICAL -> "critical"));
    ("color_output", `Bool config.color_output);
    ("plugins", `Assoc (List.map plugin_to_json config.plugins));
    ("enable_dependency_checks", `Bool config.enable_dependency_checks);
    ("enable_conflict_checks", `Bool config.enable_conflict_checks);
    ("custom_dependency_rules", `List (List.map (fun r -> `String r) config.custom_dependency_rules));
    ("verbose", `Bool config.verbose);
    ("show_skipped", `Bool config.show_skipped);
    ("output_file", match config.output_file with
      | Some file -> `String file
      | None -> `Null);
    ("include_patterns", `List (List.map (fun p -> `String p) config.include_patterns));
    ("exclude_patterns", `List (List.map (fun p -> `String p) config.exclude_patterns));
    ("focus_servers", `List (List.map (fun s -> `String s) config.focus_servers));
    ("generate_tests", `Bool config.generate_tests);
    ("test_timeout", `Int config.test_timeout);
    ("validate_restart", `Bool config.validate_restart);
  ] in

  let chan = open_out filename in
  Yojson.Basic.pretty_to_channel chan json;
  close_out chan

let generate_config_template () =
  { default_config with
    plugins = [
      ("add_header_parsing", { default_plugin_config with enabled = true });
      ("host_spoofing", { default_plugin_config with enabled = true });
      ("ssl_stapling", { default_plugin_config with severity_override = Some Warnings.HIGH });
      ("ssi", { default_plugin_config with enabled = false });
      ("method_override", default_plugin_config);
    ];
    severity_threshold = Warnings.MEDIUM;
    enable_dependency_checks = true;
    enable_conflict_checks = true;
    output_format = JSON;
    verbose = true;
    generate_tests = true;
  }
