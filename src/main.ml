open Ast
open Auditor
open Warnings
open Nginx_parser
open Plugin
open Config
open Config_manager
open Output_json

let () = register_all_plugins ()

let load_user_config () =
  let config_file =
    if Array.length Sys.argv >= 3 then Some Sys.argv.(2)
    else None
  in

  match config_file with
  | Some file when Sys.file_exists file ->
      (try
         let user_config = Config_parser.load_config file in
         create_runtime_config user_config
       with Config_parser.Config_error msg ->
         Printf.eprintf "Config error: %s\n" msg;
         exit 1)
  | Some file ->
      Printf.eprintf "Config file not found: %s\n" file;
      exit 1
  | None ->
      let default_user_config = Config_generator.generate_default_config () in
      create_runtime_config default_user_config

let process_nginx_config runtime_config nginx_filename =
  let start_time = Unix.gettimeofday () in
  match Nginx_parser.parse_file nginx_filename with
  | Ok config ->
      let end_time = Unix.gettimeofday () in
      let duration = end_time -. start_time in
      let filtered_config = apply_server_focus runtime_config config in
      let auditor_config = create_auditor_config runtime_config in
      let warnings = Auditor.audit auditor_config filtered_config in
      let filtered_warnings = filter_warnings runtime_config warnings in
      (filtered_warnings, Some duration, config)
  | Error err ->
      Printf.eprintf "Failed to parse %s: %s\n" err.file err.message;
      ([], None, {
        main_config = Simple [];
        servers = [];
        http_blocks = [];
        events_blocks = [];
        stream_blocks = [];
        upstreams = [];
        maps = [];
        geos = [];
        includes = [];
      })

let print_text_report warnings =
  if List.length warnings = 0 then
    Printf.printf "No issues found. Configuration looks good!\n"
  else
    let sorted_warnings = List.sort (fun w1 w2 ->
      compare w2.severity w1.severity
    ) warnings in

    List.iter (fun w ->
      let severity_str = match w.severity with
        | LOW -> "LOW"
        | MEDIUM -> "MEDIUM"
        | HIGH -> "HIGH"
        | CRITICAL -> "CRITICAL"
      in
      let color = match w.severity with
        | LOW -> "\027[34m"
        | MEDIUM -> "\027[33m"
        | HIGH -> "\027[31m"
        | CRITICAL -> "\027[35m"
      in
      let reset = "\027[0m" in

      Printf.printf "%s[%s] %s%s\n" color severity_str w.name reset;
      Printf.printf "  Description: %s\n" w.description;
      Printf.printf "  Reason: %s\n" w.reason;
      (match w.line with
       | Some line -> Printf.printf "  Location: %s:%d\n" (Option.value w.file ~default:"unknown") line
       | None -> ());
      List.iter (fun (k, v) ->
        if k <> "vulnerability" then
          Printf.printf "  %s: %s\n" k v
      ) w.additional_info;
      Printf.printf "\n"
    ) sorted_warnings

let main () =
  if Array.length Sys.argv < 2 then (
    Printf.eprintf "Usage: %s <nginx_config_file> [gixy_config.json]\n" Sys.argv.(0);
    Printf.eprintf "  or: %s --generate-config <output_file>\n" Sys.argv.(0);
    exit 1
  );

  if Sys.argv.(1) = "--generate-config" then (
    if Array.length Sys.argv >= 3 then
      let template = Config_generator.generate_config_template () in
      Config_generator.save_config template Sys.argv.(2);
      Printf.printf "Configuration template saved to: %s\n" Sys.argv.(2)
    else
      Printf.eprintf "Usage: %s --generate-config <output_file>\n" Sys.argv.(0)
  ) else (
    let nginx_config_file = Sys.argv.(1) in
    let runtime_config = load_user_config () in

    if runtime_config.base_config.verbose then
      Printf.printf "Analyzing: %s\n" nginx_config_file;

    let (warnings, duration, config) = process_nginx_config runtime_config nginx_config_file in

    (* Вывод в выбранном формате *)
    match runtime_config.base_config.output_format with
    | Text ->
        print_text_report warnings
    | JSON ->
        let enabled_plugins = List.map fst runtime_config.enabled_plugins in
        let report = generate_json_report
          ?duration
          config
          warnings
          enabled_plugins
        in
        let json_output = output_json_report report in
        (match runtime_config.base_config.output_file with
         | Some filename ->
             save_json_report filename report;
             if runtime_config.base_config.verbose then
               Printf.printf "JSON report saved to: %s\n" filename
         | None ->
             print_string json_output)
    | _ ->
        Printf.eprintf "Output format not yet implemented\n"

    (* Проверка безопасного перезапуска *)
    if runtime_config.base_config.validate_restart then
      let critical_warnings =
        List.filter (fun w -> w.severity = CRITICAL) warnings
      in
      if critical_warnings <> [] then
        Printf.eprintf "\n🚨 CRITICAL: %d critical issues found. Restart NOT recommended!\n"
          (List.length critical_warnings)
  )

let () = main ()
