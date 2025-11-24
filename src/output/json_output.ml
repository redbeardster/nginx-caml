open Yojson.Basic
open Ast
open Warnings

type json_report = {
  metadata : json_metadata;
  summary : json_summary;
  warnings : json_warning list;
  dependencies : json_dependency list;
  recommendations : json_recommendation list;
}

and json_metadata = {
  timestamp : string;
  gixy_version : string;
  config_file : string;
  analysis_duration : float;
  nginx_version : string option;
}

and json_summary = {
  total_warnings : int;
  warnings_by_severity : (string * int) list;
  enabled_plugins : string list;
  scanned_files : string list;
  servers_count : int;
  locations_count : int;
}

and json_warning = {
  id : string;
  name : string;
  severity : string;
  description : string;
  reason : string;
  file : string option;
  line : int option;
  directive : string option;
  plugin : string;
  additional_info : (string * string) list;
  remediation : string option;
  references : string list;
}

and json_dependency = {
  dependency_name : string;
  description : string;
  status : string; (* "satisfied", "warning", "error" *)
  details : (string * string) list;
}

and json_recommendation = {
  category : string;
  priority : string;
  description : string;
  action : string;
  impact : string;
}

let severity_to_string = function
  | LOW -> "low"
  | MEDIUM -> "medium"
  | HIGH -> "high"
  | CRITICAL -> "critical"

let get_current_timestamp () =
  let open Unix in
  let time = time () in
  let tm = gmtime time in
  Printf.sprintf "%04d-%02d-%02dT%02d:%02d:%02dZ"
    (tm.tm_year + 1900) (tm.tm_mon + 1) tm.tm_mday
    tm.tm_hour tm.tm_min tm.tm_sec

let warning_to_json warning =
  let directive_str = match warning.directive with
    | Some dir -> Some (Printf.sprintf "%s %s" dir.name
        (String.concat " " (List.map (function
          | String s -> s
          | Number n -> string_of_int n
          | Float f -> string_of_float f
          | Boolean b -> if b then "on" else "off"
          | Array arr -> String.concat " " (List.map (function String s -> s | _ -> "") arr)
          | Variable v -> v
          | Size s -> string_of_int s
        ) dir.args)))
    | None -> None
  in

  let remediation = match warning.name with
    | "add_header_parsing" ->
        Some "Remove CR/LF characters from header values or use proper encoding"
    | "host_spoofing" ->
        Some "Use proxy_set_header Host $host or $http_host instead of $proxy_host"
    | "ssl_stapling" ->
        Some "Configure ssl_stapling_verify on and set resolver for proper OCSP validation"
    | "http_splitting" ->
        Some "Sanitize user input in rewrite rules and return directives"
    | "root_alias_conflict" ->
        Some "Use either root or alias directive, not both in the same location"
    | _ -> None
  in

  let references = match warning.name with
    | "add_header_parsing" ->
        ["https://nginx.org/en/docs/http/ngx_http_headers_module.html#add_header"]
    | "http_splitting" ->
        ["https://www.acunetix.com/websitesecurity/http-response-splitting/"]
    | "ssl_stapling" ->
        ["https://nginx.org/en/docs/http/ngx_http_ssl_module.html#ssl_stapling"]
    | _ -> []
  in

  {
    id = Printf.sprintf "%s_%d" warning.name (Option.value warning.line ~default:0);
    name = warning.name;
    severity = severity_to_string warning.severity;
    description = warning.description;
    reason = warning.reason;
    file = warning.file;
    line = warning.line;
    directive = directive_str;
    plugin = warning.name;
    additional_info = warning.additional_info;
    remediation = remediation;
    references = references;
  }

let create_summary warnings scanned_files servers_count locations_count enabled_plugins =
  let total_warnings = List.length warnings in
  let warnings_by_severity =
    let counts = Hashtbl.create 4 in
    List.iter (fun w ->
      let severity_str = severity_to_string w.severity in
      Hashtbl.replace counts severity_str
        ((Hashtbl.find_opt counts severity_str |> Option.value ~default:0) + 1)
    ) warnings;
    Hashtbl.fold (fun k v acc -> (k, v) :: acc) counts []
  in

  {
    total_warnings;
    warnings_by_severity;
    enabled_plugins;
    scanned_files;
    servers_count;
    locations_count;
  }

let extract_scanned_files config =
  let files = Hashtbl.create 10 in
  let add_file file = if file <> "" then Hashtbl.replace files file () in

  let rec process_config config =
    match config with
    | Ast.Simple directives ->
        List.iter (fun dir -> add_file dir.file) directives
    | Ast.Block blocks ->
        List.iter (fun block ->
          add_file block.directive.file;
          process_config block.children
        ) blocks
  in

  process_config config.main_config;
  List.iter process_config config.http_blocks;
  List.iter (fun server ->
    add_file server.server_directive.file;
    process_config server.server_config;
    List.iter (fun location ->
      add_file location.location_directive.file;
      process_config location.location_config
    ) server.locations
  ) config.servers;

  Hashtbl.fold (fun k _ acc -> k :: acc) files []

let generate_json_report ?(duration=0.0) ?nginx_version config warnings enabled_plugins =
  let scanned_files = extract_scanned_files config in
  let servers_count = List.length config.servers in
  let locations_count =
    List.fold_left (fun acc server -> acc + List.length server.locations) 0 config.servers
  in

  let metadata = {
    timestamp = get_current_timestamp ();
    gixy_version = "1.0.0";
    config_file = "nginx.conf";
    analysis_duration = duration;
    nginx_version = nginx_version;
  } in

  let summary = create_summary warnings scanned_files servers_count locations_count enabled_plugins in

  let json_warnings = List.map warning_to_json warnings in

  let dependencies = [] in
  let recommendations = [] in

  {
    metadata;
    summary;
    warnings = json_warnings;
    dependencies;
    recommendations;
  }

let json_warning_to_yojson w =
  `Assoc [
    ("id", `String w.id);
    ("name", `String w.name);
    ("severity", `String w.severity);
    ("description", `String w.description);
    ("reason", `String w.reason);
    ("file", (match w.file with Some f -> `String f | None -> `Null));
    ("line", (match w.line with Some l -> `Int l | None -> `Null));
    ("directive", (match w.directive with Some d -> `String d | None -> `Null));
    ("plugin", `String w.plugin);
    ("additional_info", `Assoc (List.map (fun (k, v) -> (k, `String v)) w.additional_info));
    ("remediation", (match w.remediation with Some r -> `String r | None -> `Null));
    ("references", `List (List.map (fun r -> `String r) w.references));
  ]

let json_summary_to_yojson s =
  `Assoc [
    ("total_warnings", `Int s.total_warnings);
    ("warnings_by_severity", `Assoc (List.map (fun (k, v) -> (k, `Int v)) s.warnings_by_severity));
    ("enabled_plugins", `List (List.map (fun p -> `String p) s.enabled_plugins));
    ("scanned_files", `List (List.map (fun f -> `String f) s.scanned_files));
    ("servers_count", `Int s.servers_count);
    ("locations_count", `Int s.locations_count);
  ]

let json_metadata_to_yojson m =
  `Assoc [
    ("timestamp", `String m.timestamp);
    ("gixy_version", `String m.gixy_version);
    ("config_file", `String m.config_file);
    ("analysis_duration", `Float m.analysis_duration);
    ("nginx_version", (match m.nginx_version with Some v -> `String v | None -> `Null));
  ]

let json_dependency_to_yojson d =
  `Assoc [
    ("dependency_name", `String d.dependency_name);
    ("description", `String d.description);
    ("status", `String d.status);
    ("details", `Assoc (List.map (fun (k, v) -> (k, `String v)) d.details));
  ]

let json_recommendation_to_yojson r =
  `Assoc [
    ("category", `String r.category);
    ("priority", `String r.priority);
    ("description", `String r.description);
    ("action", `String r.action);
    ("impact", `String r.impact);
  ]

let report_to_yojson report =
  `Assoc [
    ("metadata", json_metadata_to_yojson report.metadata);
    ("summary", json_summary_to_yojson report.summary);
    ("warnings", `List (List.map json_warning_to_yojson report.warnings));
    ("dependencies", `List (List.map json_dependency_to_yojson report.dependencies));
    ("recommendations", `List (List.map json_recommendation_to_yojson report.recommendations));
  ]

let output_json_report ?(pretty=true) report =
  let json = report_to_yojson report in
  if pretty then
    Yojson.Basic.pretty_to_string json
  else
    Yojson.Basic.to_string json

let save_json_report filename report =
  let json = report_to_yojson report in
  let chan = open_out filename in
  Yojson.Basic.pretty_to_channel chan json;
  close_out chan
