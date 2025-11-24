open Ast
open Warnings

module HostSpoofing : Plugin = struct
  let name = "host_spoofing"
  let version = "1.0"

  let is_unsafe_host_header server =
    let has_proxy_set_header = ref false in
    let has_host_header = ref false in

    let check_directives directives =
      List.iter (fun directive ->
        match directive.name with
        | "proxy_set_header" ->
            (match directive.args with
             | [String "Host"; String value] ->
                 if value = "$host" || value = "$http_host" then
                   has_host_header := true
             | _ -> ());
            has_proxy_set_header := true
        | _ -> ()
      ) directives
    in

    let rec check_config config =
      match config with
      | Simple directives -> check_directives directives
      | Block blocks -> List.iter (fun block -> check_config block.children) blocks
    in

    check_config server.server_config;
    List.iter (fun location -> check_config location.location_config) server.locations;

    !has_proxy_set_header && not !has_host_header

  let create_warning server =
    {
      severity = MEDIUM;
      name = "host_spoofing";
      description = "Possible Host header spoofing vulnerability";
      reason = "proxy_set_header Host directive with unsafe value";
      line = Some server.server_directive.line;
      file = Some server.server_directive.file;
      directive = Some server.server_directive;
      additional_info = [
        ("server_name", match server.server_config with
          | Simple directives ->
              (List.find_opt (fun d -> d.name = "server_name") directives
               |> Option.map (fun d -> match d.args with String s -> s | _ -> "")
               |> Option.value ~default:"unknown")
          | _ -> "unknown");
        ("vulnerability", "Host Header Injection")
      ]
    }

  let audit config =
    List.fold_left (fun acc server ->
      if is_unsafe_host_header server then
        create_warning server :: acc
      else
        acc
    ) [] config.servers
end
