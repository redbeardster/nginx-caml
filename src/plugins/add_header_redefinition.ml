open Ast
open Warnings

module AddHeaderRedefinition : Plugin = struct
  let name = "add_header_redefinition"
  let version = "1.0"

  type header_info = {
    header_name : string;
    line : int;
    file : string;
    locations : string list;
  }

  let collect_headers config =
    let headers = Hashtbl.create 10 in

    let process_directive location_path directive =
      match directive.name with
      | "add_header" ->
          (match directive.args with
           | [String header_name; _] ->
               let key = String.lowercase_ascii header_name in
               if Hashtbl.mem headers key then
                 let existing = Hashtbl.find headers key in
                 Hashtbl.replace headers key {
                   existing with
                   locations = location_path :: existing.locations
                 }
               else
                 Hashtbl.add headers key {
                   header_name = header_name;
                   line = directive.line;
                   file = directive.file;
                   locations = [location_path]
                 }
           | _ -> ())
      | _ -> ()
    in

    let rec process_config location_path config =
      match config with
      | Simple directives ->
          List.iter (process_directive location_path) directives
      | Block blocks ->
          List.iter (fun block ->
            let new_path = location_path ^ "/" ^ block.directive.name in
            process_config new_path block.children
          ) blocks
    in

    process_config "main" config.main_config;

    List.iter (fun http_block ->
      process_config "http" http_block
    ) config.http_blocks;

    List.iter (fun server ->
      let server_path = "server:" ^ (match server.server_config with
        | Simple directives ->
            (List.find_opt (fun d -> d.name = "server_name") directives
             |> Option.map (fun d -> match d.args with String s -> s | _ -> "unknown")
             |> Option.value ~default:"unknown")
        | _ -> "unknown"
      ) in
      process_config server_path server.server_config;

      List.iter (fun location ->
        let loc_path = server_path ^ location.location_directive.name in
        process_config loc_path location.location_config
      ) server.locations
    ) config.servers;

    headers

  let audit config =
    let headers = collect_headers config in
    let warnings = ref [] in

    Hashtbl.iter (fun _ header_info ->
      if List.length header_info.locations > 1 then
        let warning = {
          severity = LOW;
          name = "add_header_redefinition";
          description = "Header redefined in multiple locations";
          reason = Printf.sprintf "Header '%s' is defined in %d locations"
                    header_info.header_name (List.length header_info.locations);
          line = Some header_info.line;
          file = Some header_info.file;
          directive = None;
          additional_info = [
            ("header", header_info.header_name);
            ("locations", String.concat ", " header_info.locations);
            ("count", string_of_int (List.length header_info.locations))
          ]
        } in
        warnings := warning :: !warnings
    ) headers;

    !warnings
end
