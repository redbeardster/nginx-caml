open Ast
open Warnings

module ConflictChecker : sig
  val check_all_conflicts : nginx_config -> warning list
end = struct

  let check_root_alias_conflicts config =
    let warnings = ref [] in

    let check_location location =
      let has_root = ref false in
      let has_alias = ref false in

      let check_directives directives =
        List.iter (fun directive ->
          match directive.name with
          | "root" -> has_root := true
          | "alias" -> has_alias := true
          | _ -> ()
        ) directives
      in

      let rec check_config cfg =
        match cfg with
        | Simple directives -> check_directives directives
        | Block blocks -> List.iter (fun block -> check_config block.children) blocks
      in

      check_config location.location_config;

      if !has_root && !has_alias then
        let warning = {
          severity = HIGH;
          name = "root_alias_conflict";
          description = "Both root and alias directives in same location";
          reason = "root and alias directives conflict and may cause unexpected behavior";
          line = Some location.location_directive.line;
          file = Some location.location_directive.file;
          directive = Some location.location_directive;
          additional_info = [
            ("root", "present");
            ("alias", "present");
            ("conflict", "path resolution conflict");
            ("recommendation", "Use either root or alias, not both")
          ]
        } in
        warnings := warning :: !warnings
    in

    List.iter (fun server ->
      List.iter check_location server.locations
    ) config.servers;
    !warnings

  let check_return_rewrite_conflicts config =
    let warnings = ref [] in

    let check_location location =
      let has_return = ref false in
      let has_rewrite = ref false in
      let return_line = ref 0 in

      let check_directives directives =
        List.iter (fun directive ->
          match directive.name with
          | "return" ->
              has_return := true;
              return_line := directive.line
          | "rewrite" -> has_rewrite := true
          | _ -> ()
        ) directives
      in

      let rec check_config cfg =
        match cfg with
        | Simple directives -> check_directives directives
        | Block blocks -> List.iter (fun block -> check_config block.children) blocks
      in

      check_config location.location_config;

      if !has_return && !has_rewrite then
        let warning = {
          severity = MEDIUM;
          name = "return_rewrite_conflict";
          description = "Both return and rewrite directives in same location";
          reason = "return terminates processing, rewrite may be ignored";
          line = Some !return_line;
          file = Some location.location_directive.file;
          directive = None;
          additional_info = [
            ("return", "present");
            ("rewrite", "present");
            ("conflict", "processing order conflict");
            ("recommendation", "Remove rewrite if return is intended to terminate processing")
          ]
        } in
        warnings := warning :: !warnings
    in

    List.iter (fun server ->
      List.iter check_location server.locations
    ) config.servers;
    !warnings

  let check_listen_duplicates config =
    let warnings = ref [] in
    let listen_ports = Hashtbl.create 10 in

    let record_listen server port line =
      if Hashtbl.mem listen_ports port then
        let existing = Hashtbl.find listen_ports port in
        let warning = {
          severity = MEDIUM;
          name = "listen_duplicate";
          description = "Duplicate listen port configuration";
          reason = Printf.sprintf "Port %s is used by multiple servers" port;
          line = Some line;
          file = Some server.server_directive.file;
          directive = Some server.server_directive;
          additional_info = [
            ("port", port);
            ("conflict", "port binding conflict");
            ("existing_server", existing);
            ("current_server", server.server_directive.file)
          ]
        } in
        warnings := warning :: !warnings
      else
        Hashtbl.add listen_ports port server.server_directive.file
    in

    let extract_listen_ports server =
      let extract_from_directives directives =
        List.iter (fun directive ->
          if directive.name = "listen" then
            match directive.args with
            | [String port] -> record_listen server port directive.line
            | [Number port] -> record_listen server (string_of_int port) directive.line
            | [String addr; String port] -> record_listen server port directive.line
            | [String addr; Number port] -> record_listen server (string_of_int port) directive.line
            | _ -> ()
        ) directives
      in

      let rec check_config cfg =
        match cfg with
        | Simple directives -> extract_from_directives directives
        | Block blocks -> List.iter (fun block -> check_config block.children) blocks
      in

      check_config server.server_config
    in

    List.iter extract_listen_ports config.servers;
    !warnings

  let check_all_conflicts config =
    let conflicts = ref [] in

    conflicts := !conflicts @ check_root_alias_conflicts config;
    conflicts := !conflicts @ check_return_rewrite_conflicts config;
    conflicts := !conflicts @ check_listen_duplicates config;

    !conflicts
end
