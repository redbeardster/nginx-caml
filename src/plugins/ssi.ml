open Ast
open Warnings

module SSI : Plugin = struct
  let name = "ssi"
  let version = "1.0"

  let has_ssi = ref false
  let has_ssi_last_modified = ref false
  let has_ssi_min_file_chunk_size = ref false

  let reset_flags () =
    has_ssi := false;
    has_ssi_last_modified := false;
    has_ssi_min_file_chunk_size := false

  let check_directives directives =
    List.iter (fun directive ->
      match directive.name with
      | "ssi" ->
          (match directive.args with
           | [String "on"] -> has_ssi := true
           | [Boolean true] -> has_ssi := true
           | _ -> ())
      | "ssi_last_modified" ->
          (match directive.args with
           | [String "on"] -> has_ssi_last_modified := true
           | [Boolean true] -> has_ssi_last_modified := true
           | _ -> ())
      | "ssi_min_file_chunk_size" -> has_ssi_min_file_chunk_size := true
      | _ -> ()
    ) directives

  let rec check_config config =
    match config with
    | Simple directives -> check_directives directives
    | Block blocks -> List.iter (fun block -> check_config block.children) blocks

  let check_location location =
    reset_flags ();
    check_config location.location_config;

    if !has_ssi && not !has_ssi_last_modified && not !has_ssi_min_file_chunk_size then
      Some {
        severity = MEDIUM;
        name = "ssi";
        description = "SSI enabled without ssi_last_modified or ssi_min_file_chunk_size";
        reason = "SSI can cause performance issues without proper configuration";
        line = Some location.location_directive.line;
        file = Some location.location_directive.file;
        directive = Some location.location_directive;
        additional_info = [
          ("ssi", "enabled");
          ("ssi_last_modified", string_of_bool !has_ssi_last_modified);
          ("ssi_min_file_chunk_size", string_of_bool !has_ssi_min_file_chunk_size)
        ]
      }
    else
      None

  let audit config =
    let from_locations =
      List.fold_left (fun acc server ->
        acc @ List.filter_map check_location server.locations
      ) [] config.servers
    in
    from_locations
end
