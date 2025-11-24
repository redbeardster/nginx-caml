open Ast
open Warnings

module ValidReferers : Plugin = struct
  let name = "valid_referers"
  let version = "1.0"

  let has_valid_referers = ref false
  let has_referer_ignore = ref false

  let reset_flags () =
    has_valid_referers := false;
    has_referer_ignore := false

  let check_directives directives =
    List.iter (fun directive ->
      match directive.name with
      | "valid_referers" -> has_valid_referers := true
      | "referer_ignore" -> has_referer_ignore := true
      | _ -> ()
    ) directives

  let rec check_config config =
    match config with
    | Simple directives -> check_directives directives
    | Block blocks -> List.iter (fun block -> check_config block.children) blocks

  let check_location location =
    reset_flags ();
    check_config location.location_config;

    if !has_valid_referers && not !has_referer_ignore then
      Some {
        severity = LOW;
        name = "valid_referers";
        description = "valid_referers without referer_ignore";
        reason = "Referer validation may block legitimate requests without ignore rules";
        line = Some location.location_directive.line;
        file = Some location.location_directive.file;
        directive = Some location.location_directive;
        additional_info = [
          ("valid_referers", "enabled");
          ("referer_ignore", "disabled");
          ("recommendation", "Consider adding referer_ignore for common cases")
        ]
      }
    else
      None

  let audit config =
    List.fold_left (fun acc server ->
      acc @ List.filter_map check_location server.locations
    ) [] config.servers
end
