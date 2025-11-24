open Ast
open Warnings

module MethodOverride : Plugin = struct
  let name = "method_override"
  let version = "1.0"

  let has_method_override = ref false
  let has_limit_except = ref false

  let reset_flags () =
    has_method_override := false;
    has_limit_except := false

  let check_directives directives =
    List.iter (fun directive ->
      match directive.name with
      | "method_override" ->
          (match directive.args with
           | [String method_name] when method_name <> "" -> has_method_override := true
           | _ -> ())
      | "limit_except" -> has_limit_except := true
      | _ -> ()
    ) directives

  let rec check_config config =
    match config with
    | Simple directives -> check_directives directives
    | Block blocks -> List.iter (fun block -> check_config block.children) blocks

  let check_location location =
    reset_flags ();
    check_config location.location_config;

    if !has_method_override && not !has_limit_except then
      Some {
        severity = HIGH;
        name = "method_override";
        description = "HTTP method override without proper access control";
        reason = "method_override allows changing HTTP method without limit_except restrictions";
        line = Some location.location_directive.line;
        file = Some location.location_directive.file;
        directive = Some location.location_directive;
        additional_info = [
          ("method_override", "enabled");
          ("limit_except", "disabled");
          ("risk", "Method tampering vulnerability")
        ]
      }
    else
      None

  let audit config =
    List.fold_left (fun acc server ->
      acc @ List.filter_map check_location server.locations
    ) [] config.servers
end
