open Ast
open Warnings

module ReferrerPolicy : Plugin = struct
  let name = "referrer_policy"
  let version = "1.0"

  let unsafe_referrer_values = [
    "unsafe-url";
    "";  (* empty string *)
    "no-referrer-when-downgrade"  (* default, but considered unsafe *)
  ]

  let safe_referrer_values = [
    "no-referrer";
    "same-origin";
    "strict-origin";
    "strict-origin-when-cross-origin"
  ]

  let is_unsafe_referrer value =
    List.mem value unsafe_referrer_values

  let process_add_header_directive directive =
    match directive.args with
    | [String "Referrer-Policy"; String value] ->
        if is_unsafe_referrer value then
          Some {
            severity = LOW;
            name = "referrer_policy";
            description = "Unsafe Referrer-Policy header value";
            reason = Printf.sprintf "Referrer-Policy '%s' may leak referrer information" value;
            line = Some directive.line;
            file = Some directive.file;
            directive = Some directive;
            additional_info = [
              ("header", "Referrer-Policy");
              ("value", value);
              ("recommendation", "Use 'no-referrer', 'same-origin', or 'strict-origin-when-cross-origin'")
            ]
          }
        else
          None
    | _ -> None

  let rec check_directives directives =
    List.fold_left (fun acc directive ->
      match directive.name with
      | "add_header" ->
          (match process_add_header_directive directive with
           | Some warning -> warning :: acc
           | None -> acc)
      | _ -> acc
    ) [] directives

  let rec check_config config =
    match config with
    | Simple directives -> check_directives directives
    | Block blocks ->
        List.fold_left (fun acc block ->
          acc @ check_config block.children
        ) [] blocks

  let audit config =
    let from_main = check_config config.main_config in
    let from_http_blocks =
      List.fold_left (fun acc http_block ->
        acc @ check_config http_block
      ) [] config.http_blocks
    in
    let from_servers =
      List.fold_left (fun acc server ->
        let from_server = check_config server.server_config in
        let from_locations =
          List.fold_left (fun acc location ->
            acc @ check_config location.location_config
          ) [] server.locations
        in
        acc @ from_server @ from_locations
      ) [] config.servers
    in
    from_main @ from_http_blocks @ from_servers
end
