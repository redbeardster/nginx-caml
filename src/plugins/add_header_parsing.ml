open Ast
open Warnings

module AddHeaderParsing : Plugin = struct
  let name = "add_header_parsing"
  let version = "1.0"

  let contains_crlf value =
    let value_str = match value with
      | String s -> s
      | Variable v -> v
      | _ -> ""
    in
    let rec check_chars chars =
      match chars with
      | [] -> false
      | '\r' :: '\n' :: _ -> true
      | '\n' :: _ -> true
      | _ :: rest -> check_chars rest
    in
    check_chars (List.of_seq (String.to_seq value_str))

  let check_header_value header_name value directive =
    if contains_crlf value then
      Some {
        severity = HIGH;
        name = "add_header_parsing";
        description = "Possible HTTP Response Splitting vulnerability";
        reason = Printf.sprintf "Header '%s' contains CR/LF characters" header_name;
        line = Some directive.line;
        file = Some directive.file;
        directive = Some directive;
        additional_info = [
          ("header", header_name);
          ("value", match value with String s -> s | Variable v -> v | _ -> "");
          ("vulnerability", "HTTP Response Splitting")
        ]
      }
    else
      None

  let process_add_header_directive directive =
    match directive.args with
    | [String header_name; value] ->
        check_header_value header_name value directive
    | [Variable header_name; value] ->
        check_header_value header_name value directive
    | _ -> None

  let rec check_directives directives =
    List.fold_left (fun acc directive ->
      match directive.name with
      | "add_header" ->
          (match process_add_header_directive directive with
           | Some warning -> warning :: acc
           | None -> acc)
      | "proxy_set_header" ->
          (match directive.args with
           | [String header_name; value] when header_name <> "Host" ->
               (match check_header_value header_name value directive with
                | Some warning -> warning :: acc
                | None -> acc)
           | _ -> acc)
      | _ -> acc
    ) [] directives

  let rec check_config config =
    match config with
    | Simple directives -> check_directives directives
    | Block blocks ->
        List.fold_left (fun acc block ->
          let from_children = check_config block.children in
          let from_directive =
            if block.directive.name = "add_header" then
              match process_add_header_directive block.directive with
              | Some warning -> [warning]
              | None -> []
            else []
          in
          acc @ from_directive @ from_children
        ) [] blocks

  let check_server server =
    let from_server = check_config server.server_config in
    let from_locations =
      List.fold_left (fun acc location ->
        acc @ check_config location.location_config
      ) [] server.locations
    in
    from_server @ from_locations

  let audit config =
    let from_main = check_config config.main_config in
    let from_http_blocks =
      List.fold_left (fun acc http_block ->
        acc @ check_config http_block
      ) [] config.http_blocks
    in
    let from_servers =
      List.fold_left (fun acc server ->
        acc @ check_server server
      ) [] config.servers
    in
    from_main @ from_http_blocks @ from_servers
end
