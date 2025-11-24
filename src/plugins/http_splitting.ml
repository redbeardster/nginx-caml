open Ast
open Warnings

module HttpSplitting : Plugin = struct
  let name = "http_splitting"
  let version = "1.0"

  let contains_unsafe_chars value =
    let value_str = match value with
      | String s -> s
      | Variable v -> v
      | _ -> ""
    in
    String.contains value_str '\n' ||
    String.contains value_str '\r' ||
    String.contains value_str '%'

  let check_rewrite_directive directive =
    match directive.args with
    | _ :: replacement :: _ ->
        if contains_unsafe_chars replacement then
          Some {
            severity = HIGH;
            name = "http_splitting";
            description = "Possible HTTP Response Splitting in rewrite rule";
            reason = "Rewrite replacement contains unsafe characters";
            line = Some directive.line;
            file = Some directive.file;
            directive = Some directive;
            additional_info = [
              ("directive", "rewrite");
              ("vulnerability", "HTTP Response Splitting");
              ("risk", "Attackers can inject HTTP headers")
            ]
          }
        else
          None
    | _ -> None

  let check_return_directive directive =
    match directive.args with
    | [String url] ->
        if contains_unsafe_chars (String url) then
          Some {
            severity = HIGH;
            name = "http_splitting";
            description = "Possible HTTP Response Splitting in return directive";
            reason = "Return URL contains unsafe characters";
            line = Some directive.line;
            file = Some directive.file;
            directive = Some directive;
            additional_info = [
              ("directive", "return");
              ("vulnerability", "HTTP Response Splitting")
            ]
          }
        else
          None
    | _ -> None

  let rec check_directives directives =
    List.fold_left (fun acc directive ->
      match directive.name with
      | "rewrite" ->
          (match check_rewrite_directive directive with
           | Some warning -> warning :: acc
           | None -> acc)
      | "return" ->
          (match check_return_directive directive with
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
