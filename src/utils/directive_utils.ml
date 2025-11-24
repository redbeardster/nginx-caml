open Ast

let find_directive name directives =
  List.find_opt (fun d -> d.name = name) directives

let find_directives name directives =
  List.filter (fun d -> d.name = name) directives

let get_directive_value directive =
  match directive.args with
  | [String value] -> Some value
  | [Boolean value] -> Some (if value then "on" else "off")
  | [Number value] -> Some (string_of_int value)
  | _ -> None

let has_directive name config =
  let rec search = function
    | Simple directives -> List.exists (fun d -> d.name = name) directives
    | Block blocks -> List.exists (fun b -> search b.children) blocks
  in
  search config

let extract_listen_ports server =
  let extract_from_directives directives =
    List.fold_left (fun acc directive ->
      if directive.name = "listen" then
        match directive.args with
        | [String port] -> port :: acc
        | [Number port] -> string_of_int port :: acc
        | [String addr; String port] -> port :: acc
        | [String addr; Number port] -> string_of_int port :: acc
        | _ -> acc
      else acc
    ) [] directives
  in

  let from_server =
    match server.server_config with
    | Simple directives -> extract_from_directives directives
    | Block blocks ->
        List.fold_left (fun acc block ->
          acc @ extract_from_directives (match block.children with Simple ds -> ds | _ -> [])
        ) [] blocks
  in
  from_server
