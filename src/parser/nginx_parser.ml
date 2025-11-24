open Ast

type parse_error = {
  line : int;
  message : string;
  file : string;
}

exception Parse_error of parse_error

let set_file_for_directives file config =
  let rec process_directive dir =
    { dir with file = file }
  in

  let rec process_config = function
    | Simple directives -> Simple (List.map process_directive directives)
    | Block blocks -> Block (List.map process_block blocks)

  and process_block block =
    { block with
      directive = process_directive block.directive;
      children = process_config block.children
    }
  in

  let process_server server =
    { server with
      server_directive = process_directive server.server_directive;
      locations = List.map process_location server.locations;
      server_config = process_config server.server_config
    }

  and process_location location =
    { location with
      location_directive = process_directive location.location_directive;
      location_config = process_config location.location_config
    }
  in

  { config with
    main_config = process_config config.main_config;
    servers = List.map process_server config.servers;
    http_blocks = List.map process_config config.http_blocks;
    events_blocks = List.map process_config config.events_blocks;
    stream_blocks = config.stream_blocks;
    upstreams = config.upstreams;
    maps = config.maps;
    geos = config.geos;
    includes = config.includes;
  }

let parse_string input =
  try
    let lexbuf = Lexing.from_string input in
    lexbuf.lex_curr_p <- { lexbuf.lex_curr_p with pos_fname = "string" };
    let config = Parser.main Lexer.token lexbuf in
    Ok (set_file_for_directives "string" config)
  with
  | Lexer.Lexical_error msg ->
      Error { line = 0; message = "Lexical error: " ^ msg; file = "string" }
  | Parser.Error ->
      Error { line = 0; message = "Syntax error"; file = "string" }

let parse_file filename =
  try
    let chan = open_in filename in
    try
      let lexbuf = Lexing.from_channel chan in
      lexbuf.lex_curr_p <- { lexbuf.lex_curr_p with pos_fname = filename };
      let config = Parser.main Lexer.token lexbuf in
      close_in chan;
      Ok (set_file_for_directives filename config)
    with e ->
      close_in chan;
      raise e
  with
  | Sys_error msg ->
      Error { line = 0; message = "File error: " ^ msg; file = filename }
  | Lexer.Lexical_error msg ->
      Error { line = 0; message = "Lexical error: " ^ msg; file = filename }
  | Parser.Error ->
      Error { line = 0; message = "Syntax error"; file = filename }

let print_parse_result = function
  | Ok config ->
      Printf.printf "Successfully parsed configuration\n";
      Printf.printf "Servers: %d\n" (List.length config.servers);
      Printf.printf "HTTP blocks: %d\n" (List.length config.http_blocks)
  | Error err ->
      Printf.eprintf "Parse error in %s at line ~%d: %s\n"
        err.file err.line err.message
