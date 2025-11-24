%{
open Ast
%}

%token <string> WORD STRING QUOTED_STRING VARIABLE LEVEL
%token <int> NUMBER SIZE
%token <float> FLOAT
%token <bool> BOOL

%token HTTP SERVER LOCATION EVENTS IF UPSTREAM STREAM TYPES MAP GEO LIMIT_EXCEPT
%token INCLUDE REWRITE RETURN SET PROXY_PASS FASTCGI_PASS ROOT ALIAS TRY_FILES
%token ACCESS_LOG ERROR_LOG LISTEN SERVER_NAME CLIENT_MAX_BODY_SIZE GZIP SSL RESOLVER
%token ELSE BREAK LAST PERMANENT REDIRECT

%token LBRACE RBRACE SEMICOLON LBRACKET RBRACKET LPAREN RPAREN NEWLINE EOF

%start main
%type <Ast.nginx_config> main

%%

main:
  | directives blocks EOF {
      let main_config = Simple $1 in
      let servers, http_blocks, events_blocks, stream_blocks, upstreams, maps, geos = $2 in
      {
        main_config;
        servers;
        http_blocks;
        events_blocks;
        stream_blocks;
        upstreams;
        maps;
        geos;
        includes = extract_includes $1
      }
    }

directives:
  | /* empty */ { [] }
  | directives directive { $2 :: $1 }

directive:
  | words SEMICOLON { create_directive (List.rev $1) }
  | INCLUDE file_path SEMICOLON { create_directive ["include"; $2] }
  | REWRITE pattern replacement flag SEMICOLON { create_directive ("rewrite" :: $2 :: $3 :: $4) }
  | RETURN return_value SEMICOLON { create_directive ("return" :: $2) }
  | SET variable value SEMICOLON { create_directive ["set"; $2; $3] }

file_path:
  | STRING { $1 }
  | QUOTED_STRING { $1 }

pattern:
  | regex { $1 }
  | STRING { $1 }

regex:
  | '~' STRING { "~ " ^ $2 }
  | '~' '*' STRING { "~* " ^ $3 }
  | '!' '~' STRING { "!~ " ^ $3 }
  | '!' '~' '*' STRING { "!~* " ^ $4 }

replacement:
  | STRING { $1 }
  | URL { $1 }

URL:
  | STRING { $1 }
  | VARIABLE { $1 }

flag:
  | /* empty */ { [] }
  | flag FLAG_WORD { $2 :: $1 }

FLAG_WORD:
  | "permanent" { "permanent" }
  | "redirect" { "redirect" }
  | "last" { "last" }
  | "break" { "break" }

return_value:
  | NUMBER { string_of_int $1 }
  | NUMBER STRING { string_of_int $1 ^ " " ^ $2 }
  | STRING { $1 }

value:
  | STRING { $1 }
  | NUMBER { string_of_int $1 }
  | VARIABLE { $1 }
  | BOOL { if $1 then "on" else "off" }

words:
  | word { [$1] }
  | words word { $1 @ [$2] }

word:
  | WORD { $1 }
  | STRING { $1 }
  | QUOTED_STRING { $1 }
  | VARIABLE { $1 }
  | NUMBER { string_of_int $1 }
  | FLOAT { string_of_float $1 }
  | SIZE { string_of_int $1 }
  | BOOL { if $1 then "on" else "off" }
  | LEVEL { $1 }

blocks:
  | /* empty */ { ([], [], [], [], [], [], []) }
  | blocks block {
      let s, h, e, st, u, m, g = $1 in
      let s', h', e', st', u', m', g' = $2 in
      (s @ s', h @ h', e @ e', st @ st', u @ u', m @ m', g @ g')
    }

block:
  | http_block { ([], [$1], [], [], [], [], []) }
  | server_block { ([$1], [], [], [], [], [], []) }
  | events_block { ([], [], [$1], [], [], [], []) }
  | stream_block { ([], [], [], [$1], [], [], []) }
  | upstream_block { ([], [], [], [], [$1], [], []) }
  | map_block { ([], [], [], [], [], [$1], []) }
  | geo_block { ([], [], [], [], [], [], [$1]) }

http_block:
  | HTTP LBRACE http_content RBRACE { Block [{ directive = create_simple_directive "http"; children = $3 }] }

http_content:
  | directives server_blocks locations other_blocks {
      let servers_config = List.map (fun s -> Block [s]) $2 in
      let locations_config = List.map (fun l -> Block [l]) $3 in
      let other_config = $4 in
      Simple (List.concat [$1; servers_config; locations_config; other_config])
    }

server_blocks:
  | /* empty */ { [] }
  | server_blocks server_block { $1 @ [$2] }

server_block:
  | SERVER LBRACE server_content RBRACE {
      Block [{ directive = create_simple_directive "server"; children = $3 }]
    }

server_content:
  | directives locations limit_except_blocks if_blocks {
      let locations_config = List.map (fun l -> Block [l]) $2 in
      let limit_except_config = List.map (fun le -> Block [le]) $3 in
      let if_config = List.map (fun i -> Block [i]) $4 in
      Simple (List.concat [$1; locations_config; limit_except_config; if_config])
    }

locations:
  | /* empty */ { [] }
  | locations location { $1 @ [$2] }

location:
  | LOCATION location_modifier? STRING LBRACE location_content RBRACE {
      let args = match $2 with
        | Some modifier -> [modifier; $3]
        | None -> [$3]
      in
      Block [{ directive = { create_simple_directive "location" with args = List.map (fun a -> String a) args }; children = $5 }]
    }

location_modifier:
  | "=" { "=" }
  | "~" { "~" }
  | "~*" { "~*" }
  | "^~" { "^~" }
  | "@" { "@" }

location_content:
  | directives if_blocks {
      let if_config = List.map (fun i -> Block [i]) $2 in
      Simple ($1 @ if_config)
    }

limit_except_blocks:
  | /* empty */ { [] }
  | limit_except_blocks limit_except_block { $1 @ [$2] }

limit_except_block:
  | LIMIT_EXCEPT methods LBRACE directives RBRACE {
      Block [{ directive = { create_simple_directive "limit_except" with args = List.map (fun m -> String m) $2 }; children = Simple $4 }]
    }

methods:
  | WORD { [$1] }
  | methods WORD { $1 @ [$2] }

if_blocks:
  | /* empty */ { [] }
  | if_blocks if_block { $1 @ [$2] }

if_block:
  | IF condition LBRACE directives RBRACE {
      Block [{ directive = { create_simple_directive "if" with args = [$2] }; children = Simple $4 }]
    }

condition:
  | STRING { $1 }
  | VARIABLE { $1 }
  | condition AND condition { $1 ^ " && " ^ $3 }
  | condition OR condition { $1 ^ " || " ^ $3 }
  | '(' condition ')' { "(" ^ $2 ^ ")" }

(* Upstream блоки *)
upstream_block:
  | UPSTREAM name=LBRACE upstream_servers RBRACE {
      Block [{ directive = { create_simple_directive "upstream" with args = [String $2] }; children = Simple $3 }]
    }

upstream_servers:
  | directives server_definitions { $1 @ $2 }

server_definitions:
  | /* empty */ { [] }
  | server_definitions SERVER upstream_server_params SEMICOLON {
      $1 @ [create_directive ("server" :: $3)]
    }

upstream_server_params:
  | upstream_param { [$1] }
  | upstream_server_params upstream_param { $1 @ [$2] }

upstream_param:
  | STRING { $1 }
  | WORD { $1 }
  | "weight" '=' NUMBER { "weight=" ^ string_of_int $3 }
  | "max_fails" '=' NUMBER { "max_fails=" ^ string_of_int $3 }
  | "fail_timeout" '=' NUMBER { "fail_timeout=" ^ string_of_int $3 }

(* Map блоки *)
map_block:
  | MAP map_variables LBRACE map_mappings RBRACE {
      Block [{ directive = { create_simple_directive "map" with args = $2 }; children = Simple $4 }]
    }

map_variables:
  | source_variable target_variable { [$1; $2] }

source_variable:
  | VARIABLE { $1 }
  | STRING { $1 }

target_variable:
  | VARIABLE { $1 }

map_mappings:
  | directives default_mapping mappings { $1 @ $2 @ $3 }

default_mapping:
  | "default" value SEMICOLON { [create_directive ["default"; $2]] }
  | /* empty */ { [] }

mappings:
  | /* empty */ { [] }
  | mappings mapping { $1 @ [$2] }

mapping:
  | key value SEMICOLON { create_directive [$1; $2] }

key:
  | STRING { $1 }
  | VARIABLE { $1 }
  | "~" regex_pattern { "~" ^ $2 }

regex_pattern:
  | STRING { $1 }

(* Geo блоки *)
geo_block:
  | GEO geo_variables LBRACE geo_mappings RBRACE {
      Block [{ directive = { create_simple_directive "geo" with args = $2 }; children = Simple $4 }]
    }

geo_variables:
  | variable ranges { [$1] @ $2 }

variable:
  | VARIABLE { $1 }

ranges:
  | /* empty */ { [] }
  | ranges range { $1 @ [$2] }

range:
  | STRING { $1 }

geo_mappings:
  | directives default_mapping geo_ranges { $1 @ $2 @ $3 }

geo_ranges:
  | /* empty */ { [] }
  | geo_ranges geo_range { $1 @ [$2] }

geo_range:
  | range value SEMICOLON { create_directive [$1; $2] }

(* Stream блоки *)
stream_block:
  | STREAM LBRACE stream_content RBRACE {
      Block [{ directive = create_simple_directive "stream"; children = $3 }]
    }

stream_content:
  | directives server_blocks {
      let servers_config = List.map (fun s -> Block [s]) $2 in
      Simple ($1 @ servers_config)
    }

events_block:
  | EVENTS LBRACE directives RBRACE {
      Block [{ directive = create_simple_directive "events"; children = Simple $3 }]
    }

other_blocks:
  | /* empty */ { [] }
  | other_blocks types_block { $1 @ [$2] }

types_block:
  | TYPES LBRACE types_mappings RBRACE {
      Block [{ directive = create_simple_directive "types"; children = Simple $3 }]
    }

types_mappings:
  | directives type_mappings { $1 @ $2 }

type_mappings:
  | /* empty */ { [] }
  | type_mappings type_mapping { $1 @ [$2] }

type_mapping:
  | mime_type extensions SEMICOLON { create_directive ($1 :: $2) }

mime_type:
  | STRING { $1 }

extensions:
  | extension { [$1] }
  | extensions extension { $1 @ [$2] }

extension:
  | WORD { $1 }

%%

(* Вспомогательные функции *)
let create_directive words =
  match words with
  | [] -> failwith "Empty directive"
  | name::args ->
      {
        name = name;
        args = List.map (fun a -> String a) args;
        line = symbol_start_pos () |> pos_lnum;
        file = ""
      }

let create_simple_directive name =
  {
    name = name;
    args = [];
    line = symbol_start_pos () |> pos_lnum;
    file = ""
  }

let extract_includes directives =
  List.fold_left (fun acc dir ->
    if dir.name = "include" then
      match dir.args with
      | [String path] -> path :: acc
      | _ -> acc
    else acc
  ) [] directives
