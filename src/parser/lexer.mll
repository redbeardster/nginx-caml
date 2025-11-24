{
open Parser
exception Lexical_error of string
}

let whitespace = [' ' '\t']
let newline = ['\r' '\n'] | "\r\n"
let digit = ['0'-'9']
let letter = ['a'-'z' 'A'-'Z' '_']
let special = ['/' '.' '-' '*' '~' '=' '|' ':' '?' '&' ';' '#' '@' '!' '%' '+' '^' '$']
let variable = '$' letter (letter | digit | '_')*
let string_char = [^ '"' '\\' '\n'] | '\\' _

rule token = parse
  | whitespace+    { token lexbuf }
  | newline        { NEWLINE }
  | '#' [^ '\n']*  { token lexbuf }
  | '"'            { read_string (Buffer.create 16) lexbuf }
  | '\''           { read_single_quoted_string (Buffer.create 16) lexbuf }
  | '{'            { LBRACE }
  | '}'            { RBRACE }
  | ';'            { SEMICOLON }
  | '['            { LBRACKET }
  | ']'            { RBRACKET }
  | '('            { LPAREN }
  | ')'            { RPAREN }

  (* Блоки и контексты *)
  | "http"         { HTTP }
  | "server"       { SERVER }
  | "location"     { LOCATION }
  | "events"       { EVENTS }
  | "if"           { IF }
  | "upstream"     { UPSTREAM }
  | "stream"       { STREAM }
  | "types"        { TYPES }
  | "map"          { MAP }
  | "geo"          { GEO }
  | "limit_except" { LIMIT_EXCEPT }

  (* Директивы *)
  | "include"      { INCLUDE }
  | "rewrite"      { REWRITE }
  | "return"       { RETURN }
  | "set"          { SET }
  | "proxy_pass"   { PROXY_PASS }
  | "fastcgi_pass" { FASTCGI_PASS }
  | "root"         { ROOT }
  | "alias"        { ALIAS }
  | "try_files"    { TRY_FILES }
  | "access_log"   { ACCESS_LOG }
  | "error_log"    { ERROR_LOG }
  | "listen"       { LISTEN }
  | "server_name"  { SERVER_NAME }
  | "client_max_body_size" { CLIENT_MAX_BODY_SIZE }
  | "gzip"         { GZIP }
  | "ssl"          { SSL }
  | "resolver"     { RESOLVER }

  (* Условия *)
  | "if"           { IF }
  | "else"         { ELSE }
  | "break"        { BREAK }
  | "last"         { LAST }
  | "permanent"    { PERMANENT }
  | "redirect"     { REDIRECT }

  (* Переменные nginx *)
  | variable as var { VARIABLE var }

  (* Значения *)
  | "on" | "off" as b { BOOL (b = "on") }
  | "yes" | "no" as b { BOOL (b = "yes") }
  | "true" | "false" as b { BOOL (b = "true") }
  | "none" | "blocked" | "debug" | "info" | "notice" | "warn" | "error" | "crit" | "alert" | "emerg" as level { LEVEL level }

  | digit+ ('.' digit+)? as num {
      try NUMBER (int_of_string num)
      with _ -> FLOAT (float_of_string num)
    }
  | digit+ ['k','K'] as num { SIZE (int_of_string (String.sub num 0 (String.length num - 1)) * 1024) }
  | digit+ ['m','M'] as num { SIZE (int_of_string (String.sub num 0 (String.length num - 1)) * 1024 * 1024) }
  | digit+ ['g','G'] as num { SIZE (int_of_string (String.sub num 0 (String.length num - 1)) * 1024 * 1024 * 1024) }

  | letter (letter | digit | special)* as word { WORD word }
  | eof            { EOF }
  | _              { raise (Lexical_error ("Unexpected char: " ^ Lexing.lexeme lexbuf)) }

and read_string buf = parse
  | '"'            { STRING (Buffer.contents buf) }
  | '\\' '"'       { Buffer.add_char buf '"'; read_string buf lexbuf }
  | '\\' '\\'      { Buffer.add_char buf '\\'; read_string buf lexbuf }
  | '\\' 'n'       { Buffer.add_char buf '\n'; read_string buf lexbuf }
  | '\\' 't'       { Buffer.add_char buf '\t'; read_string buf lexbuf }
  | '\\' 'r'       { Buffer.add_char buf '\r'; read_string buf lexbuf }
  | string_char    { Buffer.add_char buf (Lexing.lexeme lexbuf).[0]; read_string buf lexbuf }
  | eof            { raise (Lexical_error "Unterminated string") }

and read_single_quoted_string buf = parse
  | '\''           { QUOTED_STRING (Buffer.contents buf) }
  | '\\' '\''      { Buffer.add_char buf '\''; read_single_quoted_string buf lexbuf }
  | [^ '\'' '\\']+ { Buffer.add_string buf (Lexing.lexeme lexbuf); read_single_quoted_string buf lexbuf }
  | eof            { raise (Lexical_error "Unterminated single-quoted string") }
