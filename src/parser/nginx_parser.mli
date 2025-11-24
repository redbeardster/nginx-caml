type parse_error = {
  line : int;
  message : string;
  file : string;
}

exception Parse_error of parse_error

val parse_string : string -> (Ast.nginx_config, parse_error) result
val parse_file : string -> (Ast.nginx_config, parse_error) result
val print_parse_result : (Ast.nginx_config, parse_error) result -> unit
