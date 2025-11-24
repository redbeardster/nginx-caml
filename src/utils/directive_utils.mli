val find_directive : string -> Ast.directive list -> Ast.directive option
val find_directives : string -> Ast.directive list -> Ast.directive list
val get_directive_value : Ast.directive -> string option
val has_directive : string -> Ast.config -> bool
val extract_listen_ports : Ast.server -> string list
