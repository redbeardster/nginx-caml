type dependency_rule = {
  name : string;
  description : string;
  check : Ast.nginx_config -> Warnings.warning list;
}

val get_rules : unit -> dependency_rule list
val check_all_dependencies : Ast.nginx_config -> Warnings.warning list
