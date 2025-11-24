type auditor

val create :
  ?disabled:string list ->
  ?severity:Warnings.severity ->
  ?check_deps:bool ->
  ?check_conflicts:bool ->
  unit -> auditor

val audit : auditor -> Ast.nginx_config -> Warnings.warning list
