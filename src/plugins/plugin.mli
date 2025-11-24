open Ast

module type Plugin = sig
  val name : string
  val version : string
  val audit : nginx_config -> Warnings.warning list
end

type plugin = (module Plugin)

val register_plugin : string -> plugin -> unit
val get_plugins : unit -> (string * plugin) list
