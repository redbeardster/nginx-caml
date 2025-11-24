open Ast

module type Plugin = sig
  val name : string
  val version : string
  val audit : nginx_config -> Warnings.warning list
end

type plugin = (module Plugin)

let plugins : (string * plugin) list ref = ref []

let register_plugin name plugin =
  plugins := (name, plugin) :: !plugins

let get_plugins () = !plugins
