open Ast
open Warnings
open Dependencies

type auditor = {
  enabled_plugins : (module Plugin.Plugin) list;
  disabled_plugins : string list;
  severity_filter : severity option;
  check_dependencies : bool;
  check_conflicts : bool;
}

let create ?(disabled=[]) ?severity ?(check_deps=true) ?(check_conflicts=true) () =
  let all_plugins =
    List.map snd (Plugin.get_plugins ())
    |> List.filter (fun (module P : Plugin.Plugin) ->
        not (List.mem P.name disabled)
      )
  in
  {
    enabled_plugins = all_plugins;
    disabled_plugins = disabled;
    severity_filter = severity;
    check_dependencies = check_deps;
    check_conflicts = check_conflicts;
  }

let audit auditor config =
  let plugin_warnings =
    List.concat_map (fun (module P : Plugin.Plugin) ->
      P.audit config
    ) auditor.enabled_plugins
  in

  let dependency_warnings =
    if auditor.check_dependencies then
      DirectiveDependencies.check_all_dependencies config
    else []
  in

  let conflict_warnings =
    if auditor.check_conflicts then
      ConflictChecker.check_all_conflicts config
    else []
  in

  let all_warnings = plugin_warnings @ dependency_warnings @ conflict_warnings in

  match auditor.severity_filter with
  | Some min_severity ->
      List.filter (fun w -> w.severity >= min_severity) all_warnings
  | None -> all_warnings
