open Ast
open Warnings

module SslStapling : Plugin = struct
  let name = "ssl_stapling"
  let version = "1.0"

  let has_ssl = ref false
  let has_stapling = ref false
  let has_stapling_verify = ref false
  let has_resolver = ref false

  let reset_flags () =
    has_ssl := false;
    has_stapling := false;
    has_stapling_verify := false;
    has_resolver := false

  let check_directives directives =
    List.iter (fun directive ->
      match directive.name with
      | "ssl" ->
          (match directive.args with
           | [String "on"] -> has_ssl := true
           | [Boolean true] -> has_ssl := true
           | _ -> ())
      | "ssl_stapling" ->
          (match directive.args with
           | [String "on"] -> has_stapling := true
           | [Boolean true] -> has_stapling := true
           | _ -> ())
      | "ssl_stapling_verify" ->
          (match directive.args with
           | [String "on"] -> has_stapling_verify := true
           | [Boolean true] -> has_stapling_verify := true
           | _ -> ())
      | "resolver" -> has_resolver := true
      | _ -> ()
    ) directives

  let rec check_config config =
    match config with
    | Simple directives -> check_directives directives
    | Block blocks -> List.iter (fun block -> check_config block.children) blocks

  let check_server server =
    reset_flags ();
    check_config server.server_config;
    List.iter (fun location -> check_config location.location_config) server.locations;

    if !has_ssl && !has_stapling && (!has_stapling_verify || not !has_resolver) then
      Some {
        severity = MEDIUM;
        name = "ssl_stapling";
        description = "Insecure SSL stapling configuration";
        reason = "ssl_stapling enabled without ssl_stapling_verify or resolver";
        line = Some server.server_directive.line;
        file = Some server.server_directive.file;
        directive = Some server.server_directive;
        additional_info = [
          ("ssl", string_of_bool !has_ssl);
          ("ssl_stapling", string_of_bool !has_stapling);
          ("ssl_stapling_verify", string_of_bool !has_stapling_verify);
          ("resolver", string_of_bool !has_resolver)
        ]
      }
    else
      None

  let audit config =
    List.fold_left (fun acc server ->
      match check_server server with
      | Some warning -> warning :: acc
      | None -> acc
    ) [] config.servers
end
