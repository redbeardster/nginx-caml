open Ast
open Warnings

type dependency_rule = {
  name : string;
  description : string;
  check : nginx_config -> warning list;
}

module DirectiveDependencies : sig
  val get_rules : unit -> dependency_rule list
  val check_all_dependencies : nginx_config -> warning list
end = struct

  let proxy_ssl_dependencies config =
    let warnings = ref [] in

    let check_server server =
      let has_proxy_ssl = ref false in
      let has_ssl_verify = ref false in
      let has_ssl_trusted_certificate = ref false in

      let check_directives directives =
        List.iter (fun directive ->
          match directive.name with
          | "proxy_ssl" ->
              (match directive.args with
               | [String "on"] -> has_proxy_ssl := true
               | [Boolean true] -> has_proxy_ssl := true
               | _ -> ())
          | "proxy_ssl_verify" ->
              (match directive.args with
               | [String "on"] -> has_ssl_verify := true
               | [Boolean true] -> has_ssl_verify := true
               | _ -> ())
          | "proxy_ssl_trusted_certificate" -> has_ssl_trusted_certificate := true
          | _ -> ()
        ) directives
      in

      let rec check_config cfg =
        match cfg with
        | Simple directives -> check_directives directives
        | Block blocks -> List.iter (fun block -> check_config block.children) blocks
      in

      check_config server.server_config;
      List.iter (fun location -> check_config location.location_config) server.locations;

      if !has_proxy_ssl && !has_ssl_verify && not !has_ssl_trusted_certificate then
        let warning = {
          severity = MEDIUM;
          name = "proxy_ssl_dependency";
          description = "proxy_ssl verification enabled without trusted certificate";
          reason = "proxy_ssl_verify requires proxy_ssl_trusted_certificate for proper validation";
          line = Some server.server_directive.line;
          file = Some server.server_directive.file;
          directive = Some server.server_directive;
          additional_info = [
            ("proxy_ssl", "enabled");
            ("proxy_ssl_verify", "enabled");
            ("proxy_ssl_trusted_certificate", "missing");
            ("risk", "SSL verification may fail")
          ]
        } in
        warnings := warning :: !warnings
    in

    List.iter check_server config.servers;
    !warnings

  let gzip_buffer_dependencies config =
    let warnings = ref [] in

    let check_gzip_config directives =
      let has_gzip = ref false in
      let has_gzip_buffers = ref false in
      let has_gzip_buffer_size = ref false in

      List.iter (fun directive ->
        match directive.name with
        | "gzip" ->
            (match directive.args with
             | [String "on"] -> has_gzip := true
             | [Boolean true] -> has_gzip := true
             | _ -> ())
        | "gzip_buffers" -> has_gzip_buffers := true
        | "gzip_buffer_size" -> has_gzip_buffer_size := true
        | _ -> ()
      ) directives;

      if !has_gzip && not !has_gzip_buffers && not !has_gzip_buffer_size then
        let warning = {
          severity = LOW;
          name = "gzip_buffer_dependency";
          description = "gzip enabled without buffer configuration";
          reason = "gzip without buffer settings may cause performance issues";
          line = None;
          file = None;
          directive = None;
          additional_info = [
            ("gzip", "enabled");
            ("gzip_buffers", "not set");
            ("gzip_buffer_size", "not set");
            ("recommendation", "Set gzip_buffers for optimal performance")
          ]
        } in
        warnings := warning :: !warnings
    in

    let rec check_config cfg =
      match cfg with
      | Simple directives -> check_gzip_config directives
      | Block blocks -> List.iter (fun block -> check_config block.children) blocks
    in

    check_config config.main_config;
    List.iter check_config config.http_blocks;
    !warnings

  let client_body_buffer_dependencies config =
    let warnings = ref [] in

    let check_client_body_config directives =
      let has_client_max_body_size = ref false in
      let has_client_body_buffer_size = ref false in
      let max_body_size = ref 0 in

      List.iter (fun directive ->
        match directive.name with
        | "client_max_body_size" ->
            (match directive.args with
             | [String size] ->
                 has_client_max_body_size := true;
                 (try max_body_size := int_of_string size with _ -> ())
             | [Number size] ->
                 has_client_max_body_size := true;
                 max_body_size := size
             | _ -> ())
        | "client_body_buffer_size" -> has_client_body_buffer_size := true
        | _ -> ()
      ) directives;

      if !has_client_max_body_size && not !has_client_body_buffer_size && !max_body_size > 8192 then
        let warning = {
          severity = MEDIUM;
          name = "client_body_buffer_dependency";
          description = "Large client body size without buffer configuration";
          reason = "Large client_max_body_size without client_body_buffer_size may cause memory issues";
          line = None;
          file = None;
          directive = None;
          additional_info = [
            ("client_max_body_size", string_of_int !max_body_size);
            ("client_body_buffer_size", "not set");
            ("recommendation", "Set client_body_buffer_size for large file uploads")
          ]
        } in
        warnings := warning :: !warnings
    in

    let rec check_config cfg =
      match cfg with
      | Simple directives -> check_client_body_config directives
      | Block blocks -> List.iter (fun block -> check_config block.children) blocks
    in

    check_config config.main_config;
    List.iter check_config config.http_blocks;
    List.iter (fun server -> check_config server.server_config) config.servers;
    !warnings

  let ssl_session_cache_dependencies config =
    let warnings = ref [] in

    let check_ssl_config directives =
      let has_ssl = ref false in
      let has_ssl_session_cache = ref false in
      let has_ssl_session_timeout = ref false in

      List.iter (fun directive ->
        match directive.name with
        | "ssl" ->
            (match directive.args with
             | [String "on"] -> has_ssl := true
             | [Boolean true] -> has_ssl := true
             | _ -> ())
        | "ssl_session_cache" -> has_ssl_session_cache := true
        | "ssl_session_timeout" -> has_ssl_session_timeout := true
        | _ -> ()
      ) directives;

      if !has_ssl && (not !has_ssl_session_cache || not !has_ssl_session_timeout) then
        let warning = {
          severity = LOW;
          name = "ssl_session_dependency";
          description = "SSL enabled without session configuration";
          reason = "SSL without session cache and timeout may impact performance";
          line = None;
          file = None;
          directive = None;
          additional_info = [
            ("ssl", "enabled");
            ("ssl_session_cache", if !has_ssl_session_cache then "set" else "not set");
            ("ssl_session_timeout", if !has_ssl_session_timeout then "set" else "not set");
            ("recommendation", "Configure ssl_session_cache and ssl_session_timeout")
          ]
        } in
        warnings := warning :: !warnings
    in

    let rec check_config cfg =
      match cfg with
      | Simple directives -> check_ssl_config directives
      | Block blocks -> List.iter (fun block -> check_config block.children) blocks
    in

    List.iter check_config config.http_blocks;
    List.iter (fun server -> check_config server.server_config) config.servers;
    !warnings

  let proxy_cache_dependencies config =
    let warnings = ref [] in

    let check_proxy_cache_location location =
      let has_proxy_pass = ref false in
      let has_proxy_cache = ref false in
      let has_proxy_cache_valid = ref false in

      let check_directives directives =
        List.iter (fun directive ->
          match directive.name with
          | "proxy_pass" -> has_proxy_pass := true
          | "proxy_cache" -> has_proxy_cache := true
          | "proxy_cache_valid" -> has_proxy_cache_valid := true
          | _ -> ()
        ) directives
      in

      let rec check_config cfg =
        match cfg with
        | Simple directives -> check_directives directives
        | Block blocks -> List.iter (fun block -> check_config block.children) blocks
      in

      check_config location.location_config;

      if !has_proxy_pass && !has_proxy_cache && not !has_proxy_cache_valid then
        let warning = {
          severity = LOW;
          name = "proxy_cache_dependency";
          description = "Proxy cache enabled without cache validity settings";
          reason = "proxy_cache without proxy_cache_valid may cache responses indefinitely";
          line = Some location.location_directive.line;
          file = Some location.location_directive.file;
          directive = Some location.location_directive;
          additional_info = [
            ("proxy_pass", "enabled");
            ("proxy_cache", "enabled");
            ("proxy_cache_valid", "not set");
            ("risk", "Uncontrolled cache growth")
          ]
        } in
        warnings := warning :: !warnings
    in

    List.iter (fun server ->
      List.iter check_proxy_cache_location server.locations
    ) config.servers;
    !warnings

  let limit_req_zone_dependencies config =
    let warnings = ref [] in

    let has_limit_req_zone = ref false in
    let has_limit_req = ref false in

    let check_main_directives directives =
      List.iter (fun directive ->
        match directive.name with
        | "limit_req_zone" -> has_limit_req_zone := true
        | _ -> ()
      ) directives
    in

    let check_location location =
      let check_directives directives =
        List.iter (fun directive ->
          match directive.name with
          | "limit_req" -> has_limit_req := true
          | _ -> ()
        ) directives
      in

      let rec check_config cfg =
        match cfg with
        | Simple directives -> check_directives directives
        | Block blocks -> List.iter (fun block -> check_config block.children) blocks
      in

      check_config location.location_config
    in

    (match config.main_config with
     | Simple directives -> check_main_directives directives
     | Block blocks -> ());

    List.iter (fun server ->
      List.iter check_location server.locations
    ) config.servers;

    if !has_limit_req_zone && not !has_limit_req then
      let warning = {
        severity = LOW;
        name = "limit_req_dependency";
        description = "limit_req_zone defined but not used";
        reason = "limit_req_zone without limit_req directives is ineffective";
        line = None;
        file = None;
        directive = None;
        additional_info = [
          ("limit_req_zone", "defined");
          ("limit_req", "not used");
          ("recommendation", "Add limit_req directives to locations")
        ]
      } in
      warnings := warning :: !warnings;

    !warnings

  let resolver_dependencies config =
    let warnings = ref [] in

    let has_proxy_pass = ref false in
    let has_resolver = ref false in

    let check_location location =
      let check_directives directives =
        List.iter (fun directive ->
          match directive.name with
          | "proxy_pass" ->
              (match directive.args with
               | [String url] when String.contains url '$' -> has_proxy_pass := true
               | _ -> ())
          | "resolver" -> has_resolver := true
          | _ -> ()
        ) directives
      in

      let rec check_config cfg =
        match cfg with
        | Simple directives -> check_directives directives
        | Block blocks -> List.iter (fun block -> check_config block.children) blocks
      in

      check_config location.location_config
    in

    let check_server server =
      let check_directives directives =
        List.iter (fun directive ->
          match directive.name with
          | "resolver" -> has_resolver := true
          | _ -> ()
        ) directives
      in

      let rec check_config cfg =
        match cfg with
        | Simple directives -> check_directives directives
        | Block blocks -> List.iter (fun block -> check_config block.children) blocks
      in

      check_config server.server_config;
      List.iter check_location server.locations
    in

    List.iter check_server config.servers;

    if !has_proxy_pass && not !has_resolver then
      let warning = {
        severity = MEDIUM;
        name = "resolver_dependency";
        description = "Dynamic proxy_pass without resolver";
        reason = "proxy_pass with variables requires resolver for DNS resolution";
        line = None;
        file = None;
        directive = None;
        additional_info = [
          ("proxy_pass", "with variables");
          ("resolver", "not set");
          ("risk", "DNS resolution failures")
        ]
      } in
      warnings := warning :: !warnings;

    !warnings

  let rules = [
    {
      name = "proxy_ssl_dependencies";
      description = "Check proxy SSL verification dependencies";
      check = proxy_ssl_dependencies;
    };
    {
      name = "gzip_buffer_dependencies";
      description = "Check gzip buffer configuration";
      check = gzip_buffer_dependencies;
    };
    {
      name = "client_body_buffer_dependencies";
      description = "Check client body buffer dependencies";
      check = client_body_buffer_dependencies;
    };
    {
      name = "ssl_session_dependencies";
      description = "Check SSL session configuration";
      check = ssl_session_cache_dependencies;
    };
    {
      name = "proxy_cache_dependencies";
      description = "Check proxy cache configuration";
      check = proxy_cache_dependencies;
    };
    {
      name = "limit_req_dependencies";
      description = "Check limit_req zone usage";
      check = limit_req_zone_dependencies;
    };
    {
      name = "resolver_dependencies";
      description = "Check resolver for dynamic proxy_pass";
      check = resolver_dependencies;
    };
  ]

  let get_rules () = rules

  let check_all_dependencies config =
    List.fold_left (fun acc rule ->
      acc @ rule.check config
    ) [] rules
end
