open Plugin

let register_all_plugins () =
  register_plugin "add_header_parsing" (module Add_header_parsing.AddHeaderParsing);
  register_plugin "host_spoofing" (module Host_spoofing.HostSpoofing);
  register_plugin "ssl_stapling" (module Ssl_stapling.SslStapling);
  register_plugin "ssi" (module Ssi.SSI);
  register_plugin "method_override" (module Method_override.MethodOverride);
  register_plugin "referrer_policy" (module Referrer_policy.ReferrerPolicy);
  register_plugin "valid_referers" (module Valid_referers.ValidReferers);
  register_plugin "http_splitting" (module Http_splitting.HttpSplitting);
  register_plugin "add_header_redefinition" (module Add_header_redefinition.AddHeaderRedefinition)
