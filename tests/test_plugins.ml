open Ast
open Nginx_parser

let test_add_header_parsing () =
  let config_str = "
http {
  server {
    listen 80;
    add_header X-Test 'value\r\nInjection: true';
    location / {
      add_header X-Another 'safe_value';
    }
  }
}
" in
  match parse_string config_str with
  | Ok config ->
      let warnings = AddHeaderParsing.audit config in
      let crlf_warnings = List.filter (fun w ->
        List.exists (fun (k,v) -> k = "vulnerability" && v = "HTTP Response Splitting") w.additional_info
      ) warnings in
      assert (List.length crlf_warnings = 1);
      Printf.printf "✓ add_header_parsing test passed\n"
  | Error e ->
      Printf.printf "✗ add_header_parsing test failed: %s\n" e.message;
      exit 1

let test_host_spoofing () =
  let config_str = "
server {
  listen 80;
  server_name example.com;
  proxy_set_header Host $proxy_host;
}
" in
  match parse_string config_str with
  | Ok config ->
      let warnings = HostSpoofing.audit config in
      assert (List.length warnings = 1);
      Printf.printf "✓ host_spoofing test passed\n"
  | Error e ->
      Printf.printf "✗ host_spoofing test failed: %s\n" e.message;
      exit 1

let test_ssl_stapling () =
  let config_str = "
server {
  listen 443 ssl;
  ssl on;
  ssl_stapling on;
}
" in
  match parse_string config_str with
  | Ok config ->
      let warnings = SslStapling.audit config in
      assert (List.length warnings > 0);
      Printf.printf "✓ ssl_stapling test passed\n"
  | Error e ->
      Printf.printf "✗ ssl_stapling test failed: %s\n" e.message;
      exit 1

let run_plugin_tests () =
  test_add_header_parsing ();
  test_host_spoofing ();
  test_ssl_stapling ();
  Printf.printf "All plugin tests completed!\n"

let () = run_plugin_tests ()
