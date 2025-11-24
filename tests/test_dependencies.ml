open Ast
open Nginx_parser
open Dependencies

let test_proxy_ssl_dependencies () =
  let config_str = "
http {
  server {
    location / {
      proxy_pass http://backend;
      proxy_ssl on;
      proxy_ssl_verify on;
    }
  }
}
" in
  match parse_string config_str with
  | Ok config ->
      let warnings = DirectiveDependencies.check_all_dependencies config in
      let proxy_warnings = List.filter (fun w -> w.name = "proxy_ssl_dependency") warnings in
      assert (List.length proxy_warnings > 0);
      Printf.printf "✓ proxy_ssl dependencies test passed\n"
  | Error e ->
      Printf.printf "✗ proxy_ssl dependencies test failed: %s\n" e.message;
      exit 1

let test_root_alias_conflict () =
  let config_str = "
server {
  location /static {
    root /var/www;
    alias /var/www/static;
  }
}
" in
  match parse_string config_str with
  | Ok config ->
      let warnings = ConflictChecker.check_all_conflicts config in
      let conflict_warnings = List.filter (fun w -> w.name = "root_alias_conflict") warnings in
      assert (List.length conflict_warnings > 0);
      Printf.printf "✓ root/alias conflict test passed\n"
  | Error e ->
      Printf.printf "✗ root/alias conflict test failed: %s\n" e.message;
      exit 1

let test_listen_duplicates () =
  let config_str = "
server {
  listen 80;
  server_name example.com;
}
server {
  listen 80;
  server_name example.org;
}
" in
  match parse_string config_str with
  | Ok config ->
      let warnings = ConflictChecker.check_all_conflicts config in
      let duplicate_warnings = List.filter (fun w -> w.name = "listen_duplicate") warnings in
      assert (List.length duplicate_warnings > 0);
      Printf.printf "✓ listen duplicates test passed\n"
  | Error e ->
      Printf.printf "✗ listen duplicates test failed: %s\n" e.message;
      exit 1

let run_dependency_tests () =
  test_proxy_ssl_dependencies ();
  test_root_alias_conflict ();
  test_listen_duplicates ();
  Printf.printf "All dependency tests completed!\n"

let () = run_dependency_tests ()
