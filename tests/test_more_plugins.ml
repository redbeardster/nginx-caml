open Ast
open Nginx_parser

let test_ssi () =
  let config_str = "
server {
  location / {
    ssi on;
  }
}
" in
  match parse_string config_str with
  | Ok config ->
      let warnings = SSI.audit config in
      assert (List.length warnings > 0);
      Printf.printf "✓ SSI test passed\n"
  | Error e ->
      Printf.printf "✗ SSI test failed: %s\n" e.message;
      exit 1

let test_method_override () =
  let config_str = "
server {
  location /api {
    method_override POST;
  }
}
" in
  match parse_string config_str with
  | Ok config ->
      let warnings = MethodOverride.audit config in
      assert (List.length warnings > 0);
      Printf.printf "✓ method_override test passed\n"
  | Error e ->
      Printf.printf "✗ method_override test failed: %s\n" e.message;
      exit 1

let test_http_splitting () =
  let config_str = "
server {
  rewrite ^ /redirect%0d%0aHeader:Injected permanent;
}
" in
  match parse_string config_str with
  | Ok config ->
      let warnings = HttpSplitting.audit config in
      assert (List.length warnings > 0);
      Printf.printf "✓ http_splitting test passed\n"
  | Error e ->
      Printf.printf "✗ http_splitting test failed: %s\n" e.message;
      exit 1

let run_all_tests () =
  test_ssi ();
  test_method_override ();
  test_http_splitting ();
  Printf.printf "All additional plugin tests completed!\n"

let () = run_all_tests ()
