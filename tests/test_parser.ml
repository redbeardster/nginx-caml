open Ast
open Nginx_parser

let test_basic_parsing () =
  let config_str = "
http {
    server {
        listen 80;
        server_name example.com;

        location / {
            root /var/www;
            index index.html;
        }
    }
}
" in
  match parse_string config_str with
  | Ok config ->
      assert (List.length config.servers = 1);
      let server = List.hd config.servers in
      assert (List.length server.locations = 1);
      Printf.printf "✓ Basic parsing test passed\n"
  | Error e ->
      Printf.printf "✗ Basic parsing test failed: %s\n" e.message;
      exit 1

let test_add_header_parsing () =
  let config_str = "
server {
    add_header X-Test 'value';
    add_header X-Another 'safe_value';
}
" in
  match parse_string config_str with
  | Ok config ->
      let server = List.hd config.servers in
      (match server.server_config with
       | Simple directives ->
           let add_headers = List.filter (fun d -> d.name = "add_header") directives in
           assert (List.length add_headers = 2);
           Printf.printf "✓ Add header parsing test passed\n"
       | _ ->
           Printf.printf "✗ Add header parsing test failed: expected Simple directives\n";
           exit 1)
  | Error e ->
      Printf.printf "✗ Add header parsing test failed: %s\n" e.message;
      exit 1

let run_parser_tests () =
  test_basic_parsing ();
  test_add_header_parsing ();
  Printf.printf "All parser tests completed!\n"

let () = run_parser_tests ()
