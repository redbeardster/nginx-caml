(* AST для nginx конфигурации *)
type value =
  | String of string
  | Number of int
  | Float of float
  | Boolean of bool
  | Array of value list
  | Variable of string
  | Size of int

type directive = {
  name : string;
  args : value list;
  line : int;
  file : string;
}

type block_directive = {
  directive : directive;
  children : config;
}

and config =
  | Simple of directive list
  | Block of block_directive list

type server = {
  server_directive : directive;
  locations : location list;
  limit_except_blocks : limit_except_block list;
  if_blocks : if_block list;
  server_config : config;
}

and location = {
  location_directive : directive;
  location_config : config;
  modifier : string option;
  if_blocks : if_block list;
}

and if_block = {
  condition : string;
  if_config : config;
  line : int;
}

and limit_except_block = {
  methods : string list;
  limit_config : config;
}

type upstream = {
  name : string;
  servers : directive list;
  upstream_config : config;
}

type map = {
  source : string;
  target : string;
  mappings : directive list;
  default : string option;
}

type geo = {
  variable : string;
  ranges : directive list;
  default : string option;
}

type stream = {
  stream_config : config;
  servers : server list;
}

type nginx_config = {
  main_config : config;
  servers : server list;
  http_blocks : config list;
  events_blocks : config list;
  stream_blocks : stream list;
  upstreams : upstream list;
  maps : map list;
  geos : geo list;
  includes : string list;
}
