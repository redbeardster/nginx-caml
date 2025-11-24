type severity =
  | LOW
  | MEDIUM
  | HIGH
  | CRITICAL

type warning = {
  severity : severity;
  name : string;
  description : string;
  reason : string;
  line : int option;
  file : string option;
  directive : directive option;
  additional_info : (string * string) list;
}
