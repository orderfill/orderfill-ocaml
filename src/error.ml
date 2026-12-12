type code =
  | Bad_request
  | Unauthorized
  | Forbidden
  | Not_found
  | Conflict
  | Plan_limit
  | Login_failed
  | Server_unknown
  | Rate_limited
  | Internal
  | Not_supported
  | Upstream_failed
  | Network
  | Timeout
  | Closed
  | Other of string

type t = {
  code : code;
  message : string;
  status : int;
  details : Yojson.Safe.t option;
  request_id : string option;
}

exception Orderfill_error of t

let codes =
  [
    (Bad_request, "bad_request");
    (Unauthorized, "unauthorized");
    (Forbidden, "forbidden");
    (Not_found, "not_found");
    (Conflict, "conflict");
    (Plan_limit, "plan_limit");
    (Login_failed, "login_failed");
    (Server_unknown, "server_unknown");
    (Rate_limited, "rate_limited");
    (Internal, "internal");
    (Not_supported, "not_supported");
    (Upstream_failed, "upstream_failed");
    (Network, "network");
    (Timeout, "timeout");
    (Closed, "closed");
  ]

let code_to_string = function Other s -> s | code -> List.assoc code codes

let code_of_string s =
  match List.find_opt (fun (_, name) -> name = s) codes with
  | Some (code, _) -> code
  | None -> Other s

let make ?(status = 0) ?details ?request_id code message =
  { code; message; status; details; request_id }

let network message = make Network message
let closed () = make Closed "the client is closed"

let hint t =
  match t.details with
  | Some (`Assoc fields) -> (
      match List.assoc_opt "hint" fields with Some (`String hint) -> Some hint | _ -> None)
  | _ -> None

let retryable t =
  match t.code with
  | Rate_limited | Internal | Upstream_failed | Network | Timeout -> true
  | _ -> false

let to_string t =
  let base = code_to_string t.code ^ ": " ^ t.message in
  match hint t with Some hint -> base ^ " (" ^ hint ^ ")" | None -> base

let pp ppf t = Format.pp_print_string ppf (to_string t)

let () =
  Printexc.register_printer (function
    | Orderfill_error t -> Some ("Orderfill: " ^ to_string t)
    | _ -> None)
