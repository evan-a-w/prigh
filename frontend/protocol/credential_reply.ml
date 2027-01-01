open! Core

module Account = struct
  type t =
    { user : string
    ; email : string option
    ; password : bool
    ; oidc : bool
    ; token : bool
    ; host_token : bool
    ; superuser : bool
    }
  [@@deriving sexp_of]

  let of_json j =
    let open Or_error.Let_syntax in
    let%bind user = Json.string_field j "user" in
    let%bind email = Json.string_opt_field j "email" in
    let%bind password = Json.bool_field j "password" in
    let%bind oidc = Json.bool_field j "oidc" in
    let%bind token = Json.bool_field j "token" in
    let%bind host_token = Json.bool_field j "host_token" in
    let%map superuser = Json.bool_field j "superuser" in
    { user; email; password; oidc; token; host_token; superuser }
  ;;
end

module Inventory = struct
  type t =
    { accounts : Account.t list
    ; pull_enabled : bool
    ; pending : string option
    }
  [@@deriving sexp_of]

  let of_json j =
    let open Or_error.Let_syntax in
    let%bind accounts = Json.list_field j "accounts" ~f:Account.of_json in
    let%bind pull_enabled = Json.bool_field j "pull_enabled" in
    let%map pending = Json.string_opt_field j "pending" in
    { accounts; pull_enabled; pending }
  ;;
end

module Preview = struct
  type t =
    { sessions : int
    ; settings : int
    ; exclusions : string list
    ; token : (string[@sexp.opaque])
    ; confirmation : string
    ; transfer_admin : bool
    }
  [@@deriving sexp_of]

  let of_json j =
    let open Or_error.Let_syntax in
    let%bind sessions = Json.int_field j "sessions" in
    let%bind settings = Json.int_field j "settings" in
    let%bind exclusions =
      Json.list_field j "exclusions" ~f:Json.to_string_or_error
    in
    let%bind token = Json.string_field j "token" in
    let%bind confirmation = Json.string_field j "confirmation" in
    let%map transfer_admin = Json.bool_field j "transfer_admin" in
    { sessions; settings; exclusions; token; confirmation; transfer_admin }
  ;;
end

module Pull = struct
  type t =
    { created : int
    ; skipped : int
    }
  [@@deriving sexp_of]

  let of_json j =
    let open Or_error.Let_syntax in
    let%bind created = Json.int_field j "created" in
    let%map skipped = Json.int_field j "skipped" in
    { created; skipped }
  ;;
end
