open! Core
open! Import

type t =
  { name : string
  ; providers : Auth_status.t list
  ; hosts : Adapter_status.t list
  ; choices : Adapter_login.t list
  ; limits : Subscription_usage.Provider_usage.t list
  }

(* Group only recognised built-ins. Never infer account identity from the
   lab, an account label, a host name or matching usage windows. *)
let identity id name =
  match id with
  | "backend:codex" | "codex" | "openai-codex" | "openai" -> "openai", "OpenAI"
  | "backend:claude" | "claude" | "anthropic" -> "anthropic", "Anthropic"
  | "google"
  | "google-antigravity"
  | "google-gemini-cli"
  | "acp:gemini"
  | "acp:antigravity"
  | "backend:acp:antigravity" -> "google", "Google"
  | _ -> id, name
;;

let groups ?(limits = []) (page : Adapters_page.t) providers =
  let labs = String.Table.create () in
  let order = ref [] in
  let add (id, name) update =
    let lab =
      Hashtbl.find_or_add labs id ~default:(fun () ->
        order := id :: !order;
        { name; providers = []; hosts = []; choices = []; limits = [] })
    in
    Hashtbl.set labs ~key:id ~data:(update lab)
  in
  List.iter limits ~f:(fun (p : Subscription_usage.Provider_usage.t) ->
    add (identity p.provider p.name) (fun t ->
      { t with limits = t.limits @ [ p ] }));
  List.iter providers ~f:(fun (p : Auth_status.t) ->
    let key =
      match p.custom with
      | Some _ -> "custom:" ^ p.provider, p.name
      | None -> identity p.provider p.name
    in
    add key (fun t -> { t with providers = t.providers @ [ p ] }));
  (match page.statuses with
   | Some (Ok hosts) ->
     List.iter hosts ~f:(fun (s : Adapter_status.t) ->
       match s.installed with
       | Yes ->
         add (identity s.adapter s.label) (fun t ->
           { t with hosts = t.hosts @ [ s ] })
       | No | Unknown _ -> ())
   | _ -> ());
  List.iter page.logins ~f:(fun (l : Adapter_login.t) ->
    let key = identity l.provider (Adapter_login.provider_name l) in
    if Hashtbl.mem labs (fst key)
    then add key (fun t -> { t with choices = t.choices @ [ l ] }));
  List.rev_map !order ~f:(Hashtbl.find_exn labs)
;;

let connected t =
  List.exists t.providers ~f:(fun p -> Option.is_some p.configured)
  || List.exists t.hosts ~f:(fun s ->
    Adapter_status.Auth.equal s.auth Logged_in)
  || List.exists t.limits ~f:(fun p ->
    match p.status with
    | Limits _ | Api_key -> true
    | Failed _ | Not_signed_in -> false)
;;

let subscription name (status : Subscription_usage.Status.t) =
  match status with
  | Limits { plan = Some tier; _ } ->
    let tier = String.strip tier in
    (match String.lowercase tier with
     | "" | "unknown" | "none" | "null" -> name
     | _ when String.mem tier '/' -> name
     | _ -> name ^ " · " ^ String.capitalize tier)
  | _ -> name
;;

let connection (p : Auth_status.t) =
  match p.provider with
  | "openai-codex" -> "ChatGPT"
  | "openai" -> p.name
  | "anthropic" ->
    (match p.configured with
     | Some { method_ = "api_key"; _ } -> "Anthropic API"
     | _ -> "Claude")
  | _ -> p.name
;;
