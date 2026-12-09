open! Core
open! Import

module Channel_meta = struct
  type t =
    { session_id : string
    ; owner_user_id : string option
    ; guild_id : string option
    ; last_used : float
    }
  [@@deriving sexp_of, equal]
end

module Guild_config = struct
  type t =
    { guild_id : string
    ; general_channel_id : string
    ; user_categories : (string * string) list
    }
  [@@deriving sexp_of, equal]
end

type t =
  { path : string
  ; mutex : Eio.Mutex.t
  ; channels : Channel_meta.t String.Table.t
  ; guilds : Guild_config.t String.Table.t
  }

let default_path ~home =
  Filename.concat (Filename.concat home ".prigh") "discord-sessions.json"
;;

let ensure_parent_dir path =
  let dir = Filename.dirname path in
  let rec mkdir_p d =
    if not (String.is_empty d || String.equal d "/" || String.equal d ".")
    then (
      match Core_unix.access d [ `Exists ] with
      | Ok () -> ()
      | Error _ ->
        mkdir_p (Filename.dirname d);
        (try Core_unix.mkdir d ~perm:0o700 with
         | Core_unix.Unix_error (EEXIST, _, _) -> ()))
  in
  mkdir_p dir
;;

let field json name =
  match json with
  | `Object fields -> List.Assoc.find fields ~equal:String.equal name
  | _ -> None
;;

let string_field json name =
  match field json name with
  | Some (`String s) -> Some s
  | _ -> None
;;

let float_field json name =
  match field json name with
  | Some (`Number s) -> Float.of_string_opt s
  | _ -> None
;;

let channel_meta_to_json (m : Channel_meta.t) =
  let fields =
    [ "session_id", `String m.session_id
    ; "last_used", Json_number.of_float_exact m.last_used
    ]
    @ Option.value_map m.owner_user_id ~default:[] ~f:(fun u ->
      [ "owner_user_id", `String u ])
    @ Option.value_map m.guild_id ~default:[] ~f:(fun g ->
      [ "guild_id", `String g ])
  in
  `Object fields
;;

let channel_meta_of_json = function
  | `String session_id ->
    Some
      { Channel_meta.session_id
      ; owner_user_id = None
      ; guild_id = None
      ; last_used = 0.0
      }
  | `Object _ as obj ->
    Option.map (string_field obj "session_id") ~f:(fun session_id ->
      { Channel_meta.session_id
      ; owner_user_id = string_field obj "owner_user_id"
      ; guild_id = string_field obj "guild_id"
      ; last_used = Option.value (float_field obj "last_used") ~default:0.0
      })
  | _ -> None
;;

let guild_config_to_json (g : Guild_config.t) =
  let cats =
    g.user_categories
    |> List.sort ~compare:(fun (a, _) (b, _) -> String.compare a b)
    |> List.map ~f:(fun (u, c) -> u, `String c)
  in
  `Object
    [ "general_channel_id", `String g.general_channel_id
    ; "user_categories", `Object cats
    ]
;;

let guild_config_of_json ~guild_id = function
  | `Object _ as obj ->
    Option.map
      (string_field obj "general_channel_id")
      ~f:(fun general_channel_id ->
        let user_categories =
          match field obj "user_categories" with
          | Some (`Object pairs) ->
            List.filter_map pairs ~f:(function
              | u, `String c -> Some (u, c)
              | _ -> None)
            |> List.sort ~compare:(fun (a, _) (b, _) -> String.compare a b)
          | _ -> []
        in
        { Guild_config.guild_id; general_channel_id; user_categories })
  | _ -> None
;;

let save_locked t =
  ensure_parent_dir t.path;
  let channels_json =
    Hashtbl.to_alist t.channels
    |> List.sort ~compare:(fun (a, _) (b, _) -> String.compare a b)
    |> List.map ~f:(fun (k, m) -> k, channel_meta_to_json m)
  in
  let guilds_json =
    Hashtbl.to_alist t.guilds
    |> List.sort ~compare:(fun (a, _) (b, _) -> String.compare a b)
    |> List.map ~f:(fun (k, g) -> k, guild_config_to_json g)
  in
  let root =
    `Object
      [ "version", `Number "2"
      ; "channels", `Object channels_json
      ; "guilds", `Object guilds_json
      ]
  in
  let content = Json.to_string_hum root ^ "\n" in
  let tmp =
    sprintf
      "%s.tmp.%d.%d"
      t.path
      (Pid.to_int (Core_unix.getpid ()))
      (Random.int 1_000_000)
  in
  Out_channel.write_all tmp ~data:content;
  Core_unix.rename ~src:tmp ~dst:t.path
;;

let load ~path =
  let channels = String.Table.create () in
  let guilds = String.Table.create () in
  (match Core_unix.access path [ `Exists ] with
   | Error _ -> ()
   | Ok () ->
     (try
        let data = In_channel.read_all path in
        match Json.parse data with
        | Ok (`Object pairs as root) ->
          let has_structured =
            Option.is_some (field root "channels")
            || Option.is_some (field root "guilds")
            || Option.is_some (field root "sessions")
          in
          if has_structured
          then (
            (match field root "sessions" with
             | Some (`Object entries) ->
               List.iter entries ~f:(fun (k, v) ->
                 Option.iter (channel_meta_of_json v) ~f:(fun meta ->
                   Hashtbl.set channels ~key:k ~data:meta))
             | _ -> ());
            (match field root "channels" with
             | Some (`Object entries) ->
               List.iter entries ~f:(fun (k, v) ->
                 Option.iter (channel_meta_of_json v) ~f:(fun meta ->
                   Hashtbl.set channels ~key:k ~data:meta))
             | _ -> ());
            match field root "guilds" with
            | Some (`Object entries) ->
              List.iter entries ~f:(fun (guild_id, v) ->
                Option.iter (guild_config_of_json ~guild_id v) ~f:(fun cfg ->
                  Hashtbl.set guilds ~key:guild_id ~data:cfg))
            | _ -> ())
          else
            (* Legacy flat format: { "channel_id": "session_id", ... } *)
            List.iter pairs ~f:(function
              | k, `String v ->
                Hashtbl.set
                  channels
                  ~key:k
                  ~data:
                    { Channel_meta.session_id = v
                    ; owner_user_id = None
                    ; guild_id = None
                    ; last_used = 0.0
                    }
              | _ -> ())
        | _ -> ()
      with
      | _ -> ()));
  { path; mutex = Eio.Mutex.create (); channels; guilds }
;;

let find_channel t channel_id =
  Eio.Mutex.use_ro t.mutex (fun () -> Hashtbl.find t.channels channel_id)
;;

let find t channel_id =
  Option.map (find_channel t channel_id) ~f:(fun m -> m.session_id)
;;

let set t ~channel_id ~session_id =
  Eio.Mutex.use_rw ~protect:true t.mutex (fun () ->
    let meta =
      match Hashtbl.find t.channels channel_id with
      | Some prev -> { prev with session_id }
      | None ->
        { Channel_meta.session_id
        ; owner_user_id = None
        ; guild_id = None
        ; last_used = 0.0
        }
    in
    Hashtbl.set t.channels ~key:channel_id ~data:meta;
    save_locked t)
;;

let set_channel t ~channel_id meta =
  Eio.Mutex.use_rw ~protect:true t.mutex (fun () ->
    Hashtbl.set t.channels ~key:channel_id ~data:meta;
    save_locked t)
;;

let touch_channel t ~channel_id ~now =
  Eio.Mutex.use_rw ~protect:true t.mutex (fun () ->
    match Hashtbl.find t.channels channel_id with
    | None -> ()
    | Some prev ->
      Hashtbl.set t.channels ~key:channel_id ~data:{ prev with last_used = now };
      save_locked t)
;;

let remove t channel_id =
  Eio.Mutex.use_rw ~protect:true t.mutex (fun () ->
    Hashtbl.remove t.channels channel_id;
    save_locked t)
;;

let to_alist t =
  Eio.Mutex.use_ro t.mutex (fun () ->
    Hashtbl.to_alist t.channels
    |> List.map ~f:(fun (k, m) -> k, m.Channel_meta.session_id)
    |> List.sort ~compare:(fun (a, _) (b, _) -> String.compare a b))
;;

let channels_for_user_in_guild t ~guild_id ~user_id =
  Eio.Mutex.use_ro t.mutex (fun () ->
    Hashtbl.to_alist t.channels
    |> List.filter ~f:(fun (_, (m : Channel_meta.t)) ->
      Option.equal String.equal m.guild_id (Some guild_id)
      && Option.equal String.equal m.owner_user_id (Some user_id)))
;;

let find_channel_for_session t ~guild_id ~user_id ~session_id =
  channels_for_user_in_guild t ~guild_id ~user_id
  |> List.find_map ~f:(fun (ch_id, (m : Channel_meta.t)) ->
    if String.equal m.session_id session_id then Some ch_id else None)
;;

let find_guild t guild_id =
  Eio.Mutex.use_ro t.mutex (fun () -> Hashtbl.find t.guilds guild_id)
;;

let set_guild t (cfg : Guild_config.t) =
  Eio.Mutex.use_rw ~protect:true t.mutex (fun () ->
    Hashtbl.set t.guilds ~key:cfg.guild_id ~data:cfg;
    save_locked t)
;;

let find_user_category t ~guild_id ~user_id =
  Eio.Mutex.use_ro t.mutex (fun () ->
    match Hashtbl.find t.guilds guild_id with
    | None -> None
    | Some cfg ->
      List.Assoc.find cfg.user_categories ~equal:String.equal user_id)
;;

let set_user_category t ~guild_id ~user_id ~category_id =
  Eio.Mutex.use_rw ~protect:true t.mutex (fun () ->
    match Hashtbl.find t.guilds guild_id with
    | None -> ()
    | Some cfg ->
      let user_categories =
        List.Assoc.add
          cfg.user_categories
          ~equal:String.equal
          user_id
          category_id
        |> List.sort ~compare:(fun (a, _) (b, _) -> String.compare a b)
      in
      Hashtbl.set t.guilds ~key:guild_id ~data:{ cfg with user_categories };
      save_locked t)
;;
