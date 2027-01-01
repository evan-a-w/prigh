open! Core
open! Async_kernel
open Js_of_ocaml
open Bonsai_web
module App = Prigh_web.App
module Client = Prigh_client.Client
module Accounts = Prigh_web.Accounts
module Reconnect_gate = Prigh_web.Reconnect_gate
module Signin_link = Prigh_web.Signin_link
module Desktop_link = Prigh_web.Desktop_link

let storage =
  { Accounts.Storage.get = Browser.get_item
  ; set = Browser.set_item
  ; remove = Browser.remove_item
  }
;;

module Settings = struct
  type t =
    { backend : string
    ; login : Login.t
    ; session : string option
    ; prefer_host : string option
    }

  let load () =
    let non_empty s = Option.filter s ~f:(Fn.non String.is_empty) in
    { backend =
        Option.value
          (non_empty (Browser.query_param "backend"))
          ~default:(Browser.same_origin_ws_url ())
    ; login = Login.load Login.Storage.browser
    ; session = non_empty (Browser.query_param "session")
    ; prefer_host = non_empty (Browser.get_item Signin_link.prefer_host_key)
    }
  ;;

  (* Whose preferences the browser keeps ([Pref_cache]). *)
  let owner t = t.backend ^ " " ^ Option.value t.login.user ~default:""

  (* This page, for as long as it is loaded: its newer connections take
     over from its older ones on the backend. *)
  let tab =
    String.init 16 ~f:(fun _ ->
      "0123456789abcdef".[Float.iround_down_exn (Js.to_float Js.math##random *. 16.)])
  ;;

  let hello t ~session =
    [ "name", `String "prigh-web"
    ; "client", `String "web"
    ; "tools", `False
    ; "tab", `String tab
    ; "features", `Array [ `String "stream_deltas" ]
    ]
    @ Login.hello_fields t.login
    @ Option.value_map t.prefer_host ~default:[] ~f:(fun host ->
      [ "prefer_host", `String host ])
    @ Option.value_map session ~default:[] ~f:(fun s ->
      [ "session", `String s ]
      @ Option.value_map (Tab_memory.temporary_key_of s) ~default:[] ~f:(fun key ->
        [ "temporary_key", `String key ]))
  ;;
end

let refused error = String.is_prefix error ~prefix:"unauthorised"

let transient_hello_error error =
  String.equal error "backend closed"
  || String.equal error "not connected"
  || String.equal error "websocket not open"
  || String.is_prefix error ~prefix:"send failed: "
  || String.equal error "timed out"
  || String.equal error "client disconnected"
;;

(* A session the backend no longer has (e.g. never saved before it restarted)
   must not keep us out: we join another, and say which one we lost. Do not
   treat transport/auth errors as a missing session. *)
let send_hello client settings ~session ~extra =
  let hello session =
    Deferred.map
      (Client.call client "hello" (Settings.hello settings ~session @ extra))
      ~f:(Result.map_error ~f:Error.to_string_hum)
  in
  match%bind.Deferred hello session with
  | Error error
    when Option.is_some session
         && Client.is_connected client
         && not
              (refused error
               || String.is_prefix error ~prefix:"no user "
               || transient_hello_error error) ->
    Deferred.map (hello None) ~f:(Result.map ~f:(fun reply -> reply, session))
  | result -> Deferred.return (Result.map result ~f:(fun reply -> reply, None))
;;

let url_session () =
  Option.filter (Browser.query_param "session") ~f:(Fn.non String.is_empty)
;;

(* A socket on a flaky network can take minutes to fail: give up sooner and
   try again. The [hello] may take longer: the backend may be reading a large
   session for it. *)
let connect_timeout = Time_ns.Span.of_sec 10.

let hello_timeout = Time_ns.Span.of_sec 30.

let connection_epoch = ref 0
let probe_in_flight = ref false

(* Connects, then says hello, each within its time. *)
let connect_and_hello ?(extra = []) client settings ~session =
  match%bind.Deferred
    Clock_ns.with_timeout connect_timeout (Client.connect client)
  with
  | `Timeout -> Deferred.return (Error "timed out")
  | `Result (Error e) -> Deferred.return (Error (Error.to_string_hum e))
  | `Result (Ok ()) ->
    incr connection_epoch;
    (match%map.Deferred
       Clock_ns.with_timeout
         hello_timeout
         (send_hello client settings ~session ~extra)
     with
     | `Timeout -> Error "timed out"
     | `Result result -> result)
;;

(* Attempts made stale by a newer one stay put when they are due. *)
let reconnect_gate = Reconnect_gate.create ()

let reconnect client settings ~generation ~session ~extra =
  let session = Option.first_some session (url_session ()) in
  match%map.Deferred connect_and_hello ~extra client settings ~session with
  | Error e ->
    if Reconnect_gate.due reconnect_gate ~generation
    then Client.disconnect client;
    App.Reply_tag.Reconnect generation, Error e
  | Ok (reply, None) -> Reconnect generation, Ok reply
  | Ok (reply, Some session) -> Session_gone { generation; session }, Ok reply
;;

(* After a suspension or a change of network, a socket can look open but
   carry nothing: one that does not answer is dropped (and so reconnected).
   One that is slow but alive is not: while fresh messages keep arriving (or
   for one grace window when another large reply was already in flight ahead
   of ours), it gets more time, up to a minute. Overlapping probes are
   coalesced, and a probe bound to an older connection never drops a newer
   one. *)
let probe client =
  if (not (Client.is_connected client)) || !probe_in_flight
  then Deferred.unit
  else (
    probe_in_flight := true;
    let epoch = !connection_epoch in
    let others = Client.waiting client in
    let answered = Client.call client "ping" [] in
    let rec wait ~waited ~received =
      if !connection_epoch <> epoch || not (Client.is_connected client)
      then Deferred.unit
      else (
        match%bind.Deferred
          Clock_ns.with_timeout (Time_ns.Span.of_sec 8.) answered
        with
        | `Result _ -> Deferred.unit
        | `Timeout ->
          if !connection_epoch <> epoch || not (Client.is_connected client)
          then Deferred.unit
          else (
            let now_received = Client.received client in
            if
              waited < 7
              && (now_received > received || (waited = 0 && others > 0))
            then wait ~waited:(waited + 1) ~received:now_received
            else (
              Client.disconnect client;
              Deferred.unit)))
    in
    Monitor.protect
      ~finally:(fun () ->
        probe_in_flight := false;
        Deferred.unit)
      (fun () -> wait ~waited:0 ~received:(Client.received client)))
;;

(* A pong proves the socket works, not that the send was acknowledged.
   Probe once after eight seconds, sharing any probe already running. Bound
   the original RPC independently at thirty seconds, even during streaming.
   Disconnecting resolves it through the usual "backend closed" path. *)
let watch_delivery client answered =
  let epoch = !connection_epoch in
  let pending () =
    !connection_epoch = epoch
    && Client.is_connected client
    && not (Deferred.is_determined answered)
  in
  match%bind.Deferred
    Clock_ns.with_timeout (Time_ns.Span.of_sec 8.) answered
  with
  | `Result _ -> Deferred.unit
  | `Timeout when not (pending ()) -> Deferred.unit
  | `Timeout ->
    don't_wait_for (probe client);
    (match%map.Deferred
       Clock_ns.with_timeout (Time_ns.Span.of_sec 22.) answered
     with
     | `Result _ -> ()
     | `Timeout -> if pending () then Client.disconnect client)
;;

(* The page that loads next shows the sign-in form with this. *)
let refused_key = "prigh-web.refused"

let auth_failed message =
  Browser.set_item refused_key message;
  Dom_html.window##.location##reload
;;

let focus id =
  Browser.after_render (fun () ->
    Option.iter (Dom_html.getElementById_opt id) ~f:(fun el -> el##focus))
;;

(* Keeps the highlighted item of a picker, the completion popup or a chip's
   menu in view. *)
let reveal_selected () =
  Browser.after_render (fun () ->
    List.iter
      [ ".picker-item.selected"
      ; ".popup-item.selected"
      ; ".popover-item.selected"
      ]
      ~f:(fun selector ->
        Js.Opt.iter
          (Dom_html.document##querySelector (Js.string selector))
          (fun el ->
             (Js.Unsafe.coerce el)##scrollIntoView
               (Js.Unsafe.obj
                  [| "block", Js.Unsafe.inject (Js.string "nearest") |]))))
;;

(* The composer's image picker, a hidden input (Files_view.pickers): what
   is chosen goes through [read_images] (see the [change] listener). *)
let image_input_id = "image-attach-input"

let pick_images () =
  Option.iter (Dom_html.getElementById_opt image_input_id) ~f:(fun el ->
    el##click)
;;

(* A chip's menu (or the + menu) opens upward from what opened it, its left
   edge on the chip's; below it when there is not room enough above and more
   below, as for the header's chips. The height it may take goes to
   style.css as [--popover-room]; [--popover-shift] moves it left as far as
   it must to stay inside what holds it ([data-popover-box]: the composer,
   the status) and the window. *)
let place_popover () =
  Browser.after_render (fun () ->
    Option.iter (Dom_html.getElementById_opt "chip-popover") ~f:(fun el ->
      Js.Opt.iter el##.parentNode (fun anchor ->
        let anchor : Dom_html.element Js.t = Js.Unsafe.coerce anchor in
        let chip = anchor##getBoundingClientRect in
        let box =
          match Browser.closest anchor "[data-popover-box]" with
          | Some box -> box##getBoundingClientRect
          | None -> chip
        in
        let margin = 8. in
        let above = Js.to_float chip##.top -. margin in
        let viewport_height =
          Option.value
            (Browser.visual_height ())
            ~default:(Float.of_int Dom_html.window##.innerHeight)
        in
        let below = viewport_height -. Js.to_float chip##.bottom -. margin in
        let wanted = Float.of_int el##.scrollHeight in
        let down = Float.(above < wanted && below > above) in
        let set name value =
          el##.style##setProperty
            (Js.string name)
            (Js.string (sprintf "%.0fpx" value))
            Js.undefined
          |> ignore
        in
        el##setAttribute
          (Js.string "data-placement")
          (Js.string (if down then "below" else "above"));
        set "--popover-room" (if down then below else above);
        set "--popover-shift" 0.;
        let right =
          Float.min
            (Js.to_float box##.right)
            (Float.of_int Dom_html.window##.innerWidth -. margin)
        in
        if Js.to_bool (el##.classList##contains (Js.string "model-menu"))
        then (
          (* Its right edge on what holds it, measured from the chip's
             right, which stays put when the chip's label changes. *)
          let width = Float.of_int el##.offsetWidth in
          let left = Float.max margin (right -. width) in
          set "--popover-right" (Js.to_float chip##.right -. (left +. width)))
        else (
          let menu = el##getBoundingClientRect in
          let over = Js.to_float menu##.right -. right in
          if Float.(over > 0.)
          then (
            let room =
              Float.max 0. (Js.to_float menu##.left -. Js.to_float box##.left)
            in
            set "--popover-shift" (-.Float.min over room)));
        (* The current choice in the middle of a long list. *)
        Js.Opt.iter
          (el##querySelector
             (Js.string ".popover-item.selected, .model-row.selected"))
          (fun item ->
             (Js.Unsafe.coerce item)##scrollIntoView
               (Js.Unsafe.obj
                  [| "block", Js.Unsafe.inject (Js.string "center") |])))))
;;

(* At once, so that a key typed before the next frame lands after the
   insert, and again once the page has rendered the draft, unless the text has
   changed since. *)
let set_caret ~draft byte =
  let apply ~put_value =
    Option.iter (Dom_html.getElementById_opt "editor") ~f:(fun el ->
      match Dom_html.tagged el with
      | Textarea t ->
        let same = String.equal (Js.to_string t##.value) draft in
        if put_value && not same then t##.value := Js.string draft;
        if same || put_value
        then (
          let n = Prigh_web.Utf16.units draft ~byte in
          t##focus;
          t##setSelectionRange n n)
      | _ -> ())
  in
  apply ~put_value:true;
  Browser.after_render (fun () -> apply ~put_value:false)
;;

(* Loads the page for [backend] (and rejoins [session]). *)
let navigate ~backend ~session =
  let location = Dom_html.window##.location in
  let search =
    Option.value_map session ~default:"" ~f:(fun s ->
      Browser.with_query_param ~search:"" "session" s)
  in
  location##.href
  := Js.string
       (Browser.href_with_backend
          ~pathname:(Js.to_string location##.pathname)
          ~search
          ~backend)
;;

(* Reloading drops the socket; the next page load sees the note and shows the
   sign-in form, with the other saved accounts. *)
let sign_out (settings : Settings.t) =
  Option.iter
    (Accounts.current storage ~backend:settings.backend)
    ~f:(fun account -> Accounts.remove storage account);
  Login.forget Login.Storage.browser;
  Browser.reload_without_query_param "session"
;;

let switch_account (account : Accounts.Account.t) =
  Accounts.activate storage account;
  navigate ~backend:account.backend ~session:account.session
;;

(* The next page load shows the sign-in form instead of connecting. *)
let adding_key = "prigh-web.adding"

let add_account () =
  Browser.set_item adding_key "1";
  Browser.reload_without_query_param "session"
;;

let take_adding () =
  let adding = Option.is_some (Browser.get_item adding_key) in
  Browser.remove_item adding_key;
  adding
;;

let chat_element () = Dom_html.getElementById_opt "chat"

(* Either the column or the window can resize while the other stays fixed.
   Read the layout itself so drawers and split views need no special cases. *)
let watch_chat_centre =
  let watched = ref None in
  fun () ->
    match !watched, chat_element () with
    | Some (old, _), Some chat when phys_equal old chat -> ()
    | previous, chat ->
      Option.iter previous ~f:(fun (_, observers) ->
        List.iter observers ~f:(fun (o : ResizeObserver.resizeObserver Js.t) ->
          o##disconnect));
      watched
      := (let open Option.Let_syntax in
          let%bind chat = chat in
          let%bind main = Browser.closest chat ".main" in
          let%map app = Browser.closest main ".app" in
          let update _ _ =
            let r = main##getBoundingClientRect in
            let left = Js.to_float r##.left in
            let right = Js.to_float r##.right in
            let shift =
              if Float.(right > left)
              then (left +. right -. Float.of_int app##.clientWidth) /. 2.
              else 0.
            in
            app##.style##setProperty
              (Js.string "--chat-shift")
              (Js.string (sprintf "%.1fpx" shift))
              Js.undefined
            |> ignore
          in
          let observers =
            if ResizeObserver.is_supported ()
            then
              List.map [ main; app ] ~f:(fun node ->
                ResizeObserver.observe ~node ~f:update ())
            else []
          in
          chat, observers)
;;

(* Whether the chat follows new output: until the user scrolls up, again once
   they scroll back to the end, press the jump button or send something. *)
let following = ref true

(* What the page last heard of [following] ([Chat_scrolled]): it follows
   again whenever it scrolls to the end itself ([Scroll_to_bottom]). *)
let reported = ref true

(* Where we last put the chat's scroll position, to tell the user's scrolls
   from ours. *)
let last_set = ref None

let position (el : Dom_html.element Js.t) : Chat_follow.Position.t =
  { top = Js.to_float el##.scrollTop
  ; height = Float.of_int el##.scrollHeight
  ; client = Float.of_int el##.clientHeight
  }
;;

let at_end el = Chat_follow.at_end (position el)

(* Measure before the patch; leave the same scroll container alone if the
   reader moved away from the end. *)
let follow_job () =
  let tail () = Dom_html.getElementById_opt "job-tail" in
  if Option.value_map (tail ()) ~default:true ~f:(fun el ->
       let p = position el in
       Float.(p.height -. p.client -. p.top <= 2.))
  then
    Browser.after_render (fun () ->
      Option.iter (tail ()) ~f:(fun el ->
        el##.scrollTop := Js.float (Float.of_int el##.scrollHeight)))
;;

let follow_to_end (el : Dom_html.element Js.t) =
  if Chat_follow.off_end (position el)
  then (
    el##.scrollTop := Js.float (Float.of_int el##.scrollHeight);
    last_set := Some (Js.to_float el##.scrollTop))
;;

let scroll_to_bottom () =
  following := true;
  Option.iter (chat_element ()) ~f:follow_to_end
;;

(* The user scrolled the chat themselves (wheel, touch, scrollbar, keys). *)
let user_scrolled = ref false

(* Where the chat was before the page reloaded, [from_end] its end. Not ours
   as far as the scroll listener knows, so it stops following (and shows the
   jump button). Older pages load until it is reached; what is above may
   still grow (fonts, images): it is put back while it does, until the user
   scrolls. *)
let restore_scroll from_end =
  following := false;
  user_scrolled := false;
  let rec put tries =
    Option.iter (chat_element ()) ~f:(fun chat ->
      if not (!following || !user_scrolled)
      then (
        let target = Float.of_int chat##.scrollHeight -. from_end in
        let tries =
          if Float.(target < 0.) && Paging_listeners.more ()
          then (
            chat##.scrollTop := Js.float 0.;
            Paging_listeners.load_older ();
            tries)
          else if Float.(target < 0.) && Paging_listeners.loading ()
          then tries
          else (
            if Float.(abs (Js.to_float chat##.scrollTop -. target) > 2.)
            then chat##.scrollTop := Js.float (Float.max 0. target);
            (* Reached: a little longer, while what is above settles. *)
            Int.min tries 6)
        in
        if tries > 0
        then
          ignore
            (Dom_html.setTimeout (fun () -> put (tries - 1)) 150.
             : Dom_html.timeout_id_safe)))
  in
  (* 9 s: time for a few older pages. *)
  put 60
;;

let scroll_chat pages =
  user_scrolled := true;
  if pages < 0 then following := false;
  Option.iter (chat_element ()) ~f:(fun chat ->
    let by = Float.of_int (pages * chat##.clientHeight) *. 0.85 in
    chat##.scrollTop := Js.float (Js.to_float chat##.scrollTop +. by))
;;

(* The previous (or next) of the user's messages above (or below) the top of
   the transcript's view; [false] when there is none loaded. *)
let jump_to_user_message direction =
  user_scrolled := true;
  if direction < 0 then following := false;
  Option.value_map (chat_element ()) ~default:false ~f:(fun chat ->
    let top = Js.to_float chat##getBoundingClientRect##.top in
    let offsets =
      Dom.list_of_nodeList (chat##querySelectorAll (Js.string ".msg.user"))
      |> List.map ~f:(fun (el : Dom_html.element Js.t) ->
        Js.to_float el##getBoundingClientRect##.top -. top)
    in
    let target =
      if direction < 0
      then
        List.filter offsets ~f:(fun o -> Float.(o < -8.))
        |> List.max_elt ~compare:Float.compare
      else
        List.filter offsets ~f:(fun o -> Float.(o > 8.))
        |> List.min_elt ~compare:Float.compare
    in
    Option.iter target ~f:(fun offset ->
      chat##.scrollTop := Js.float (Js.to_float chat##.scrollTop +. offset -. 8.));
    Option.is_some target)
;;

(* A landmark jumped to ([Jump]): at the top of the view, marked for a
   moment. *)
let scroll_to ?(mark = true) find =
  Browser.after_render (fun () ->
    Option.iter (chat_element ()) ~f:(fun chat ->
      Option.iter (find chat) ~f:(fun (el : Dom_html.element Js.t) ->
        user_scrolled := true;
        following := false;
        let offset =
          Js.to_float el##getBoundingClientRect##.top
          -. Js.to_float chat##getBoundingClientRect##.top
        in
        chat##.scrollTop := Js.float (Js.to_float chat##.scrollTop +. offset -. 12.);
        if mark then Jump_listeners.arrived el)))
;;

let scroll_to_entry n = scroll_to (fun chat -> Jump_listeners.entry chat n)

let scroll_to_trimmed () =
  scroll_to (fun chat ->
    Js.Opt.to_option
      (chat##querySelector
         (Js.string (":scope > ." ^ Prigh_web.Trim_view.divider_class))))
;;

let scroll_to_hidden entry =
  scroll_to (fun chat ->
    Js.Opt.to_option
      (chat##querySelector
         (Js.string
            (sprintf
               ".trim-divider[%s=\"%s\"]"
               Prigh_web.Chat_view.hidden_attribute
               entry))))
;;

(* Where a deleted message was: the one before it at the top, unmarked. *)
let scroll_to_message n =
  scroll_to ~mark:false (fun chat ->
    Js.Opt.to_option
      (chat##querySelector
         (Js.string
            (sprintf
               ":scope > .entries > [%s=\"%d\"]"
               Prigh_web.Chat_view.message_attribute
               n))))
;;

(* The tab's title: the count of what happened unseen and the session's
   name (there is no header over the chat to name it). *)
let shown_title = ref ""

let sync_title (m : App.Model.t) =
  let session =
    Option.map m.state ~f:(Prigh_web.Session_title.of_state m)
  in
  let title = Prigh_web.Page_notify.title ?session m.notifications in
  if not (String.equal title !shown_title)
  then (
    shown_title := title;
    Page_notifications.set_title title)
;;

(* A slow probe from an earlier login can finish after its replacement. *)
let models_epoch = ref 0

let perform
      client
      settings
      ctx
      ~push_session
      (model : App.Model.t)
      (command : App.Command.t)
  =
  let inject = Bonsai.Apply_action_context.inject ctx in
  let eff =
    match command with
    | Rpc { method_; params; tag } ->
      let list_models =
        match tag with
        | Models -> true
        | _ -> false
      in
      if list_models then incr models_epoch;
      let epoch = !models_epoch in
      let%bind.Effect result =
        Effect.of_deferred_fun
          (fun () ->
             let answered = Client.call client method_ params in
             (match tag with
              | Sent { delivery_id = Some _; _ }
              | Sent_with_files { delivery_id = Some _; _ }
              | Steered { delivery_id = Some _; _ } ->
                don't_wait_for (watch_delivery client answered)
              | _ -> ());
             Deferred.map answered ~f:(Result.map_error ~f:Error.to_string_hum))
          ()
      in
      if list_models && epoch <> !models_epoch
      then Effect.Ignore
      else inject (App.Action.Reply (tag, result))
    | Reconnect { generation; delay_ms; session } ->
      (* The router picks the namespace on the first hello, even when
         the session is missing and we have to ask again without it. *)
      let extra = App.reconnect_fields model in
      let%bind.Effect reply =
        Effect.of_deferred_fun
          (fun () ->
             Reconnect_gate.schedule reconnect_gate ~generation;
             (* Pages that lost the backend together do not all come back
                at the same moment. *)
             let jittered =
               Float.of_int delay_ms *. (0.8 +. (0.4 *. Js.to_float Js.math##random))
             in
             let%bind.Deferred () =
               Clock_ns.after (Time_ns.Span.of_ms jittered)
             in
             if Reconnect_gate.due reconnect_gate ~generation
             then
               Deferred.map
                 (reconnect client settings ~generation ~session ~extra)
                 ~f:Option.some
             else Deferred.return None)
          ()
      in
      (match reply with
       | Some (tag, result) -> inject (App.Action.Reply (tag, result))
       | None -> Effect.Ignore)
    | Probe_connection -> Effect.of_deferred_fun probe client
    | Drop_connection -> Effect.of_sync_fun Client.disconnect client
    | Reload_page { keep_session } ->
      Effect.of_sync_fun
        (fun () ->
           if keep_session
           then Dom_html.window##.location##reload
           else Browser.reload_without_query_param "session")
        ()
    | Auth_failed message -> Effect.of_sync_fun auth_failed message
    | Apply_update -> Effect.of_sync_fun Service_worker.apply_update ()
    | Remember_temporary temporary ->
      Effect.of_sync_fun Tab_memory.remember_temporary temporary
    | Set_url_session session ->
      Effect.of_sync_fun
        (fun () ->
           Browser.set_query_param ~push:push_session "session" session;
           (* Acting as another user, the session is not this account's. *)
           match
             ( model.account
             , Option.bind model.hello ~f:Prigh_protocol.Hello_reply.acting_as )
           with
           | Some account, None
             when not (Option.exists model.state ~f:(fun s -> s.temporary)) ->
             Accounts.set_session storage account session
           | _ -> ())
        ()
    | Expire_toast { id; after_ms } ->
      let%bind.Effect () =
        Effect.of_deferred_fun
          (fun () -> Clock_ns.after (Time_ns.Span.of_int_ms after_ms))
          ()
      in
      inject (App.Action.Dismiss_toast id)
    | Search_sessions_later { search; after_ms } ->
      let%bind.Effect () =
        Effect.of_deferred_fun
          (fun () -> Clock_ns.after (Time_ns.Span.of_int_ms after_ms))
          ()
      in
      inject (App.Action.Search_sessions search)
    | Focus id -> Effect.of_sync_fun focus id
    | Clear_text_selection -> Effect.of_sync_fun Selection_listeners.clear ()
    | Scroll_change by ->
      let%bind.Effect found = Effect.of_sync_fun Review_changes.scroll by in
      if found then Effect.Ignore else inject (App.Action.Review (Step by))
    | Place_popover -> Effect.of_sync_fun place_popover ()
    | Pick_images -> Effect.of_sync_fun pick_images ()
    | Downsize_image { image; target } ->
      Effect.of_sync_fun (fun () -> Downsize.run image target) ()
    | Annotate_setup ->
      Effect.of_sync_fun (fun () -> Browser.after_render Annotate_widget.setup) ()
    | Annotate_undo -> Effect.of_sync_fun Annotate_widget.undo ()
    | Annotate_clear -> Effect.of_sync_fun Annotate_widget.clear ()
    | Annotate_export -> Effect.of_sync_fun Annotate_widget.export ()
    | Place_menu anchor -> Effect.of_sync_fun Menu_listeners.place anchor
    | Place_field_menu anchor ->
      Effect.of_sync_fun
        (Menu_listeners.place ~id:Prigh_web.Field_menu_view.id)
        anchor
    | Edit_field item ->
      (match%bind.Effect
         Effect.of_deferred_fun Field_menu_listeners.edit item
       with
       | None -> Effect.Ignore
       | Some text -> inject (App.Action.Show_toast { text; error = true }))
    | Open_window session ->
      Effect.of_sync_fun
        (fun () ->
           let location = Dom_html.window##.location in
           let search =
             Browser.with_query_param
               ~search:(Js.to_string location##.search)
               "session"
               session
           in
           Desktop_page.open_window (Js.to_string location##.pathname ^ search))
        ()
    | Set_caret byte -> Effect.of_sync_fun (set_caret ~draft:model.draft) byte
    | Sign_out -> Effect.of_sync_fun sign_out settings
    | Quit_desktop -> Effect.of_sync_fun Desktop_page.quit ()
    | Copy { text; copied } ->
      let%bind.Effect ok = Effect.of_deferred_fun Gesture_copy.copy text in
      inject
        (if ok
         then App.Action.Copied copied
         else Copy_failed { secure = Browser.secure_context () })
    | Select_message n -> Effect.of_sync_fun Menu_listeners.select_message n
    | Switch_account account -> Effect.of_sync_fun switch_account account
    | Add_account -> Effect.of_sync_fun add_account ()
    | Scroll_chat pages -> Effect.of_sync_fun scroll_chat pages
    | Scroll_to_bottom ->
      Effect.of_sync_fun
        (fun () ->
           reported := true;
           Browser.after_render (fun () ->
             match Tab_memory.take_scroll () with
             | Some from_end -> restore_scroll from_end
             | None -> scroll_to_bottom ()))
        ()
    | Jump_to_user_message direction ->
      let%bind.Effect found = Effect.of_sync_fun jump_to_user_message direction in
      (* None above: the previous one is not loaded. *)
      if found
         || direction > 0
         || not (Paging_listeners.more () || Paging_listeners.loading ())
      then Effect.Ignore
      else inject App.Action.Jump_older
    | Scroll_to_entry n -> Effect.of_sync_fun scroll_to_entry n
    | Scroll_to_trimmed -> Effect.of_sync_fun scroll_to_trimmed ()
    | Scroll_to_hidden entry -> Effect.of_sync_fun scroll_to_hidden entry
    | Scroll_to_message n -> Effect.of_sync_fun scroll_to_message n
    | Focus_terminal -> Effect.of_sync_fun Terminal_widget.focus ()
    | Notify notification ->
      Effect.of_sync_fun Page_notifications.show notification
    | Request_notification_permission ->
      let%bind.Effect permission =
        Effect.of_deferred_fun Page_notifications.request_permission ()
      in
      inject (App.Action.Notification_permission permission)
    | Set_title _ -> Effect.of_sync_fun sync_title model
    | Files page -> Effect.of_sync_fun Files_widget.perform page
    | Code_editor c -> Effect.of_sync_fun Code_editor_widget.command c
    | Cache_prefs changes ->
      Effect.of_sync_fun
        (Pref_cache.save Login.Storage.browser ~owner:(Settings.owner settings))
        changes
    | Apply_theme theme -> Effect.of_sync_fun Page_theme.apply theme
    | Keep_scroll_position ->
      Effect.of_sync_fun Paging_listeners.keep_position ()
  in
  Bonsai.Apply_action_context.schedule_event ctx eff
;;

module Result_ = struct
  type t =
    { view : Vdom.Node.t
    ; inject : App.Action.t -> unit Effect.t
    }

  type extra = unit
  type incoming = App.Action.t

  let view t = t.view
  let extra _ = ()
  let incoming t action = t.inject action
end

(* When the first of the tool confirmations on show appeared: an Enter typed
   just before must not answer it. *)
let confirm_shown = ref Time_ns.epoch

let terminal
      (settings : Settings.t)
      ~inject
      (target : Prigh_web.Terminal.Target.t)
  =
  let key = Prigh_web.Terminal.Target.key target in
  Terminal_widget.view
    ~url:
      (Terminal_panel.url
         ~backend:settings.backend
         ~user:settings.login.user
         ~as_user:target.as_user
         ~token:settings.login.password
         ~session:(Some target.session)
         ~dir:target.dir)
    ~key
    ~on_status:(fun status ->
      inject (App.Action.Terminal_status { key; status }))
;;

let component client settings ~init ~current (local_ graph) =
  let model, inject =
    Bonsai.state_machine
      ~sexp_of_action:App.Action.sexp_of_t
      ~default_model:init
      ~apply_action:(fun ctx model action ->
        let model', commands = App.update model action in
        (match action, model'.dialog with
         | Reply (Job_detail seq, Ok _), Some (Inspector d) when d.seq = seq ->
           follow_job ()
         | _ -> ());
        current := model';
        if not (String.equal model.draft model'.draft)
        then Tab_memory.save_draft_soon model'.draft;
        (* A confirmation or question just showed (also one over another). *)
        if
          (App.Model.waiting model' && not (App.Model.waiting model))
          || (List.is_empty model.confirms
              && not (List.is_empty model'.confirms))
        then confirm_shown := Time_ns.now ();
        (* The text, the placeholder or the editor's width changed. *)
        let layout (m : App.Model.t) =
          ( App.Model.running m
          , m.narrow
          , Option.is_some m.subagent_chat
          , App.Model.docked m
          , m.review.open_
          , Option.is_some m.state )
        in
        if
          not
            ([%equal: bool * bool * bool * bool * bool * bool]
               (layout model)
               (layout model')
             && App.Connection.equal model.connection model'.connection)
        then Editor_size.fit ~grown:false
        else if not (String.equal model.draft model'.draft)
        then
          Editor_size.fit
            ~grown:(String.is_prefix model'.draft ~prefix:model.draft);
        sync_title model';
        (* Record confirmed switches only. On Back or Forward the URL
           already names the destination, so no entry is added. *)
        let push_session =
          match model.pending.session with
          | Some (Switching _) -> not (App.temporary model)
          | _ -> false
        in
        (match action, model'.state with
         | Reply (Reload_state, Error _), Some state ->
           Browser.set_query_param ~push:false "session" state.session_id
         | Close_dialog, Some state when Option.is_some model.leaving ->
           Browser.set_query_param ~push:false "session" state.session_id
         | _ -> ());
        List.iter commands ~f:(perform client settings ctx ~push_session model');
        model')
      graph
  in
  (* After Bonsai has patched the DOM and before the browser paints it: what
     measures or scrolls the page (the editor's height, the chat's scroll
     position, focus) lands in the frame that shows the change. A frame
     later, the editor showed new lines scrolled out of view at each
     newline and a cleared draft at its old height. *)
  Bonsai.Edge.after_display
    (Bonsai.return
       (Effect.of_sync_fun
          (fun () ->
             watch_chat_centre ();
             Browser.rendered ())
          ()))
    graph;
  let open Bonsai.Let_syntax in
  let%arr model
  and inject in
  { Result_.view =
      Prigh_web.View.view
        model
        ~inject
        ~terminal:(terminal settings ~inject)
        ~code_editor:Code_editor_widget.view
  ; inject
  }
;;

(* Pasted, dropped or attached files that are images become images in the
   prompt, to view, draw on and downsize (the backend checks and downscales
   them too), whatever their MIME type says: one models accept by its magic
   number, or another the browser can draw (HEIC on Safari, AVIF, BMP),
   re-encoded as PNG. Other files go through the attachment uploader. *)
let read_images ~schedule (files : File.fileList Js.t) =
  let others = ref [] in
  let as_file file = Files_widget.choose Chat [ file ] in
  let add ~mime_type data =
    schedule
      (App.Action.Add_image
         { mime_type; data; bytes = Prigh_protocol.Image.decoded_size data })
  in
  (* Drawn on a canvas and re-encoded: what the browser can show but models
     do not take. *)
  let convert file url =
    let img = Dom_html.createImg Dom_html.document in
    img##.onload
    := Dom_html.handler (fun _ ->
         let w = img##.naturalWidth
         and h = img##.naturalHeight in
         (if w <= 0 || h <= 0
          then as_file file
          else (
            let canvas = Dom_html.createCanvas Dom_html.document in
            canvas##.width := w;
            canvas##.height := h;
            let ctx = canvas##getContext Dom_html._2d_ in
            ctx##drawImage img (Js.float 0.) (Js.float 0.);
            match
              String.lsplit2
                (Js.to_string (canvas##toDataURL_type (Js.string "image/png")))
                ~on:','
            with
            | Some (_, data) -> add ~mime_type:"image/png" data
            | None -> as_file file));
         Js._false);
    img##.onerror
    := Dom_html.handler (fun _ ->
         as_file file;
         Js._false);
    img##.src := Js.string url
  in
  for i = 0 to files##.length - 1 do
    Js.Opt.iter
      (files##item i)
      (fun file ->
         let mime_type = Js.to_string file##._type in
         let name = Js.to_string file##.name in
         if not (Prigh_web.Image_size.looks_like_image ~mime_type ~name)
         then others := file :: !others
         else (
           let reader = new%js File.fileReader in
           reader##.onload
           := Dom.handler (fun _ ->
                (match
                   Js.Opt.to_option (File.CoerceTo.string reader##.result)
                 with
                 | Some url ->
                   let url = Js.to_string url in
                   (match String.lsplit2 url ~on:',' with
                    | Some (_, data) ->
                      (match Prigh_web.Image_size.sniff data with
                       | Some mime_type -> add ~mime_type data
                       | None -> convert file url)
                    | None -> as_file file)
                 | None -> as_file file);
                Js._true);
           reader##readAsDataURL file))
  done;
  Files_widget.choose Chat (List.rev !others)
;;

let resize_handle (el : Dom_html.element Js.t) =
  Js.Opt.to_option (el##getAttribute (Js.string "data-resize"))
  |> Option.bind ~f:(fun name ->
    Prigh_web.Resize.Handle.of_name (Js.to_string name))
;;

let key_target (ev : Dom_html.keyboardEvent Js.t) : Prigh_web.Keys.Target.t =
  match Js.Opt.to_option ev##.target with
  | None -> Page
  | Some el when Terminal_widget.contains el -> Terminal
  | Some el when Code_editor_widget.contains el -> Code
  | Some el when Option.is_some (resize_handle el) ->
    Resize (Option.value_exn (resize_handle el))
  | Some el
    when Files_widget.in_panel el
         &&
         match Dom_html.tagged el with
         | Input _ | Textarea _ | Select _ | Button _ | A _ -> false
         | _ -> true -> Files
  | Some el
    when (match Dom_html.getElementById_opt "review-page" with
          | None -> false
          | Some page ->
            Js.to_bool ((Js.Unsafe.coerce page)##contains el : bool Js.t))
         &&
         match Dom_html.tagged el with
         | Input _ | Textarea _ | Select _ | A _ -> false
         | Button _ ->
           (* The file list's rows and the dock's buttons take the review's
              keys: Space approves there rather than pressing them. *)
           Js.Opt.test (el##getAttribute (Js.string "data-review-keys"))
         | _ -> true -> Review
  | Some el when Js.Opt.test (el##getAttribute (Js.string "data-settings-tab"))
    -> Settings_tab
  | Some el
    when Js.Opt.test (el##getAttribute (Js.string "data-worktree")) ->
    let attr name =
      Js.to_string
        (Js.Opt.get (el##getAttribute (Js.string name)) (fun () -> Js.string ""))
    in
    Worktree { session = attr "data-owner"; path = attr "data-worktree" }
  | Some el
    when Js.Opt.test (el##getAttribute (Js.string "tabindex"))
         && Js.Opt.test
              (el##getAttribute
                 (Js.string Prigh_web.Chat_view.message_attribute)) ->
    (match
       Int.of_string_opt
         (Js.to_string
            (Js.Opt.get
               (el##getAttribute
                  (Js.string Prigh_web.Chat_view.message_attribute))
               (fun () -> Js.string "")))
     with
     | Some n -> Message n
     | None -> Page)
  | Some el
    when Js.Opt.test (el##getAttribute (Js.string "data-session")) ->
    Session
      (Js.to_string
         (Js.Opt.get (el##getAttribute (Js.string "data-session")) (fun () ->
            Js.string "")))
  | Some el ->
    (match Dom_html.tagged el with
     | Textarea t when String.equal (Js.to_string t##.id) "editor" ->
       Editor
         { cursor =
             Prigh_web.Utf16.byte_offset
               (Js.to_string t##.value)
               ~utf16:t##.selectionStart
         }
     | Textarea _ -> Multiline
     | Input _ | Select _ -> Field
     | Button _ | A _ -> Control
     | _ ->
       if String.equal (String.lowercase (Js.to_string el##.tagName)) "summary"
       then Control
       else Page)
;;

(* Selected text in a field or the page (so Ctrl+X cuts or does nothing). *)
let has_selection (ev : Dom_html.keyboardEvent Js.t) =
  let in_field =
    match Js.Opt.to_option ev##.target with
    | None -> false
    | Some el ->
      (match Dom_html.tagged el with
       | Textarea t -> t##.selectionStart <> t##.selectionEnd
       | Input i -> i##.selectionStart <> i##.selectionEnd
       | _ -> false)
  in
  in_field
  || not
       (String.is_empty
          (Js.to_string
             (Js.Unsafe.meth_call
                (Js.Unsafe.meth_call Dom_html.window "getSelection" [||])
                "toString"
                [||])))
;;

let key (ev : Dom_html.keyboardEvent Js.t) : Prigh_web.Keys.t =
  { key = Js.Optdef.case ev##.key (fun () -> "") Js.to_string
  ; code = Js.Optdef.case ev##.code (fun () -> "") Js.to_string
  ; selection = has_selection ev
  ; shift = Js.to_bool ev##.shiftKey
  ; alt = Js.to_bool ev##.altKey
  ; ctrl = Js.to_bool ev##.ctrlKey
  ; meta = Js.to_bool ev##.metaKey
  ; target = key_target ev
  }
;;

(* Tab and Shift+Tab go round the open dialog (the page behind is inert),
   not out to the browser's toolbar. The page moves the focus itself, so the
   order does not depend on where each browser starts sequential navigation;
   a scrolling body is a stop, as browsers make it one. *)
let wrap_focus (ev : Dom_html.keyboardEvent Js.t) =
  let k = key ev in
  if (not (String.equal k.key "Tab")) || k.alt || k.ctrl || k.meta
  then false
  else (
    let is_visible_focusable (el : Dom_html.element Js.t) =
      let inert =
        Js.Opt.test
          (Js.Unsafe.meth_call
             el
             "closest"
             [| Js.Unsafe.inject (Js.string "[inert]") |])
      in
      if inert
      then false
      else (
        let style = Dom_html.window##getComputedStyle el in
        let hidden =
          String.equal (Js.to_string style##.display) "none"
          || String.equal (Js.to_string style##.visibility) "hidden"
        in
        (not hidden) && (Js.Unsafe.coerce el)##getClientRects##.length > 0)
    in
    match
      Dom.list_of_nodeList
        (Dom_html.document##querySelectorAll (Js.string ".modal, .preset-editor[role=dialog]"))
      |> List.filter ~f:is_visible_focusable
      |> List.last
    with
    | None -> false
    | Some modal ->
      let stops =
        Dom.list_of_nodeList
          (modal##querySelectorAll
             (Js.string
                "button:not(:disabled), input:not(:disabled), \
                 textarea:not(:disabled), select:not(:disabled), a[href], \
                 summary, [tabindex]:not([tabindex='-1']), .modal-body"))
        |> List.filter ~f:(fun (el : Dom_html.element Js.t) ->
          is_visible_focusable el
          &&
          if Js.to_bool (el##.classList##contains (Js.string "modal-body"))
          then el##.scrollHeight > el##.clientHeight
          else true)
        |> Array.of_list
      in
      let n = Array.length stops in
      if n = 0
      then false
      else (
        let active : Dom_html.element Js.t option =
          Js.Opt.to_option (Js.Unsafe.coerce Dom_html.document)##.activeElement
        in
        let index =
          Option.bind active ~f:(fun a ->
            Array.findi stops ~f:(fun _ el ->
              phys_equal (Js.Unsafe.coerce a) el)
            |> Option.map ~f:fst)
        in
        let target =
          match index, k.shift with
          | Some i, false -> (i + 1) % n
          | Some i, true -> (i - 1 + n) % n
          | None, false -> 0
          | None, true -> n - 1
        in
        let stop = stops.(target) in
        (* WebKit does not focus a scroller without a tabindex. *)
        if
          Js.to_bool (stop##.classList##contains (Js.string "modal-body"))
          && not (Js.to_bool (stop##hasAttribute (Js.string "tabindex")))
        then stop##setAttribute (Js.string "tabindex") (Js.string "-1");
        stop##focus;
        true))
;;

let input_focused () =
  Js.Opt.case
    Dom_html.document##.activeElement
    (fun () -> false)
    (fun el ->
       let tag = String.lowercase (Js.to_string el##.tagName) in
       String.equal tag "input"
       || String.equal tag "textarea"
       || Js.to_bool (Js.Unsafe.get el (Js.string "isContentEditable")))
;;

let narrow () =
  let window = Dom_html.window in
  Prigh_web.Resize.Viewport.narrow
    { width = window##.innerWidth; height = window##.innerHeight }
    ~coarse:
      (Js.to_bool
         (window##matchMedia (Js.string "(pointer: coarse)"))##.matches)
    ~input_focused:(input_focused ())
;;

(* The app is as tall as what the user sees: the on-screen keyboard shrinks
   the visual viewport, and the composer stays over it (phone.css). *)
let set_visual_height () =
  Option.iter (Browser.visual_viewport ()) ~f:(fun (h, top) ->
    let style =
      Js.Unsafe.get Dom_html.document##.documentElement (Js.string "style")
    in
    let set name value =
      ignore
        (Js.Unsafe.meth_call
           style
           "setProperty"
           [| Js.Unsafe.inject (Js.string name)
            ; Js.Unsafe.inject (Js.string (sprintf "%.0fpx" value))
           |]
         : unit)
    in
    let inner = Float.of_int Dom_html.window##.innerHeight in
    set "--vvh" h;
    set "--vvt" top;
    set "--vvb" (Float.max 0. (inner -. (h +. top))))
;;

let install_listeners ~schedule ~current =
  let document = Dom_html.document in
  let listen ?(capture = false) event handler =
    ignore
      (Dom_html.addEventListener
         document
         event
         (Dom.handler handler)
         (Js.bool capture)
       : Dom_html.event_listener_id)
  in
  let in_terminal (ev : #Dom_html.event Js.t) =
    Js.Opt.case ev##.target (fun () -> false) Terminal_widget.contains
  in
  (* Before xterm.js, which keeps the keys it handles to itself: only Ctrl+`
     is ours there. *)
  listen ~capture:true Dom_html.Event.keydown (fun ev ->
    match
      if in_terminal ev then Prigh_web.Keys.handle !current (key ev) else None
    with
    | Some action ->
      Dom.preventDefault ev;
      Dom_html.stopPropagation ev;
      (let model, commands = App.update !current action in
       Gesture_copy.in_gesture commands;
       current := model);
      schedule action;
      Js._false
    | None -> Js._true);
  listen Dom_html.Event.keydown (fun ev ->
    (* An IME composing text owns its keys. *)
    if Js.to_bool (Js.Unsafe.coerce ev)##.isComposing || in_terminal ev
    then Js._true
    else if
      App.Model.waiting !current
      && String.equal (key ev).key "Enter"
      && Time_ns.Span.(
           Time_ns.diff (Time_ns.now ()) !confirm_shown < of_int_ms 350)
    then (
      Dom.preventDefault ev;
      Js._false)
    else (
      match Prigh_web.Keys.handle !current (key ev) with
      | None ->
        if wrap_focus ev
        then (
          Dom.preventDefault ev;
          Js._false)
        else Js._true
      | Some action ->
        Dom.preventDefault ev;
        (* Bonsai applies it on the next frame: a key pressed before then must
           see its effect (e.g. Esc closing a dialog, then Ctrl+K). *)
        (let model, commands = App.update !current action in
         Gesture_copy.in_gesture commands;
         current := model);
        schedule action;
        reveal_selected ();
        Js._false));
  set_visual_height ();
  Editor_size.install ();
  Browser.on_viewport_change (fun () ->
    set_visual_height ();
    Editor_size.fit ~grown:false;
    (* Shrinking the chat over a keyboard need not mutate its contents or
       move scrollTop, so neither observer below will notice the new end. *)
    if !following then Option.iter (chat_element ()) ~f:follow_to_end;
    schedule (App.Action.Set_narrow (narrow ()));
    schedule (Resize_widget.viewport ()));
  (* Ctrl+Shift+V (Cmd+Shift+V), "paste as plain text": a long paste goes in
     the box as text rather than as a chip. The keydown comes just before
     its paste, and the keyup after it (the terminal's Ctrl+Shift+V reads the
     clipboard instead: no paste). *)
  let plain_paste = ref false in
  listen ~capture:true Dom_html.Event.keydown (fun ev ->
    plain_paste
    := Js.to_bool ev##.shiftKey
       && (Js.to_bool ev##.ctrlKey || Js.to_bool ev##.metaKey)
       && ev##.keyCode = 86;
    Js._true);
  listen ~capture:true Dom_html.Event.keyup (fun _ ->
    plain_paste := false;
    Js._true);
  let in_editor (ev : #Dom_html.event Js.t) =
    Js.Opt.case ev##.target (fun () -> false) (fun t ->
      String.equal (Js.to_string t##.id) "editor")
  in
  listen Dom_html.Event.paste (fun (ev : Dom_html.clipboardEvent Js.t) ->
    let plain = !plain_paste in
    plain_paste := false;
    Js.Opt.iter ev##.clipboardData (fun data ->
      if data##.files##.length > 0 && not (in_terminal ev)
      then (
        Dom.preventDefault ev;
        read_images ~schedule data##.files)
      else if in_editor ev && not plain
      then (
        (* Before the textarea takes it: a long one never reaches it. *)
        let text = Js.to_string (data##getData (Js.string "text/plain")) in
        if Prigh_ui.Pasted_text.is_long text
        then (
          Dom.preventDefault ev;
          schedule (App.Action.Paste_text text))));
    Js._true);
  listen Dom_html.Event.dragover (fun ev ->
    Dom.preventDefault ev;
    Js._true);
  listen Dom_html.Event.drop (fun (ev : Dom_html.dragEvent Js.t) ->
    Dom.preventDefault ev;
    Files_widget.drag_end ();
    if not (in_terminal ev)
    then
      Js.Opt.iter ev##.dataTransfer (fun data ->
        if Js.Opt.case ev##.target (fun () -> false) Files_widget.in_panel
        then Files_widget.choose Here (Files_widget.files_of data##.files)
        else read_images ~schedule data##.files);
    Js._true);
  (* A context menu's item: its copy, in the click (see [Gesture_copy]). *)
  listen Dom_html.Event.click (fun ev ->
    Js.Opt.iter ev##.target (fun target ->
      Option.iter
        (Browser.closest
           target
           ".context-menu:not(.field-menu) [data-item]:not([aria-disabled])")
        ~f:(fun item ->
          Js.Opt.iter
            (item##getAttribute (Js.string "data-item"))
            (fun id ->
              Gesture_copy.in_gesture
                (snd
                   (App.update !current (Picker_choose (Js.to_string id)))))));
    Js._true);
  (* Click-swallowing capture listeners first, before chat/link/paging clicks. *)
  Gesture_listeners.install ~schedule;
  Menu_listeners.install ();
  Chat_listeners.install ~schedule;
  Session_link_listeners.install ~schedule;
  ignore
    (Dom_html.addEventListener
       Dom_html.window
       (Dom_html.Event.make "popstate")
       (Dom.handler (fun _ ->
          Option.iter (url_session ()) ~f:(fun id ->
            schedule (App.Action.Follow_session_link { id; new_window = false }));
          Js._true))
       Js._false
     : Dom_html.event_listener_id);
  Annotate_widget.install ~schedule;
  Downsize.install ~schedule;
  Viewer_widget.install ~schedule;
  listen (Dom.Event.make "change") (fun ev ->
    (match Js.Opt.to_option ev##.target with
     | Some el
       when String.equal (Js.to_string el##.id) image_input_id
            || String.equal (Js.to_string el##.id) "chat-attach-input" ->
       let input : Dom_html.inputElement Js.t = Js.Unsafe.coerce el in
       Js.Opt.iter input##.files (fun files -> read_images ~schedule files);
       input##.value := Js.string ""
     | _ -> ());
    Js._true);
  Paging_listeners.install ~schedule;
  Agents_listeners.install ~schedule;
  Jump_listeners.install ();
  Selection_listeners.install ~schedule;
  Field_menu_listeners.install ~schedule;
  Review_margin.install ();
  (* The chat follows new output unless the user has scrolled up. The page
     hears of a change of mind ([Chat_scrolled]) to show the jump button. *)
  let set_following value =
    following := value;
    if not (Bool.equal value !reported)
    then (
      reported := value;
      schedule (App.Action.Chat_scrolled { at_bottom = value }))
  in
  let in_chat (ev : #Dom_html.event Js.t) =
    match chat_element () with
    | None -> false
    | Some chat ->
      Js.Opt.case
        ev##.target
        (fun () -> false)
        (fun target ->
           Js.to_bool
             ((Js.Unsafe.coerce chat)##contains target : bool Js.t))
  in
  (* The scroll events miss what changed the chat's height since the last
     one (an output folded, a message added): leaving the page has the last
     word. *)
  let save_scroll () =
    Option.iter (chat_element ()) ~f:Tab_memory.save_scroll
  in
  (* Following the output scrolls at every chunk: sessionStorage is written
     at most every 300ms (and when the page goes). *)
  let save_pending = ref false in
  let save_scroll_soon () =
    if not !save_pending
    then (
      save_pending := true;
      ignore
        (Dom_html.setTimeout
           (fun () ->
              save_pending := false;
              save_scroll ())
           300.
         : Dom_html.timeout_id_safe))
  in
  ignore
    (Dom_html.addEventListener
       Dom_html.window
       (Dom_html.Event.make "pagehide")
       (Dom.handler (fun _ ->
          save_scroll ();
          Tab_memory.flush_draft ();
          Js._true))
       Js._false
     : Dom_html.event_listener_id);
  listen (Dom_html.Event.make "visibilitychange") (fun _ ->
    if Js.to_bool (Js.Unsafe.get Dom_html.document "hidden")
    then (
      save_scroll ();
      Tab_memory.flush_draft ());
    Js._true);
  listen (Dom_html.Event.make "focusout") (fun _ ->
    Tab_memory.flush_draft ();
    Js._true);
  List.iter
    [ Dom_html.Event.make "wheel"
    ; Dom_html.Event.make "touchstart"
    ; Dom_html.Event.mousedown
    ]
    ~f:(fun event ->
      listen event (fun ev ->
        if in_chat ev then user_scrolled := true;
        Js._true));
  (* Intent first ([Chat_follow.Turn_up]): a wheel or swipe up stops
     following at once; the scroll listener shows the jump button once the
     chat moves, and a turn it does not take follows again. *)
  let turn_up = ref None in
  let touching = ref false in
  let rec settle () =
    ignore
      (Dom_html.window##requestAnimationFrame
         (Js.wrap_callback (fun (_ : Js.number_t) ->
            match !turn_up, chat_element () with
            | None, _ -> ()
            | Some _, None -> turn_up := None
            | Some turn, Some el ->
              (match
                 Chat_follow.Turn_up.frame
                   turn
                   ~top:(Js.to_float el##.scrollTop)
                   ~held:!touching
               with
               | Taken -> turn_up := None
               | Waiting turn ->
                 turn_up := Some turn;
                 settle ()
               | Not_taken ->
                 turn_up := None;
                 if not !following
                 then (
                   set_following true;
                   follow_to_end el))))
       : Dom_html.animation_frame_request_id)
  in
  let turned_up () =
    match !turn_up, chat_element () with
    | Some turn, _ -> turn_up := Some (Chat_follow.Turn_up.again turn)
    | None, Some el when !following ->
      following := false;
      turn_up := Some (Chat_follow.Turn_up.start ~top:(Js.to_float el##.scrollTop));
      settle ()
    | None, _ -> ()
  in
  listen
    (Dom_html.Event.make "wheel")
    (fun (ev : Dom_html.mouseScrollEvent Js.t) ->
       if in_chat ev && Float.(Js.to_float (Js.Unsafe.coerce ev)##.deltaY < 0.)
       then turned_up ();
       Js._true);
  let touch_y = ref None in
  listen Dom_html.Event.touchstart (fun (ev : Dom_html.touchEvent Js.t) ->
    touching := true;
    touch_y
    := Js.Optdef.to_option (ev##.touches##item 0)
       |> Option.map ~f:(fun t -> Js.to_float t##.clientY);
    Js._true);
  List.iter [ Dom_html.Event.touchend; Dom_html.Event.touchcancel ] ~f:(fun event ->
    listen ~capture:true event (fun (ev : Dom_html.touchEvent Js.t) ->
      touching := ev##.touches##.length > 0;
      if not !touching then touch_y := None;
      Js._true));
  ignore
    (Dom_html.addEventListener
       Dom_html.window
       Dom_html.Event.blur
       (Dom.handler (fun _ ->
          touching := false;
          touch_y := None;
          Js._true))
       Js._false
     : Dom_html.event_listener_id);
  listen (Dom_html.Event.make "visibilitychange") (fun _ ->
    if Js.to_bool (Js.Unsafe.get Dom_html.document "hidden")
    then (
      touching := false;
      touch_y := None);
    Js._true);
  listen Dom_html.Event.touchmove (fun (ev : Dom_html.touchEvent Js.t) ->
    (match !touch_y, Js.Optdef.to_option (ev##.touches##item 0) with
     | Some y0, Some t when in_chat ev ->
       let y = Js.to_float t##.clientY in
       if Float.(y > y0 +. 4.)
       then turned_up ()
       else if Float.(y < y0)
       then touch_y := Some y
     | _ -> ());
    Js._true);
  (* Scroll events do not bubble: only capturing sees the chat's. Scrolling
     back to the end follows again; scrolling up any other way (scrollbar,
     keys) stops. *)
  listen ~capture:true (Dom_html.Event.make "scroll") (fun ev ->
    (match chat_element () with
     | Some el when phys_equal (Dom_html.eventTarget ev :> Dom.node Js.t) (el :> Dom.node Js.t) ->
       save_scroll_soon ();
       let top = Js.to_float el##.scrollTop in
       let ours =
         Option.value_map !last_set ~default:false ~f:(fun s ->
           Float.(abs (top -. s) < 2.))
       in
       if at_end el
       then (
         if Option.is_none !turn_up then set_following true)
       else if not ours
       then (
         turn_up := None;
         set_following false)
     | _ -> ());
    Js._true);
  let touches_chat
        (chat : Dom_html.element Js.t)
        (records : MutationObserver.mutationRecord Js.t Js.js_array Js.t)
    =
    let contains (node : Dom.node Js.t) =
      Js.to_bool ((Js.Unsafe.coerce chat)##contains node : bool Js.t)
    in
    let rec check i =
      if i >= records##.length
      then false
      else
        Js.Optdef.case
          (Js.array_get records i)
          (fun () -> check (i + 1))
          (fun (record : MutationObserver.mutationRecord Js.t) ->
             if contains record##.target
             then true
             else (
               let added = record##.addedNodes in
               let rec check_added j =
                 if j >= added##.length
                 then false
                 else
                   Js.Opt.case
                     (added##item j)
                     (fun () -> check_added (j + 1))
                     (fun node ->
                        phys_equal node (chat :> Dom.node Js.t)
                        || contains node
                        || Js.to_bool
                             ((Js.Unsafe.coerce node)##contains chat : bool Js.t)
                        || check_added (j + 1))
               in
               check_added 0 || check (i + 1)))
    in
    check 0
  in
  let observer =
    new%js MutationObserver.mutationObserver
      (Js.wrap_callback (fun records _ ->
         if !following && not (Terminal_widget.only_inside records)
         then
           Option.iter (chat_element ()) ~f:(fun chat ->
             if touches_chat chat records then follow_to_end chat)))
  in
  let options = MutationObserver.empty_mutation_observer_init () in
  options##.childList := true;
  options##.subtree := true;
  options##.characterData := true;
  observer##observe (document :> Dom.node Js.t) options
;;

let escape s =
  String.concat_map s ~f:(function
    | '<' -> "&lt;"
    | '>' -> "&gt;"
    | '&' -> "&amp;"
    | '"' -> "&quot;"
    | c -> String.of_char c)
;;

let on_click id f =
  Option.iter (Dom_html.getElementById_opt id) ~f:(fun el ->
    el##.onclick
    := Dom_html.handler (fun ev ->
         Dom.preventDefault ev;
         f ();
         Js._false))
;;

external browser_auth
  :  Js.js_string Js.t
  -> bool
  -> Js.Unsafe.any
  -> Js.Unsafe.any
  -> Js.Unsafe.any
  -> unit
  = "prigh_browser_auth"

let bind_auth ~finish ~legacy ~failed ~session =
  let backend = Browser.same_origin_ws_url () in
  let accepted user token =
    Accounts.activate
      storage
      { Accounts.Account.backend
      ; user = Some (Js.to_string user)
      ; token = Some (Js.to_string token)
      ; session = None
      };
    ignore (Login.take_signed_out Login.Storage.browser : bool);
    ignore (take_adding () : bool);
    Browser.remove_item refused_key;
    navigate ~backend ~session
  in
  let callback f = Js.Unsafe.inject (Js.wrap_callback f) in
  browser_auth
    (Js.string backend)
    finish
    (callback accepted)
    (callback legacy)
    (callback failed)
;;

(* [adding]: another account, keeping the one we are signed in as. *)
let rec sign_in_form
          ?(notice = false)
          ?(adding = false)
          (settings : Settings.t)
          ~error
  =
  let value = Option.value_map ~default:"" ~f:escape in
  let accounts = Accounts.load storage in
  let current = Accounts.current storage ~backend:settings.backend in
  let is_current account =
    Option.exists current ~f:(Accounts.Account.same account)
  in
  let saved =
    match accounts with
    | [] -> ""
    | accounts ->
      sprintf
        {|<div class="saved-accounts"><p class="saved-title">%s</p>%s</div><p class="saved-or">or sign in</p>|}
        (if adding then "Saved accounts" else "Continue as")
        (String.concat
           (List.mapi accounts ~f:(fun i account ->
              sprintf
                {|<div class="saved-account%s"><button class="saved-switch" type="button" id="account-%d"><span class="avatar">%s</span><span class="saved-who"><span class="saved-name">%s</span><span class="saved-host">%s</span></span>%s</button><button class="btn icon ghost saved-forget" type="button" id="forget-%d" title="Forget %s" aria-label="Forget %s">×</button></div>|}
                (if is_current account then " current" else "")
                i
                (escape
                   (String.prefix
                      (String.uppercase (Accounts.Account.name account))
                      1))
                (escape (Accounts.Account.name account))
                (escape (Accounts.Account.host account))
                (if is_current account && not adding
                 then {|<span class="saved-badge">last used</span>|}
                 else "")
                i
                (escape (Accounts.Account.name account))
                (escape (Accounts.Account.name account)))))
  in
  let back =
    match adding, current with
    | true, Some account ->
      sprintf
        {|<button class="btn ghost" type="button" id="signin-back">Back to %s</button>|}
        (escape (Accounts.Account.name account))
    | _ -> ""
  in
  let login : Login.t =
    if adding then { user = None; password = None } else settings.login
  in
  Browser.set_app_html
    (sprintf
       {|<div class="signin-page"><form class="signin" id="signin-form" method="post">
  <div class="brand"><span class="logo">prigh</span><span class="brand-sub">web</span></div>
  <h1>%s</h1>
  <p class="signin-sub">to the prigh backend at %s</p>
  <p class="signin-error%s" role="alert">%s</p>
  %s
  <button class="btn" type="button" id="authentik" hidden>Sign in with Authentik</button>
  <label hidden>Username <input name="register" autocomplete="off" autocapitalize="off" spellcheck="false"></label>
  <label><span id="identifier">Email or username</span><input id="user" name="user" value="%s" autofocus autocomplete="username" autocapitalize="off" spellcheck="false"></label>
  <label>Password <input id="password" name="password" type="password" value="%s" autocomplete="current-password"></label>
  <details><summary>Backend</summary><input id="backend" name="backend" value="%s"></details>
  <button class="btn primary" type="submit">Sign in</button>
  <button class="btn ghost" type="button" id="signup" hidden>Create an account</button>
  %s
</form></div>|}
       (if adding then "Add an account" else "Sign in")
       (escape settings.backend)
       (if notice then " notice" else "")
       (escape error)
       saved
       (value login.user)
       (value login.password)
       (escape settings.backend)
       back);
  List.iteri accounts ~f:(fun i account ->
    on_click (sprintf "account-%d" i) (fun () -> switch_account account);
    on_click (sprintf "forget-%d" i) (fun () ->
      Accounts.remove storage account;
      sign_in_form ~notice ~adding settings ~error));
  Option.iter current ~f:(fun account ->
    on_click "signin-back" (fun () -> switch_account account));
  let legacy () =
    let field id =
      Option.filter
        (Some (String.strip (Browser.input_value id)))
        ~f:(Fn.non String.is_empty)
    in
    let backend =
      Option.value (field "backend") ~default:settings.backend
    in
    let account =
      { Accounts.Account.backend
      ; user = field "user"
      ; token = field "password"
      ; session = None
      }
    in
    (* Saved as an account once the backend accepts it. *)
    Accounts.activate storage account;
    navigate
      ~backend
      ~session:
        (if adding || not (String.equal backend settings.backend)
         then None
         else settings.session)
  in
  bind_auth ~finish:false ~legacy ~failed:ignore
    ~session:(if adding then None else settings.session)
;;

(* [getTimezoneOffset] is UTC minus local time, in minutes. *)
let utc_offset () =
  let minutes = (new%js Js.date_now)##getTimezoneOffset in
  Time_ns.Span.of_min (Float.of_int (-minutes))
;;

(* The IANA name, when the browser knows it. *)
let time_zone () =
  match
    let intl = Js.Unsafe.get Js.Unsafe.global "Intl" in
    let format = Js.Unsafe.fun_call (Js.Unsafe.get intl "DateTimeFormat") [||] in
    let options = Js.Unsafe.meth_call format "resolvedOptions" [||] in
    Js.Optdef.to_option (Js.Unsafe.get options "timeZone")
  with
  | Some (zone : Js.js_string Js.t) ->
    let zone = String.strip (Js.to_string zone) in
    Option.some_if (not (String.is_empty zone)) zone
  | None -> None
  | exception _ -> None
;;

let run_app (settings : Settings.t) =
  let client =
    Client.create ~connect:(fun () ->
      Ws_transport.connect ~timeout:connect_timeout ~url:settings.backend ())
  in
  (* A page that was in a session before (reloaded, or brought back by the
     browser) on a network that is down starts offline and reconnects. *)
  let known () =
    Option.is_some settings.session
    || List.exists (Accounts.load storage) ~f:(fun a ->
      String.equal a.backend settings.backend)
  in
  don't_wait_for
    (match%bind.Deferred
       match%map.Deferred
         connect_and_hello client settings ~session:settings.session
       with
       | Error _ as e ->
         Client.disconnect client;
         e
       | Ok _ as ok -> ok
     with
     | Error error when refused error || not (known ()) ->
       let%map.Deferred () = Client.close client in
       (* Nothing to be wrong about before the first sign-in. *)
       let error =
         match settings.login.password with
         | None when String.is_prefix error ~prefix:"unauthorised" -> ""
         | _ -> error
       in
       sign_in_form settings ~error
     | result ->
       let handle_ref = ref None in
       (* Laid out for a phone from the first frame: the drawer would show,
          then slide away. *)
       let init = fst (App.update App.init (Set_narrow (narrow ()))) in
       let current = ref init in
       let schedule action =
         Option.iter !handle_ref ~f:(fun handle ->
           Start.Handle.schedule handle action)
       in
       let handle =
         Start.start_and_get_handle
           (module Result_)
           ~bind_to_element_with_id:"app"
           (component client settings ~init ~current)
       in
       handle_ref := Some handle;
       Option.iter (Result.ok result) ~f:(fun (reply, _) ->
         Option.iter
           (Prigh_protocol.Hello_reply.of_json reply |> Or_error.ok)
           ~f:(fun hello -> schedule (App.Action.Hello hello)));
       if
         Option.is_some settings.login.password
         || Option.is_some settings.login.user
       then schedule App.Action.Saved_login;
       schedule
         (App.Action.Set_accounts
            { accounts =
                (if Result.is_ok result
                 then Accounts.remember storage ~backend:settings.backend
                 else Accounts.load storage)
            ; current = Accounts.current storage ~backend:settings.backend
            });
       schedule (App.Action.Set_narrow (narrow ()));
       schedule (App.Action.Set_desktop (Desktop_page.active ()));
       schedule
         (App.Action.Set_origin
            (Js.to_string Dom_html.window##.location##.origin));
       schedule (App.Action.Set_browser_shell (Desktop_page.in_browser ()));
       schedule
         (App.Action.Set_notification_permission
            (Page_notifications.permission ()));
       (let prefs, legacy =
          Pref_cache.load Login.Storage.browser ~owner:(Settings.owner settings)
        in
        schedule (App.Action.Restore_prefs { prefs; legacy }));
       Page_notifications.set_title "prigh";
       Service_worker.on_update_ready (fun () ->
         schedule App.Action.Update_ready);
       Page_notifications.on_visibility_change (fun hidden ->
         schedule (App.Action.Page_hidden hidden));
       Option.iter (Tab_memory.saved_draft ()) ~f:(fun draft ->
         schedule (App.Action.Set_draft draft));
       (match result with
        | Ok (_, None) -> schedule App.Action.Start
        | Ok (_, Some lost) ->
          schedule App.Action.Start;
          schedule
            (App.Action.Show_toast
               { text =
                   sprintf
                     "Session %s is no longer on the backend (it restarted \
                      before saving it): this is another one."
                     lost
               ; error = true
               })
        | Error _ -> schedule App.Action.Backend_closed);
       let on_window event action =
         ignore
           (Dom_html.addEventListener
              Dom_html.window
              (Dom_html.Event.make event)
              (Dom.handler (fun _ ->
                 schedule action;
                 Js._true))
              Js._false
            : Dom_html.event_listener_id)
       in
       on_window "online" (App.Action.Network true);
       on_window "offline" (App.Action.Network false);
       (* iOS Safari restores pages from bfcache with [pageshow.persisted]
          without firing [visibilitychange] or [online]. *)
       ignore
         (Dom_html.addEventListener
            Dom_html.window
            (Dom_html.Event.make "pageshow")
            (Dom.handler (fun ev ->
               if Js.to_bool (Js.Unsafe.get ev (Js.string "persisted"))
               then schedule (App.Action.Page_hidden false);
               Js._true))
            Js._false
          : Dom_html.event_listener_id);
       (* The offset changes with daylight saving time. *)
       let tick () =
         schedule (App.Action.Tick (Time_ns.now ()));
         let utc_offset = utc_offset () in
         if not (Time_ns.Span.equal utc_offset !current.utc_offset)
         then schedule (App.Action.Set_utc_offset utc_offset)
       in
       tick ();
       Option.iter (time_zone ()) ~f:(fun zone ->
         schedule (App.Action.Set_browser_time_zone zone));
       Clock_ns.every (Time_ns.Span.of_sec 30.) tick;
       Clock_ns.every (Time_ns.Span.of_sec 1.) (fun () ->
         if App.Model.ticking !current
         then schedule (App.Action.Clock (Time_ns.now ())));
       install_listeners ~schedule ~current;
       Files_widget.install ~schedule ~backend:settings.backend;
       Resize_widget.install ~schedule;
       don't_wait_for
         (Pipe.iter_without_pushback
            (Client.incoming client)
            ~f:(fun incoming ->
              schedule
                (match incoming with
                 | Event e ->
                   Event (Prigh_web.Chat.received e ~at:(Time_ns.now ()))
                 | Protocol_error e -> Protocol_error e
                 | Stderr text -> Show_toast { text; error = true }
                 | Closed -> Backend_closed)));
       Deferred.unit)
;;

let start () =
  let settings = Settings.load () in
  let refused_message = Browser.get_item refused_key in
  Browser.remove_item refused_key;
  match refused_message with
  | Some message -> sign_in_form settings ~notice:true ~error:message
  | None when Login.take_signed_out Login.Storage.browser ->
    sign_in_form settings ~notice:true ~error:"Signed out."
  | None when take_adding () -> sign_in_form settings ~adding:true ~error:""
  | None -> run_app settings
;;

(* Opened by [prigh web]: signed in with what it was given, which replaces
   any sign-out or refusal noted before. A code already used changes
   nothing. *)
let sign_in_from_link code ~f =
  Browser.post
    ~content_type:"text/plain"
    ~url:Signin_link.path
    ~body:code
    ~f:(fun reply ->
      Option.iter
        (Option.bind reply ~f:Signin_link.Credentials.of_json)
        ~f:(fun (c : Signin_link.Credentials.t) ->
          (match c.prefer_host with
           | Some host -> Browser.set_item Signin_link.prefer_host_key host
           | None -> Browser.remove_item Signin_link.prefer_host_key);
          Accounts.activate
            storage
            { Accounts.Account.backend = (Settings.load ()).backend
            ; user = c.user
            ; token = c.token
            ; session = None
            };
          ignore (Login.take_signed_out Login.Storage.browser : bool);
          ignore (take_adding () : bool);
          Browser.remove_item refused_key);
      f ())
;;

let signed_in_by_desktop = function
  | Some code -> sign_in_from_link code ~f:start
  | None -> start ()
;;

(* [prigh desktop] without a working connection: the backend to run this
   computer's tools for, checked and saved by the sidecar. [unencrypted]:
   the address the sidecar warned is not encrypted, which submitting
   unchanged connects to anyway. *)
let rec desktop_form
          ~key
          ?(connecting = false)
          ?unencrypted
          ~address
          ~user
          ~error
          ()
  =
  let value = Option.value_map ~default:"" ~f:escape in
  let confirming =
    Option.is_some unencrypted
    && [%equal: string option] unencrypted address
  in
  Browser.set_app_html
    (sprintf
       {|<div class="signin-page"><form class="signin" id="desktop-form">
  <div class="brand"><span class="logo">prigh</span><span class="brand-sub">desktop</span></div>
  <h1>Connect to a backend</h1>
  <p class="signin-sub">prigh runs this computer's tools for a prigh backend (prigh serve). The connection is saved for next time.</p>
  <p class="signin-error" role="alert">%s</p>
  <label>Backend address <input id="address" name="address" value="%s" placeholder="wss://host/ws or host:port" autofocus autocomplete="url" autocapitalize="off" spellcheck="false" inputmode="url"></label>
  <label>User name <input id="user" name="user" value="%s" placeholder="optional" autocomplete="username" autocapitalize="off" spellcheck="false"></label>
  <label>Password <input id="password" name="password" type="password" placeholder="the backend's token" autocomplete="current-password"></label>
  <button class="btn %s" type="submit" id="desktop-connect"%s>%s</button>
  <button class="btn ghost" type="button" id="desktop-quit">Quit prigh</button>
</form></div>|}
       (escape (Option.value error ~default:""))
       (value address)
       (value user)
       (if confirming then "danger" else "primary")
       (if connecting then " disabled" else "")
       (if connecting
        then "Connecting…"
        else if confirming
        then "Connect without encryption"
        else "Connect"));
  on_click "desktop-quit" Desktop_page.quit;
  Option.iter
    (Dom_html.getElementById_coerce "desktop-form" Dom_html.CoerceTo.form)
    ~f:(fun form ->
      ignore
        (Dom_html.addEventListener
           form
           Dom_html.Event.submit
           (Dom.handler (fun ev ->
              Dom.preventDefault ev;
              let field id =
                Option.filter
                  (Some (String.strip (Browser.input_value id)))
                  ~f:(Fn.non String.is_empty)
              in
              let address = field "address" in
              let user = field "user" in
              let token = field "password" in
              (match address with
               | None ->
                 desktop_form
                   ~key
                   ~address
                   ~user
                   ~error:
                     (Some
                        "Enter the backend's address: HOST:PORT (its -web or \
                         -listen port), or a prigh-web URL such as \
                         wss://host/ws.")
                   ()
               | Some address ->
                 desktop_form
                   ~key
                   ~connecting:true
                   ~address:(Some address)
                   ~user
                   ~error:None
                   ();
                 Desktop_page.connect
                   ~key
                   ~address
                   ~user
                   ~token
                   ~plaintext:
                     ([%equal: string option] unencrypted (Some address))
                   ~f:(function
                   | Some (Connected code) -> signed_in_by_desktop code
                   | Some (Remote url) ->
                     Browser.navigate (Desktop_page.follow url)
                   | Some Signin -> desktop key
                   | Some (Refused error) ->
                     desktop_form
                       ~key
                       ~address:(Some address)
                       ~user
                       ~error:(Some error)
                       ()
                   | Some (Plaintext warning) ->
                     desktop_form
                       ~key
                       ~unencrypted:address
                       ~address:(Some address)
                       ~user
                       ~error:(Some warning)
                       ()
                   | None -> desktop_lost ()));
              Js._false))
           Js._false
         : Dom_html.event_listener_id))

and desktop_lost () =
  Dom_html.document##.onkeydown := Dom_html.no_handler;
  Browser.set_app_html
    {|<div class="signin-page"><div class="signin"><div class="brand"><span class="logo">prigh</span><span class="brand-sub">desktop</span></div><h1>prigh desktop is not answering</h1><p class="signin-error" role="alert">It has stopped, or this page is not its window: close it and start prigh again.</p></div></div>|}

(* Where the sidecar stands, shown: [signin] tells it the window was sent
   back to its sign-in page. *)
and desktop ?signin key =
  Desktop_page.status ?signin ~key () ~f:(function
    | Some (Connect { address; user; error }) ->
      desktop_form ~key ~address ~user ~error ()
    | Some (Connected { code }) -> signed_in_by_desktop code
    | Some (Remote url) -> Browser.navigate (Desktop_page.follow url)
    | Some (Signin { site; login; waiting; error; expired }) ->
      let s = { Desktop_link.Signin_page.site; login; expired } in
      (match waiting with
       | Some _ ->
         (* A reload while it waits: joins the sign-in under way. *)
         desktop_signin_browser ~key s
       | None -> desktop_signin ~key s ~error)
    | None -> desktop_lost ())

(* [prigh desktop -ui remote] when a sign-in proxy guards the backend's
   site: signing in to it through the default browser (where the user is
   already signed in), or in the window. *)
and desktop_signin ~key (s : Desktop_link.Signin_page.t) ~error =
  Dom_html.document##.onkeydown := Dom_html.no_handler;
  Browser.set_app_html
    (sprintf
       {|<div class="signin-page"><form class="signin" id="desktop-signin">
  <div class="brand"><span class="logo">prigh</span><span class="brand-sub">desktop</span></div>
  <h1>%s</h1>
  <p class="signin-sub">%s</p>
  <p class="signin-error" role="alert">%s</p>
  <button class="btn primary" type="submit" id="desktop-signin-browser" autofocus>Sign in with your browser</button>
  <button class="btn ghost" type="button" id="desktop-signin-here">Sign in here</button>
  <button class="btn ghost" type="button" id="desktop-quit">Quit prigh</button>
</form></div>|}
       (escape (Desktop_link.Signin_page.heading s))
       (escape (Desktop_link.Signin_page.explanation s))
       (escape (Option.value error ~default:"")));
  Option.iter
    (Dom_html.getElementById_coerce
       "desktop-signin-browser"
       Dom_html.CoerceTo.button)
    ~f:(fun button -> button##focus);
  on_click "desktop-quit" Desktop_page.quit;
  on_click "desktop-signin-here" (fun () ->
    Desktop_page.signin ~key ~how:Here ~f:(desktop_signed_in ~key));
  Option.iter
    (Dom_html.getElementById_coerce "desktop-signin" Dom_html.CoerceTo.form)
    ~f:(fun form ->
      ignore
        (Dom_html.addEventListener
           form
           Dom_html.Event.submit
           (Dom.handler (fun ev ->
              Dom.preventDefault ev;
              desktop_signin_browser ~key s;
              Js._false))
           Js._false
         : Dom_html.event_listener_id))

(* Waiting for the sign-in through the browser; Esc cancels it. *)
and desktop_signin_browser ~key (s : Desktop_link.Signin_page.t) =
  Browser.set_app_html
    (sprintf
       {|<div class="signin-page"><div class="signin" id="desktop-signin" role="dialog" aria-labelledby="desktop-signin-title">
  <div class="brand"><span class="logo">prigh</span><span class="brand-sub">desktop</span></div>
  <h1 id="desktop-signin-title">%s</h1>
  <p class="signin-sub" role="status">Waiting for you to allow it in your browser…</p>
  <button class="btn primary" type="button" id="desktop-signin-again">Open it again</button>
  <button class="btn ghost" type="button" id="desktop-signin-cancel">Cancel</button>
</div></div>|}
       (escape (Desktop_link.Signin_page.heading s)));
  Option.iter
    (Dom_html.getElementById_coerce
       "desktop-signin-again"
       Dom_html.CoerceTo.button)
    ~f:(fun button -> button##focus);
  let cancel () =
    desktop_signin ~key s ~error:None;
    Desktop_page.signin ~key ~how:Cancel ~f:(fun (_ : _ option) -> ())
  in
  on_click "desktop-signin-cancel" cancel;
  on_click "desktop-signin-again" (fun () ->
    Desktop_page.signin ~key ~how:Again ~f:(function
      | Some (Failed _) -> desktop key
      | Some (Remote _ | Done | Cancelled) | None -> ()));
  Dom_html.document##.onkeydown
  := Dom_html.handler (fun ev ->
    match Js.Optdef.to_option ev##.key with
    | Some key when String.equal (Js.to_string key) "Escape" ->
      cancel ();
      Js._false
    | _ -> Js._true);
  Desktop_page.signin ~key ~how:Browser ~f:(desktop_signed_in ~key)

and desktop_signed_in ~key : Desktop_link.Signin_reply.t option -> unit =
  function
  | Some (Remote url) ->
    Dom_html.document##.onkeydown := Dom_html.no_handler;
    Browser.navigate (Desktop_page.follow url)
  | Some Done -> ()
  | Some (Failed _ | Cancelled) -> desktop key
  | None -> desktop_lost ()
;;

(* vdom_thunk.js: without it, no [View_cache] node is ever reused. *)
external reuse_vdom_thunks : unit -> unit = "prigh_reuse_vdom_thunks"

let run () =
  reuse_vdom_thunks ();
  Async_js.init ();
  Service_worker.register ();
  Desktop_page.take_shell ();
  External_link_listeners.install ();
  Desktop_page.take_hint ();
  let signin = Desktop_page.signin_requested () in
  match Desktop_page.key () with
  | Some key -> desktop ~signin key
  | None
    when Option.exists (Browser.query_param "authentik") ~f:(function
      | "finish" | "error" -> true
      | _ -> false) ->
    let failed () =
      sign_in_form
        { Settings.backend = Browser.same_origin_ws_url ()
        ; login = { user = None; password = None }
        ; session = None
        ; prefer_host = None
        }
        ~error:
          "Couldn’t sign in with Authentik. Ask your administrator to \
           provision your account, then try again."
    in
    if Option.equal String.equal (Browser.query_param "authentik") (Some "finish")
    then bind_auth ~finish:true ~legacy:ignore ~failed ~session:None
    else failed ()
  | None ->
    (match Cli_signin_page.take (), Signin_link.code_of_hash (Browser.hash ()) with
     | Some request, _ ->
       let settings = Settings.load () in
       Cli_signin_page.show request ~login:settings.login ~sign_in:(fun ~error ->
         sign_in_form settings ~notice:true ~error)
     | None, Some code ->
       Browser.clear_hash ();
       sign_in_from_link code ~f:start
     | None, None -> start ())
;;
