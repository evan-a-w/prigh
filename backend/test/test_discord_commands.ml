open! Core
open Prigh
module Json = Jsonaf

let json text = Or_error.ok_exn (Json.parse text)

let%expect_test "Discord slash commands for servers and DMs" =
  List.iter Discord_commands.definitions ~f:(function
    | `Object fields ->
      let get = List.Assoc.find_exn fields ~equal:String.equal in
      if
        List.mem
          [ `String "init-server"; `String "sessions" ]
          (get "name")
          ~equal:Poly.equal
      then
        List.map [ "name"; "type"; "integration_types"; "contexts" ] ~f:get
        |> fun values -> print_endline (Json.to_string (`Array values))
    | _ -> assert false);
  [%expect
    {|
    ["init-server",1,[0],[0]]
    ["sessions",1,[0],[0,1]]
    |}];
  List.iter
    [ {|{"type":2,"application_id":"1","id":"2","token":"example","guild_id":"3","channel":{"id":"4"},"member":{"user":{"id":"5","username":"owner"}},"data":{"type":1,"name":"init-server","options":[{"type":5,"name":"force","value":true}]}}|}
    ; {|{"type":2,"application_id":"1","id":"2","token":"example","channel_id":"4","user":{"id":"5","username":"owner"},"data":{"type":1,"name":"session","options":[{"type":3,"name":"session","value":"2"}]}}|}
    ; {|{"type":2,"application_id":"1","id":"2","token":"example","channel_id":"4","user":{"id":"5"},"data":{"type":1,"name":"init-server","options":[{"type":3,"name":"force","value":"true"}]}}|}
    ; {|{"type":4}|}
    ]
    ~f:(fun raw ->
      let command =
        Option.map
          (Discord_commands.interaction (json raw))
          ~f:(fun i -> i.guild_id, i.channel_id, i.user_id, i.command)
      in
      print_s
        [%sexp
          (command : (string option * string * string * string option) option)]);
  [%expect
    {|
    (((3) 4 5 ("/init-server --force")))
    ((() 4 5 ("/session 2")))
    ((() 4 5 ()))
    ()
    |}]
;;
