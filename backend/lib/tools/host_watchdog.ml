open! Core
open! Import

module Outcome = struct
  type 'a t =
    | Answer of 'a
    | Silent of float
end

let deadline ~name ~arguments =
  if String.equal name (Tool.name Tool_bash.tool)
  then Tool_bash.host_deadline arguments
  else None
;;

let await ~sleep ~name ~arguments answer : _ Outcome.t =
  match deadline ~name ~arguments with
  | None -> Answer (answer ())
  | Some after ->
    Fiber.first
      (fun () -> Outcome.Answer (answer ()))
      (fun () ->
         sleep after;
         Silent after)
;;

let silent_result ~host_name after =
  Tool_result.error
    (sprintf
       "[tool host %S did not answer within %s, past the command's timeout: it \
        was told to stop it. Check the host is still running (restart its TUI \
        or prigh tool-host), then run the command again]"
       host_name
       (Background_tasks.seconds_text after))
;;
