open! Core
open! Import

type t = P.Approval_mode.t [@@deriving sexp_of, equal]

let of_state (s : P.State.t) = s.approval_mode

let cycle (t : t) : t =
  match t with
  | Ask -> Auto_edit
  | Auto_edit -> Smart
  | Smart -> Auto
  | Auto -> Ask
;;

let label = P.Approval_mode.to_string
let choices = P.Approval_mode.all
let names = List.map choices ~f:label
let of_name = P.Approval_mode.of_string

(* The backend's classification: its test "which built-in tools ask in each
   mode" lists the tools that ask. *)
let others_ask = "bash, job_input and MCP tools ask first"

let title (t : t) =
  match t with
  | Ask -> "Asks: edits & commands"
  | Auto_edit -> "Asks: commands"
  | Smart -> "Smart: a model decides"
  | Auto -> "Auto: never asks"
;;

let describe (t : t) =
  match t with
  | Ask -> "bash, job_input, edits and MCP tools ask first"
  | Auto_edit -> "file edits run; " ^ others_ask
  | Smart ->
    "edits in the project run; the approval model lets other calls run or asks \
     you, saying why (/approval-model)"
  | Auto -> "tools run without asking"
;;

let params t = [ "approval_mode", P.Json.str (label t) ]
