open! Core

module Style = struct
  type t =
    | Short
    | Status
    | Detail
    | Thousands
end

let short n =
  if Float.(n < 1000.)
  then sprintf "%.0f" n
  else if Float.(n < 10000.)
  then sprintf "%.1fk" (n /. 1e3)
  else if Float.(n < 1e6)
  then sprintf "%.0fk" (Float.round (n /. 1e3))
  else if Float.(n < 1e7)
  then sprintf "%.1fM" (n /. 1e6)
  else if Float.(n < 1e9)
  then sprintf "%.0fM" (Float.round (n /. 1e6))
  else if Float.(n < 1e10)
  then sprintf "%.1fB" (n /. 1e9)
  else sprintf "%.0fB" (Float.round (n /. 1e9))
;;

let status n =
  if Float.(n >= 1e9)
  then sprintf "%.1fB" (n /. 1e9)
  else if Float.(n >= 1e6)
  then sprintf "%.1fM" (n /. 1e6)
  else if Float.(n >= 10_000.)
  then sprintf "%.0fk" (Float.round_down (n /. 1000.))
  else if Float.(n >= 1000.)
  then sprintf "%.1fk" (n /. 1000.)
  else sprintf "%.0f" n
;;

let detail n =
  if Float.(n >= 1e9)
  then sprintf "%.1fB" (n /. 1e9)
  else if Float.(n >= 1e6)
  then sprintf "%.1fM" (n /. 1e6)
  else if Float.(n >= 1000.)
  then sprintf "%.1fk" (n /. 1000.)
  else sprintf "%.0f" n
;;

let thousands n =
  if Float.(n < 1000.)
  then sprintf "%.0f" n
  else if Float.(n < 100_000.)
  then sprintf "%.1fk" (n /. 1000.)
  else if Float.(n < 1e6)
  then sprintf "%.0fk" (Float.round_down (n /. 1000.))
  else status n
;;

let to_string ?(style = Style.Short) n =
  match style with
  | Short -> short n
  | Status -> status n
  | Detail -> detail n
  | Thousands -> thousands n
;;
