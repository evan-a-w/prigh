open! Core

let to_string n =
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
