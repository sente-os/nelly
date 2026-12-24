(* How long ago, as short as a column at a post's right has room for. *)

let text ~now at =
  let seconds = Ptime.Span.to_float_s (Ptime.diff now at) in
  let whole unit = Float.to_int (seconds /. unit) in
  if Float.compare seconds 60. < 0 then "now"
  else if Float.compare seconds 3600. < 0 then
    Printf.sprintf "%d min" (whole 60.)
  else if Float.compare seconds 86_400. < 0 then
    Printf.sprintf "%d h" (whole 3600.)
  else if Float.compare seconds (7. *. 86_400.) < 0 then
    Printf.sprintf "%d d" (whole 86_400.)
  else Guitype.Locale.date at
