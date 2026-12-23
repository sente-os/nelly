(* Nelly's own log source, on which the program writes what went wrong. *)

let src = Logs.Src.create "nelly" ~doc:"Nelly, a Mastodon client"

include (val Logs.src_log src : Logs.LOG)
