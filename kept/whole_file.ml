(* Files of the person's own, written whole or not at all, and never readable
   by another, even as they are written. *)

let within folder name =
  (match Sys.mkdir folder 0o700 with () -> () | exception Sys_error _ -> ());
  Filename.concat folder name

let remove path =
  match Sys.remove path with () -> () | exception Sys_error _ -> ()

let write path text =
  let fresh = path ^ ".new" in
  remove fresh;
  match
    Out_channel.with_open_gen
      [ Open_wronly; Open_creat; Open_excl; Open_binary ] 0o600 fresh
      (fun file -> Out_channel.output_string file text);
    Sys.rename fresh path
  with
  | () -> Ok ()
  | exception Sys_error why ->
      remove fresh;
      Error why
