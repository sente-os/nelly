module R = Guitype.Reactive
module App = Guitype.App

type download =
  url:string -> string -> (Guitype_web.outcome, Guitype_web.error) result

type state = Fetching | Ready of string | None_there

type t = {
  download : download;
  folder : string;
  states : (string, state) Hashtbl.t;
  arrived : int R.accessor;
  set_arrived : int R.setter;
  turns : Eio.Semaphore.t;
}

let at_once = 6
let kept_for = 14. *. 86_400.

let clear_out ~now folder =
  let old path =
    match Unix.stat path with
    | { Unix.st_mtime; _ } ->
        Float.compare (Ptime.to_float_s now -. st_mtime) kept_for > 0
    | exception Unix.Unix_error _ -> false
  in
  let names =
    match Sys.readdir folder with
    | names -> names
    | exception Sys_error _ -> [||]
  in
  Array.iter
    (fun name ->
      let path = Filename.concat folder name in
      if old path then
        match Sys.remove path with () -> () | exception Sys_error _ -> ())
    names

let make ~download ~now ~folder =
  (match Sys.mkdir folder 0o755 with () -> () | exception Sys_error _ -> ());
  clear_out ~now:(now ()) folder;
  let arrived, set_arrived = R.create_signal ~equals:Int.equal 0 in
  {
    download;
    folder;
    states = Hashtbl.create 256;
    arrived;
    set_arrived;
    turns = Eio.Semaphore.make at_once;
  }

let read path =
  match In_channel.with_open_bin path In_channel.input_all with
  | text -> Some text
  | exception Sys_error _ -> None

let fetch t address path =
  Eio.Semaphore.acquire t.turns;
  let state =
    Fun.protect ~finally:(fun () -> Eio.Semaphore.release t.turns) @@ fun () ->
    match t.download ~url:address path with
    | Ok Fetched -> (
        match read path with
        | Some picture when Mastodon.Png.sound picture -> Ready path
        | Some _ | None ->
            (match Sys.remove path with
            | () -> ()
            | exception Sys_error _ -> ());
            None_there)
    | Ok Not_found -> None_there
    | Error (`Download why) ->
        Logging.info (fun m -> m "a picture did not come: %s" why);
        None_there
  in
  Hashtbl.replace t.states address state;
  R.update t.set_arrived succ

let file t address =
  ignore (R.get t.arrived : int);
  match Hashtbl.find_opt t.states address with
  | Some (Ready path) -> Some path
  | Some (Fetching | None_there) -> None
  | None when not (Mastodon.Rich.is_web address) -> None
  | None ->
      let path =
        Filename.concat t.folder (Digest.to_hex (Digest.string address))
      in
      if Sys.file_exists path then (
        Hashtbl.replace t.states address (Ready path);
        Some path)
      else (
        Hashtbl.replace t.states address Fetching;
        R.detach (fun () -> App.fork (fun () -> fetch t address path));
        None)

let is_coming t address =
  ignore (R.get t.arrived : int);
  match Hashtbl.find_opt t.states address with
  | Some Fetching -> true
  | Some (Ready _ | None_there) | None -> false
