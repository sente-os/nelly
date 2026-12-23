module J = Wiretype

type t = {
  notifications : bool; [@default true]
  deskbar : bool; [@default true]
  columns : string list; [@default []]
}
[@@deriving wiretype]

let at_first = { notifications = true; deskbar = true; columns = [] }
let file folder = Whole_file.within folder "Preferences"

let read ~folder =
  match In_channel.with_open_bin (file folder) In_channel.input_all with
  | exception Sys_error _ -> at_first
  | text -> (
      match J.Json.decode shape text with Ok t -> t | Error _ -> at_first)

let write ~folder t =
  match J.Json.encode shape t with
  | Ok text -> Whole_file.write (file folder) text
  | Error why -> Error (J.Unwritable.to_string why)
