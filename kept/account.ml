module J = Wiretype

let src = Logs.Src.create "nelly.kept" ~doc:"What Nelly keeps"

module Log = (val Logs.src_log src : Logs.LOG)

type t = { file : string }

type kept = {
  server : string;
  token : string;
  client_id : string;
  client_secret : string;
}
[@@deriving wiretype]

let make ~folder = { file = Whole_file.within folder "Account" }

let read t =
  match In_channel.with_open_bin t.file In_channel.input_all with
  | exception Sys_error _ -> None
  | text -> (
      match J.Json.decode kept_shape text with
      | Ok { server; token; client_id; client_secret } ->
          Some
            { Client.Sign_in.server; token; app = { client_id; client_secret } }
      | Error problems ->
          Log.warn (fun m ->
              m "the account kept could not be read: %d problems"
                (List.length problems));
          None)

let keep t = function
  | None ->
      Whole_file.remove t.file;
      if Sys.file_exists t.file then Error "its file could not be removed"
      else Ok ()
  | Some { Client.Sign_in.server; token; app = { client_id; client_secret } }
    -> (
      match
        J.Json.encode kept_shape { server; token; client_id; client_secret }
      with
      | Ok text -> Whole_file.write t.file text
      | Error why -> Error (J.Unwritable.to_string why))
