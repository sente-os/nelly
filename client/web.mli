(** What the client asks of the web, so that a test can be a server. *)

type request = {
  method_ : Mastodon.Api.method_;
  url : string;
  headers : (string * string) list;
  body : string;
}

type answer = {
  status : int;
  links : string option;  (** Its [Link] header. *)
  text : string;
}

type t = {
  send : request -> (answer, string) result;
      (** Any status is an answer. An error says why there was none. *)
  listen :
    url:string ->
    headers:(string * string) list ->
    (name:string -> string -> unit) ->
    string;
      (** Hands on each event of a stream until it ends: why it did. *)
}

val make : Guitype_web.t -> t
