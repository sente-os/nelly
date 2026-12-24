(** Pictures of the web's, kept in the cache. *)

type t

type download =
  url:string -> string -> (Guitype_web.outcome, Guitype_web.error) result

val make : download:download -> now:(unit -> Ptime.t) -> folder:string -> t
(** Keeps them in [folder], made if it is missing, and clears out those not
    fetched for a while. Made inside {!Guitype.App.run}. *)

val file : t -> string -> string option
(** The file of the picture at the address, once it is fetched: asking fetches
    it, and what draws it is drawn again when it comes. *)

val is_coming : t -> string -> bool
(** Whether the picture at the address, asked for by {!file}, may still come. *)
