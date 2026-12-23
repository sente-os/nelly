(** What a column can show, by itself and from one run to the next. *)

type t =
  | Home
  | Notifications
  | Local
  | Federated
  | Mine
  | Favourites
  | Bookmarks
  | List of Mastodon.Entity.people_list
  | Tag of string
  | Person of { id : Mastodon.Id.Account.t; name : string }

val equal : t -> t -> bool
val name : t -> string
val icon : t -> Guitype.Icon.source

val to_string : t -> string
(** As it is kept, for {!of_string}. *)

val of_string : string -> t option
