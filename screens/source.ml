module Id = Mastodon.Id
module Entity = Mastodon.Entity
module Icon = Guitype.Icon

type t =
  | Home
  | Notifications
  | Local
  | Federated
  | Mine
  | Favourites
  | Bookmarks
  | List of Entity.people_list
  | Tag of string
  | Person of { id : Id.Account.t; name : string }

let name = function
  | Home -> "Home"
  | Notifications -> "Notifications"
  | Local -> "This server"
  | Federated -> "All servers"
  | Mine -> "Profile"
  | Favourites -> "Favourites"
  | Bookmarks -> "Bookmarks"
  | List { title; _ } -> title
  | Tag name -> "#" ^ name
  | Person { name; _ } -> name

let icon : t -> Icon.source = function
  | Home -> Type "application/x-vnd.Be-directory"
  | Notifications -> Type "application/x-vnd.Haiku-notification_server"
  | Local -> Type "application/x-vnd.Be-volume"
  | Federated -> Type "text/html"
  | Mine | Person _ | List _ -> Type "application/x-person"
  | Favourites | Tag _ -> Type "application/x-vnd.Be-query"
  | Bookmarks -> Type "application/x-vnd.Be-bookmark"

(* A word, and for what the server names, its id and its name. *)
let to_string = function
  | Home -> "home"
  | Notifications -> "notifications"
  | Local -> "local"
  | Federated -> "federated"
  | Mine -> "mine"
  | Favourites -> "favourites"
  | Bookmarks -> "bookmarks"
  | List { id; title } -> String.concat " " [ "list"; (id :> string); title ]
  | Tag name -> "tag " ^ name
  | Person { id; name } -> String.concat " " [ "person"; (id :> string); name ]

let equal a b = String.equal (to_string a) (to_string b)

let of_string text =
  match String.split_on_char ' ' text with
  | [ "home" ] -> Some Home
  | [ "notifications" ] -> Some Notifications
  | [ "local" ] -> Some Local
  | [ "federated" ] -> Some Federated
  | [ "mine" ] -> Some Mine
  | [ "favourites" ] -> Some Favourites
  | [ "bookmarks" ] -> Some Bookmarks
  | "list" :: id :: title ->
      Some (List { id = Id.List.of_string id; title = String.concat " " title })
  | [ "tag"; name ] -> Some (Tag name)
  | "person" :: id :: name ->
      Some
        (Person { id = Id.Account.of_string id; name = String.concat " " name })
  | _ -> None
