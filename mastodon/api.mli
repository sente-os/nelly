(** What is asked of a server, and how its answer is read: values alone, which
    {!Client} sends. *)

type timeline =
  | Home
  | Local
  | Federated
  | Favourites
  | Bookmarks
  | Of_account of Id.Account.t
  | Of_tag of string
  | Of_list of Id.List.t

(** What a request carries. *)
type body =
  | Empty
  | Form of (string * string) list
  | File of { name : string; type_ : string; contents : string }

type method_ = Get | Post | Put | Delete

type 'a call = {
  method_ : method_;
  path : string;  (** From the server's root, with its query. *)
  body : body;
  once : string option;
      (** A key by which the server knows a request sent again, and does it
          once. *)
  read : string -> ('a, string) result;
}

type 'a page = { items : 'a list; older : 'a page_call option }
(** Some of a list, and how to ask for what comes after. *)

and 'a page_call = { from : string; read_items : 'a list Entity.reader }

val page :
  'a page_call -> links:string option -> string -> ('a page, string) result
(** Reads a page, given the answer's [Link] header. *)

val timeline : timeline -> Entity.post page_call

val stream : timeline -> string option
(** The path its new posts are told of at as they come, if they are. The home
    timeline's tells of the person's notifications too. *)

val notifications : Entity.notification page_call

val unread : int call
(** How many notifications are new to the person, wherever they read them. *)

val read_up_to : Id.Notification.t -> unit call
val people_lists : Entity.people_list list call
val home_server : Entity.server call

val home_server_before_4 : Entity.server call
(** As servers older than Mastodon 4, and others like it, answer. *)

val own_account : Entity.account call
val account : Id.Account.t -> Entity.account call
val relationship : Id.Account.t -> Entity.relationship call
val follow : Id.Account.t -> bool -> unit call
val context : Id.Status.t -> Entity.context call

val search : string -> Entity.found call
(** People, hashtags and posts with these words, as far as the server lets them
    be found; an address of either, wherever it is. *)

(** What a person does to a post, and undoes. *)
type mark = Boost | Favourite | Bookmark

val mark : Id.Status.t -> mark -> bool -> unit call
val delete : Id.Status.t -> unit call

type draft = {
  text : string;
  warning : string;
  visibility : Entity.visibility;
  answers : Id.Status.t option;
  media : Id.Media.t list;
}

val publish : once:string -> draft -> Entity.post call

val upload : name:string -> type_:string -> string -> Entity.media call
(** Sends a file's contents, to go with a post. *)

val describe : Id.Media.t -> string -> unit call

val uploaded : Id.Media.t -> Entity.media call
(** Asked until the server has made a file ready. *)

val letters : string -> int
(** How many of a post's letters the text takes, as Mastodon counts: an address
    is 23, and an account of another server only its name. *)

(** {1 Signing in} *)

type app = { client_id : string; client_secret : string }

val register : name:string -> website:string -> redirect:string -> app call

val authorize :
  server:string ->
  redirect:string ->
  state:string ->
  creates:bool ->
  app ->
  string
(** The address a person lets the program in at, making an account first if it
    [creates] one, where the server can. *)

val token : redirect:string -> code:string -> app -> string call
val revoke : token:string -> app -> unit call
val joining : Entity.joining call

val sign_up_page : string -> string
(** Where Mastodon has the page an account is made on, of the server. *)

val directory_server : string

val directory : Entity.listing list call
(** The servers that take new people, asked of {!directory_server}. *)

val server_of : string -> string option
(** The server a person means by what they typed, as [https://example.social]: a
    name, an address or an account, [\@me\@example.social]. *)
