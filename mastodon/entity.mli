(** What a server tells of: accounts, posts and what happened to them. *)

type account = {
  id : Id.Account.t;
  name : string;  (** The one shown, or the user's where there is none. *)
  handle : string;  (** [user], or [user@server] of another server. *)
  url : string;
  avatar : string;
  header : string option;
  note : Rich.block list;
  followers : int;
  following : int;
  posts : int;
  locked : bool;  (** Whether a follower is let in by hand. *)
  bot : bool;
  emojis : Rich.emoji list;
}

type media_kind = Image | Video | Audio | Other

type media = {
  id : Id.Media.t;
  kind : media_kind;
  url : string;
  preview : string option;
  description : string option;
  shape : float option;  (** How many times as wide as it is high. *)
  width : float option;  (** How many pixels wide the one at [url] is. *)
}

type visibility = Public | Unlisted | Followers | Direct

val visibility_to_string : visibility -> string
(** As the server writes it. *)

type answer = { title : string; votes : int option }
type poll = { answers : answer list; votes : int; ended : bool }

type card = {
  url : string;
  title : string;
  provider : string;
  image : string option;
}
(** The page a post links to, as it says of itself. *)

type mention = { account : Id.Account.t; handle : string; url : string }

type status = {
  id : Id.Status.t;
  url : string option;
  at : Ptime.t;
  account : account;
  body : Rich.block list;
  warning : string;
      (** What is said in its place at first; empty if nothing. *)
  sensitive : bool;  (** Whether its pictures are covered at first. *)
  visibility : visibility;
  answers : Id.Status.t option;  (** The post it replies to. *)
  replies : int;
  boosts : int;
  favourites : int;
  boosted : bool;
  favourited : bool;
  bookmarked : bool;
  media : media list;
  mentions : mention list;
  tags : string list;
  card : card option;
  poll : poll option;
  quoted : status option;
}

type post = { id : Id.Status.t; booster : account option; status : status }
(** A place in a timeline: a post, or one an account boosted there. [id] is the
    place's own. *)

type event =
  | Mentioned
  | Boosted
  | Favourited
  | Followed
  | Asked_to_follow
  | Poll_ended
  | Edited
  | Posted
  | Quoted
  | Something_else  (** A kind a newer server has. *)

type notification = {
  id : Id.Notification.t;
  event : event;
  at : Ptime.t;
  account : account;
  status : status option;
}

type relationship = { following : bool; requested : bool; followed_by : bool }

type server = {
  title : string;
  most_letters : int;  (** In a post. *)
  most_media : int;  (** With a post. *)
  streaming : string option;
      (** The address its events come from, if it says one. *)
  local_feed : bool;  (** Whether its own live feed can be read. *)
  federated_feed : bool;  (** Whether its feed of every server's can be. *)
}

(** How an account is made on a server. *)
type joining =
  | Closed
  | In_the_browser of { reviewed : bool }
      (** On the page it lets a program in at, asked to make an account. *)
  | On_its_page of { reviewed : bool; page : string option }
      (** Apart from any program: at [page], or where Mastodon has it. The
          person then signs in. *)

(** What a server of the directory is about, as joinmastodon.org sorts them. *)
type category =
  | General
  | Regional
  | Technology
  | Games
  | Music
  | Art
  | Books
  | Food
  | Sport
  | Hobbies
  | Activism
  | Academia
  | Journalism
  | Religion
  | Lgbt
  | Furry
  | People_of_colour
  | Other of string  (** One not known here, as it is written there. *)

type listing = {
  domain : string;
  about : string;
  category : category;
  picture : string option;  (** The address of the one it shows of itself. *)
  languages : string list;
  people : int;  (** Active in the last week. *)
  reviewed : bool;  (** A person looks at each who asks to join. *)
}
(** A server of the directory joinmastodon.org keeps. *)

type people_list = { id : Id.List.t; title : string }
(** Of accounts, which the person made to read apart. *)

type context = { before : post list; after : post list }
(** The posts a post replies to, and those that reply to it, in order. *)

type link = Profile of Id.Account.t | Tag of string | Web of string

type found = {
  people : account list;
  hashtags : string list;
  posts : post list;
}
(** What a search finds, each kind in the order the server gives. *)

val link : status -> string -> link
(** Where an address in the post's text leads: to a profile if it is one of
    those mentioned, to a hashtag if it is one of its own, or to the web. *)

(** {1 Saying} *)

val event_text : event -> string
(** What the one who did it did, after their name. *)

val told : notification -> string * string
(** A title and a text to tell the person of it. *)

(** {1 Reading} *)

type 'a reader = string -> ('a, string) result
(** Reads a server's answer, or says why it is not one, without quoting it. *)

val account : account reader
val status : status reader
val post : post reader

val posts : post list reader
(** One that cannot be read is left out, and hides no other. *)

val notification : notification reader
val notifications : notification list reader

val relationship : relationship reader
(** The first of a list of them. *)

val joining : joining reader
(** Of a server's own answer, of Mastodon 4 or later. *)

val directory : listing list reader
val people_lists : people_list list reader
val count : int reader
val context : context reader
val found : found reader

val server : server reader
(** Of either version of the answer; what it does not say is as Mastodon has it
    at first. *)

val media : media reader
