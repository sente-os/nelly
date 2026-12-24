module J = Wiretype

type account = {
  id : Id.Account.t;
  name : string;
  handle : string;
  url : string;
  avatar : string;
  header : string option;
  note : Rich.block list;
  followers : int;
  following : int;
  posts : int;
  locked : bool;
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
  shape : float option;
  width : float option;
}

type visibility = Public | Unlisted | Followers | Direct

let visibility_to_string = function
  | Public -> "public"
  | Unlisted -> "unlisted"
  | Followers -> "private"
  | Direct -> "direct"

type answer = { title : string; votes : int option }
type poll = { answers : answer list; votes : int; ended : bool }

type card = {
  url : string;
  title : string;
  provider : string;
  image : string option;
}

type mention = { account : Id.Account.t; handle : string; url : string }

type status = {
  id : Id.Status.t;
  url : string option;
  at : Ptime.t;
  account : account;
  body : Rich.block list;
  warning : string;
  sensitive : bool;
  visibility : visibility;
  answers : Id.Status.t option;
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
  | Something_else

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
  most_letters : int;
  most_media : int;
  streaming : string option;
  local_feed : bool;
  federated_feed : bool;
}

type joining =
  | Closed
  | In_the_browser of { reviewed : bool }
  | On_its_page of { reviewed : bool; page : string option }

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
  | Other of string

type listing = {
  domain : string;
  about : string;
  category : category;
  picture : string option;
  languages : string list;
  people : int;
  reviewed : bool;
}

type people_list = { id : Id.List.t; title : string }
type context = { before : post list; after : post list }
type link = Profile of Id.Account.t | Tag of string | Web of string

type found = {
  people : account list;
  hashtags : string list;
  posts : post list;
}

(* As the server writes them, as far as they are read here. *)
module Wire = struct
  type emoji = { shortcode : string; url : string; static_url : string option }
  [@@deriving wiretype]

  type account = {
    id : string;
    username : string;
    acct : string;
    display_name : string; [@default ""]
    url : string option;
    avatar : string; [@default ""]
    avatar_static : string option;
    header_static : string option;
    note : string option;
    followers_count : int; [@default 0]
    following_count : int; [@default 0]
    statuses_count : int; [@default 0]
    locked : bool; [@default false]
    bot : bool option;
    emojis : emoji list; [@default []]
  }
  [@@deriving wiretype]

  type size = {
    aspect : float option;
    width : float option;
    height : float option;
  }
  [@@deriving wiretype]

  type sizes = { original : size option; small : size option }
  [@@deriving wiretype]

  type media = {
    id : string;
    type_ : string;
    url : string option;
    preview_url : string option;
    remote_url : string option;
    description : string option;
    meta : J.Value.t; [@default J.Value.Null]
  }
  [@@deriving wiretype]

  type mention = { id : string; acct : string; url : string }
  [@@deriving wiretype]

  type tag = { name : string } [@@deriving wiretype]

  type card = {
    url : string;
    title : string; [@default ""]
    provider_name : string; [@default ""]
    image : string option;
  }
  [@@deriving wiretype]

  type answer = { title : string; votes_count : int option }
  [@@deriving wiretype]

  type poll = {
    options : answer list;
    votes_count : int; [@default 0]
    expired : bool; [@default false]
  }
  [@@deriving wiretype]

  type status = {
    id : string;
    url : string option;
    created_at : string;
    account : account;
    content : string; [@default ""]
    spoiler_text : string; [@default ""]
    sensitive : bool; [@default false]
    visibility : string; [@default "public"]
    in_reply_to_id : string option;
    replies_count : int; [@default 0]
    reblogs_count : int; [@default 0]
    favourites_count : int; [@default 0]
    reblogged : bool option;
    favourited : bool option;
    bookmarked : bool option;
    media_attachments : media list; [@default []]
    mentions : mention list; [@default []]
    tags : tag list; [@default []]
    emojis : emoji list; [@default []]
    card : J.Value.t; [@default J.Value.Null]
    poll : J.Value.t; [@default J.Value.Null]
    quote : J.Value.t; [@default J.Value.Null]
    reblog : J.Value.t; [@default J.Value.Null]
  }
  [@@deriving wiretype]

  type quote = { quoted_status : J.Value.t [@default J.Value.Null] }
  [@@deriving wiretype]

  type notification = {
    id : string;
    type_ : string;
    created_at : string;
    account : account;
    status : J.Value.t; [@default J.Value.Null]
  }
  [@@deriving wiretype]

  type relationship = {
    following : bool; [@default false]
    requested : bool; [@default false]
    followed_by : bool; [@default false]
  }
  [@@deriving wiretype]

  type context = { ancestors : J.Value.t list; descendants : J.Value.t list }
  [@@deriving wiretype]

  type hashtag = { name : string } [@@deriving wiretype]

  type found = {
    accounts : J.Value.t list; [@default []]
    hashtags : J.Value.t list; [@default []]
    statuses : J.Value.t list; [@default []]
  }
  [@@deriving wiretype]

  type statuses = {
    max_characters : int option;
    max_media_attachments : int option;
  }
  [@@deriving wiretype]

  type urls = { streaming : string option; streaming_api : string option }
  [@@deriving wiretype]

  type live_feeds = {
    local : string; [@default "public"]
    remote : string; [@default "public"]
  }
  [@@deriving wiretype]

  type timelines_access = { live_feeds : live_feeds option }
  [@@deriving wiretype]

  type configuration = {
    statuses : statuses option;
    urls : urls option;
    timelines_access : timelines_access option;
  }
  [@@deriving wiretype]

  type registrations = {
    enabled : bool;
    approval_required : bool; [@default false]
    oauth : bool option;
    url : string option;
  }
  [@@deriving wiretype]

  type joining = { registrations : registrations } [@@deriving wiretype]

  type listing = {
    domain : string;
    description : string; [@default ""]
    category : string; [@default "general"]
    proxied_thumbnail : string option;
    languages : string list; [@default []]
    last_week_users : int; [@default 0]
    approval_required : bool; [@default false]
  }
  [@@deriving wiretype]

  type people_list = { id : string; title : string } [@@deriving wiretype]
  type count = { count : int } [@@deriving wiretype]

  type server = {
    title : string; [@default ""]
    configuration : configuration option;
    urls : urls option;
    max_toot_chars : int option;
  }
  [@@deriving wiretype]
end

type 'a reader = string -> ('a, string) result

let ( let* ) = Result.bind

(* A problem's own sentence may quote the answer; where it is does not. *)
let explain problems =
  "The server's answer could not be read: "
  ^ String.concat ", "
      (List.map
         (fun (p : J.Problem.t) ->
           J.Problem.path ~root:"answer" p.at
           ^ " "
           ^ J.Problem.code_to_string p.code)
         problems)
  ^ "."

let of_text shape text = Result.map_error explain (J.Json.decode shape text)
let of_value shape value = Result.map_error explain (J.of_value shape value)

let instant text =
  match Ptime.of_rfc3339 text with
  | Ok (t, _, _) -> Ok t
  | Error _ -> Error "The server's answer has a time that is none."

let some_text = function Some "" | None -> None | Some _ as text -> text

let emojis =
  List.map (fun (e : Wire.emoji) : Rich.emoji ->
      { code = e.shortcode; picture = Option.value e.static_url ~default:e.url })

let of_account (a : Wire.account) : account =
  let emojis = emojis a.emojis in
  {
    id = Id.Account.of_string a.id;
    name =
      (match String.trim a.display_name with "" -> a.username | name -> name);
    handle = a.acct;
    url = Option.value a.url ~default:"";
    avatar = Option.value (some_text a.avatar_static) ~default:a.avatar;
    header = some_text a.header_static;
    note =
      Rich.with_emojis emojis (Rich.of_html (Option.value a.note ~default:""));
    followers = a.followers_count;
    following = a.following_count;
    posts = a.statuses_count;
    locked = a.locked;
    bot = Option.value a.bot ~default:false;
    emojis;
  }

let shape_of value =
  let of_size (s : Wire.size) =
    match (s.width, s.height, s.aspect) with
    | Some w, Some h, _ when Float.compare w 0. > 0 && Float.compare h 0. > 0 ->
        Some (w /. h)
    | _, _, Some aspect when Float.compare aspect 0. > 0 -> Some aspect
    | _, _, _ -> None
  in
  match J.of_value Wire.sizes_shape value with
  | Error (_ : J.Problem.t list) -> None
  | Ok { original; small } -> (
      match Option.bind original of_size with
      | Some _ as shape -> shape
      | None -> Option.bind small of_size)

let width_of value =
  match J.of_value Wire.sizes_shape value with
  | Error (_ : J.Problem.t list) -> None
  | Ok { original; _ } ->
      Option.bind original (fun (s : Wire.size) ->
          Option.bind s.width (fun width ->
              if Float.compare width 0. > 0 then Some width else None))

let of_media (m : Wire.media) : media =
  let url =
    match (some_text m.url, some_text m.remote_url) with
    | Some url, _ | None, Some url -> url
    | None, None -> ""
  in
  {
    id = Id.Media.of_string m.id;
    kind =
      (match m.type_ with
      | "image" -> Image
      | "video" | "gifv" -> Video
      | "audio" -> Audio
      | _ -> Other);
    url;
    preview = some_text m.preview_url;
    description = some_text m.description;
    shape = shape_of m.meta;
    width = width_of m.meta;
  }

let of_card value =
  match J.of_value Wire.card_shape value with
  | Ok { url; title; provider_name; image } when Rich.is_web url ->
      Some { url; title; provider = provider_name; image = some_text image }
  | Ok _ | Error (_ : J.Problem.t list) -> None

let of_poll value =
  match J.of_value Wire.poll_shape value with
  | Error (_ : J.Problem.t list) -> None
  | Ok { options; votes_count; expired } ->
      Some
        {
          answers =
            List.map
              (fun (o : Wire.answer) ->
                { title = o.title; votes = o.votes_count })
              options;
          votes = votes_count;
          ended = expired;
        }

(* A post quoted by one quoted is not read: it is shown nowhere. *)
let rec of_status ~quotes (s : Wire.status) =
  let* at = instant s.created_at in
  let emojis = emojis s.emojis in
  Ok
    {
      id = Id.Status.of_string s.id;
      url = some_text s.url;
      at;
      account = of_account s.account;
      body = Rich.with_emojis emojis (Rich.of_html s.content);
      warning = String.trim s.spoiler_text;
      sensitive = s.sensitive;
      visibility =
        (match s.visibility with
        | "public" -> Public
        | "unlisted" -> Unlisted
        | "direct" -> Direct
        (* One not known is taken for a narrow one, as a reply takes it on. *)
        | _ -> Followers);
      answers = Option.map Id.Status.of_string s.in_reply_to_id;
      replies = s.replies_count;
      boosts = s.reblogs_count;
      favourites = s.favourites_count;
      boosted = Option.value s.reblogged ~default:false;
      favourited = Option.value s.favourited ~default:false;
      bookmarked = Option.value s.bookmarked ~default:false;
      media = List.map of_media s.media_attachments;
      mentions =
        List.map
          (fun (m : Wire.mention) ->
            {
              account = Id.Account.of_string m.id;
              handle = m.acct;
              url = m.url;
            })
          s.mentions;
      tags = List.map (fun (t : Wire.tag) -> t.name) s.tags;
      card = of_card s.card;
      poll = of_poll s.poll;
      quoted = (if quotes then quoted s.quote else None);
    }

(* Mastodon wraps the post quoted with whether its author agrees; the servers
   that had quotes before it give the post itself. *)
and quoted value =
  let status value =
    match of_value Wire.status_shape value with
    | Error _ -> None
    | Ok status -> Result.to_option (of_status ~quotes:false status)
  in
  match J.of_value Wire.quote_shape value with
  | Ok { quoted_status = Null } | Error (_ : J.Problem.t list) -> status value
  | Ok { quoted_status } -> status quoted_status

let of_post (s : Wire.status) =
  let id = Id.Status.of_string s.id in
  match s.reblog with
  | Null ->
      let* status = of_status ~quotes:true s in
      Ok { id; booster = None; status }
  | value ->
      let* original = of_value Wire.status_shape value in
      let* status = of_status ~quotes:true original in
      Ok { id; booster = Some (of_account s.account); status }

let of_notification (n : Wire.notification) =
  let* at = instant n.created_at in
  let status =
    Result.to_option
      (let* status = of_value Wire.status_shape n.status in
       of_status ~quotes:true status)
  in
  Ok
    {
      id = Id.Notification.of_string n.id;
      event =
        (match n.type_ with
        | "mention" -> Mentioned
        | "reblog" -> Boosted
        | "favourite" -> Favourited
        | "follow" -> Followed
        | "follow_request" -> Asked_to_follow
        | "poll" -> Poll_ended
        | "update" -> Edited
        | "status" -> Posted
        | "quote" -> Quoted
        | _ -> Something_else);
      at;
      account = of_account n.account;
      status;
    }

let each shape read values =
  List.filter_map
    (fun value ->
      Result.to_option
        (let* wire = of_value shape value in
         read wire))
    values

let list shape read text =
  let* values = of_text (J.list J.Value.shape) text in
  Ok (each shape read values)

let one shape read text =
  let* wire = of_text shape text in
  read wire

let account = one Wire.account_shape (fun a -> Ok (of_account a))
let status = one Wire.status_shape (of_status ~quotes:true)
let post = one Wire.status_shape of_post
let posts = list Wire.status_shape of_post
let notification = one Wire.notification_shape of_notification
let notifications = list Wire.notification_shape of_notification
let media = one Wire.media_shape (fun m -> Ok (of_media m))

let relationship text =
  let* found = of_text (J.list Wire.relationship_shape) text in
  match found with
  | { following; requested; followed_by } :: _ ->
      Ok { following; requested; followed_by }
  | [] -> Error "The server's answer is empty."

let joining =
  one Wire.joining_shape (fun { registrations = r } ->
      let reviewed = r.approval_required in
      Ok
        (match (r.enabled, some_text r.url, r.oauth) with
        | false, _, _ -> Closed
        | true, (Some _ as page), _ -> On_its_page { reviewed; page }
        | true, None, Some true -> In_the_browser { reviewed }
        | true, None, (Some false | None) ->
            On_its_page { reviewed; page = None }))

let one_line text =
  String.concat " "
    (List.filter
       (fun word -> not (String.equal word ""))
       (String.split_on_char ' '
          (String.map
             (function '\n' | '\r' | '\t' -> ' ' | c -> c)
             (Rich.to_text (Rich.of_html text)))))

let category = function
  | "general" -> General
  | "regional" -> Regional
  | "tech" -> Technology
  | "games" -> Games
  | "music" -> Music
  | "art" -> Art
  | "books" -> Books
  | "food" -> Food
  | "sports" -> Sport
  | "hobby" -> Hobbies
  | "activism" -> Activism
  | "academia" -> Academia
  | "journalism" -> Journalism
  | "religion" -> Religion
  | "lgbt" -> Lgbt
  | "furry" -> Furry
  | "bipoc" -> People_of_colour
  | other -> Other other

let directory =
  list Wire.listing_shape (fun l ->
      Ok
        {
          domain = l.domain;
          about = one_line l.description;
          category = category l.category;
          picture = some_text l.proxied_thumbnail;
          languages = l.languages;
          people = l.last_week_users;
          reviewed = l.approval_required;
        })

let people_lists =
  list Wire.people_list_shape (fun l ->
      Ok { id = Id.List.of_string l.id; title = l.title })

let count = one Wire.count_shape (fun { count } -> Ok count)

let context text =
  let* { ancestors; descendants } = of_text Wire.context_shape text in
  Ok
    {
      before = each Wire.status_shape of_post ancestors;
      after = each Wire.status_shape of_post descendants;
    }

let found text =
  let* { accounts; hashtags; statuses } = of_text Wire.found_shape text in
  Ok
    {
      people = each Wire.account_shape (fun a -> Ok (of_account a)) accounts;
      hashtags =
        each Wire.hashtag_shape (fun (h : Wire.hashtag) -> Ok h.name) hashtags;
      posts = each Wire.status_shape of_post statuses;
    }

let server text =
  let* { title; configuration; urls; max_toot_chars } =
    of_text Wire.server_shape text
  in
  let statuses =
    Option.bind configuration (fun (c : Wire.configuration) -> c.statuses)
  in
  let of_urls (u : Wire.urls) =
    match some_text u.streaming with
    | Some _ as address -> address
    | None -> some_text u.streaming_api
  in
  let first a b = match a with Some _ -> a | None -> b in
  (* Mastodon 4.5 lets a server turn its live feeds off, or show them only to
     those signed in, as Nelly always is; an older one does not say. *)
  let live =
    Option.bind configuration (fun (c : Wire.configuration) ->
        Option.bind c.timelines_access (fun (t : Wire.timelines_access) ->
            t.live_feeds))
  in
  let open_ feed =
    Option.fold ~none:true live ~some:(fun (l : Wire.live_feeds) ->
        not (String.equal (feed l) "disabled"))
  in
  Ok
    {
      title;
      local_feed = open_ (fun l -> l.local);
      federated_feed = open_ (fun l -> l.remote);
      most_letters =
        Option.value ~default:500
          (first
             (Option.bind statuses (fun (s : Wire.statuses) -> s.max_characters))
             max_toot_chars);
      most_media =
        Option.value ~default:4
          (Option.bind statuses (fun (s : Wire.statuses) ->
               s.max_media_attachments));
      streaming =
        first
          (Option.bind
             (Option.bind configuration (fun (c : Wire.configuration) -> c.urls))
             of_urls)
          (Option.bind urls of_urls);
    }

(* The hashtag an address is of: its last part, after one that says so. *)
let tag_of address =
  let address =
    match String.index_opt address '?' with
    | Some i -> String.sub address 0 i
    | None -> address
  in
  match List.rev (String.split_on_char '/' address) with
  | name :: ("tags" | "tag") :: _ | "" :: name :: ("tags" | "tag") :: _ -> (
      match Spindle_http.Urlencoded.parse ("t=" ^ name) with
      | [ (_, name) ] -> Some (String.lowercase_ascii name)
      | _ -> None)
  | _ -> None

let link status address =
  match
    List.find_opt
      (fun (m : mention) -> String.equal m.url address)
      status.mentions
  with
  | Some { account; _ } -> Profile account
  | None -> (
      let is_own name tag = String.equal (String.lowercase_ascii tag) name in
      match tag_of address with
      | Some name when List.exists (is_own name) status.tags -> Tag name
      | Some _ | None -> Web address)

let event_text : event -> string = function
  | Mentioned -> "mentioned you"
  | Boosted -> "boosted"
  | Favourited -> "favourited your post"
  | Followed -> "followed you"
  | Asked_to_follow -> "asked to follow you"
  | Poll_ended -> "ran a poll that has ended"
  | Edited -> "edited a post"
  | Posted -> "posted"
  | Quoted -> "quoted your post"
  | Something_else -> "did something this version of Nelly does not know"

let told (n : notification) =
  ( n.account.name ^ " " ^ event_text n.event,
    match n.status with
    | None -> "@" ^ n.account.handle
    | Some { warning = ""; body; _ } -> Rich.to_text body
    | Some { warning; _ } -> warning )
