module J = Wiretype
module E = Entity

type timeline =
  | Home
  | Local
  | Federated
  | Favourites
  | Bookmarks
  | Of_account of Id.Account.t
  | Of_tag of string
  | Of_list of Id.List.t

type body =
  | Empty
  | Form of (string * string) list
  | File of { name : string; type_ : string; contents : string }

type method_ = Get | Post | Put | Delete

type 'a call = {
  method_ : method_;
  path : string;
  body : body;
  once : string option;
  read : string -> ('a, string) result;
}

type 'a page = { items : 'a list; older : 'a page_call option }
and 'a page_call = { from : string; read_items : 'a list E.reader }

let ( let* ) = Result.bind
let query fields = Spindle_http.Urlencoded.to_string fields

let encoded text =
  let b = Buffer.create (String.length text) in
  String.iter
    (function
      | ('a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '_' | '.' | '~') as c ->
          Buffer.add_char b c
      | c -> Buffer.add_string b (Printf.sprintf "%%%02X" (Char.code c)))
    text;
  Buffer.contents b

(* The path and query alone: a server's own links are followed on that server,
   so that no answer can have the person's token sent to another. *)
let path_of address =
  match String.split_on_char '/' address with
  | ("https:" | "http:") :: "" :: _host :: path ->
      Some ("/" ^ String.concat "/" path)
  | _ -> None

(* RFC 8288, as Mastodon writes it: <address>; rel="next", <address>; ... *)
let next links =
  List.find_map
    (fun link ->
      match (String.index_opt link '<', String.index_opt link '>') with
      | Some from, Some upto when from < upto ->
          let after = String.sub link upto (String.length link - upto) in
          let is_next part =
            match String.trim part with
            | "rel=\"next\"" | "rel=next" -> true
            | _ -> false
          in
          if List.exists is_next (String.split_on_char ';' after) then
            path_of (String.sub link (from + 1) (upto - from - 1))
          else None
      | _, _ -> None)
    (String.split_on_char ',' links)

let page { read_items; from = _ } ~links text =
  let* items = read_items text in
  Ok
    {
      items;
      older =
        Option.map (fun from -> { from; read_items }) (Option.bind links next);
    }

let timeline timeline =
  let from =
    match timeline with
    | Home -> "/api/v1/timelines/home?limit=40"
    | Local -> "/api/v1/timelines/public?local=true&limit=40"
    | Federated -> "/api/v1/timelines/public?limit=40"
    | Favourites -> "/api/v1/favourites?limit=40"
    | Bookmarks -> "/api/v1/bookmarks?limit=40"
    | Of_account id ->
        "/api/v1/accounts/"
        ^ encoded (id :> string)
        ^ "/statuses?exclude_replies=true&limit=40"
    | Of_tag name -> "/api/v1/timelines/tag/" ^ encoded name ^ "?limit=40"
    | Of_list id ->
        "/api/v1/timelines/list/" ^ encoded (id :> string) ^ "?limit=40"
  in
  { from; read_items = E.posts }

let stream = function
  | Home -> Some "/api/v1/streaming/user"
  | Local -> Some "/api/v1/streaming/public/local"
  | Federated -> Some "/api/v1/streaming/public"
  | Of_tag name -> Some ("/api/v1/streaming/hashtag?" ^ query [ ("tag", name) ])
  | Of_list id ->
      Some ("/api/v1/streaming/list?" ^ query [ ("list", (id :> string)) ])
  | Favourites | Bookmarks | Of_account _ -> None

let notifications =
  { from = "/api/v1/notifications?limit=40"; read_items = E.notifications }

let call ?once method_ path body read = { method_; path; body; once; read }
let get path read = call Get path Empty read
let done_ (_ : string) = Ok ()
let home_server = get "/api/v2/instance" E.server
let home_server_before_4 = get "/api/v1/instance" E.server
let joining = get "/api/v2/instance" E.joining
let directory_server = "https://api.joinmastodon.org"
let directory = get "/servers" E.directory
let people_lists = get "/api/v1/lists" E.people_lists
let unread = get "/api/v1/notifications/unread_count" E.count

let read_up_to (id : Id.Notification.t) =
  call Post "/api/v1/markers"
    (Form [ ("notifications[last_read_id]", (id :> string)) ])
    done_

let own_account = get "/api/v1/accounts/verify_credentials" E.account
let accounts (id : Id.Account.t) = "/api/v1/accounts/" ^ encoded (id :> string)
let statuses (id : Id.Status.t) = "/api/v1/statuses/" ^ encoded (id :> string)
let account id = get (accounts id) E.account

let relationship (id : Id.Account.t) =
  get
    ("/api/v1/accounts/relationships?" ^ query [ ("id[]", (id :> string)) ])
    E.relationship

let follow id yes =
  call Post (accounts id ^ if yes then "/follow" else "/unfollow") Empty done_

let context id = get (statuses id ^ "/context") E.context

(* Resolved, an address of a post or a person on another server is looked up
   there. *)
let search words =
  get ("/api/v2/search?q=" ^ encoded words ^ "&resolve=true&limit=20") E.found

type mark = Boost | Favourite | Bookmark

let mark id mark yes =
  let what =
    match mark with
    | Boost -> "reblog"
    | Favourite -> "favourite"
    | Bookmark -> "bookmark"
  in
  call Post (statuses id ^ (if yes then "/" else "/un") ^ what) Empty done_

let delete id = call Delete (statuses id) Empty done_

type draft = {
  text : string;
  warning : string;
  visibility : E.visibility;
  answers : Id.Status.t option;
  media : Id.Media.t list;
}

let publish ~once { text; warning; visibility; answers; media } =
  let warning = String.trim warning in
  call ~once Post "/api/v1/statuses"
    (Form
       ([ ("status", text); ("visibility", E.visibility_to_string visibility) ]
       @ (if String.equal warning "" then []
          else [ ("spoiler_text", warning); ("sensitive", "true") ])
       @ (match answers with
         | Some id -> [ ("in_reply_to_id", (id :> string)) ]
         | None -> [])
       @ List.map
           (fun (id : Id.Media.t) -> ("media_ids[]", (id :> string)))
           media))
    E.post

let upload ~name ~type_ contents =
  call Post "/api/v2/media" (File { name; type_; contents }) E.media

let media_path (id : Id.Media.t) = "/api/v1/media/" ^ encoded (id :> string)
let uploaded id = get (media_path id) E.media

let describe id text =
  call Put (media_path id) (Form [ ("description", text) ]) done_

let letters_of_an_address = 23

let letters text =
  let scalars word =
    String.fold_left
      (fun n c -> if Char.code c land 0xc0 = 0x80 then n else n + 1)
      0 word
  in
  let word word =
    if Rich.is_web word then letters_of_an_address
    else
      match String.split_on_char '@' word with
      | [ ""; name; server ] when String.contains server '.' -> 1 + scalars name
      | _ -> scalars word
  in
  let lines = String.split_on_char '\n' text in
  List.fold_left
    (fun sum line ->
      let words = String.split_on_char ' ' line in
      List.fold_left (fun sum w -> sum + word w) sum words
      + List.length words - 1)
    (List.length lines - 1)
    lines

type app = { client_id : string; client_secret : string } [@@deriving wiretype]
type grant = { access_token : string } [@@deriving wiretype]

let scopes = "read write follow"

let read_as shape text =
  Result.map_error
    (fun (_ : J.Problem.t list) ->
      "This server does not answer as Mastodon does.")
    (J.Json.decode shape text)

let register ~name ~website ~redirect =
  call Post "/api/v1/apps"
    (Form
       [
         ("client_name", name);
         ("redirect_uris", redirect);
         ("scopes", scopes);
         ("website", website);
       ])
    (read_as app_shape)

let authorize ~server ~redirect ~state ~creates { client_id; client_secret = _ }
    =
  server ^ "/oauth/authorize?"
  ^ query
      ([
         ("response_type", "code");
         ("client_id", client_id);
         ("redirect_uri", redirect);
         ("scope", scopes);
         ("state", state);
       ]
      @ if creates then [ ("prompt", "create") ] else [])

let token ~redirect ~code { client_id; client_secret } =
  call Post "/oauth/token"
    (Form
       [
         ("grant_type", "authorization_code");
         ("client_id", client_id);
         ("client_secret", client_secret);
         ("redirect_uri", redirect);
         ("scope", scopes);
         ("code", code);
       ])
    (fun text ->
      let* { access_token } = read_as grant_shape text in
      Ok access_token)

let revoke ~token { client_id; client_secret } =
  call Post "/oauth/revoke"
    (Form
       [
         ("client_id", client_id);
         ("client_secret", client_secret);
         ("token", token);
       ])
    done_

let sign_up_page server = server ^ "/auth/sign_up"

let server_of typed =
  let after prefix text =
    if String.starts_with ~prefix text then
      let n = String.length prefix in
      String.sub text n (String.length text - n)
    else text
  in
  let text =
    after "http://"
      (after "https://" (String.lowercase_ascii (String.trim typed)))
  in
  let host =
    match String.split_on_char '/' text with h :: _ -> h | [] -> ""
  in
  let host =
    match String.rindex_opt host '@' with
    | Some i -> String.sub host (i + 1) (String.length host - i - 1)
    | None -> host
  in
  let is_name =
    String.contains host '.'
    && String.for_all
         (function
           | ' ' | '\t' | '"' | '<' | '>' | '\\' | '?' | '#' | '%' -> false
           | _ -> true)
         host
    && List.for_all
         (fun part -> not (String.equal part ""))
         (String.split_on_char '.' host)
  in
  if is_name then Some ("https://" ^ host) else None
