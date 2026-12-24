(* What a server says and is asked, with no network. *)

module Rich = Mastodon.Rich
module Entity = Mastodon.Entity
module Api = Mastodon.Api
module Id = Mastodon.Id

let case name f = Alcotest.test_case name `Quick f
let text = Alcotest.(check string)
let read html = Rich.to_text (Rich.of_html html)
let ok = function Ok v -> v | Error why -> Alcotest.fail why

(* Texts. *)

let links blocks =
  List.concat_map
    (fun (b : Rich.block) ->
      List.filter_map
        (function
          | Rich.Text ({ link = Some address; _ }, said) -> Some (said, address)
          | Text ({ link = None; _ }, _) | Emoji _ | Break -> None)
        b.inlines)
    blocks

let pairs = Alcotest.(check (list (pair string string)))

let paragraphs =
  case "paragraphs, new lines and entities" (fun () ->
      text "two paragraphs" "One & <two>\nthree\n\nFour\u{2019}s"
        (read "<p>One &amp; &lt;two&gt;<br />three</p>\n<p>Four&#8217;s</p>");
      text "spaces are one" "a b" (read "<p>  a \n\t b </p>");
      text "nothing" "" (read "");
      text "an empty paragraph" "" (read "<p></p><p> <br></p>");
      text "no tags at all" "plain" (read "plain"))

let long_address =
  case "a long address is cut as its server says" (fun () ->
      let blocks =
        Rich.of_html
          "<p>See <a href=\"https://example.org/a/long/path\"><span \
           class=\"invisible\">https://</span><span \
           class=\"ellipsis\">example.org/a/lo</span><span \
           class=\"invisible\">ng/path</span></a></p>"
      in
      text "shown" "See example.org/a/lo\u{2026}" (Rich.to_text blocks);
      List.iter
        (fun (_, address) ->
          text "it leads to" "https://example.org/a/long/path" address)
        (links blocks))

let only_web =
  case "only the web's addresses are links" (fun () ->
      pairs "none" []
        (links
           (Rich.of_html
              "<a href=\"javascript:x()\">a</a> <a href=\"file:///etc\">b</a> \
               <a>c</a>")))

let lists =
  case "lists and quotes" (fun () ->
      text "marks" "\u{2022} a\n\n\u{2022} b\n\n1. c\n\n2. d\n\nq"
        (read
           "<ul><li>a</li><li>b</li></ul><ol><li>c</li><li>d</li></ol><blockquote><p>q</p></blockquote>"))

let broken =
  case "broken HTML keeps its words" (fun () ->
      text "a bare angle" "1 < 2 > 0" (read "1 < 2 > 0");
      text "a tag with no end" "a <b" (read "a <b");
      text "one closed twice" "ab" (read "<b>a</b></b>b");
      text "an angle in an attribute" "x" (read "<a title=\"a>b\">x</a>");
      text "no such entity" "&nope; & co" (read "&nope; & co"))

let emojis =
  case "a server's emojis" (fun () ->
      let cat : Rich.emoji = { code = "cat"; picture = "https://e/cat.png" } in
      let codes text =
        List.map
          (function
            | Rich.Text (_, s) -> s
            | Emoji { code; _ } -> "[" ^ code ^ "]"
            | Break -> "/")
          (Rich.inlines ~emojis:[ cat ] text)
      in
      let list = Alcotest.(check (list string)) in
      list "between words" [ "a "; "[cat]"; " b" ] (codes "a :cat: b");
      list "two" [ "[cat]"; "[cat]" ] (codes ":cat::cat:");
      list "not one" [ "at 10:30: go" ] (codes "at 10:30: go");
      list "none" [] (codes ""))

let never_fails =
  let html =
    QCheck2.Gen.(
      map (String.concat "")
        (list_size (int_bound 30)
           (oneof_list
              [
                "<";
                ">";
                "</";
                "p";
                "a href=";
                "\"";
                "'";
                "&";
                "#";
                "x41";
                ";";
                " ";
                "<p>";
                "</p>";
                "<ul>";
                "</ul>";
                "<li>";
                "<ol>";
                "<br>";
                "<span class=\"ellipsis\">";
                "</span>";
                "=";
                "/";
                "\xff";
                "\n";
                "<pre>";
                "&#99999999;";
                "&amp;";
                "word";
              ])))
  in
  QCheck_alcotest.to_alcotest
    (QCheck2.Test.make ~name:"any HTML is read" ~count:5000
       ~print:(Printf.sprintf "%S") html (fun html ->
         List.for_all
           (fun (b : Rich.block) -> not (List.is_empty b.inlines))
           (Rich.of_html html)))

(* What a server answers. *)

let account_json id name =
  Printf.sprintf
    {|{"id":"%s","username":"%s","acct":"%s@example.social","display_name":"","note":"<p>Hi</p>","avatar":"https://e/a.png","emojis":[],"followers_count":3}|}
    id name name

let status_json ?(at = "2026-12-19T12:10:00.000Z") ?(more = "") id words =
  Printf.sprintf
    {|{"id":"%s","created_at":"%s","account":%s,"content":"<p>%s</p>","visibility":"public","url":"https://e/%s"%s}|}
    id at (account_json "7" "ada") words id more

let body (s : Entity.status) = Rich.to_text s.body

let statuses =
  case "posts, and a boost of one" (fun () ->
      let boost =
        status_json "2" "" ~more:(",\"reblog\":" ^ status_json "1" "Original")
      in
      match
        ok (Entity.posts ("[" ^ status_json "3" "New" ^ "," ^ boost ^ "]"))
      with
      | [ a; b ] ->
          text "its text" "New" (body a.status);
          text "a name not given is the user's" "ada" a.status.account.name;
          Alcotest.(check bool) "not boosted" true (Option.is_none a.booster);
          text "the boost's place" "2" (b.id :> string);
          text "the post boosted" "1" (b.status.id :> string);
          text "its text" "Original" (body b.status);
          Alcotest.(check bool) "boosted" true (Option.is_some b.booster)
      | posts -> Alcotest.failf "%d posts" (List.length posts))

let one_bad =
  case "a post that cannot be read hides no other" (fun () ->
      Alcotest.(check int)
        "read" 1
        (List.length
           (ok
              (Entity.posts
                 ("[{\"id\":4}," ^ status_json "1" "a" ^ ","
                 ^ status_json "5" "b" ~at:"now"
                 ^ "]"))));
      Alcotest.(check bool)
        "not a list" true
        (Result.is_error (Entity.posts "<html>")))

let details =
  case "pictures, polls, cards and quotes" (fun () ->
      let more =
        {|,"media_attachments":[{"id":"9","type":"image","url":"https://e/p.jpg","preview_url":"https://e/s.jpg","description":"A cat","meta":{"original":{"width":800,"height":400}}},{"id":"10","type":"gifv","url":"https://e/v.mp4","meta":{}}],"poll":{"id":"1","options":[{"title":"Yes","votes_count":3},{"title":"No","votes_count":null}],"votes_count":3,"expired":true},"card":{"url":"https://e/page","title":"Page"},"quote":{"state":"accepted","quoted_status":|}
        ^ status_json "8" "Quoted" ^ "}"
      in
      let s = ok (Entity.status (status_json "1" "a" ~more)) in
      (match s.media with
      | [ picture; video ] ->
          Alcotest.(check (option (float 0.001)))
            "how wide it is" (Some 800.) picture.width;
          Alcotest.(check (option (float 0.001)))
            "a width that is not said" None video.width;
          Alcotest.(check (option (float 0.001)))
            "its shape" (Some 2.) picture.shape;
          Alcotest.(check (option string))
            "its description" (Some "A cat") picture.description;
          Alcotest.(check bool)
            "a video" true
            (match video.kind with
            | Video -> true
            | Image | Audio | Other -> false)
      | media -> Alcotest.failf "%d media" (List.length media));
      Alcotest.(check (option int))
        "answers" (Some 2)
        (Option.map (fun (p : Entity.poll) -> List.length p.answers) s.poll);
      Alcotest.(check (option string))
        "card" (Some "Page")
        (Option.map (fun (c : Entity.card) -> c.title) s.card);
      Alcotest.(check (option string))
        "quoted" (Some "Quoted") (Option.map body s.quoted))

let leads =
  case "where a post's links lead" (fun () ->
      let s =
        ok
          (Entity.status
             (status_json "1" "a"
                ~more:
                  {|,"mentions":[{"id":"12","acct":"bob@b.example","url":"https://b.example/@bob"}],"tags":[{"name":"HaikuOS","url":"https://e/tags/HaikuOS"}]|}))
      in
      let leads address =
        match Entity.link s address with
        | Profile id -> "profile " ^ (id :> string)
        | Tag name -> "tag " ^ name
        | Web address -> address
      in
      text "a mention" "profile 12" (leads "https://b.example/@bob");
      text "a hashtag, on any server" "tag haikuos"
        (leads "https://other.example/tags/HaikuOS");
      text "another post's hashtag" "https://e/tags/else"
        (leads "https://e/tags/else");
      text "a page" "https://b.example/" (leads "https://b.example/"))

let servers =
  case "what a server allows, in either version" (fun () ->
      let check what (s : Entity.server) letters streaming =
        Alcotest.(check int) what letters s.most_letters;
        Alcotest.(check (option string)) what streaming s.streaming
      in
      check "new"
        (ok
           (Entity.server
              {|{"title":"E","configuration":{"statuses":{"max_characters":1000,"max_media_attachments":4},"urls":{"streaming":"wss://s.example"}}}|}))
        1000 (Some "wss://s.example");
      check "old"
        (ok
           (Entity.server
              {|{"title":"E","max_toot_chars":5000,"urls":{"streaming_api":"wss://o.example"}}|}))
        5000 (Some "wss://o.example");
      check "neither" (ok (Entity.server "{}")) 500 None)

let live_feeds =
  case "the live feeds a server has turned off" (fun () ->
      let feeds text =
        let (s : Entity.server) = ok (Entity.server text) in
        (s.local_feed, s.federated_feed)
      in
      let check what expected text =
        Alcotest.(check (pair bool bool)) what expected (feeds text)
      in
      check "off" (false, false)
        {|{"configuration":{"timelines_access":{"live_feeds":{"local":"disabled","remote":"disabled"}}}}|};
      check "to those signed in, and one off" (true, false)
        {|{"configuration":{"timelines_access":{"live_feeds":{"local":"authenticated","remote":"disabled"}}}}|};
      check "public" (true, true)
        {|{"configuration":{"timelines_access":{"live_feeds":{"local":"public","remote":"public"}}}}|};
      check "an older server, which does not say" (true, true) "{}")

let found =
  case "what a search finds: people, hashtags and posts" (fun () ->
      let (f : Entity.found) =
        ok
          (Entity.found
             (Printf.sprintf
                {|{"accounts":[%s],"hashtags":[{"name":"haiku","url":"https://e/tags/haiku"},{"name":"HaikuOS"}],"statuses":[%s,%s]}|}
                (account_json "9" "bo") (status_json "1" "One")
                (status_json "2" "Two")))
      in
      Alcotest.(check (list string))
        "people" [ "bo" ]
        (List.map (fun (a : Entity.account) -> a.name) f.people);
      Alcotest.(check (list string))
        "hashtags" [ "haiku"; "HaikuOS" ] f.hashtags;
      Alcotest.(check (list string))
        "posts" [ "One"; "Two" ]
        (List.map (fun (p : Entity.post) -> body p.status) f.posts);
      let (none : Entity.found) = ok (Entity.found "{}") in
      Alcotest.(check int)
        "nothing" 0
        (List.length none.people + List.length none.hashtags
       + List.length none.posts))

(* What is asked. *)

let older links =
  match ok (Api.page (Api.timeline Home) ~links "[]") with
  | { older = Some { from; _ }; _ } -> from
  | { older = None; _ } -> "none"

let pages =
  case "the page after, on the person's own server alone" (fun () ->
      text "next" "/api/v1/favourites?limit=40&max_id=5"
        (older
           (Some
              "<https://evil.example/api/v1/favourites?limit=40&max_id=5>; \
               rel=\"next\", <https://e/api?min_id=9>; rel=\"prev\""));
      text "only the one before" "none"
        (older (Some "<https://e/api?min_id=9>; rel=\"prev\""));
      text "none said" "none" (older None);
      text "nonsense" "none" (older (Some "><; rel=\"next\"")))

let typed_servers =
  case "a server as people write it" (fun () ->
      let check typed expected =
        Alcotest.(check (option string)) typed expected (Api.server_of typed)
      in
      let e = Some "https://example.social" in
      check "example.social" e;
      check "  Example.Social " e;
      check "https://example.social/@me" e;
      check "@me@example.social" e;
      check "me@example.social" e;
      check "" None;
      check "example" None;
      check "@me" None;
      check "a b.social" None;
      check "example..social" None;
      check ".social" None)

let joinings =
  case "how an account is made on a server" (fun () ->
      let check said registrations expected =
        let said_of : (Entity.joining, string) result -> string = function
          | Ok Closed -> "closed"
          | Ok (In_the_browser { reviewed }) ->
              if reviewed then "browser, reviewed" else "browser"
          | Ok (On_its_page { page; reviewed = _ }) ->
              "page " ^ Option.value page ~default:"its own"
          | Error why -> why
        in
        Alcotest.(check string)
          said expected
          (said_of
             (Entity.joining
                (Printf.sprintf {|{"registrations":{%s}}|} registrations)))
      in
      check "closed" {|"enabled":false,"oauth":true|} "closed";
      check "Mastodon 5" {|"enabled":true,"oauth":true|} "browser";
      check "reviewed" {|"enabled":true,"approval_required":true,"oauth":true|}
        "browser, reviewed";
      check "Mastodon 4" {|"enabled":true,"url":null|} "page its own";
      check "elsewhere"
        {|"enabled":true,"oauth":true,"url":"https://x.example"|}
        "page https://x.example")

let directories =
  case "the directory, one entry unreadable" (fun () ->
      match
        Entity.directory
          {|[{"domain":"a.example","description":"<p>Hi,\r\n\r\nall</p>","category":"tech","proxied_thumbnail":"https://p.example/1","languages":["en"],"last_week_users":5,"approval_required":true},{"domain":3}]|}
      with
      | Ok
          [
            {
              domain;
              about;
              category = Technology;
              picture = Some "https://p.example/1";
              languages;
              people;
              reviewed;
            };
          ] ->
          Alcotest.(check (list string))
            "it"
            [ "a.example"; "Hi, all"; "en"; "5"; "true" ]
            [
              domain;
              about;
              String.concat " " languages;
              string_of_int people;
              string_of_bool reviewed;
            ]
      | Ok l -> Alcotest.failf "%d entries" (List.length l)
      | Error why -> Alcotest.fail why)

let streams =
  case "which timelines are told of as they grow" (fun () ->
      let check said timeline expected =
        Alcotest.(check (option string)) said expected (Api.stream timeline)
      in
      check "home" Home (Some "/api/v1/streaming/user");
      check "a tag" (Of_tag "a b") (Some "/api/v1/streaming/hashtag?tag=a+b");
      check "a list"
        (Of_list (Id.List.of_string "5"))
        (Some "/api/v1/streaming/list?list=5");
      check "favourites" Favourites None)

let searches =
  case "a search, on every server it can reach" (fun () ->
      text "path" "/api/v2/search?q=haiku%20os&resolve=true&limit=20"
        (Api.search "haiku os").path)

let publishes =
  case "a post's fields" (fun () ->
      let call =
        Api.publish ~once:"k"
          {
            text = "Hello";
            warning = " ";
            visibility = Followers;
            answers = Some (Id.Status.of_string "5");
            media = [ Id.Media.of_string "1"; Id.Media.of_string "2" ];
          }
      in
      match call.body with
      | Form fields ->
          pairs "fields"
            [
              ("status", "Hello");
              ("visibility", "private");
              ("in_reply_to_id", "5");
              ("media_ids[]", "1");
              ("media_ids[]", "2");
            ]
            fields
      | Empty | File _ -> Alcotest.fail "not a form")

let counts =
  case "a post's letters, as Mastodon counts them" (fun () ->
      let check said n = Alcotest.(check int) said n (Api.letters said) in
      check "" 0;
      check "Hello, world" 12;
      check "\u{0422}\u{0430}\u{043A}" 3;
      check "a\nb" 3;
      check "@ada@example.social hi" 7;
      check "@ada" 4;
      check "see https://example.org/a/very/long/path/that/goes/on ." 29)

let () =
  Alcotest.run "mastodon"
    [
      ( "texts",
        [
          paragraphs; long_address; only_web; lists; broken; emojis; never_fails;
        ] );
      ( "answers",
        [
          statuses;
          one_bad;
          details;
          leads;
          servers;
          live_feeds;
          found;
          joinings;
          directories;
        ] );
      ( "requests",
        [ pages; typed_servers; searches; publishes; counts; streams ] );
    ]
