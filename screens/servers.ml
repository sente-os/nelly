(* The servers of the directory: how they are sorted, found and spoken of. *)

module Entity = Mastodon.Entity
module Sidebar = Guitype.Sidebar
module Icon = Guitype.Icon

type shelf = All | At_once | Of of Entity.category

let category_name : Entity.category -> string = function
  | General -> "General"
  | Regional -> "Regional"
  | Technology -> "Technology"
  | Games -> "Games"
  | Music -> "Music"
  | Art -> "Art"
  | Books -> "Books"
  | Food -> "Food"
  | Sport -> "Sport"
  | Hobbies -> "Hobbies"
  | Activism -> "Activism"
  | Academia -> "Academia"
  | Journalism -> "Journalism"
  | Religion -> "Religion"
  | Lgbt -> "LGBTQ+"
  | Furry -> "Furry"
  | People_of_colour -> "People of colour"
  | Other name -> String.capitalize_ascii name

let category_icon : Entity.category -> Icon.source = function
  | General -> Type "text/html"
  | Regional -> Type "application/x-vnd.Be-directory"
  | Technology -> Type "application/x-vnd.Haiku-Terminal"
  | Games -> Type "application/x-vnd.Be-elfexecutable"
  | Music -> Type "audio"
  | Art -> Type "image"
  | Books -> Type "application/pdf"
  | Journalism -> Type "text/plain"
  | Academia -> Type "application/x-vnd.Haiku-DeskCalc"
  | Activism -> Type "application/x-vnd.Haiku-notification_server"
  | Lgbt | People_of_colour | Religion -> Type "application/x-person"
  | Food | Sport | Hobbies | Furry | Other _ ->
      Type "application/x-vnd.Be-bookmark"

let same_category a b = String.equal (category_name a) (category_name b)

let same_shelf a b =
  match (a, b) with
  | All, All | At_once, At_once -> true
  | Of a, Of b -> same_category a b
  | (All | At_once | Of _), _ -> false

let is_on shelf (l : Entity.listing) =
  match shelf with
  | All -> true
  | At_once -> not l.reviewed
  | Of category -> same_category category l.category

(* The fullest category first, as it is the likeliest. *)
let sidebar listed =
  let count shelf = List.length (List.filter (is_on shelf) listed) in
  let entry icon text shelf =
    Sidebar.Entry
      {
        icon;
        text =
          (match count shelf with
          | 0 -> text
          | n -> Printf.sprintf "%s (%d)" text n);
        value = shelf;
      }
  in
  let categories =
    List.fold_left
      (fun found (l : Entity.listing) ->
        if List.exists (same_category l.category) found then found
        else l.category :: found)
      [] listed
    |> List.map (fun category -> (count (Of category), category))
    |> List.sort (fun (a, x) (b, y) ->
        match Int.compare b a with
        | 0 -> String.compare (category_name x) (category_name y)
        | order -> order)
  in
  [
    Sidebar.Heading "Servers";
    entry (Type "application/x-vnd.Be-volume") "All" All;
    entry (Type "application/x-person") "Open to anyone" At_once;
  ]
  @
  match categories with
  | [] -> []
  | some ->
      Sidebar.Heading "Categories"
      :: List.map
           (fun (_, c) -> entry (category_icon c) (category_name c) (Of c))
           some

let language = function
  | "en" -> "English"
  | "de" -> "German"
  | "fr" -> "French"
  | "es" -> "Spanish"
  | "ko" -> "Korean"
  | "zh" -> "Chinese"
  | "pt" -> "Portuguese"
  | "it" -> "Italian"
  | "nl" -> "Dutch"
  | "sv" -> "Swedish"
  | "da" -> "Danish"
  | "no" -> "Norwegian"
  | "fi" -> "Finnish"
  | "pl" -> "Polish"
  | "cs" -> "Czech"
  | "et" -> "Estonian"
  | "uk" -> "Ukrainian"
  | "be" -> "Belarusian"
  | "ja" -> "Japanese"
  | "eu" -> "Basque"
  | "ca" -> "Catalan"
  | "gl" -> "Galician"
  | "ar" -> "Arabic"
  | "tr" -> "Turkish"
  | "el" -> "Greek"
  | "hu" -> "Hungarian"
  | code -> String.uppercase_ascii code

let languages (l : Entity.listing) =
  String.concat ", " (List.map language l.languages)

let rec thousands n =
  if n < 1000 then string_of_int n
  else Printf.sprintf "%s,%03d" (thousands (n / 1000)) (n mod 1000)

let people = function 1 -> "1 person" | n -> thousands n ^ " people"

let note (l : Entity.listing) =
  String.concat " \u{00B7} "
    (List.filter
       (fun part -> not (String.equal part ""))
       [ people l.people; languages l; (if l.reviewed then "approval" else "") ])

let contains text part =
  let long = String.length part in
  let rec at i =
    i + long <= String.length text
    && (String.equal (String.sub text i long) part || at (i + 1))
  in
  at 0

(* [typed] is part of its name or of what it says of itself, or a language or
   its category; or a whole address there, as [@ada@mastodon.social]. *)
let matches typed (l : Entity.listing) =
  let typed = String.lowercase_ascii (String.trim typed) in
  let has text = contains (String.lowercase_ascii text) typed in
  has l.domain || has l.about
  || has (category_name l.category)
  || List.exists (String.equal typed) l.languages
  || List.exists (fun code -> has (language code)) l.languages

let by_people (a : Entity.listing) (b : Entity.listing) =
  Int.compare b.people a.people
