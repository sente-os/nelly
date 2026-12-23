type style = { bold : bool; italic : bool; fixed : bool; link : string option }

let plain = { bold = false; italic = false; fixed = false; link = None }

type emoji = { code : string; picture : string }
type inline = Text of style * string | Emoji of emoji | Break
type kind = Paragraph | Quote | Code | Item of string
type block = { kind : kind; inlines : inline list }

let entity name =
  let code text = Option.bind (int_of_string_opt text) in
  let utf_8 n =
    if Uchar.is_valid n && n > 0 then (
      let b = Buffer.create 4 in
      Buffer.add_utf_8_uchar b (Uchar.of_int n);
      Some (Buffer.contents b))
    else None
  in
  let rest n = String.sub name n (String.length name - n) in
  if
    String.starts_with ~prefix:"#x" name || String.starts_with ~prefix:"#X" name
  then code ("0x" ^ rest 2) utf_8
  else if String.starts_with ~prefix:"#" name then code ("0u" ^ rest 1) utf_8
  else
    match name with
    | "amp" -> Some "&"
    | "lt" -> Some "<"
    | "gt" -> Some ">"
    | "quot" -> Some "\""
    | "apos" -> Some "'"
    | "nbsp" -> Some "\u{00A0}"
    | "hellip" -> Some "\u{2026}"
    | "ndash" -> Some "\u{2013}"
    | "mdash" -> Some "\u{2014}"
    | "lsquo" -> Some "\u{2018}"
    | "rsquo" -> Some "\u{2019}"
    | "ldquo" -> Some "\u{201C}"
    | "rdquo" -> Some "\u{201D}"
    | _ -> None

(* The longest entity known, and a little more: an ampersand with no semicolon
   this near is itself. *)
let longest_entity = 10

let decoded text =
  let b = Buffer.create (String.length text) in
  let size = String.length text in
  let rec go i =
    if i < size then
      let found =
        if not (Char.equal text.[i] '&') then None
        else
          match String.index_from_opt text i ';' with
          | Some j when j - i <= longest_entity ->
              Option.map
                (fun s -> (s, j + 1))
                (entity (String.sub text (i + 1) (j - i - 1)))
          | Some _ | None -> None
      in
      match found with
      | Some (s, next) ->
          Buffer.add_string b s;
          go next
      | None ->
          Buffer.add_char b text.[i];
          go (i + 1)
  in
  go 0;
  Buffer.contents b

type token =
  | Words of string
  | Open of { name : string; attributes : (string * string) list }
  | Close of string

let is_space = function ' ' | '\t' | '\n' | '\r' -> true | _ -> false

(* The attributes of a tag, from [i] in what is between its angles. *)
let attributes tag i =
  let size = String.length tag in
  let rec skip p i = if i < size && p tag.[i] then skip p (i + 1) else i in
  let rec go found i =
    let i = skip (fun c -> is_space c || Char.equal c '/') i in
    if i >= size then List.rev found
    else
      let stop =
        skip
          (fun c -> not (is_space c || Char.equal c '=' || Char.equal c '/'))
          i
      in
      let name = String.lowercase_ascii (String.sub tag i (stop - i)) in
      let after = skip is_space stop in
      if after < size && Char.equal tag.[after] '=' then
        let from = skip is_space (after + 1) in
        let value, next =
          if
            from < size
            && (Char.equal tag.[from] '"' || Char.equal tag.[from] '\'')
          then
            let quote = tag.[from] in
            let stop = skip (fun c -> not (Char.equal c quote)) (from + 1) in
            (String.sub tag (from + 1) (stop - from - 1), stop + 1)
          else
            let stop = skip (fun c -> not (is_space c)) from in
            (String.sub tag from (stop - from), stop)
        in
        go ((name, decoded value) :: found) next
      else go ((name, "") :: found) (Int.max after (i + 1))
  in
  go [] i

let tag inside =
  let size = String.length inside in
  let closes = size > 0 && Char.equal inside.[0] '/' in
  let from = if closes then 1 else 0 in
  let rec name_end i =
    if i < size && not (is_space inside.[i] || Char.equal inside.[i] '/') then
      name_end (i + 1)
    else i
  in
  let stop = name_end from in
  let name = String.lowercase_ascii (String.sub inside from (stop - from)) in
  if closes then Close name
  else Open { name; attributes = attributes inside stop }

(* Where a tag ends: an angle in a quoted attribute does not end it. *)
let tag_end html from =
  let size = String.length html in
  let rec go quote i =
    if i >= size then None
    else
      match (quote, html.[i]) with
      | None, '>' -> Some i
      | None, (('"' | '\'') as q) -> go (Some q) (i + 1)
      | Some q, c when Char.equal q c -> go None (i + 1)
      | (None | Some _), _ -> go quote (i + 1)
  in
  go None from

let starts_tag html i =
  i + 1 < String.length html
  &&
  match html.[i + 1] with
  | 'a' .. 'z' | 'A' .. 'Z' | '/' | '!' -> true
  | _ -> false

let tokens html =
  let size = String.length html in
  let words from upto found =
    if upto > from then
      Words (decoded (String.sub html from (upto - from))) :: found
    else found
  in
  let rec go from i found =
    if i >= size then List.rev (words from size found)
    else if Char.equal html.[i] '<' && starts_tag html i then
      match tag_end html (i + 1) with
      | None -> List.rev (words from size found)
      | Some stop ->
          let inside = String.sub html (i + 1) (stop - i - 1) in
          go (stop + 1) (stop + 1) (tag inside :: words from i found)
    else go from (i + 1) found
  in
  go 0 0 []

(* A run of white space is one space, as a browser shows it. *)
let collapsed text =
  let b = Buffer.create (String.length text) in
  let (_ : bool) =
    String.fold_left
      (fun spaced c ->
        if is_space c then (
          if not spaced then Buffer.add_char b ' ';
          true)
        else (
          Buffer.add_char b c;
          false))
      false text
  in
  Buffer.contents b

(* What is being read: the tags open around it, innermost first, each with what
   it was before, so that closing one gives it back. *)
type around = { style : style; kind : kind; hidden : bool; ellipsis : bool }
type list_ = Bullets | Numbers of int

type state = {
  around : around;
  opened : (string * around) list;
  lists : list_ list;
  inlines : inline list;  (** Of the block being read, last first. *)
  blocks : block list;  (** Last first. *)
}

(* From the last of a block's inlines back. *)
let rec without_end = function
  | Break :: rest -> without_end rest
  | Text (style, text) :: rest when String.ends_with ~suffix:" " text -> (
      match String.sub text 0 (String.length text - 1) with
      | "" -> without_end rest
      | text -> Text (style, text) :: rest)
  | (Text _ | Emoji _) :: _ as inlines -> inlines
  | [] -> []

let end_block t =
  let inlines = List.rev (without_end t.inlines) in
  let blocks =
    if List.is_empty inlines then t.blocks
    else { kind = t.around.kind; inlines } :: t.blocks
  in
  { t with inlines = []; blocks }

let is_block = function
  | "p" | "div" | "blockquote" | "pre" | "ul" | "ol" | "li" | "h1" | "h2" | "h3"
  | "h4" | "h5" | "h6" ->
      true
  | _ -> false

let has_class name attributes =
  match List.assoc_opt "class" attributes with
  | None -> false
  | Some classes -> List.mem name (String.split_on_char ' ' classes)

let is_web address =
  String.starts_with ~prefix:"https://" address
  || String.starts_with ~prefix:"http://" address

let opened t name attributes =
  let t = if is_block name then end_block t else t in
  let { style; kind; hidden; ellipsis } = t.around in
  let lists, kind =
    match (name, t.lists) with
    | "ul", lists -> (Bullets :: lists, kind)
    | "ol", lists -> (Numbers 1 :: lists, kind)
    | "li", Numbers n :: lists ->
        (Numbers (n + 1) :: lists, Item (string_of_int n ^ "."))
    | "li", (([] | Bullets :: _) as lists) -> (lists, Item "\u{2022}")
    | "blockquote", lists -> (lists, Quote)
    | "pre", lists -> (lists, Code)
    | _, lists -> (lists, kind)
  in
  let style =
    match name with
    | "strong" | "b" | "h1" | "h2" | "h3" | "h4" | "h5" | "h6" ->
        { style with bold = true }
    | "em" | "i" -> { style with italic = true }
    | "code" | "pre" -> { style with fixed = true }
    | "a" -> (
        match List.assoc_opt "href" attributes with
        | Some address when is_web address -> { style with link = Some address }
        | Some _ | None -> style)
    | _ -> style
  in
  let around =
    {
      style;
      kind;
      hidden = hidden || has_class "invisible" attributes;
      ellipsis = ellipsis || has_class "ellipsis" attributes;
    }
  in
  { t with around; lists; opened = (name, t.around) :: t.opened }

(* One closed that was never opened closes nothing. *)
let closed t name =
  if not (List.exists (fun (n, _) -> String.equal n name) t.opened) then t
  else
    let t = if is_block name then end_block t else t in
    let ends_ellipsis (before : around) =
      t.around.ellipsis && not (before.ellipsis || t.around.hidden)
    in
    let rec back = function
      | [] -> t
      | (n, before) :: rest when String.equal n name ->
          let inlines =
            if ends_ellipsis before then
              Text (t.around.style, "\u{2026}") :: t.inlines
            else t.inlines
          in
          let lists =
            match (name, t.lists) with
            | ("ul" | "ol"), _ :: lists -> lists
            | _, lists -> lists
          in
          { t with around = before; opened = rest; inlines; lists }
      | _ :: rest -> back rest
    in
    back t.opened

let lines style text =
  List.concat
    (List.mapi
       (fun i line ->
         let line =
           if String.equal line "" then [] else [ Text (style, line) ]
         in
         if i = 0 then line else Break :: line)
       (String.split_on_char '\n' text))

let read t = function
  | Words _ when t.around.hidden -> t
  | Words text -> (
      match t.around.kind with
      | Code ->
          {
            t with
            inlines = List.rev_append (lines t.around.style text) t.inlines;
          }
      | Paragraph | Quote | Item _ -> (
          let text = collapsed text in
          let after_space =
            match t.inlines with
            | [] | Break :: _ -> true
            | Text (_, before) :: _ -> String.ends_with ~suffix:" " before
            | Emoji _ :: _ -> false
          in
          let text =
            if after_space && String.starts_with ~prefix:" " text then
              String.sub text 1 (String.length text - 1)
            else text
          in
          match text with
          | "" -> t
          | text ->
              { t with inlines = Text (t.around.style, text) :: t.inlines }))
  | Open { name = "br"; _ } when t.around.hidden || List.is_empty t.inlines -> t
  | Open { name = "br"; _ } -> { t with inlines = Break :: t.inlines }
  | Open { name = "hr" | "img" | "wbr"; _ } -> t
  | Open { name; attributes } -> opened t name attributes
  | Close name -> closed t name

let of_html html =
  let start =
    {
      around =
        { style = plain; kind = Paragraph; hidden = false; ellipsis = false };
      opened = [];
      lists = [];
      inlines = [];
      blocks = [];
    }
  in
  List.rev (end_block (List.fold_left read start (tokens html))).blocks

let of_text text =
  let lines = List.map String.trim (String.split_on_char '\n' text) in
  let ended paragraph blocks =
    match paragraph with
    | [] -> blocks
    | last :: before ->
        let inlines =
          List.fold_left
            (fun after line -> Text (plain, line) :: Break :: after)
            [ Text (plain, last) ]
            before
        in
        { kind = Paragraph; inlines } :: blocks
  in
  let paragraph, blocks =
    List.fold_left
      (fun (paragraph, blocks) line ->
        if String.equal line "" then ([], ended paragraph blocks)
        else (line :: paragraph, blocks))
      ([], []) lines
  in
  List.rev (ended paragraph blocks)

(* The text's parts between colons, each an emoji or put back as it was. *)
let split emojis style text =
  let said text = if String.equal text "" then [] else [ Text (style, text) ] in
  let rec go before = function
    | [] -> said before
    | [ last ] -> said (before ^ ":" ^ last)
    | code :: (after :: rest as others) -> (
        match List.find_opt (fun e -> String.equal e.code code) emojis with
        | Some emoji -> said before @ (Emoji emoji :: go after rest)
        | None -> go (before ^ ":" ^ code) others)
  in
  match String.split_on_char ':' text with
  | [] -> []
  | first :: rest -> go first rest

let inlines ~emojis text = split emojis plain text

let with_emojis emojis blocks =
  if List.is_empty emojis then blocks
  else
    List.map
      (fun (block : block) ->
        {
          block with
          inlines =
            List.concat_map
              (function
                | Text (style, text) when not style.fixed ->
                    split emojis style text
                | (Text _ | Emoji _ | Break) as inline -> [ inline ])
              block.inlines;
        })
      blocks

let to_text blocks =
  String.concat "\n\n"
    (List.map
       (fun ({ kind; inlines } : block) ->
         let words =
           String.concat ""
             (List.map
                (function
                  | Text (_, s) -> s
                  | Emoji { code; _ } -> ":" ^ code ^ ":"
                  | Break -> "\n")
                inlines)
         in
         match kind with
         | Item mark -> mark ^ " " ^ words
         | Paragraph | Quote | Code -> words)
       blocks)
