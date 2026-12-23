module Drawing = Guitype.Drawing
module Rich = Mastodon.Rich
module Entity = Mastodon.Entity

type press =
  | Open of Entity.status
  | Open_profile of Entity.account
  | Open_link of Entity.link
  | Reveal of Entity.status
  | Uncover of Entity.status
  | View of Entity.media list * int
  | Reply of Entity.status
  | Toggle of Entity.status * Mastodon.Api.mark
  | More of Entity.status

type said = {
  event : Entity.event;
  account : Entity.account;
  at : Ptime.t option;
}

type found = Person of Entity.account | Hashtag of string | Heading of string

type row = {
  key : string;
  said : said option;
  status : Entity.status option;
  found : found option;
}

type shown = { revealed : bool; uncovered : bool; large : bool }

(* What a part is drawn with: where, and what is here by now. *)
type canvas = {
  top : float;
  now : Ptime.t;
  read : ?height:float -> string -> Drawing.picture option;
      (** The picture at an address. *)
}

type part = { height : float; draw : canvas -> press Drawing.t list }
type t = { tall : float; parts : part list }

let height t = t.tall
let ink : Drawing.color = Document_text
let muted = Drawing.muted ~on:Document ink
let line : Drawing.color = Mixed (Document, Document_text, 0.15)
let under : Drawing.color = Mixed (Document, Document_text, 0.07)

(* In the font's size. *)
let margin = 1.2
let avatar = 3.4
let gap = 0.9
let tallest_picture = 26.
let emoji canvas address = canvas.read address
let space height = { height; draw = (fun _ -> []) }

let box ~left ~top ~width ~height : Drawing.rect =
  { left; top; right = left +. width; bottom = top +. height }

(* A picture in the frame, or an empty one until it comes. It is read twice as
   high as it is drawn, in points, as a screen at 200% has two pixels to each,
   or higher where its sides are cut to fill the frame. *)
let picture_in canvas ?shape address (frame : Drawing.rect) =
  let wide = frame.right -. frame.left and high = frame.bottom -. frame.top in
  let height =
    match shape with
    | Some shape when Float.compare (high *. shape) wide < 0 ->
        Float.round (wide /. shape)
    | Some _ | None -> high
  in
  match Option.bind address (fun a -> canvas.read ~height:(2. *. height) a) with
  | Some picture -> [ Drawing.picture picture frame ]
  | None -> [ Drawing.fill under (Drawing.rounded frame) ]

let name_inlines (a : Entity.account) = Rich.inlines ~emojis:a.emojis a.name

let event_sign :
    Entity.event -> (Drawing.point -> float -> press Drawing.t list) option =
  function
  | Boosted -> Some (Signs.boost muted)
  | Favourited -> Some (Signs.star ~full:true muted)
  | Mentioned | Quoted -> Some (Signs.reply muted)
  | Followed | Asked_to_follow | Poll_ended | Edited | Posted | Something_else
    ->
      None

let said_part ~em ~x ~right { event; account; at } =
  let height = Float.round (em *. 1.6) and size = em *. 0.95 in
  {
    height;
    draw =
      (fun canvas ->
        let middle = canvas.top +. (height /. 2.) in
        let time = Option.fold ~none:"" ~some:(Ago.text ~now:canvas.now) at in
        let time_width = Lines.width ~size time in
        let within = right -. x -. time_width -. em in
        let name_width, name =
          Lines.line ~picture:(emoji canvas) ~bold:true ~color:muted ~size
            ~within:(within *. 0.6) ~left:x ~middle (name_inlines account)
        in
        let after = x +. name_width +. (size *. 0.4) in
        (match event_sign event with
          | Some sign ->
              sign { x = x -. (gap *. em) -. (em *. 0.5); y = middle } em
          | None -> [])
        @ name
        @ [
            Drawing.area
              (box ~left:x ~top:canvas.top ~width:name_width ~height)
              (Open_profile account);
            Drawing.text
              ~within:(Float.max 0. (x +. within -. after))
              muted ~size { x = after; y = middle } (Entity.event_text event);
          ]
        @
        if String.equal time "" then []
        else
          [
            Drawing.text ~align:Right muted ~size { x = right; y = middle } time;
          ]);
  }

let visibility_text : Entity.visibility -> string option = function
  | Public -> None
  | Unlisted -> Some "Unlisted"
  | Followers -> Some "Followers"
  | Direct -> Some "Direct"

let avatar_shapes canvas ~em ~left (account : Entity.account) =
  let side = Float.round (em *. avatar) in
  let frame = box ~left ~top:canvas.top ~width:side ~height:side in
  picture_in canvas ~shape:1. (Some account.avatar) frame
  @ [ Drawing.area frame (Open_profile account) ]

let handle (a : Entity.account) = "@" ^ a.handle

let header ~em ~left ~x ~right (s : Entity.status) =
  let height = Float.round (em *. 1.5) in
  {
    height;
    draw =
      (fun canvas ->
        let middle = canvas.top +. (height /. 2.) and size = em *. 0.95 in
        let time =
          String.concat " \u{00B7} "
            (Option.to_list (visibility_text s.visibility)
            @ [ Ago.text ~now:canvas.now s.at ])
        in
        let end_ = right -. Lines.width ~size time -. em in
        let name_width, name =
          Lines.line ~picture:(emoji canvas) ~bold:true ~color:ink ~size:em
            ~within:(end_ -. x) ~left:x ~middle (name_inlines s.account)
        in
        let after = x +. name_width +. (em *. 0.5) in
        avatar_shapes canvas ~em ~left s.account
        @ name
        @ (if Float.compare (end_ -. after) (em *. 2.) > 0 then
             [
               Drawing.text ~within:(end_ -. after) muted ~size
                 { x = after; y = middle } (handle s.account);
             ]
           else [])
        @ [
            Drawing.text ~align:Right muted ~size { x = right; y = middle } time;
            Drawing.area
              (box ~left:x ~top:canvas.top
                 ~width:(Float.max 0. (end_ -. x))
                 ~height)
              (Open_profile s.account);
          ]);
  }

let text_part ~x ~within ~size ~on_link blocks =
  let lines = Lines.make ~within ~size blocks in
  {
    height = Lines.height lines;
    draw =
      (fun canvas ->
        Lines.draw lines ~picture:(emoji canvas) ~color:ink ~muted ~left:x
          ~top:canvas.top ~on_link);
  }

(* A button in the text: what it says, in a frame of the system's. *)
let button ~em ~x said press =
  let height = Float.round (em *. 1.9) in
  let width = Float.round (Lines.width ~size:em said +. (em *. 1.6)) in
  {
    height;
    draw =
      (fun canvas ->
        let frame = box ~left:x ~top:canvas.top ~width ~height in
        [
          Drawing.button frame;
          Drawing.text ~align:Center Panel_text ~size:em
            { x = x +. (width /. 2.); y = canvas.top +. (height /. 2.) }
            said;
          Drawing.area frame press;
        ]);
  }

let media_text (m : Entity.media) =
  match (m.kind, m.description) with
  | _, Some text -> text
  | Image, None -> "Picture"
  | Video, None -> "Video"
  | Audio, None -> "Sound"
  | Other, None -> "File"

let is_seen (m : Entity.media) =
  match m.kind with Image | Video -> true | Audio | Other -> false

(* The pictures side by side in twos, or one in its own shape. *)
let pictures_part ~em ~x ~within media =
  let one shape =
    let wide = Float.min within (em *. tallest_picture *. shape) in
    [ box ~left:0. ~top:0. ~width:wide ~height:(wide /. shape) ]
  in
  let apart = Float.round (em *. 0.3) in
  let frames =
    match media with
    | [ ({ shape; _ } : Entity.media) ] ->
        one (Float.max 0.3 (Option.value shape ~default:1.6))
    | media ->
        let wide = (within -. apart) /. 2. in
        let high = wide /. 1.5 in
        List.mapi
          (fun i _ ->
            box
              ~left:(Float.of_int (i mod 2) *. (wide +. apart))
              ~top:(Float.of_int (i / 2) *. (high +. apart))
              ~width:wide ~height:high)
          media
  in
  let height =
    List.fold_left
      (fun tall (f : Drawing.rect) -> Float.max tall f.bottom)
      0. frames
  in
  {
    height;
    draw =
      (fun canvas ->
        let draw i ((m : Entity.media), (f : Drawing.rect)) =
          let frame : Drawing.rect =
            {
              left = Float.round (x +. f.left);
              top = Float.round (canvas.top +. f.top);
              right = Float.round (x +. f.right);
              bottom = Float.round (canvas.top +. f.bottom);
            }
          in
          let address =
            match (m.preview, m.kind) with
            | Some preview, _ -> Some preview
            | None, Image -> Some m.url
            | None, (Video | Audio | Other) -> None
          in
          let centre : Drawing.point =
            {
              x = (frame.left +. frame.right) /. 2.;
              y = (frame.top +. frame.bottom) /. 2.;
            }
          in
          let black : Drawing.color = Rgb Guitype.Color.black
          and white : Drawing.color = Rgb Guitype.Color.white in
          picture_in canvas ?shape:m.shape address frame
          @ (match m.kind with
            | Video ->
                Drawing.fill
                  (Faded (black, 0.55))
                  (Drawing.circle centre ~radius:(em *. 1.8))
                :: Signs.play white centre (em *. 1.8)
            | Image | Audio | Other -> [])
          @ [ Drawing.area frame (View (media, i)) ]
        in
        (* As many frames as there are media, since each was made for one. *)
        List.concat
          (List.mapi
             (fun i m ->
               match List.nth_opt frames i with
               | Some frame -> draw i (m, frame)
               | None -> [])
             media));
  }

(* A box of one or two lines that leads somewhere, with a picture on its
   left. *)
let leading_box ~em ~x ~within ?image ~title ~detail press =
  let height = Float.round (em *. 4.4) in
  {
    height;
    draw =
      (fun canvas ->
        let frame = box ~left:x ~top:canvas.top ~width:within ~height in
        let pad = em *. 0.8 in
        let left =
          match image with Some _ -> x +. height +. pad | None -> x +. pad
        in
        let room = x +. within -. pad -. left in
        Drawing.fill under (Drawing.rounded frame)
        ::
        (match image with
        | Some _ ->
            picture_in canvas ~shape:1. image
              (box ~left:x ~top:canvas.top ~width:height ~height)
        | None -> [])
        @ [
            Drawing.text ~bold:true ~within:room ink ~size:em
              { x = left; y = canvas.top +. (height *. 0.34) }
              title;
            Drawing.text ~within:room muted ~size:(em *. 0.95)
              { x = left; y = canvas.top +. (height *. 0.68) }
              detail;
            Drawing.area frame press;
          ]);
  }

let poll_part ~em ~x ~within (s : Entity.status) (p : Entity.poll) =
  let row = Float.round (em *. 2.) and apart = Float.round (em *. 0.35) in
  let n = Float.of_int (List.length p.answers) in
  let foot = em *. 1.7 in
  {
    height = (n *. (row +. apart)) +. foot;
    draw =
      (fun canvas ->
        let answer i ({ title; votes } : Entity.answer) =
          let top = canvas.top +. (Float.of_int i *. (row +. apart)) in
          let part =
            match votes with
            | Some votes when p.votes > 0 ->
                Some (Float.of_int votes /. Float.of_int p.votes)
            | Some _ | None -> None
          in
          let middle = top +. (row /. 2.) and pad = em *. 0.6 in
          let frame = box ~left:x ~top ~width:within ~height:row in
          Drawing.fill under (Drawing.rounded frame)
          ::
          (match part with
          | Some part ->
              [
                Drawing.fill
                  (Mixed (Document, Link, 0.3))
                  (Drawing.rounded
                     (box ~left:x ~top
                        ~width:(within *. Float.min 1. part)
                        ~height:row));
                Drawing.text ~align:Right ink ~size:em
                  { x = x +. within -. pad; y = middle }
                  (Printf.sprintf "%.0f%%" (part *. 100.));
              ]
          | None -> [])
          @ [
              Drawing.text
                ~within:(within -. (pad *. 2.) -. (em *. 3.))
                ink ~size:em
                { x = x +. pad; y = middle }
                title;
            ]
        in
        List.concat (List.mapi answer p.answers)
        @ [
            Drawing.text muted ~size:(em *. 0.95)
              { x; y = canvas.top +. (n *. (row +. apart)) +. (foot /. 2.) }
              (Printf.sprintf "%d %s%s" p.votes
                 (if p.votes = 1 then "vote" else "votes")
                 (if p.ended then ", ended" else ""));
          ]
        @
        match s.url with
        | Some url ->
            [
              Drawing.area
                (box ~left:x ~top:canvas.top ~width:within
                   ~height:(n *. (row +. apart)))
                (Open_link (Web url));
            ]
        | None -> []);
  }

let count n = if n = 0 then "" else string_of_int n

let boosted : Drawing.color =
  Rgb (Guitype.Color.rgb ~red:0x2f ~green:0x9e ~blue:0x5b)

let starred : Drawing.color =
  Rgb (Guitype.Color.rgb ~red:0xe0 ~green:0x98 ~blue:0x10)

let can_be_boosted (s : Entity.status) =
  match s.visibility with
  | Public | Unlisted -> true
  | Followers | Direct -> false

let actions ~em ~x ~within (s : Entity.status) =
  let height = Float.round (em *. 2.) in
  let step = Float.min (em *. 6.) ((within -. (em *. 2.)) /. 4.) in
  let lit on color = if on then color else muted in
  {
    height;
    draw =
      (fun canvas ->
        let middle = canvas.top +. (height /. 2.) in
        let place i sign n press =
          let left = x +. (Float.of_int i *. step) in
          sign
            ({ x = left +. (em *. 0.6); y = middle } : Drawing.point)
            (em *. 1.15)
          @ (if String.equal n "" then []
             else
               [
                 Drawing.text muted ~size:(em *. 0.95)
                   { x = left +. (em *. 1.6); y = middle }
                   n;
               ])
          @
          match press with
          | Some press ->
              [
                Drawing.area
                  (box
                     ~left:(left -. (em *. 0.4))
                     ~top:canvas.top ~width:(step -. 1.) ~height)
                  press;
              ]
          | None -> []
        in
        place 0 (Signs.reply muted) (count s.replies) (Some (Reply s))
        @ place 1
            (Signs.boost
               (if can_be_boosted s then lit s.boosted boosted else line))
            (count s.boosts)
            (if can_be_boosted s then Some (Toggle (s, Boost)) else None)
        @ place 2
            (Signs.star ~full:s.favourited (lit s.favourited starred))
            (count s.favourites)
            (Some (Toggle (s, Favourite)))
        @ place 3
            (Signs.bookmark ~full:s.bookmarked (lit s.bookmarked Link))
            ""
            (Some (Toggle (s, Bookmark)))
        @ place 4 (Signs.more muted) "" (Some (More s)));
  }

let quoted_part ~em ~x ~within (q : Entity.status) =
  let pad = em *. 0.8 in
  let lines =
    Lines.make
      ~within:(within -. (2. *. pad))
      ~size:em
      (if String.equal q.warning "" then q.body else Rich.of_text q.warning)
  in
  let name = em *. 1.7 in
  let height = Float.round ((pad *. 1.4) +. name +. Lines.height lines) in
  {
    height;
    draw =
      (fun canvas ->
        let left = x +. pad in
        let frame = box ~left:x ~top:canvas.top ~width:within ~height in
        let middle = canvas.top +. (pad *. 0.7) +. (name /. 2.) in
        let name_width, named =
          Lines.line ~picture:(emoji canvas) ~bold:true ~color:ink ~size:em
            ~within:((within -. (2. *. pad)) *. 0.7)
            ~left ~middle (name_inlines q.account)
        in
        let after = left +. name_width +. (em *. 0.5) in
        [
          Drawing.stroke line ~width:1. (Drawing.rounded frame);
          Drawing.area frame (Open q);
          Drawing.text
            ~within:(Float.max 0. (x +. within -. pad -. after))
            muted ~size:(em *. 0.95) { x = after; y = middle }
            (handle q.account);
        ]
        @ named
        @ Lines.draw lines ~picture:(emoji canvas) ~color:ink ~muted ~left
            ~top:(canvas.top +. (pad *. 0.7) +. name)
            ~on_link:(fun address -> Open_link (Entity.link q address)));
  }

let content ~em ~x ~within shown (s : Entity.status) =
  let size = if shown.large then em *. 1.15 else em in
  let on_link address = Open_link (Entity.link s address) in
  let has_warning = not (String.equal s.warning "") in
  let warning =
    if has_warning then
      [
        text_part ~x ~within ~size ~on_link (Rich.of_text s.warning);
        space (em *. 0.4);
        button ~em ~x (if shown.revealed then "Hide" else "Show") (Reveal s);
      ]
    else []
  in
  if has_warning && not shown.revealed then warning
  else
    let body =
      if List.is_empty s.body then []
      else [ text_part ~x ~within ~size ~on_link s.body ]
    in
    let seen, others = List.partition is_seen s.media in
    let pictures =
      match seen with
      | [] -> []
      | _ :: _ when s.sensitive && not (shown.uncovered || has_warning) ->
          [
            button ~em ~x
              (match seen with
              | [ _ ] -> "Show a sensitive picture"
              | _ -> "Show sensitive pictures")
              (Uncover s);
          ]
      | _ :: _ -> [ pictures_part ~em ~x ~within seen ]
    in
    let files =
      List.map
        (fun (m : Entity.media) ->
          leading_box ~em ~x ~within ~title:(media_text m)
            ~detail:
              (match m.kind with
              | Audio -> "Sound"
              | Image | Video | Other -> "File")
            (Open_link (Web m.url)))
        others
    in
    let poll =
      Option.to_list (Option.map (poll_part ~em ~x ~within s) s.poll)
    in
    let quoted =
      Option.to_list (Option.map (quoted_part ~em ~x ~within) s.quoted)
    in
    (* A page is shown only where there is nothing else to look at. *)
    let card =
      match (s.card, s.media, s.quoted) with
      | Some card, [], None ->
          [
            leading_box ~em ~x ~within ?image:card.image ~title:card.title
              ~detail:
                (if String.equal card.provider "" then card.url
                 else card.provider)
              (Open_link (Web card.url));
          ]
      | (Some _ | None), _, _ -> []
    in
    let parts = warning @ body @ pictures @ files @ poll @ quoted @ card in
    match parts with
    | [] -> []
    | first :: rest ->
        first :: List.concat_map (fun part -> [ space (em *. 0.6); part ]) rest

let account_part ~em ~left ~x ~right (a : Entity.account) =
  let height = Float.round (em *. avatar) in
  {
    height;
    draw =
      (fun canvas ->
        let _, name =
          Lines.line ~picture:(emoji canvas) ~bold:true ~color:ink ~size:em
            ~within:(right -. x) ~left:x
            ~middle:(canvas.top +. (height *. 0.3))
            (name_inlines a)
        in
        avatar_shapes canvas ~em ~left a
        @ name
        @ [
            Drawing.text ~within:(right -. x) muted ~size:(em *. 0.95)
              { x; y = canvas.top +. (height *. 0.7) }
              (handle a);
            Drawing.area
              (box ~left:x ~top:canvas.top ~width:(right -. x) ~height)
              (Open_profile a);
          ]);
  }

(* A hashtag found, as a post writes it, opening its posts. *)
let hashtag_part ~em ~x ~right name =
  let height = Float.round (em *. 1.6) in
  {
    height;
    draw =
      (fun canvas ->
        let text = "#" ^ name in
        let middle = canvas.top +. (height /. 2.) in
        [
          Drawing.text ~within:(right -. x) Link ~size:em { x; y = middle } text;
          Drawing.area
            (box ~left:x ~top:canvas.top
               ~width:(Float.min (right -. x) (Lines.width ~size:em text))
               ~height)
            (Open_link (Tag name));
        ]);
  }

(* Over the rows of one kind. *)
let heading_part ~em ~left ~right text =
  let height = Float.round (em *. 1.4) in
  {
    height;
    draw =
      (fun canvas ->
        [
          Drawing.text ~bold:true ~within:(right -. left) muted
            ~size:(em *. 0.95)
            { x = left; y = canvas.top +. (height /. 2.) }
            text;
        ]);
  }

let rec make ~em ~width shown { key = _; said; status; found } =
  match found with
  | Some found ->
      let left = Float.round (em *. margin) in
      let x = Float.round (left +. (em *. (avatar +. gap))) in
      let right = Float.round (width -. (em *. margin)) in
      let part, top, bottom =
        match found with
        | Person a -> (account_part ~em ~left ~x ~right a, 0.9, 0.9)
        | Hashtag name -> (hashtag_part ~em ~x ~right name, 0.5, 0.5)
        | Heading text -> (heading_part ~em ~left ~right text, 1.2, 0.3)
      in
      let parts = [ space (em *. top); part; space (em *. bottom) ] in
      {
        tall =
          Float.round
            (List.fold_left (fun sum part -> sum +. part.height) 0. parts);
        parts;
      }
  | None -> made ~em ~width shown ~said ~status

and made ~em ~width shown ~said ~status =
  let left = Float.round (em *. margin) in
  let x = Float.round (left +. (em *. (avatar +. gap))) in
  let right = Float.round (width -. (em *. margin)) in
  let within = Float.max em (right -. x) in
  let said_parts = Option.to_list (Option.map (said_part ~em ~x ~right) said) in
  let main =
    match (status, said) with
    | Some s, _ ->
        (header ~em ~left ~x ~right s :: content ~em ~x ~within shown s)
        @ [ space (em *. 0.3); actions ~em ~x ~within s ]
    | None, Some { account; _ } -> [ account_part ~em ~left ~x ~right account ]
    | None, None -> []
  in
  let parts = (space (em *. 1.) :: said_parts) @ main @ [ space (em *. 0.9) ] in
  let tall = List.fold_left (fun sum part -> sum +. part.height) 0. parts in
  (* A post of few words is still as tall as its picture. *)
  { tall = Float.round (Float.max tall (em *. (avatar +. 1.9))); parts }

(* The whole row, from one line to the next. *)
let card t ~(size : Drawing.size) ~top =
  box ~left:0. ~top ~width:size.width ~height:t.tall

(* Chosen, it is ringed within its lines. *)
let ring t ~(size : Drawing.size) ~top =
  let inset = Float.round (size.em *. 0.25) in
  box ~left:inset ~top:(top +. inset)
    ~width:(size.width -. (2. *. inset))
    ~height:(t.tall -. (2. *. inset))

let draw t ~(size : Drawing.size) ~picture ~now ~chosen ~top =
  let read ?height address =
    Option.bind (picture address) (fun file -> size.read ?height file)
  in
  let _, drawn =
    List.fold_left
      (fun (top, drawn) part ->
        ( top +. part.height,
          List.rev_append (part.draw { top; now; read }) drawn ))
      (top, []) t.parts
  in
  let under =
    if chosen then
      Drawing.stroke Highlight ~width:2.
        (Drawing.rounded
           ~radius:(Float.round (size.em /. 2.))
           (ring t ~size ~top))
    else
      Drawing.fill line
        (Drawing.rounded ~radius:0.
           (box ~left:0.
              ~top:(top +. t.tall -. 1.)
              ~width:size.width ~height:1.))
  in
  List.rev (under :: drawn)
