(** A post's text, read from the HTML a server sends. *)

type style = {
  bold : bool;
  italic : bool;
  fixed : bool;
  link : string option;  (** The address it leads to. *)
}

val plain : style

type emoji = { code : string; picture : string }
(** A server's own emoji: what is typed between colons, and the address of its
    picture. *)

type inline =
  | Text of style * string
  | Emoji of emoji
  | Break  (** A new line in the same paragraph. *)

(** What a block of text is. An [Item] is a list's, with its mark. *)
type kind = Paragraph | Quote | Code | Item of string

type block = { kind : kind; inlines : inline list }

val of_html : string -> block list
(** What the HTML says, whatever it is: a tag not known is passed over and its
    text kept, and what a server marks as hidden in a long address is left out,
    with an ellipsis where it says so. A block with nothing in it is left out.
*)

val of_text : string -> block list
(** A plain text, a paragraph for each part between empty lines. *)

val inlines : emojis:emoji list -> string -> inline list
(** A plain line, as a name is, with each of the [emojis] in it. *)

val with_emojis : emoji list -> block list -> block list
(** The blocks with each of the emojis that their texts name between colons. *)

val to_text : block list -> string
(** The words alone, an empty line between blocks. *)

val is_web : string -> bool
(** Whether an address is one of the web's, which alone is a link. *)
