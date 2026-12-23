(** What Nelly does while its window is closed: it hears what happens to the
    account, tells the person, and keeps the count of it on Deskbar's item. *)

type computer = {
  web : Client.Web.t;
  notify : title:string -> string -> unit;
  add_item : unit -> unit;  (** Puts it in Deskbar, unless it is there. *)
  remove_item : unit -> unit;
  show_count : int -> unit;  (** On the item. *)
  on_message : (string -> unit) -> unit;
      (** Hears the names of what Nelly sends: {!changed} and {!seen}. *)
  on_quit : (unit -> unit) -> unit;
  quit : unit -> unit;
}
(** What it asks of the computer and the network. *)

val signature : string

val changed : string
(** Sent when the account or the preferences are others. *)

val seen : string
(** Sent when the person has read their notifications. *)

val make :
  computer -> mono_clock:_ Eio.Time.Mono.t -> folder:string -> unit -> unit
(** Runs until it is quit, or there is no account to watch, or the person wants
    no item in Deskbar. [folder] is Nelly's own among the settings. Made inside
    {!Guitype.App.run}. *)
