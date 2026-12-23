(** How the person wants Nelly, read by its window and its server alike. *)

type t = {
  notifications : bool;  (** Whether the system shows what happens. *)
  deskbar : bool;
      (** Whether the server runs, with its item in Deskbar, also while Nelly
          does not. *)
  columns : string list;
      (** Those beside the first, each as the window writes it. *)
}

val read : folder:string -> t
(** As they are now, or as at first where they cannot be read. *)

val write : folder:string -> t -> (unit, string) result
