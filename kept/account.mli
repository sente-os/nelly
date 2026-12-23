(** Who is signed in. *)

type t

val make : folder:string -> t
(** Keeps it in [folder], made if it is missing. *)

val read : t -> Client.Sign_in.account option

val keep : t -> Client.Sign_in.account option -> (unit, string) result
(** Keeps the account, or forgets the one kept. Its file is the person's alone
    to read, as the token in it is as good as their password. *)
