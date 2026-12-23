(** A person's leave to use their account, asked for in their browser: they give
    the server their password, and the program is given a token. *)

type account = { server : string; token : string; app : Mastodon.Api.app }

val run :
  web:Web.t ->
  net:_ Eio.Net.t ->
  random:(int -> string) ->
  open_url:(string -> (unit, string) result) ->
  creates:bool ->
  string ->
  (account, Session.error) result
(** [run ... server] opens the server's page and waits until the person has
    answered there, however long: cancelling the fiber gives up. The browser
    comes back to a port of this computer's own (RFC 8252 §7.3), which no other
    computer reaches. [random n] is [n] bytes nobody can guess. The page is the
    one an account is made on if it [creates] one. *)

type made =
  | Signed_in of account
  | Elsewhere
      (** The server's own page was opened, which does not come back here: the
          person signs in once they have the account. *)

val create :
  web:Web.t ->
  net:_ Eio.Net.t ->
  random:(int -> string) ->
  open_url:(string -> (unit, string) result) ->
  string ->
  (made, Session.error) result
(** Has the person make an account on the server, and signs them in where it
    can, as {!run} does. *)

val out : web:Web.t -> account -> (unit, Session.error) result
(** Has the server forget the token. *)
