(** Decoders from tool results to typed values, reporting the path of the first
    field that does not match.

    Results reach a page through JavaScript, where an integral float such as
    [80.0] becomes [80], so [number] accepts integers. *)

type error

val error_to_string : error -> string
(** For example [today.remaining_kcal: expected an integer or null]. *)

type 'a t = Yojson.Safe.t -> ('a, error) result

val fail : string -> ('a, error) result
(** [fail expected] at the current path. *)

val int : int t
val number : float t
val string : string t
val bool : bool t

val timestamp : float t
(** An RFC 3339 timestamp, as seconds since the Unix epoch. *)

val nullable : 'a t -> 'a option t
val list : 'a t -> 'a list t

val field : string -> 'a t -> 'a t
(** A field that must be present. *)

val field_opt : string -> 'a t -> 'a option t
(** A field that may be absent; present as [null] is an error unless the decoder
    accepts it. *)

val ( let* ) : ('a, 'e) result -> ('a -> ('b, 'e) result) -> ('b, 'e) result
