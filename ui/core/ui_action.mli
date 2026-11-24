(** A control that calls a tool. A destructive action asks for a second press
    before it calls; a pending action ignores presses, so it can never send a
    second call. *)

type kind = Safe | Destructive

type state =
  | Idle
  | Confirming of int
      (** Waiting for the second press; the number tells this confirmation from
          earlier ones whose timeouts may still fire. *)
  | Pending
  | Failed of string  (** The last call failed, and why. *)

type t

val idle : t
val state : t -> state

type effect_ =
  | Call  (** Send the tool call now. *)
  | Expire_confirmation_later of int
      (** Schedule {!confirmation_expired} with this number. *)
  | Nothing

val press : kind -> t -> t * effect_

val confirmation_expired : int -> t -> t
(** Back to [Idle] if this confirmation is still the one waiting. *)

val succeeded : t -> t
val failed : string -> t -> t
