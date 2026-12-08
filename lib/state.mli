(** Immutable snapshot of drug amounts in each compartment at one time.
    Compartment [i] here is compartment [i] in {!Dynamics}. *)

type t

val create : names:string list -> volumes:float list -> float list -> t
(** [create ~names ~volumes amounts] is the state at time 0 with nothing
    eliminated yet. Raises [Invalid_argument] if the lists have different
    lengths or are empty, a name repeats, a volume is not positive, or an amount
    is negative or not finite. *)

val update : time:float -> eliminated:float -> float array -> t -> t
(** [update ~time ~eliminated amounts s] has the same compartments as [s] with
    new values. Raises [Invalid_argument] on a length mismatch. *)

val time : t -> float
(** [time s] is the simulation time (h) of [s]. *)

val size : t -> int
(** [size s] is the number of compartments in [s]. *)

val names : t -> string list
(** [names s] is the compartment names of [s], in compartment order. *)

val index_of : string -> t -> int
(** [index_of name s] is the index of the compartment called [name] in [s].
    Raises [Not_found] if no compartment has that name. *)

val amounts : t -> float array
(** [amounts s] is a fresh copy of the amounts (mg) in [s], so callers cannot
    change [s]. *)

val concentrations : t -> float array
(** [concentrations s] is each compartment's amount divided by its volume
    (mg/L). *)

val eliminated : t -> float
(** [eliminated s] is the total drug (mg) that has left the body so far. *)

val total_in_body : t -> float
(** [total_in_body s] is the total drug (mg) across all compartments of [s]. *)

val total_mass : t -> float
(** [total_mass s] is [total_in_body s +. eliminated s]. Constant when mass is
    conserved. *)
