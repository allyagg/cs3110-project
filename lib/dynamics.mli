(** Rate equations for drug exchange and elimination.

    The model is linear in the drug amounts, so every exchange and elimination
    term can be collected into a single rate matrix [K] (units 1/h):

    {[
    dA / dt = K A
    ]}

    where [A] is the vector of amounts (mg) in each compartment, indexed the
    same way as {!State}.

    - For [i <> j], [K(i,j) >= 0] is the first-order rate constant at which drug
      moves from compartment [j] into compartment [i].
    - [K(i,i) <= 0] is minus the total rate constant at which drug leaves
      compartment [i], whether to other compartments or out of the body.

    Moving drug between compartments conserves mass. Elimination is tracked
    separately so the amount leaving the body can be accumulated in
    {!State.eliminated}.

    A value of type [t] is immutable: the [add_*] functions return a new set of
    dynamics and take [t] last so they can be chained with [|>]:
    {[
    Dynamics.create 2
    |> Dynamics.add_perfusion ~blood:0 ~organ:1 ~flow:90. ~blood_volume:5.
         ~organ_volume:1.8 ~kp:2.
    |> Dynamics.add_clearance ~organ:1 ~clearance:20. ~organ_volume:1.8 ~kp:2.
    ]} *)

type t
(** The exchange and elimination rates for a fixed set of compartments. *)

(** {1 Construction} *)

val create : int -> t
(** [create n] is the dynamics for [n] compartments with no exchange and no
    elimination. Raises [Invalid_argument] if [n <= 0]. *)

val add_transfer : from_:int -> to_:int -> float -> t -> t
(** [add_transfer ~from_ ~to_ k d] is [d] plus a first-order transfer from
    compartment [from_] to compartment [to_] with rate constant [k] (1/h).
    Repeated transfers between the same pair add together. Raises
    [Invalid_argument] if an index is out of range, [from_ = to_], or [k] is
    negative or not finite. *)

val add_elimination : int -> float -> t -> t
(** [add_elimination i k d] is [d] plus first-order elimination from compartment
    [i] with rate constant [k] (1/h). Raises [Invalid_argument] if [i] is out of
    range or [k] is negative or not finite. *)

val add_perfusion :
  blood:int ->
  organ:int ->
  flow:float ->
  blood_volume:float ->
  organ_volume:float ->
  kp:float ->
  t ->
  t
(** [add_perfusion ~blood ~organ ~flow ~blood_volume ~organ_volume ~kp d] is [d]
    plus perfusion-limited exchange between a blood compartment and an organ:
    blood flows in at concentration [A_blood / blood_volume] and leaves at the
    organ's venous concentration [A_organ / (organ_volume * kp)]. That is two
    transfers:
    - blood to organ at rate [flow /. blood_volume]
    - organ to blood at rate [flow /. (organ_volume *. kp)]

    [flow] is the organ's blood flow (L/h), volumes are in L, and [kp] is the
    organ's tissue-to-plasma partition coefficient. Raises [Invalid_argument] if
    an index is out of range, [blood = organ], [flow] is negative or not finite,
    or a volume or [kp] is not positive and finite. *)

val add_clearance :
  organ:int -> clearance:float -> organ_volume:float -> kp:float -> t -> t
(** [add_clearance ~organ ~clearance ~organ_volume ~kp d] is [d] plus
    elimination from [organ] for a clearance of [clearance] L/h acting on the
    organ's venous concentration. This is {!add_elimination} with rate
    [clearance /. (organ_volume *. kp)]. Raises [Invalid_argument] if [organ] is
    out of range, [clearance] is negative or not finite, or [organ_volume] or
    [kp] is not positive and finite. *)

(** {1 Queries} *)

val size : t -> int
(** [size d] is the number of compartments [d] describes. *)

val rate : int -> int -> t -> float
(** [rate i j d] is the matrix entry [K(i,j)] described above. Raises
    [Invalid_argument] if an index is out of range. *)

val elimination : int -> t -> float
(** [elimination i d] is the total elimination rate constant (1/h) of
    compartment [i]. Raises [Invalid_argument] if [i] is out of range. *)

val rates : t -> float array -> float array
(** [rates d amounts] is [dA/dt] (mg/h) for each compartment, given the amount
    (mg) in each. Raises [Invalid_argument] if [amounts] does not have
    [size d] entries. *)

val elimination_rate : t -> float array -> float
(** [elimination_rate d amounts] is the rate (mg/h) at which drug is leaving
    the body. Mass balance: the entries of [rates d amounts] sum to
    [-. elimination_rate d amounts]. Raises [Invalid_argument] if [amounts] does
    not have [size d] entries. *)

val max_stable_step : t -> float
(** [max_stable_step d] is the largest explicit Euler step (h) that keeps every
    amount non-negative: [1 /. r], where [r] is the fastest total rate at which
    drug leaves any one compartment. [Float.infinity] if drug never leaves any
    compartment. *)
