type neutral_drug = {
  log_p : float;
  plasma_unbound_fraction : float;
}
(** Properties of a non-ionizing drug, or in other words a neutral_drug. log_p
    is the base-10 log of the OTW partition coefficient. The unbound fraction is
    0<f<1 *)

(** This was originally a part of organ, but was extracted out into a new MLI/ML
    file pairing as it made more sense conceptually (since the drug was not an
    actual organ or organ property)*)
