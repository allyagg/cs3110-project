
(** Properties of a non-ionizing drug, or in other words a neutral_drug. log_p
    is the base-10 log of the OTW partition coefficient. The unbound fraction is
    0<f<1 *)
type neutral_drug = {
  log_p : float;
  plasma_unbound_fraction : float;
}
