val log_p_of_smiles : string -> float
(** logP of a SMILES string using RDKit through [python3]. Raises
    [Invalid_argument] if the SMILES is invalid or RDKit is unavailable. *)