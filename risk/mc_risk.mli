(** Portfolio P&L aggregation and empirical Value-at-Risk / Expected Shortfall. *)

type metrics = {
  confidence : float;
  var_loss : float;
  es_loss : float;
  sample_count : int;
}

(** Combine [(weight, pnl_vector)] legs into a single portfolio P&L vector.
    Requires at least one non-empty leg, equal sample counts across all legs,
    and finite floats throughout. *)
val combine_pnl : (float * float array) list -> (float array, string) result

(** Convert P&L samples [pnl_i] into loss magnitudes [-.pnl_i], validating
    that the array is non-empty and every entry is finite. *)
val losses_of_pnl : float array -> (float array, string) result

(** Compute empirical quantile VaR (positive loss magnitude) from a P&L vector
    at [confidence] in (0, 1). *)
val var_of_pnl : confidence:float -> float array -> (float, string) result

(** Compute empirical tail Expected Shortfall (positive loss magnitude) from a
    P&L vector at [confidence] in (0, 1). *)
val es_of_pnl : confidence:float -> float array -> (float, string) result

(** Compute both VaR and Expected Shortfall on a P&L vector at [confidence]. *)
val metrics_of_pnl : confidence:float -> float array -> (metrics, string) result
