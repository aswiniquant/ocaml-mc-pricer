(** Deterministic JSON, CSV, and CLI summary formatting for risk metrics. *)

type run_report = {
  label : string;
  price : float;
  std_err : float;
  risk : Mc_risk.metrics;
}

(** Render a single run report as deterministic, human-readable JSON. *)
val to_json : run_report -> (string, string) result

(** Render a run report as two-line CSV (header row followed by data row). *)
val to_csv : run_report -> (string, string) result

(** Render a concise terminal summary block. *)
val format_summary : run_report -> (string, string) result
