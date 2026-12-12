(** Deterministic, pure functional random number generation for Monte Carlo simulation. *)

type t

(** Create a deterministic RNG state from a 64-bit seed. *)
val make : int64 -> t

(** Split an RNG state into two independent child states. *)
val split : t -> t * t

(** Combine two RNG states deterministically into a new state. *)
val combine : t -> t -> t

(** Draw a uniform float in [0.0, 1.0) using 53 bits of entropy. *)
val uniform_01 : t -> float * t

(** Draw a standard normal variate N(0, 1) and updated state. *)
val normal : t -> float * t

(** Draw a standard normal variate [z] and its antithetic twin [-z]. *)
val normal_antithetic : t -> (float * float) * t
