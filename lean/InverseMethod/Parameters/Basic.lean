import Mathlib.Basic.NNReal.Basic
import Mathlib.Data.Finset.Basic

open scoped NNReal

namespace Parameters

/-!
# Section 2.1.2: Parameters and parameter valuations

The thesis fixes `P = {p₁, ..., p_M}`. Parameters are
unknown constants: a valuation assigns each one a nonnegative real value.
-/

/-- An indexed finite type of `M` parameter identifiers. -/
abbrev Parameter (M : Nat) := Fin M

/-- A parameter valuation `π : P → ℝ≥0` as in Section 2.1.2. -/
abbrev ParameterValuation (P : Type) := P → ℝ≥0

/-- The finite collection of all parameter identifiers, when `P` is finite. -/
def allParameters (P : Type) [Fintype P] : Finset P := Finset.univ

/-- View a parameter valuation as a function with real-valued coordinates. -/
def ParameterValuation.toReal {P : Type} (π : ParameterValuation P) : P → ℝ :=
  fun p => (π p : ℝ)

end Parameters
