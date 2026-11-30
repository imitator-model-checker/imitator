import Mathlib.Basic.NNReal.Basic
import Mathlib.Data.Finset.Basic

open scoped NNReal

/-!
# Section 2.1.1: Clocks

The thesis fixes `X = {x₁, ..., x_H}`. A clock is an identifier in `X`;
a valuation assigns each identifier a nonnegative real value. All clocks
advance by the same nonnegative delay.
-/

namespace Clocks

/-- An indexed finite type of `H` clock identifiers. -/
abbrev Clock (H : Nat) := Fin H

/-- A valuation of clocks in an arbitrary clock type `X`.
`ℝ≥0` enforces the thesis' nonnegativity condition by construction. -/
abbrev ClockValuation (X : Type) := X → ℝ≥0

/-- The finite collection of all clocks, when `X` is finite. -/
def allClocks (X : Type) [Fintype X] : Finset X := Finset.univ

/-- A valuation viewed as the user's proposed function `X → ℝ`. -/
def ClockValuation.toReal {X : Type} (w : ClockValuation X) : X → ℝ :=
  fun x => (w x : ℝ)

/-- Advance every clock by the same delay. -/
def ClockValuation.delay {X : Type} (w : ClockValuation X)
    (d : ℝ≥0) : ClockValuation X :=
  fun x => w x + d

/-- Set the clocks in `ρ` to zero; other clocks keep their values.
    TOCHECK: Should we enforce that `ρ` is a subset of `allClocks X`? -/
def ClockValuation.reset {X : Type} [DecidableEq X]
    (ρ : Finset X) (w : ClockValuation X) : ClockValuation X :=
  fun x => if x ∈ ρ then 0 else w x

end Clocks
