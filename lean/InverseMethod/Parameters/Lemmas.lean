import InverseMethod.Parameters.Basic

namespace Parameters

open scoped NNReal

/-- The real coordinate of `π` at `p` is its assigned parameter value. -/
theorem toReal_apply {P : Type} (π : ParameterValuation P) (p : P) :
    π.toReal p = (π p : ℝ) := by rfl

/-- Every real coordinate of a parameter valuation is nonnegative. -/
theorem toReal_nonneg {P : Type} (π : ParameterValuation P) (p : P) :
    0 ≤ π.toReal p := by
  simp [toReal_apply]

/-- Two parameter valuations are equal when they agree at every parameter. -/
theorem ext {P : Type} (π₁ π₂ : ParameterValuation P)
    (h : ∀ p, π₁ p = π₂ p) : π₁ = π₂ := by
  funext h
  rename_i h2
  exact h2 h

end Parameters
