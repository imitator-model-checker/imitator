import InverseMethod.Clocks.Basic

namespace Clocks

open scoped NNReal

/-- After a delay `d`, each clock has its old value plus `d`. -/
theorem delay_apply {X : Type} (w : ClockValuation X)
    (d : ℝ≥0) (x : X) : (w.delay d) x = w x + d := by
  rfl

/-- A zero delay leaves every clock unchanged. -/
theorem delay_zero {X : Type} (w : ClockValuation X) :
    w.delay 0 = w := by funext x ; simp [delay_apply]

/-- Two successive delays have the same effect as their sum. -/
theorem delay_add {X : Type} (w : ClockValuation X)
    (d e : ℝ≥0) : (w.delay d).delay e = w.delay (d + e) := by
  funext x
  simp [delay_apply, add_assoc]

/-- A clock selected for reset has value zero afterward. -/
theorem reset_mem {X : Type} [DecidableEq X]
    (ρ : Finset X) (w : ClockValuation X) (x : X) (hx : x ∈ ρ) :
    (w.reset ρ) x = 0 := by
  simp [ClockValuation.reset, hx]

/-- A clock not selected for reset retains its value. -/
theorem reset_not_mem {X : Type} [DecidableEq X]
    (ρ : Finset X) (w : ClockValuation X) (x : X) (hx : x ∉ ρ) :
    (w.reset ρ) x = w x := by
  simp [ClockValuation.reset, hx]

end Clocks
