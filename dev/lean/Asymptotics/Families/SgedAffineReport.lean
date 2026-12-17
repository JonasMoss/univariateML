module

public import Asymptotics.Families.SgedAffine

set_option linter.style.header false

/-! # Reported moments for an all-free SGED on any uniform interval

The fit uses only the raw trial. Endpoint errors and moment errors are
measured in units of the interval length. The two temperatures retain
the fitted fraction off the uniform face and vanish together on it.

## Deviations

The uniform distribution does not identify its skew fraction. At zero
temperature the report omits the fraction and retains both hard flags.
-/

@[expose] public section
open Set Real MeasureTheory
namespace Asymptotics.SgedAffine
open SgedData SgedFree
open GedAffine (standard)
open Rate2EndpointCriterion (totalWidth)

variable {L B : ℝ} {n : ℕ} {x : Trial} {y : Fin n → ℝ}

/-- Fitted mean, standard deviation, left fraction and total temperature.
The two displacements in the input trial are relative to zero and one. -/
noncomputable def fit (n : ℕ) (x : Trial) :=
  ((SgedFreeMoments.mean n x.1.1 x.1.2 x.2.1 x.2.2,
    SgedFreeMoments.sd n x.1.1 x.1.2 x.2.1 x.2.2), x.2)

/-- Kernel endpoints in the original observation units. -/
noncomputable def ends (n : ℕ) (x : Trial) :=
  (-x.1.1 / n, 1 + x.1.2 / n)

theorem ends_eq (hn : 0 < n) (x : Trial) :
    let c := Rate2EndpointCriterion.join n x.1.1 x.1.2 x.2.1
    ends n x = (c - x.2.1 * width n x, c + (1 - x.2.1) * width n x) := by
  have hn' : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  simp only [ends, Rate2EndpointCriterion.join, width, totalWidth, Prod.mk.injEq]
  constructor <;> field_simp <;> ring

theorem fit_eq (L : ℝ) (hB : 0 < B) (hn : 0 < n) (x : Trial) :
    fit n (unit L B n x) =
      ((standard L B (fit n x).1.1, (fit n x).1.2 / B), (fit n x).2) := by
  have hn' : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  have he : totalWidth n (unit L B n x).1.1 (unit L B n x).1.2 =
      totalWidth n x.1.1 x.1.2 / B := width_eq L hB hn x
  simp only [fit, SgedFreeMoments.mean, SgedFreeMoments.sd, Rate2EndpointCriterion.join,
    he, standard, Prod.mk.injEq]
  refine ⟨⟨?_,?_⟩,rfl⟩
  · change -((x.1.1 + n * L) / B) / n + x.2.1 * (totalWidth n x.1.1 x.1.2 / B) +
        Twopiece3SgedUniformChart.halfExt (x.2.2 / n) * (1 - 2 * x.2.1) *
          (totalWidth n x.1.1 x.1.2 / B) = _
    field_simp
    ring
  · simp only [unit]
    ring

noncomputable def report (L B : ℝ) (y : Fin n → ℝ) (x : Trial) :=
  summary (standard L B ∘ y) (unit L B n x)

/-- The score is the gain over the true uniform density. This identity
holds for every admissible trial, including both hard contacts. -/
theorem report_eq (hB : 0 < B) (hn : 0 < n) (hx : x ∈ box n) :
    report L B y x =
      let q := fit n x
      let a := ends n x
      let p := (q.2.1 * q.2.2, (1 - q.2.1) * q.2.2)
      (((n * (L - a.1) / B, n * (a.2 - (L + B)) / B), p),
        flags p, ll y x + n * log B,
        (n * (q.1.1 - (L + B/2)) / B, n * (q.1.2 - B / sqrt 12) / B)) := by
  have hn' : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  have he : (unit L B n x).1 = (n * (L - (ends n x).1) / B,
      n * ((ends n x).2 - (L + B)) / B) := by
    simp only [unit, ends, Prod.mk.injEq]
    constructor <;> field_simp <;> ring
  have hm : SgedFreeMoments.report n (unit L B n x).1.1 (unit L B n x).1.2
      (unit L B n x).2.1 (unit L B n x).2.2 =
        (n * ((fit n x).1.1 - (L + B/2)) / B, n * ((fit n x).1.2 - B / sqrt 12) / B) := by
    change (n * ((fit n (unit L B n x)).1.1 - 1/2),
      n * ((fit n (unit L B n x)).1.2 - 1/sqrt 12)) = _
    rw [fit_eq L hB hn x]
    simp only [standard, Prod.mk.injEq]
    constructor <;> field_simp
    ring
  rw [report, summary, ll_eq hB hn hx, hm, he]
  rfl

end Asymptotics.SgedAffine
