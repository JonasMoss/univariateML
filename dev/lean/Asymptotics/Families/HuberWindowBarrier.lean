module

public import Asymptotics.Families.HuberFaceBarrier
public import Asymptotics.Families.HuberProfileLimit

set_option linter.style.header false

/-! # Localization uniform in the Huber cutoff

The barrier at the true face also works at every other cutoff in
a fixed window. Subtract the value at the same cutoff and the true
nuisance pair. The cutoff contribution cancels, so one score bound
and one uniform expansion suffice for all the slices.

## Deviations

The cutoff window is fixed. The location and scale optimization is
unrestricted. The fixed rectangle provides a continuous version on
exceptional samples where unrestricted maxima might fail to exist.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
namespace Asymptotics.HuberWindow
noncomputable section

open HuberProfile HuberFaceScore Face
open GB2Cubic (Window Paths lo width)
local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "Mat" => Matrix (Fin 2) (Fin 2) ℝ
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {ν : Measure ℝ}

def fixed : Search where
  region := Icc (-1) 1 ×ˢ Icc (1 / 2) (3/2)
  compact := isCompact_Icc.prod isCompact_Icc
  ne := ⟨(0,1), by norm_num⟩
  pos := fun _ h ↦ lt_of_lt_of_le (by norm_num : (0:ℝ) < 1 / 2) h.2.1

def Fits (f : ℝ × ℝ → ℝ) (p : ℝ × ℝ) :=
  0 < p.2 ∧ ∀ q : ℝ × ℝ, 0 < q.2 → f q ≤ f p

def Inside (r : ℝ) (p : ℝ × ℝ) := |p.1| ≤ r ∧ |p.2 - 1| ≤ r

theorem inside_fixed {r : ℝ} (hr : r < 1 / 2) {p : ℝ × ℝ} (hp : Inside r p) :
    p ∈ fixed.region := by
  obtain ⟨a,b⟩ := abs_le.mp hp.1
  obtain ⟨c,d⟩ := abs_le.mp hp.2
  exact ⟨⟨by linarith,by linarith⟩,⟨by linarith,by linarith⟩⟩

def Approx (n : ℕ) (J : Mat) (z : V) (r δ : ℝ) (f : ℝ × ℝ → ℝ) (c : ℝ) :=
  ∀ m σ : ℝ, |m| ≤ r → |σ-1| ≤ r →
    |f (m,σ) - c - quadratic J z (localParam n m σ)| < δ

theorem confine (s : IIDSample P ν) {n : ℕ} (hn : 0 < n) (ω : Ω)
    {f : ℝ × ℝ → ℝ} {J : Mat} (hJ : Dominates J)
    {K : ℝ} (hk : 0 < K) {z : V} (hz : ‖z‖ ≤ K)
    (hr : (2 * K + 2) / sqrt n < 1 / 2)
    {δ c : ℝ} (hd : δ ≤ 1 / 2) (ha : Approx n J z ((2 * K + 2) / sqrt n) δ f c)
    {g : ℝ → ℝ} (hg : ConvexOn ℝ univ g)
    (he : ∀ m σ : ℝ, 0 < σ → f (m,σ) - f (0,1) = sharpGain g s n ω m σ)
    (p : ℝ × ℝ) (hp : 0 < p.2) (hw : f (0,1) ≤ f p) :
    Inside ((2 * K + 2) / sqrt n) p := by
  have ht : 0 ≤ sharpGain g s n ω p.1 p.2 := by
    rw [← he _ _ hp]
    exact sub_nonneg.mpr hw
  refine outside hg s hJ hk hz hn ω ?_ hp ht
  rintro ⟨m,σ,hm,hs,hbad⟩
  have hσ : 0 < σ := by linarith [(abs_le.mp hs).1]
  rw [← he _ _ hσ] at hbad
  have h₁ := abs_lt.mp (ha m σ hm hs)
  have h₀ := ha 0 1 (by rw [abs_zero]; positivity) (by rw [sub_self,abs_zero]; positivity)
  have hzero : localParam n 0 1 = 0 := by ext i; fin_cases i <;> simp [localParam]
  rw [hzero,show quadratic J z 0 = 0 by simp [quadratic],sub_zero] at h₀
  apply hbad.not_gt
  apply abs_lt.mpr
  constructor <;> linarith only [h₁,abs_lt.mp h₀,hd]

theorem cover {f : ℝ × ℝ → ℝ} {M r : ℝ}
    (hr : r < 1 / 2) (hc : ∀ p : ℝ × ℝ, 0 < p.2 → f (0,1) ≤ f p → Inside r p)
    (hm : ∃ p ∈ fixed.region, M = f p ∧ ∀ q ∈ fixed.region, f q ≤ f p) :
    (∃ p, Fits f p ∧ M = f p) ∧ ∀ p, Fits f p → Inside r p ∧ M = f p := by
  obtain ⟨p,hp,ep,mp⟩ := hm
  have hf : Fits f p := by
    refine ⟨fixed.pos _ hp,fun q hq ↦ ?_⟩
    rcases le_total (f (0,1)) (f q) with h|h
    · exact mp q (inside_fixed hr (hc q hq h))
    exact h.trans (mp (0,1) (by norm_num [fixed]))
  refine ⟨⟨p,hf,ep⟩,fun q hq ↦ ⟨hc q hq.1 (hq.2 (0,1) one_pos),?_⟩⟩
  exact ep.trans ((hq.2 p hf.1).antisymm (hf.2 q hq.1))

end
end Asymptotics.HuberWindow
end
