module

public import Asymptotics.Families.SkewTFaceSeparation

set_option linter.style.header false

/-! # Global localization of skew-t fits at every finite skew-normal slant

Every trial outside a fixed neighbourhood loses a positive amount
per observation with probability tending to one. The same event works
for the full search and its restriction to the skew-normal face.

## Deviations

The comparison uses exact likelihood products and convergence in
outer probability. It makes no assertion of uniqueness or rate.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.SkewTFace
open HalfSkewStudentConfine (D I selection density interior_subset density_interior)
open HalfNormalSelectionConfine (alpha)
open Singular.SkewNormal (directDomain density_pos)
open SkewNormalInterior (law)
open TwoPieceStudentRegular (V)
local notation "N" => SkewNormalInterior.V
local notation "f" => Singular.SkewNormal.density
noncomputable section
variable {p : N} {q : V}

open HalfSkewStudentConfine (project ell box_mem density_nonneg)
open PositiveTruth (root)
open Face

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {s : IIDSample P (law p)} {n : ℕ} {ω : Ω}

def likelihood (s : IIDSample P (law p)) (n : ℕ) (ω : Ω) (q : V) :=
  ∏ i ∈ Finset.range n, density (s.obs i ω) q

theorem baseline (hp : p ∈ directDomain) (s : IIDSample P (law p)) (n : ℕ) (ω : Ω) :
    0 < likelihood s n ω (center p) :=
  Finset.prod_pos fun i _ ↦ (center_density hp _).symm ▸ density_pos (s.obs i ω) hp

private theorem log_mean (C : ℝ) (hl : 0 < likelihood s n ω q) :
    log (likelihood s n ω q) = ∑ i ∈ Finset.range n, ell C (s.obs i ω) q := by
  have hd : ∀ i ∈ Finset.range n, density (s.obs i ω) q ≠ 0 := by
    intro i hi he
    exact hl.ne' (Finset.prod_eq_zero hi he)
  rw [likelihood,log_prod hd]
  exact Finset.sum_congr rfl fun i hi ↦ by rw [ell,ite_eq_right (hd i hi)]

private theorem compare (hp : p ∈ directDomain) (hq : q ∈ D) (C : ℝ)
    (hl : 0 < likelihood s n ω q) :
    2 * meanGap s (root density (center p)) (center p) n ω q ≤
      meanGap s (ell C) (center p) n ω q := by
  have he (i) (hi : i ∈ Finset.range n) :
      2 * (root density (center p) (s.obs i ω) (center p) -
        root density (center p) (s.obs i ω) q) ≤
      ell C (s.obs i ω) (center p) - ell C (s.obs i ω) q := by
    have h₁ : 0 < density (s.obs i ω) q :=
      (density_nonneg hq _).lt_of_ne (fun h ↦ hl.ne' (Finset.prod_eq_zero hi h.symm))
    have h₂ : 0 < density (s.obs i ω) (center p) := by
      rw [center_density hp]
      exact density_pos _ hp
    have h := log_le_sub_one_of_pos (sqrt_pos.mpr (div_pos h₁ h₂))
    rw [log_sqrt (div_pos h₁ h₂).le,log_div h₁.ne' h₂.ne'] at h
    simp only [root,ell,ite_eq_right h₁.ne',ite_eq_right h₂.ne',div_self h₂.ne',sqrt_one]
    linarith
  unfold meanGap empiricalMean
  simp only [smul_eq_mul,← mul_sub,← Finset.sum_sub_distrib]
  rw [mul_left_comm,Finset.mul_sum]
  exact mul_le_mul_of_nonneg_left (Finset.sum_le_sum he) (by positivity)

variable [IsProbabilityMeasure P]

/-- A simultaneous positive gap in total log likelihood divided by n.
Zero products are excluded before taking any logarithms. -/
theorem confine (hp : p ∈ directDomain) (s : IIDSample P (law p)) {r : ℝ} (hr : 0 < r) :
    ∃ δ > 0, ∀ᶠ i in highProbability P, ∀ q ∈ D,
      0 < likelihood s i.1 i.2 q →
      log (likelihood s i.1 i.2 (center p)) ≤ log (likelihood s i.1 i.2 q) + i.1 * δ →
      dist q (center p) < r := by
  obtain ⟨C,_,M,J,_,_,G,hG,hout⟩ := nuisance hp s
  obtain ⟨d,hd,F,hF,hin⟩ := separation hp s M J hr
  let δ := min 1 (2*d)
  refine ⟨δ, lt_min one_pos (by positivity), ?_⟩
  have hg : ∀ᶠ i in highProbability P, i.2 ∈ G i.1 := hG
  have hf : ∀ᶠ i in highProbability P, i.2 ∈ F i.1 := hF
  filter_upwards [hg,hf,highProbability_atTop P (eventually_gt_atTop 0)]
    with i h₁ h₂ hn q hq hL h
  rw [log_mean C (baseline hp s i.1 i.2),log_mean C hL] at h
  have hg' : meanGap s (ell C) (center p) i.1 i.2 q ≤ δ := by
    unfold meanGap empiricalMean
    rw [smul_eq_mul,smul_eq_mul,← mul_sub,inv_mul_le_iff₀ (by positivity)]
    linarith
  have hloc : |(project q) 0| ≤ M ∧ |(project q) 1| ≤ J := by
    by_contra hh
    exact (hout _ _ h₁ q ⟨hq,hh⟩).not_ge (hg'.trans (min_le_left _ _))
  by_contra! hfar
  have hh := hin _ _ h₂ q ⟨box_mem hq hloc.1 hloc.2,hfar⟩
  linarith only [hh,compare hp hq C hL,hg'.trans (min_le_right _ _)]

/-- Finite slant and localization in the original location, scale,
slant and inverse degrees of freedom for every near-maximizer. -/
theorem localize (hp : p ∈ directDomain) (s : IIDSample P (law p)) {ε : ℝ} (he : 0 < ε) :
    ∃ δ > 0, ∀ᶠ i in highProbability P, ∀ q ∈ D,
      0 < likelihood s i.1 i.2 q →
      log (likelihood s i.1 i.2 (center p)) ≤ log (likelihood s i.1 i.2 q) + i.1 * δ →
      q ∈ I ∧ dist (direct q) (target p) < ε := by
  have ht : ∀ᶠ q in 𝓝 (center p), q 2 ∈ Ioo (-1 : ℝ) 1 ∧
      dist (direct q) (target p) < ε := by
    rw [← direct_center]
    exact ((PiLp.continuous_apply 2 (fun _ : Fin 4 ↦ ℝ) 2).continuousAt.tendsto.eventually
      (isOpen_Ioo.mem_nhds (center_mem hp).2.1)).and
      ((direct_cont (center_mem hp)).tendsto.eventually (Metric.ball_mem_nhds _ he))
  obtain ⟨r,hr,h⟩ := Metric.eventually_nhds_iff.mp ht
  obtain ⟨δ,hd,hc⟩ := confine hp s hr
  refine ⟨δ,hd,?_⟩
  filter_upwards [hc] with i hi q hq hL hl
  have hz := h (hi q hq hL hl)
  exact ⟨⟨hq.1,hz.1,hq.2.2⟩,hz.2⟩

end
end Asymptotics.SkewTFace
end
