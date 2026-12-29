module

public import Asymptotics.Families.FKMLFractionalCover
public import Asymptotics.Families.FKMLFractionalChange
public import Asymptotics.Families.FKMLFractionalCentered
public import Asymptotics.Families.FKMLFractionalIntegrable
public import Asymptotics.Families.FKMLFractionalAbsorb
public import Asymptotics.Families.FKMLFractionalWindow
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-!
# From local FKML likelihood maxima to the joint Poisson law

The fitted score is compared with its pole term at the fitted shift.
A subquadratic moment suffices for the centered remainder at truth.

## Deviations
The per-observation comparison and stationarity are inputs.
-/

@[expose] public section
noncomputable section
open MeasureTheory ProbabilityTheory Filter Topology Set Asymptotics.Face
open Asymptotics.Edge
open Asymptotics.Endpoint

namespace Asymptotics.FKMLFractional
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {t r δ : ℝ}

def Interior (t r : ℝ) (p : ℕ → ℝ) (n : ℕ) (h : ℝ) :=
  ∀ i < n, 0 < gap t r (p i) ∧ 0 < gap t r (p i) + h

theorem pole_sign_closed (ht : t ∈ Ico (1 / 2 : ℝ) 1)
    {p : ℕ → ℝ} {n : ℕ} {h : ℝ} (hi : Interior t r p n h) :
    (∀ i < n, basePole t r (p i) ≤ poleTerm t r (p i) h) ∨
    (∀ i < n, poleTerm t r (p i) h ≤ basePole t r (p i)) := by
  have hb := (sub_pos.mpr ((one_lt_div (by linarith [ht.1] : 0 < t)).mpr ht.2)).le
  rcases le_total h 0 with hh | hh
  · left
    intro i i'
    exact mul_le_mul_of_nonneg_left (sub_le_sub
      (inv_anti₀ (hi i i').2 (by linarith)) le_rfl) hb
  · right
    intro i i'
    exact mul_le_mul_of_nonneg_left (sub_le_sub
      (inv_anti₀ (by simpa using (hi i i').1) (by linarith)) le_rfl) hb

theorem pole_sign (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    {p : ℕ → ℝ} {n : ℕ} {h : ℝ} (hi : Interior t r p n h) :
    (∀ i < n, basePole t r (p i) ≤ poleTerm t r (p i) h) ∨
    (∀ i < n, poleTerm t r (p i) h ≤ basePole t r (p i)) :=
  pole_sign_closed ⟨ht.1.le, ht.2⟩ hi

theorem score_identity (s : IIDSample P (gapLaw t r)) {n : ℕ} (hn : 0 < n)
    (w : Ω) (v : ℝ) {p : ℕ → ℝ} (hp : ∀ j, s.obs j w = gap t r (p j)) :
    score (gapLaw t r) (1 / t) (scale 1 (1 / t) n) n (fun j ↦ s.obs j w) v =
    (∑ i ∈ Finset.range n, poleTerm t r (p i) (v / (n : ℝ) ^ t)) / (n : ℝ) ^ t := by
  have hn' : (0 : ℝ) < n := by exact_mod_cast hn
  have h : (0 : ℝ) < (n : ℝ) ^ t := by positivity
  unfold score poleTerm
  rw [rate, ← Finset.mul_sum, Finset.sum_sub_distrib, Finset.sum_const,
    Finset.card_range, nsmul_eq_mul]
  simp_rw [hp, show ∀ x : ℝ, ((n : ℝ) ^ t * x + v)⁻¹ =
    (x + v / (n : ℝ) ^ t)⁻¹ / (n : ℝ) ^ t from fun x ↦ by
      rw [show (n : ℝ) ^ t * x + v = (n : ℝ) ^ t * (x + v / (n : ℝ) ^ t) by field_simp,
        mul_inv_rev, div_eq_mul_inv _ ((n : ℝ) ^ t)]; simp only [div_eq_mul_inv]]
  rw [← Finset.sum_div]
  ring

structure Fit (t r : ℝ) (p : ℕ → ℝ) (n : ℕ) (h : ℝ) where
  a : ℝ
  b : ℝ
  L : ℝ
  u : ℕ → ℝ
  ha : 0 < a
  hb : 0 < b
  hL : 0 < L
  hu : ∀ i < n, u i ∈ Ioo (0 : ℝ) 1
  hi : Interior t r p n h
  eqn : ∀ i < n, gap a b (u i) = (1 + a / b) * (gap t r (p i) + h) / L
  stationary : ∑ i ∈ Finset.range n, endpointScore a b (u i) = 0

def Controlled (t r K C η : ℝ) (G : ℝ → ℝ) (p : ℕ → ℝ) (n : ℕ) (h : ℝ) :=
  ∃ fit : Fit t r p n h, ∃ scaleFactor : ℝ, ∀ i < n, ∀ ρ : ℝ, 0 < ρ → ρ ≤ 1 →
    |endpointScore fit.a fit.b (fit.u i) * scaleFactor -
      (poleTerm t r (p i) h + smoothTerm t r (p i))| ≤
    C * ρ ^ η * |poleTerm t r (p i) h - basePole t r (p i)| +
      C * ρ ^ (η - 1) * (K * logWindow n) * G (p i)

theorem true_remainder (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1) :
    Moment t (smoothTerm t r) := by
  apply smoothTerm_moment ht hr
  simpa only [smoothTerm, basePole, poleTerm, add_zero] using
    remainder_moment ht hr (∫ x, x⁻¹ ∂gapLaw t r)

theorem bound_score (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (s : IIDSample P unitLaw) (y : IIDSample P (gapLaw t r))
    (hy : ∀ j w, y.obs j w = gap t r (s.obs j w))
    {n : ℕ} {w : Ω} {K C η v ρ : ℝ} {G : ℝ → ℝ}
    (hn : 0 < n) (hk : ((n : ℝ) ^ δ)⁻¹ ≤ 1 / 2)
    (hg : ∀ x, 0 ≤ G x) (hρ : 0 < ρ) (hρ' : ρ ≤ 1)
    (h1 : C * ρ ^ η ≤ ((n : ℝ) ^ δ)⁻¹)
    (h2 : C * ρ ^ (η - 1) * (K * logWindow n) ≤ ((n : ℝ) ^ (1 - t + δ))⁻¹)
    (hfit : Controlled t r K C η G (fun i ↦ s.obs i w) n (v / (n : ℝ) ^ t)) :
    feasible (scale 1 (1 / t) n) n (fun i ↦ y.obs i w) v ∧
    |score (gapLaw t r) (1 / t) (scale 1 (1 / t) n) n (fun i ↦ y.obs i w) v| ≤
      2 * (|scaledSum s (smoothTerm t r) t n w| +
        |scaledSum s (basePole t r) (t + δ) n w| +
        ((n : ℝ) ^ δ)⁻¹ * empiricalMean s G n w) := by
  obtain ⟨fit, scaleFactor, hf⟩ := hfit
  have hn' : (0 : ℝ) < n := by exact_mod_cast hn
  have h : (0 : ℝ) < (n : ℝ) ^ t := by positivity
  constructor
  · intro i hi
    simp only [rate, hy]
    simpa [mul_add, mul_div_cancel₀ _ h.ne'] using mul_pos h (fit.hi i hi).2
  rw [score_identity y hn w v (fun j ↦ hy j w), abs_div, abs_of_pos h]
  have hz := fit.stationary
  let E := fun i ↦ endpointScore fit.a fit.b (fit.u i) * scaleFactor
  have he : ∑ i ∈ Finset.range n, E i = 0 := by
    unfold E
    rw [← Finset.sum_mul, hz, zero_mul]
  have hh := absorb (k := ((n : ℝ) ^ δ)⁻¹) (d := ((n : ℝ) ^ (1 - t + δ))⁻¹)
    (F := fun i ↦ smoothTerm t r (s.obs i w)) (G := fun i ↦ G (s.obs i w))
    (by positivity) hk (pole_sign ht fit.hi) he (fun i hi ↦
      (hf i hi ρ hρ hρ').trans (add_le_add (mul_le_mul_of_nonneg_right h1 (abs_nonneg _))
        (mul_le_mul_of_nonneg_right h2 (hg _))))
  refine (div_le_div_of_nonneg_right hh h.le).trans_eq ?_
  unfold scaledSum empiricalMean
  rw [abs_div, abs_div, abs_of_pos h, abs_of_pos (Real.rpow_pos_of_pos hn' (t + δ)),
    smul_eq_mul, Real.rpow_add hn', Real.rpow_add hn', Real.rpow_sub hn', Real.rpow_one]
  field_simp

def LocalFits (t r : ℝ) (s : IIDSample P unitLaw) (Y : ℕ → Ω → ℝ) : Prop :=
  ∃ K C η : ℝ, 0 < K ∧ 0 < C ∧ 0 < η ∧ ∃ G : ℝ → ℝ,
    Measurable G ∧ Integrable G unitLaw ∧ (∀ x, 0 ≤ G x) ∧
    ∀ᶠ i in highProbability P, Controlled t r K C η G (fun j ↦ s.obs j i.2)
      i.1 (Y i.1 i.2 / (i.1 : ℝ) ^ t)

theorem residual [IsProbabilityMeasure P] (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    (s : IIDSample P unitLaw) (y : IIDSample P (gapLaw t r))
    (hy : ∀ j w, y.obs j w = gap t r (s.obs j w))
    {Y : ℕ → Ω → ℝ} (hY : LocalFits t r s Y) {ε : ℝ} (hε : 0 < ε) :
    ∀ᶠ i in highProbability P, Accurate y i.1 i.2 (Y i.1 i.2) ε := by
  obtain ⟨K, C, η, hK, hC, hη, G, hm, hi, hg, hf⟩ := hY
  obtain ⟨δ, hδ, hw⟩ := change_window ht.1 hη hK hC
  have hbase := (basePole_moment ht hr hδ).small s
  have hrem := (true_remainder ht hr).small s
  have hrate : Tendsto (fun n : ℕ ↦ ((n : ℝ) ^ δ)⁻¹) atTop (𝓝 0) :=
    ((tendsto_rpow_atTop hδ).comp tendsto_natCast_atTop_atTop).inv_tendsto_atTop
  have htend : Tendsto (fun i : ℕ × Ω ↦ i.1) (highProbability P) atTop :=
    fun _ ha ↦ highProbability_atTop P ha
  have hmean : Tendsto (fun i ↦ empiricalMean s G i.1 i.2) (highProbability P)
      (𝓝 (∫ x, G x ∂unitLaw)) := by
    rw [Metric.tendsto_nhds]
    intro e he
    simpa only [Real.dist_eq] using s.empiricalMean_highProbability hm hi he
  have hbound := ((hrem.abs.add hbase.abs).add ((hrate.comp htend).mul hmean)).const_mul 2
  simp only [abs_zero, zero_add, zero_mul, mul_zero] at hbound
  filter_upwards [hf, highProbability_atTop P hw, highProbability_atTop P
    (eventually_gt_atTop 0), highProbability_atTop P
    (hrate.eventually (ge_mem_nhds (show (0 : ℝ) < 1 / 2 by norm_num))),
    hbound.eventually (gt_mem_nhds hε)] with i fit hi hn hk he
  obtain ⟨ρ, hρ, hρ', h1, h2⟩ := hi
  have h := bound_score ht s y hy hn hk hg hρ hρ' h1 h2 fit
  exact ⟨h.1, h.2.trans_lt he⟩

def orientedLeft (s : IIDSample P unitLaw) : IIDSample P unitLaw where
  obs i w := inside (s.obs i w)
  independent := s.independent.comp (fun _ ↦ inside) (fun _ ↦ measurable_inside)
  law i := inside_law.comp (s.law i)

def orientedRight (s : IIDSample P unitLaw) : IIDSample P unitLaw where
  obs i w := 1 - inside (s.obs i w)
  independent := s.independent.comp (fun _ p ↦ 1 - inside p)
    (fun _ ↦ measurable_const.sub measurable_inside)
  law i := reflected_inside_law.comp (s.law i)

theorem fitted_pair [IsProbabilityMeasure P] (s : IIDSample P unitLaw)
    (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    (Y : ℕ → Ω → ℝ × ℝ) (hm : ∀ n, AEMeasurable (Y n) P)
    (hl : LocalFits t r (orientedLeft s) (fun n w ↦ (Y n w).1))
    (hu : LocalFits r t (orientedRight s) (fun n w ↦ (Y n w).2)) :
    let := poissonLaw_probability (1 / t)
    let := poissonLaw_probability (1 / r)
    let := (Measure.isProbabilityMeasure_map_iff
      (measurable_poissonRoot (1 / t)).aemeasurable).mpr
        (inferInstance : IsProbabilityMeasure (poissonLaw (1 / t)))
    let := (Measure.isProbabilityMeasure_map_iff
      (measurable_poissonRoot (1 / r)).aemeasurable).mpr
        (inferInstance : IsProbabilityMeasure (poissonLaw (1 / r)))
    TendstoInDistribution Y atTop id (fun _ ↦ P)
      (((poissonLaw (1 / t)).map (poissonRoot (1 / t))).prod
        ((poissonLaw (1 / r)).map (poissonRoot (1 / r)))) := by
  apply approximate_pair s ht hr Y hm
  intro ε hε
  have l := residual ht hr (orientedLeft s) (leftGaps s t r) (fun _ _ ↦ rfl) hl hε
  have u := residual hr ht (orientedRight s) (rightGaps s t r) (fun _ _ ↦ rfl) hu hε
  simpa only [Measure.real, Function.comp_def, ENNReal.toReal_zero] using
    (ENNReal.tendsto_toReal ENNReal.zero_ne_top).comp (highProbability_iff.mp (l.and u))

end Asymptotics.FKMLFractional
