module

public import Asymptotics.Families.BhattRule
public import Asymptotics.Families.BhattNormalDecision
import Asymptotics.Threshold.Contact

set_option linter.style.header false

/-! # Global Bhattacharjee selections at normal truth

## Deviations

Both the free and zero-mean fits are included. The law is standard normal.
The closed criterion admits a measurable optimal selection almost surely
from sample size two. A positive Gaussian scale is assured only on events
whose probabilities tend to one.
-/

@[expose] public section

open Real Filter Topology ProbabilityTheory MeasureTheory
namespace Asymptotics.BhattNormalChart
open BhattClosed
open Bhatt (Param fitDomain fitDensity fitLog)
open EMGNormalSample (avg)

variable {n : ℕ} {x : Fin n → ℝ} {p q : Param} {held : Bool}

def Physical (held : Bool) (x : Fin n → ℝ) (q : Param) : Prop :=
  q ∈ fitDomain ∧ (held = true → q.2.1 = 0) ∧
  ∀ p ∈ fitDomain, (held = true → p.2.1 = 0) → criterion x p ≤ criterion x q

private theorem covered (hw : win held 0 x q) (hs : q.2.2 = 0) :
    ∀ i, |x i - q.2.1| ≤ q.1 := by
  intro i
  have h := hw.pos i
  rw [density_hard hs] at h
  by_contra hx
  simp [hx] at h

private noncomputable def score (x : Fin n → ℝ) (q : Param) :=
  avg (fun i ↦ log (density (x i) q)) + log (2*π)/2

private theorem score_soft (x : Fin n → ℝ) (hp : p ∈ fitDomain) :
    score x p = criterion x p := by simp [score,criterion,density_soft hp.2,fitLog]

private theorem soft_le (hw : win held 0 x q) (hp : p ∈ fitDomain)
    (hm : held = true → p.2.1 = 0) : criterion x p ≤ score x q := by
  rw [← score_soft x hp]
  unfold score avg
  apply add_le_add_left
  apply div_le_div_of_nonneg_right _ (by positivity)
  refine hw.log_le ⟨fit_subset hp,hm⟩ fun i ↦ ?_
  rw [density_soft hp.2]
  exact Bhatt.fitDensity_pos hp _

theorem physical (hn : 0 < n) (hw : win held 0 x q)
    (h : ∀ a m : ℝ, 0 < a → (∀ i, |x i - m| ≤ a) →
      -log (2*a) + log (2*π)/2 < NormalFaceFit.normal x 0 1) : Physical held x q := by
  have hq : q ∈ fitDomain := by
    rcases hw.1.1.2.1.eq_or_lt with hz | hs
    · have hc := covered hw hz.symm
      have hlo := soft_le hw (show (0,0,1) ∈ fitDomain from ⟨le_rfl,one_pos⟩) (fun _ ↦ rfl)
      have hi := h _ _ (width_pos hw.1.1 hz.symm) hc
      rw [normal hn one_pos,score] at hlo
      simp_rw [density_hard hz.symm,ite_eq_left (hc _),one_div,log_inv,
        EMGNormalSample.avg_const hn] at hlo
      exact (hi.not_ge hlo).elim
    exact ⟨hw.1.1.1,hs⟩
  refine ⟨hq,hw.1.2,fun p hp hm ↦ ?_⟩
  rw [← score_soft x hq]
  exact soft_le hw hp hm


open NormalFaceFit (first second best Wins Decision)
open BhattNormalDecision (values center)

private theorem positive_variance (held : Bool) (hn : 0 < n) (hx : ∃ i j, x i ≠ x j) :
    0 < second x - center held x ^ 2 := by
  obtain ⟨i,j,hij⟩ := hx
  let a := center held x
  have hp : 0 < ∑ k, (x k - a)^2 := by
    apply Finset.sum_pos' (fun _ _ ↦ sq_nonneg _)
    by_cases h : x i = a
    · exact ⟨j,Finset.mem_univ _,sq_pos_of_ne_zero
        (sub_ne_zero.mpr (fun h' ↦ hij (h.trans h'.symm)))⟩
    · exact ⟨i,Finset.mem_univ _,sq_pos_of_ne_zero (sub_ne_zero.mpr h)⟩
  have he : ∑ k, (x k - a)^2 = (n : ℝ)*(second x - a^2) := by
    simp only [sub_sq, Finset.sum_add_distrib, Finset.sum_sub_distrib, Finset.sum_const,
      Finset.card_univ, Fintype.card_fin, nsmul_eq_mul, ← Finset.sum_mul, ← Finset.mul_sum]
    cases held <;> simp only [a,center,first,second,Bool.false_eq_true,↓reduceIte] <;>
      field_simp <;> ring
  rw [he] at hp
  exact pos_of_mul_pos_right hp (by positivity)

private theorem best_le (hn : 0 < n) (hx : ∃ i j, x i ≠ x j)
    (hw : Physical held x q) : best x (center held x) ≤ criterion x q := by
  have hv := sqrt_pos.mpr (positive_variance held hn hx)
  unfold best NormalFaceFit.scale
  rw [← normal hn hv]
  exact hw.2.2 _ ⟨le_rfl,hv⟩ (fun he ↦ by simp [center,he])

/-- On the event of a strict comparison, every closed maximum with
positive Gaussian scale makes exactly the same half-width decision. -/
theorem width_iff {z : ℝ} (hn : 0 < n) (hx : ∃ i j, x i ≠ x j)
    (hw : Physical held x q)
    (hu : ∀ a m : ℝ, 0 < a → (∀ i, |x i - m| ≤ a) →
      -log (2*a) + log (2*π)/2 < NormalFaceFit.normal x 0 1)
    (hd : Decision x (center held x) (values held x) z) :
    q.1 = 0 ↔ z ≤ 0 := by
  constructor
  · intro hq
    by_contra! hz
    obtain ⟨y,hy,hgt⟩ := hd.2 hz
    have hle : y ≤ criterion x q := by
      rcases hy with ⟨p,hp,_,hc,rfl⟩ | ⟨a,m,ha,_,hc,rfl⟩
      · exact hw.2.2 _ hp hc
      · apply (hu a m ha hc).le.trans
        rw [← normal hn one_pos]
        exact hw.2.2 _ ⟨le_rfl,one_pos⟩ (fun _ ↦ rfl)
    have hv := positive_variance held hn hx
    have ha : center held x = first x ∨ (center held x = 0 ∧ q.2.1 = 0) := by
      cases held
      · exact Or.inl rfl
      · exact Or.inr ⟨rfl,hw.2.1 rfl⟩
    have hl := NormalFaceFit.loss ha (sqrt_pos.mpr hv) (sq_sqrt hv.le) hw.1.2
    have he : criterion x q = NormalFaceFit.normal x q.2.1 q.2.2 := by
      convert normal (x := x) (m := q.2.1) hn hw.1.2 using 2
      exact Prod.ext hq rfl
    rw [he] at hle
    unfold best NormalFaceFit.scale at hgt
    exact (not_lt_of_ge (sub_nonpos.mp (hl.trans
      (div_nonpos_of_nonpos_of_nonneg (by apply neg_nonpos.mpr; positivity)
        (by positivity))))) (hgt.trans_le hle)
  · intro hz
    by_contra hq
    have hy : criterion x q ∈ values held x :=
      Or.inl ⟨q,hw.1,lt_of_le_of_ne' hw.1.1 hq,hw.2.1,rfl⟩
    exact (hd.1 hz _ hy).not_ge (best_le hn hx hw)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
local notation "N" => gaussianReal 0 1
open NormalFaceFit (data)

omit [IsProbabilityMeasure P] in
private theorem inter {G H : ℕ → Set Ω}
    (hg : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0))
    (hh : Tendsto (fun n ↦ P (H n)ᶜ) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P (G n ∩ H n)ᶜ) atTop (𝓝 0) := by
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa using hg.add hh) (Eventually.of_forall fun _ ↦ bot_le)
  exact Eventually.of_forall fun n ↦ by rw [Set.compl_inter]; exact measure_union_le _ _

/-- Simultaneous control of all closed maximizers, including both possible
mean masks. The positive-width sign is reversed by the quartic score. -/
theorem all_maxima (sample : IIDSample P N) (held : Bool) :
    ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω, ω ∈ G n → let x := data sample n ω;
        ∀ q, win held 0 x q → Physical held x q ∧
          (q.1 = 0 ↔ √(n : ℝ) * BhattMatchedEight.empirical x ≤ 0) ∧
          (q.1 = 0 ↔ 0 < EMGNormalMoments.excess x held) := by
  let : NullSingletonClass N := nullSingletonClass_gaussianReal (by norm_num)
  let A (n : ℕ) := {ω | 2 ≤ n ∧ Function.Injective fun i ↦ sample.obs i ω}
  have ha : Tendsto (fun n ↦ P (A n)ᶜ) atTop (𝓝 0) := by
    apply tendsto_const_nhds.congr'
    filter_upwards [eventually_ge_atTop 2] with n hn
    exact (ae_iff.mp ((Threshold.ae_injective_obs sample).mono (fun _ h ↦ And.intro hn h))).symm
  obtain ⟨B,hb,hu⟩ := uniform_excluded sample
  let D (n : ℕ) := {ω | let x := data sample n ω;
    Decision x (center held x) (values held x) (√(n : ℝ) * BhattMatchedEight.empirical x)}
  have hd : Tendsto (fun n ↦ P (D n)ᶜ) atTop (𝓝 0) :=
    BhattNormalDecision.agreement sample held
  let E (n : ℕ) := {ω | let x := data sample n ω;
    0 < EMGNormalMoments.excess x held ↔ √(n : ℝ) * BhattMatchedEight.empirical x ≤ 0}
  have he : Tendsto (fun n ↦ P (E n)ᶜ) atTop (𝓝 0) :=
    EMGNormalMoments.quartic_sign sample held
  refine ⟨_,inter (inter ha hb) (inter hd he),?_⟩
  rintro n w ⟨⟨⟨hn,hi⟩,hb'⟩,hd',he'⟩ x q hw
  have hx : ∃ i j, x i ≠ x j := by
    refine ⟨⟨0,by omega⟩,⟨1,by omega⟩,?_⟩
    exact fun h ↦ Nat.zero_ne_one (hi h)
  have hn' : 0 < n := by omega
  have hU := hu n w hb' hn'
  have hp := physical hn' hw hU
  have hq := width_iff hn' hx hp hU hd'
  exact ⟨hp,hq,hq.trans (Iff.symm he')⟩

/-- Every measurable global fit, even one required to succeed only with
probability tending to one, has the same limiting normal selection probability. -/
theorem selected (sample : IIDSample P N) (held : Bool) (e : EstimatorSequence Ω Param)
    (h : Tendsto (fun n ↦ P {ω | ¬ win held 0 (data sample n ω) (e.estimate n ω)})
      atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {ω | (e.estimate n ω).1 = 0}) atTop (𝓝 (1 / 2)) := by
  obtain ⟨G,hG,hg⟩ := all_maxima sample held
  let H (n : ℕ) := {ω | win held 0 (data sample n ω) (e.estimate n ω)}
  have hh : Tendsto (fun n ↦ P (H n)ᶜ) atTop (𝓝 0) := h
  exact SelectionPriority.transfer (inter hG hh) (fun n ω hw ↦ (hg n ω hw.1 _ hw.2).2.1)
    (EMGNormalMoments.quartic_half sample)

/-- A measurable closed maximizer exists almost surely from sample size
two and selects the normal member with limiting probability one half. -/
theorem exists_global_normal (sample : IIDSample P N) (held : Bool) :
    ∃ e : EstimatorSequence Ω Param,
      (∀ n, 2 ≤ n → ∀ᵐ ω ∂P, win held 0 (data sample n ω) (e.estimate n ω)) ∧
      Tendsto (fun n ↦ P {ω | (e.estimate n ω).1 = 0}) atTop (𝓝 (1 / 2)) := by
  let : NullSingletonClass N := nullSingletonClass_gaussianReal (by norm_num)
  obtain ⟨e,he⟩ := exists_global_ae_of_diffuse held 0 sample
  refine ⟨e,he,selected sample held e (tendsto_const_nhds.congr' ?_)⟩
  filter_upwards [eventually_ge_atTop 2] with n hn
  exact (ae_iff.mp (he n hn)).symm

end Asymptotics.BhattNormalChart
