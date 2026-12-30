module

public import Asymptotics.Families.FKMLContactClearanceConstant
import all Asymptotics.Families.FKMLContactLeftScore
import all Asymptotics.Families.FKMLRegularScale
import all Asymptotics.Families.FKMLRegularLikelihood
import all Asymptotics.Families.FKMLRegularGlobal
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Spatial scores at a slack FKML maximum

Move the location if possible and otherwise decrease log scale. The
minimum then contributes its contact pole with a weight tending to
one. A reciprocal bound controls all other contact poles, including
when the quantile is unbounded at the opposite endpoint.

## Deviations
Left contact in canonical units, with interior observed probabilities
at the fitted chart. At least one physical coordinate must be free.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold Asymptotics.Endpoint
namespace Asymptotics.FKMLContact

namespace Clearance

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {t : ℝ} {f : Free} {Q : ℕ → Ω → Chart}

def multiplier (loc : Bool) (a b u : ℝ) := if loc then 1 else -quantile a b u

def smooth (loc : Bool) (a b u : ℝ) :=
  (if loc then 0 else 1) + multiplier loc a b u * contribution b a (1-u)

def pole (loc : Bool) (a b u : ℝ) :=
  multiplier loc a b u * contribution a b u

private def direction (loc : Bool) : ScoreSpace :=
  if loc then WithLp.toLp 2 ![1,0,0,0] else WithLp.toLp 2 ![0,-1,0,0]

variable {q : Chart} {n : ℕ} {w : Ω}

private theorem move_mem (hq : q ∈ holds t f) (hu : f.loc = true ∨ f.scale = true)
    (x : ℝ) : move q (x • direction f.loc) ∈ holds t f := by
  cases hl : f.loc
  · have hs := hu.resolve_left (by simp [hl])
    rw [show move q (x • direction false) = ((q.1.1,q.1.2*exp (-x)),q.2) by
      simp [move,direction]]
    exact ⟨⟨mul_pos hq.1.1 (exp_pos _),hq.1.2⟩,hq.2.1,by simp [hs],hq.2.2.2⟩
  rw [show move q (x • direction true) = ((q.1.1+q.1.2*x,q.1.2),q.2) by
    simp [move,direction]]
  exact ⟨⟨hq.1.1,hq.1.2⟩,by simp [hl],hq.2.2⟩

private theorem spatial_log (l : Bool) {u : ℝ} (hq : q ∈ domain) (hp : u ∈ Ioo (0 : ℝ) 1) :
    (∀ᶠ x : ℝ in 𝓝 0, 0 < density (physical q u) (move q (x • direction l))) ∧
    HasDerivAt (fun x : ℝ ↦ logAt q u (x • direction l))
      (smooth l q.2.1 q.2.2 u - pole l q.2.1 q.2.2 u) 0 := by
  obtain ⟨_,_,_,he⟩ := local_formula hq.1 hp
  have ht : Tendsto (fun x : ℝ ↦ x • direction l) (𝓝 0) (𝓝 0) := by
    simpa using (show Continuous (fun x : ℝ ↦ x • direction l) by fun_prop).tendsto 0
  refine ⟨(ht.eventually he).mono (fun _ hh ↦ hh.2.1),?_⟩
  have hh := logAt_deriv hq.1 hp (direction l)
  convert hh using 1
  cases l <;> simp [vector_inner,fullScore,projection,direction,smooth,pole,multiplier,
    locationScore,scaleScore]
  ring

omit [IsProbabilityMeasure P] in
theorem spatial_stationary (hq : q ∈ holds t f)
    (hmax : IsMaxOn (logTotal s t n w) (holds t f) q)
    (hf : f.loc = true ∨ f.scale = true) {u : ℕ → ℝ}
    (hu : ∀ j < n, u j ∈ Ioo (0 : ℝ) 1 ∧ physical q (u j) = (leftGaps s 1 t).obs j w) :
    ∑ j ∈ Finset.range n, (smooth f.loc q.2.1 q.2.2 (u j) - pole f.loc q.2.1 q.2.2 (u j)) = 0 := by
  let g := leftGaps s 1 t
  have hd (j) (hj : j ∈ Finset.range n) :=
    spatial_log f.loc hq.1 (hu j (Finset.mem_range.mp hj)).1
  have he : ∀ᶠ x : ℝ in 𝓝 0, ∀ j < n, 0 < density (g.obs j w) (move q (x • direction f.loc)) := by
    filter_upwards [(eventually_all_finset (Finset.range n)).mpr fun j hj ↦ (hd j hj).1]
      with x hx j hj
    rw [← (hu j hj).2]
    exact hx j (Finset.mem_range.mpr hj)
  have htotal (x : ℝ) (hx : ∀ j < n, 0 < density (g.obs j w) (move q (x • direction f.loc))) :
      logTotal s t n w (move q (x • direction f.loc)) =
        ((∑ j ∈ Finset.range n, logAt q (u j) (x • direction f.loc) : ℝ) : EReal) := by
    rw [logTotal,total_real _ _ _ _ hx]
    congr 1
    refine Finset.sum_congr rfl fun j hj ↦ ?_
    rw [logAt,(hu j (Finset.mem_range.mp hj)).2]
  have hz := htotal 0 he.self_of_nhds
  rw [zero_smul,move_zero] at hz
  have hlocal : IsLocalMax (fun x : ℝ ↦ ∑ j ∈ Finset.range n, logAt q (u j) (x • direction f.loc)) 0 := by
    filter_upwards [he] with x hx
    have hm' := move_mem hq hf x
    have h := isMaxOn_iff.mp hmax _ hm'
    rw [htotal x hx,hz,EReal.coe_le_coe_iff] at h
    simpa only [zero_smul] using h
  exact hlocal.hasDerivAt_eq_zero (HasDerivAt.fun_sum (u:=Finset.range n) fun j hj ↦ (hd j hj).2)

private theorem multiplier_bound (loc : Bool) {a b p : ℝ} (ha : a ∈ Icc (1 / 2 : ℝ) 1)
    (hb : b ≤ 1) (hp : p ∈ Ioo (0 : ℝ) 1) :
    |multiplier loc a b p| ≤ 2*productFactor a b p := by
  have hp₀ := hp.1
  have ha₀ : 0 < a := by linarith [ha.1]
  have h₁ : 0 < tilt b p := rpow_pos_of_pos (sub_pos.mpr hp.2) _
  have h₂ : 0 ≤ tilt b p * p^(1-a) := by positivity
  have hl : tail a p ∈ Icc (0:ℝ) 2 := by
    refine ⟨(tail_mvt _ hp ha.2).1,?_⟩
    rw [tail,ite_eq_right ha₀.ne',div_le_iff₀ ha₀]
    linarith [ha.1,rpow_pos_of_pos hp₀ a]
  have hr := contact_tail_bounds hb hp
  have hu : p ≤ p^(1-a) :=
    (rpow_one p).symm.trans_le
      (rpow_le_rpow_of_exponent_ge hp₀ hp.2.le (by linarith : 1-a ≤ 1))
  have hj := ((div_le_iff₀ hp₀).mp hr.2).trans (mul_le_mul_of_nonneg_left hu h₁.le)
  have hh := (le_div_iff₀ hp₀).mp hr.1
  unfold multiplier productFactor
  split
  · rw [abs_one]
    linarith
  rw [abs_neg,quantile,abs_le]
  constructor <;> linarith [hl.1,hl.2]

theorem pole_bound (loc : Bool) (hq : q ∈ domain) (hs : q.1.2 ≤ 2) (ha : 1/2 ≤ q.2.1)
    {p : ℝ} (hp : p ∈ Ioo (0 : ℝ) 1) :
    |pole loc q.2.1 q.2.2 p| ≤
      24*(1-q.2.1)*(1+(physical q p - edge q)⁻¹) := by
  obtain ⟨_,hi⟩ := left_distance hq hs ha hp
  have hm := multiplier_bound loc ⟨ha,hq.2.1.2⟩ hq.2.2.2 hp
  have hp₀ := hp.1
  have hd := sub_nonneg.mpr hq.2.1.2
  let F := productFactor q.2.1 q.2.2 p
  have hF : 1 ≤ F := by
    have ht₀ : 0 < tilt q.2.2 p := rpow_pos_of_pos (sub_pos.mpr hp.2) _
    exact le_add_of_nonneg_right (by positivity)
  have hF₀ : 0 < F := by linarith
  rw [pole,abs_mul,pole_identity hp]
  change _ * |(1-q.2.1)/(p^q.2.1*F^2)| ≤ _
  rw [abs_of_nonneg (by positivity : 0 ≤ (1-q.2.1)/(p^q.2.1*F^2))]
  calc
    _ ≤ (2*F) * ((1-q.2.1)/(p^q.2.1*F^2)) := mul_le_mul_of_nonneg_right hm (by positivity)
    _ ≤ 2*(1-q.2.1)*p^(-q.2.1) := by
      rw [rpow_neg hp₀.le]
      field_simp
      nlinarith
    _ ≤ _ := by
      unfold edge
      linarith only [mul_le_mul_of_nonneg_left hi hd]

omit [IsProbabilityMeasure P] in
theorem balance (hq : q ∈ holds t f) (hs : q.1.2 ≤ 2) (ha : 1/2 ≤ q.2.1)
    (hmax : IsMaxOn (logTotal s t n w) (holds t f) q)
    (hf : f.loc = true ∨ f.scale = true) {v : ℕ → ℝ}
    (hv : ∀ k < n, v k ∈ Ioo (0 : ℝ) 1 ∧ physical q (v k) = (leftGaps s 1 t).obs k w)
    {j : ℕ} (hj : Separated s n w t j) :
    |(∑ k ∈ Finset.range n, smooth f.loc q.2.1 q.2.2 (v k)) / (n:ℝ) -
        pole f.loc q.2.1 q.2.2 (v j) / n| ≤ 24*(1-q.2.1)*(1+(n:ℝ)^(2/5:ℝ)) := by
  let y := fun k ↦ (leftGaps s 1 t).obs k w
  let S := (Finset.range n).erase j
  obtain ⟨hj,_,hsep,hsum⟩ := hj
  have hn : 0 < (n:ℝ) := Nat.cast_pos.mpr (by omega)
  have he : edge q ≤ y j := by
    have h₀ := (left_score_lower hq.1 hs ha (hv j hj).1).1
    rw [(hv j hj).2] at h₀
    exact (sub_pos.mp h₀).le
  have hh := spatial_stationary s hq hmax hf hv
  rw [Finset.sum_sub_distrib, sub_eq_zero] at hh
  rw [hh,← sub_div,← Finset.sum_erase_eq_sub (Finset.mem_range.mpr hj),abs_div,abs_of_pos hn,
    div_le_iff₀ hn]
  apply (Finset.abs_sum_le_sum_abs _ _).trans
  have hδ : 0 ≤ 24*(1-q.2.1) := by linarith [hq.1.2.1.2]
  calc
    _ ≤ ∑ k ∈ S, 24*(1-q.2.1)*(1+(y k-y j)⁻¹) := by
      apply Finset.sum_le_sum
      intro k hk
      have hu := hv k (Finset.mem_range.mp (Finset.mem_of_mem_erase hk))
      refine (pole_bound _ hq.1 hs ha hu.1).trans ?_
      rw [hu.2]
      exact mul_le_mul_of_nonneg_left (add_le_add_right
        (inv_anti₀ (sub_pos.mpr (hsep k hk).1) (sub_le_sub_left he (y k))) _) hδ
    _ ≤ _ := by
      rw [← Finset.mul_sum,Finset.sum_add_distrib,Finset.sum_const,nsmul_eq_mul,mul_one,
        mul_assoc (24*(1-q.2.1))]
      apply mul_le_mul_of_nonneg_left _ hδ
      have hcard : (S.card:ℝ) ≤ n := by
        exact_mod_cast (Finset.card_le_card (Finset.erase_subset _ _)).trans_eq (Finset.card_range n)
      exact (add_le_add hcard hsum).trans_eq (by ring)

end Clearance
end Asymptotics.FKMLContact
