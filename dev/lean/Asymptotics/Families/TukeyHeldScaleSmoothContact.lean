module

public import Asymptotics.Families.TukeyHeldScaleSelection
import all Asymptotics.Families.TukeyHeldScaleSelection
import all Asymptotics.Families.TukeyHeldJumpConfinement
import all Asymptotics.Families.TukeyHeldJumpEndpoints
import all UnivariateML.Family.LocScaleTukeyLambda

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
namespace Asymptotics.TukeyLambdaRegular
open UnivariateML.LocScaleTukeyLambda

theorem jumpWeightDenom_pos_closed {l u : ℝ} (hl : 2<l) (hu : u∈Icc (0:ℝ) 1) :
    0<jumpWeightDenom l u := by
  unfold jumpWeightDenom
  rcases hu.1.eq_or_lt with he|he
  · rw [←he,sub_zero,one_rpow]; positivity
  · exact add_pos_of_pos_of_nonneg (rpow_pos_of_pos he _) (rpow_nonneg (sub_nonneg.mpr hu.2) _)

noncomputable def jumpClampedSlope {l : ℝ} (hl : 0<l) (z : ℝ) :=
  jumpLogSlope l (clampedCDF hl z)

noncomputable def jumpClampedSlopeD (l u : ℝ) :=
  let D := jumpWeightDenom l u
  let B := jumpWeightSlope l u
  let C := (l-1)*(l-2)*(u^(l-3)+(1-u)^(l-3))
  (-C*D^2+2*D*B^2)/D^5

theorem jumpClampedSlope_deriv {l z : ℝ} (hl : 2<l) (hz : z∈Ioo (-1/l) (1/l)) :
    HasDerivAt (jumpClampedSlope (by linarith : 0<l))
      (jumpClampedSlopeD l (clampedCDF (by linarith : 0<l) z)) z := by
  let hL : 0<l := by linarith
  let u := clampedCDF hL z
  have hu := clampedCDF_interior hL hz
  have hD := jumpWeightDenom_pos (l:=l) hu
  have h := ((jumpWeightSlope_deriv (l:=l) hu).neg).div
    ((jumpWeightDenom_deriv (l:=l) hu).pow 2) (pow_ne_zero 2 hD.ne')
  have hc := h.comp z (clampedCDF_deriv (by linarith : 1<l) hz)
  convert hc using 1
  · rfl
  · unfold jumpClampedSlopeD
    have hW : weight l (clampedCDF hL z)=(jumpWeightDenom l (clampedCDF hL z))⁻¹ := by
      simp [weight,not_lt.mpr (show 1≤l by linarith),show l≠1 by linarith,jumpWeightDenom,one_div]
    rw [hW]
    dsimp [u]
    field_simp [hD.ne']
    ring

theorem jumpClampedSlope_continuous {l : ℝ} (hl : 2<l) :
    Continuous (jumpClampedSlope (by linarith : 0<l)) := by
  have hA : Continuous (jumpWeightDenom l) := by
    unfold jumpWeightDenom
    exact (Real.continuous_rpow_const (by linarith)).add
      ((Real.continuous_rpow_const (by linarith)).comp (by fun_prop))
  have hB : Continuous (jumpWeightSlope l) := by
    unfold jumpWeightSlope
    exact ((Real.continuous_rpow_const (by linarith)).sub
      ((Real.continuous_rpow_const (by linarith)).comp (by fun_prop))).const_mul _
  unfold jumpClampedSlope jumpLogSlope
  exact (hB.comp (clampedCDF_continuous _)).neg.div
    ((hA.comp (clampedCDF_continuous _)).pow 2)
    (fun z ↦ pow_ne_zero 2 (jumpWeightDenom_pos_closed hl (clampedCDF_mem _ z)).ne')

theorem jumpClampedSlopeD_continuousOn {l : ℝ} (hl : 3≤l) :
    ContinuousOn (jumpClampedSlopeD l) (Icc 0 1) := by
  have hA : Continuous (jumpWeightDenom l) := by
    unfold jumpWeightDenom
    exact (Real.continuous_rpow_const (by linarith)).add
      ((Real.continuous_rpow_const (by linarith)).comp (by fun_prop))
  have hB : Continuous (jumpWeightSlope l) := by
    unfold jumpWeightSlope
    exact ((Real.continuous_rpow_const (by linarith)).sub
      ((Real.continuous_rpow_const (by linarith)).comp (by fun_prop))).const_mul _
  have hC : Continuous (fun u : ℝ ↦ (l-1)*(l-2)*(u^(l-3)+(1-u)^(l-3))) :=
    ((Real.continuous_rpow_const (by linarith)).add
      ((Real.continuous_rpow_const (by linarith)).comp (by fun_prop))).const_mul _
  unfold jumpClampedSlopeD
  exact (((hC.neg.mul (hA.pow 2)).add ((hA.const_mul 2).mul (hB.pow 2))).continuousOn).div
    (hA.pow 5).continuousOn (fun u hu ↦ pow_ne_zero 5 (jumpWeightDenom_pos_closed (by linarith) hu).ne')

theorem jumpClampedSlope_lipschitz {l : ℝ} (hl : 3≤l) :
    ∃ C≥0,∀ x∈Icc (-1/l) (1/l),∀ y∈Icc (-1/l) (1/l),
      |jumpClampedSlope (by linarith : 0<l) x-jumpClampedSlope (by linarith : 0<l) y|≤C*|x-y| := by
  obtain ⟨C,hC⟩ := isCompact_Icc.exists_bound_of_continuousOn (jumpClampedSlopeD_continuousOn hl)
  let K := max 0 C
  refine ⟨K,le_max_left _ _,?_⟩
  intro x hx y hy
  let S := Icc (-1/l) (1/l)
  let f := jumpClampedSlope (by linarith : 0<l)
  have hcont : ContinuousOn f S := (jumpClampedSlope_continuous (by linarith : 2<l)).continuousOn
  have hd : ∀ z∈interior S,HasDerivAt f
      (jumpClampedSlopeD l (clampedCDF (by linarith : 0<l) z)) z := by
    intro z hz
    rw [show interior S=Ioo (-1/l) (1/l) by rw [interior_Icc]] at hz
    exact jumpClampedSlope_deriv (by linarith) hz
  have hD : ∀ z∈interior S,‖deriv f z‖≤K := by
    intro z hz
    rw [(hd z hz).deriv]
    exact (hC _ (clampedCDF_mem _ _)).trans (le_max_right _ _)
  have hbound (a b : ℝ) (ha : a∈S) (hb : b∈S) (hab : a<b) :
      |f b-f a|≤K*|b-a| := by
    have hsubset : Icc a b⊆S := Icc_subset_Icc ha.1 hb.2
    have hsub : Ioo a b⊆interior S := by
      rw [show interior S=Ioo (-1/l) (1/l) by rw [interior_Icc]]
      exact Ioo_subset_Ioo ha.1 hb.2
    obtain ⟨c,hc,he⟩ := exists_deriv_eq_slope f hab (hcont.mono hsubset)
      (fun z hz ↦ (hd z (hsub hz)).differentiableAt.differentiableWithinAt)
    have h := hD c (hsub hc)
    rw [he,Real.norm_eq_abs,abs_div,abs_of_pos (sub_pos.mpr hab)] at h
    rw [abs_of_pos (sub_pos.mpr hab)]
    exact (div_le_iff₀ (sub_pos.mpr hab)).mp h
  rcases lt_trichotomy y x with h|rfl|h
  · exact hbound y x hy hx h
  · simp
  · rw [abs_sub_comm (f x) (f y),abs_sub_comm x y]
    exact hbound x y hx hy h


open Threshold
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

noncomputable def jumpLocationScore {l : ℝ} (hl : 0<l) (x : ℝ) :=
  -jumpClampedSlope hl x

/-- For the smooth large-shape jump branch, a signed bulk location
score larger than the maximum shift correction forces a contact.
No convexity of the likelihood is assumed. -/
theorem heldScale_smooth_contact_of_sign {l C : ℝ} (hl : 3≤l) (hC : 0≤C)
    (hLip : ∀ x∈Icc (-1/l) (1/l),∀ y∈Icc (-1/l) (1/l),
      |jumpClampedSlope (by linarith : 0<l) x-jumpClampedSlope (by linarith : 0<l) y|≤C*|x-y|)
    (sample : IIDSample P (boundedQuantileLaw 0 1 l)) {n : ℕ} (hn : 0<n) (ω : Ω)
    (hx : ∀ i : Fin n,sample.obs i ω∈Icc (-1/l) (1/l))
    (v : ℝ) (p : Fin n→ℝ)
    (hp : (v,p)∈heldScaleGraph (fun i ↦ sample.obs i ω) l 1)
    (hm : ∀ (t : ℝ) (q : Fin n→ℝ), (t,q)∈heldScaleGraph (fun i ↦ sample.obs i ω) l 1 →
      graphLikelihood l 1 (t,q)≤graphLikelihood l 1 (v,p)) :
    let A := sampleMax sample n ω-1/l
    let B := sampleMin sample n ω+1/l
    let S := ∑ i : Fin n,jumpLocationScore (by linarith : 0<l) (sample.obs i ω)
    (C*(n:ℝ)*max |A| |B|<S → v=B) ∧
      (S< -(C*(n:ℝ)*max |A| |B|) → v=A) := by
  dsimp only
  let A := sampleMax sample n ω-1/l
  let B := sampleMin sample n ω+1/l
  let x : Fin n→ℝ := fun i ↦ sample.obs i ω
  let hL : 0<l := by linarith
  let g := jumpLocationScore hL
  let S := ∑ i,g (x i)
  have hfeas := held_scale_location_feasible_iff (by norm_num : (0:ℝ)<1) hL sample hn ω
  have hv : v∈Icc A B := (hfeas v).mp ⟨p,hp⟩
  have hAB : A≤B := hv.1.trans hv.2
  let F (t : ℝ) := ∑ i,Real.log (weight l (clampedCDF hL (x i-t)))
  have hc : Continuous F := by
    apply continuous_finsetSum _ fun i _ ↦ ?_
    have h0 : Continuous (fun t : ℝ ↦ clampedCDF hL (x i-t)) :=
      (clampedCDF_continuous hL).comp (continuous_const.sub continuous_id)
    have h := (weight_continuousOn l).comp_continuous h0 (fun t ↦ clampedCDF_mem hL _)
    exact h.log fun t ↦ ((weight_pos (clampedCDF_mem hL _)).mpr
      (Or.inl (by linarith : ¬l<1))).ne'
  have hfeas' (t : ℝ) (ht : t∈Icc A B) (i : Fin n) : x i-t∈Icc (-1/l) (1/l) := by
    have hmin := (UnivariateML.Endpoint.min_spec hn x).1 i
    have hmax := (UnivariateML.Endpoint.max_spec hn x).1 i
    rw [←sampleMin_eq_fin sample hn ω] at hmin
    rw [←sampleMax_eq_fin sample hn ω] at hmax
    change sampleMin sample n ω ≤ x i at hmin
    change x i ≤ sampleMax sample n ω at hmax
    have h1 : sampleMax sample n ω - 1/l ≤ t := ht.1
    have h2 : t ≤ sampleMin sample n ω + 1/l := ht.2
    exact ⟨by rw [neg_div]; linarith only [hmin,h2],by linarith only [hmax,h1]⟩
  have hder (t : ℝ) (ht : t∈Ioo A B) :
      HasDerivAt F (∑ i,g (x i-t)) t := by
    unfold F
    apply HasDerivAt.fun_sum
    intro i _
    have hmin := (UnivariateML.Endpoint.min_spec hn x).1 i
    have hmax := (UnivariateML.Endpoint.max_spec hn x).1 i
    rw [←sampleMin_eq_fin sample hn ω] at hmin
    rw [←sampleMax_eq_fin sample hn ω] at hmax
    change sampleMin sample n ω ≤ x i at hmin
    change x i ≤ sampleMax sample n ω at hmax
    have h1 : sampleMax sample n ω - 1/l < t := ht.1
    have h2 : t < sampleMin sample n ω + 1/l := ht.2
    have hstrict : x i-t∈Ioo (-1/l) (1/l) :=
      ⟨by rw [neg_div]; linarith only [hmin,h2],by linarith only [hmax,h1]⟩
    have h := (jump_log_deriv (by linarith : 1<l) hstrict).comp t
      ((hasDerivAt_id t).const_sub (x i))
    convert h using 1
    all_goals try rfl
    all_goals try simp [g,jumpLocationScore,jumpClampedSlope]
  have hshift (t : ℝ) (ht : t∈Icc A B) :
      |(∑ i,g (x i-t))-S|≤C*(n:ℝ)*max |A| |B| := by
    unfold S
    rw [←Finset.sum_sub_distrib]
    apply (Finset.abs_sum_le_sum_abs _ _).trans
    calc
      _ ≤ ∑ i : Fin n,C*|t| := by
        apply Finset.sum_le_sum
        intro i _
        have h := hLip (x i-t) (hfeas' t ht i) (x i) (hx i)
        rw [show x i-t-x i= -t by ring,abs_neg] at h
        change |-jumpClampedSlope hL (x i-t) - -jumpClampedSlope hL (x i)| ≤ C*|t|
        rw [neg_sub_neg,abs_sub_comm]
        exact h
      _ = C*(n:ℝ)*|t| := by simp <;> ring
      _ ≤ _ := by
        apply mul_le_mul_of_nonneg_left _ (mul_nonneg hC (Nat.cast_nonneg _))
        rw [abs_le]
        constructor
        · have h : -A ≤ max |A| |B| := by
            calc
              -A ≤ |-A| := le_abs_self _
              _ = |A| := abs_neg _
              _ ≤ _ := le_max_left _ _
          exact (neg_le_neg h).trans (by simpa using ht.1)
        · exact ht.2.trans ((le_abs_self B).trans (le_max_right _ _))
  have hlog (t : ℝ) (q : Fin n→ℝ) (hq : (t,q)∈heldScaleGraph x l 1) :
      F t=Real.log (graphLikelihood l 1 (t,q)) := by
    rw [clampLog_graph (by linarith : 1<l) x (by norm_num) q hq]
    unfold F clampLog clampedDensity
    simp
  have hpos (t : ℝ) (q : Fin n→ℝ) (hq : (t,q)∈heldScaleGraph x l 1) :
      0<graphLikelihood l 1 (t,q) := by
    unfold graphLikelihood
    exact Finset.prod_pos fun i _ ↦ div_pos ((weight_pos (hq i).1).mpr (Or.inl (by linarith : ¬l<1))) one_pos
  have hmax (t : ℝ) (ht : t∈Icc A B) : F t≤F v := by
    obtain ⟨q,hq⟩ := (hfeas t).mpr ht
    rw [hlog t q hq,hlog v p hp]
    exact Real.log_le_log (hpos t q hq) (hm t q hq)
  constructor
  · intro hS
    by_contra hn'
    have hlt : v<B := lt_of_le_of_ne hv.2 hn'
    have hmon : StrictMonoOn F (Icc A B) := by
      apply strictMonoOn_of_deriv_pos (convex_Icc _ _) hc.continuousOn
      intro t ht
      rw [interior_Icc] at ht
      rw [(hder t ht).deriv]
      have h := (abs_le.mp (hshift t (Ioo_subset_Icc_self ht))).1
      linarith
    exact (hmon hv ⟨hAB,le_rfl⟩ hlt).not_ge (hmax B ⟨hAB,le_rfl⟩)
  · intro hS
    by_contra hn'
    have hlt : A<v := lt_of_le_of_ne hv.1 (fun he ↦ hn' he.symm)
    have hmon : StrictAntiOn F (Icc A B) := by
      apply strictAntiOn_of_deriv_neg (convex_Icc _ _) hc.continuousOn
      intro t ht
      rw [interior_Icc] at ht
      rw [(hder t ht).deriv]
      have h := (abs_le.mp (hshift t (Ioo_subset_Icc_self ht))).2
      linarith
    exact (hmon ⟨le_rfl,hAB⟩ hv hlt).not_ge (hmax A ⟨le_rfl,hAB⟩)

end Asymptotics.TukeyLambdaRegular
end
