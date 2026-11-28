module

public import UnivariateML.Family.TLHeldLocation
public import UnivariateML.Generic.TL3CriticalBox

import Mathlib.Tactic

set_option linter.style.header false

/-! # Divergent collapse at held Tukey lambda shape

## Deviations

At fixed negative shape the centered path supplies the critical height.
The upper envelope allows joint drift in location, and a strict collar
localizes every finite comparison at the critical height to a rectangle.
-/

@[expose] public section

open Set Filter Real
open scoped Topology

namespace UnivariateML.TL3HeldLambda

open LocScaleTukeyLambda TLHeldScale TLCollapse

/-- A negative exponent at any observed location, or constant data at
nonnegative held shape, precludes a maximum by observed-value collapse. -/
private theorem held_lambda_divergent_collapse {n : ℕ} (x : Fin n → ℝ) (i : Fin n) (l : ℝ)
    (h : (l < 0 ∧ ((n : ℝ)-TLCollapse.multiplicity x (x i))/(-l)-TLCollapse.multiplicity x (x i) < 0) ∨
      (0 ≤ l ∧ ∀ j, x j = x i)) :
    ∀ B : ℝ, ∀ δ > 0, ∃ s ∈ Ioo (0 : ℝ) δ, ∃ p : Fin n → ℝ,
      (x i,p) ∈ graph x l s ∧ B < graphLikelihood l s (x i,p) := by
  rcases h with ⟨hl,he⟩ | ⟨hl,hx⟩
  · simpa only [neg_neg] using
      negative_exponent_unbounded x (x i) (neg_pos.mpr hl) he
  · have H := (TLHeldLocation.held_shape_location_failure x (x i) l (Nat.zero_le i.val |>.trans_lt i.isLt)).2
    rw [ite_eq_right (not_lt.mpr hl)] at H
    exact H.2 hx

private theorem fixed_negative_bounds {a s y p : ℝ} (ha : 0 < a) (hs : 0 < s)
    (hp : p ∈ Ioo (0 : ℝ) 1) (hq : Q (-a) p = y/s) :
    0 ≤ weight (-a) p / s ∧ weight (-a) p / s ≤ 1/s ∧
      (y ≠ 0 → weight (-a) p / s ≤ (1/(a*|y|)^((a+1)/a))*s^(1/a : ℝ)) := by
  have hq' : 0 < 1-p := sub_pos.mpr hp.2
  let u := p^(1+a)
  let v := (1-p)^(1+a)
  have hu : 0 < u := rpow_pos_of_pos hp.1 _
  have hv : 0 < v := rpow_pos_of_pos hq' _
  have hu' : u ≤ 1 := rpow_le_one hp.1.le hp.2.le (by positivity)
  have hw : weight (-a) p = u*v/(u+v) := by
    rw [weight,if_pos (by linarith : -a < 1), sub_neg_eq_add]
  have hw' : weight (-a) p ≤ 1 := by
    rw [hw]
    apply (div_le_iff₀ (add_pos hu hv)).mpr
    nlinarith [mul_le_mul_of_nonneg_right hu' hv.le]
  refine ⟨by rw [hw]; positivity,div_le_div_of_nonneg_right hw' hs.le,?_⟩
  intro hy
  choose q hmem he using fun t : ℝ ↦
    nonpositive_quantile_surjective (neg_nonpos.mpr ha.le) (y/t)
  let r : ℝ → ℝ := fun t ↦ if t = s then p else q t
  have hr (t : ℝ) (_ : 0 < t) : r t ∈ Ioo 0 1 ∧ Q (-a) (r t) = y/t := by
    by_cases ht : t = s
    · subst t
      simpa only [r, ite_true] using And.intro hp hq
    · simpa only [r, if_neg ht] using And.intro (hmem t) (he t)
  have H := (negative_tail_normalized ha hy r hr).1 s hs
  simp only [r, ite_true] at H
  have H' := (div_lt_iff₀ (rpow_pos_of_pos hs _)).mp H
  apply ((div_lt_iff₀ hs).mpr ?_).le
  have Hpow : s^((a+1)/a) = s^(1/a : ℝ)*s := by
    rw [show (a+1)/a = 1/a+1 by field_simp; ring, rpow_add hs, rpow_one]
  rw [Hpow] at H'
  simpa only [mul_assoc] using H'

/-- At a strictly positive collapse exponent the joint envelope is zero
even when location drifts toward the candidate atom. The point need
not be observed, so the statement also handles zero counts. -/
private theorem held_negative_vanishes_at {n : ℕ} (x : Fin n → ℝ) (t : ℝ) {a : ℝ}
    (ha : 0 < a) (he : 0 < ((n : ℝ)-TLCollapse.multiplicity x t)/a-TLCollapse.multiplicity x t) :
    ∀ c > 0, ∃ δ > 0, ∀ s ∈ Ioo (0 : ℝ) δ, ∀ m, |m-t| < δ →
      ∀ p : Fin n → ℝ, (m,p) ∈ graph x (-a) s → graphLikelihood (-a) s (m,p) < c := by
  classical
  let S := Finset.univ.filter (fun j : Fin n ↦ x j = t)
  let T := Finset.univ.filter (fun j : Fin n ↦ x j ≠ t)
  obtain ⟨d,hd,hsmall⟩ : ∃ d > (0 : ℝ), ∀ j ∈ T, d ≤ |x j-t| / 2 := by
    by_cases hT : T.Nonempty
    · obtain ⟨j,hj,hmin⟩ := T.exists_min_image (fun j ↦ |x j-t|/2) hT
      exact ⟨|x j-t|/2, half_pos (abs_pos.mpr (sub_ne_zero.mpr
        (Finset.mem_filter.mp hj).2)),hmin⟩
    · refine ⟨1,zero_lt_one,fun j hj ↦ ?_⟩
      exact (hT ⟨j,hj⟩).elim
  let C := 1/(a*d)^((a+1)/a)
  let e := ((n : ℝ)-TLCollapse.multiplicity x t)/a-TLCollapse.multiplicity x t
  have hsizes : S.card + T.card = n := by
    exact Finset.card_filter_add_card_filter_not (s := Finset.univ) (p := fun j ↦ x j = t)
      |>.trans (by simp)
  have hcE : (T.card : ℝ)/a-(S.card : ℝ) = e := by
    have h : (S.card : ℝ) + T.card = n := by exact_mod_cast hsizes
    have hS : S.card = TLCollapse.multiplicity x t := rfl
    dsimp [e]
    rw [← hS,show (n : ℝ) - S.card = T.card by linarith]
  have hlim : Tendsto (fun s : ℝ ↦ C^T.card * s^e) (𝓝[>] 0) (𝓝 0) := by
    simpa only [zero_rpow he.ne',mul_zero] using
      (((continuous_rpow_const he.le).continuousAt (x := (0 : ℝ))).tendsto.mono_left
        nhdsWithin_le_nhds).const_mul (C^T.card)
  intro c hc
  obtain ⟨ε,hε,hlt⟩ := mem_nhdsGT_iff_exists_Ioo_subset.mp (hlim (Iio_mem_nhds hc))
  refine ⟨min d ε,lt_min hd hε,fun s hs m hm p hp ↦ ?_⟩
  rw [graph,if_pos (neg_nonpos.mpr ha.le)] at hp
  have hspos := hs.1
  have hb (j : Fin n) := fixed_negative_bounds ha hs.1 (hp j).1 (y := x j-m) (by
    apply (eq_div_iff hs.1.ne').mpr
    have hh := (hp j).2
    change m+s*Q (-a) (p j)=x j at hh
    rw [mul_comm]
    linarith)
  have hbound (j : Fin n) (hj : j ∈ T) : weight (-a) (p j)/s ≤ C*s^(1/a : ℝ) := by
    have htri : |x j-t| ≤ |x j-m|+|m-t| := by
      convert abs_add_le (x j-m) (m-t) using 2
      ring
    have hm' := hm.trans_le (min_le_left d ε)
    have hdist : d ≤ |x j-m| := by linarith [hsmall j hj]
    have hneq : x j-m ≠ 0 := abs_pos.mp (hd.trans_le hdist)
    refine ((hb j).2.2 hneq).trans ?_
    apply mul_le_mul_of_nonneg_right _ (rpow_nonneg hs.1.le _)
    exact one_div_le_one_div_of_le (by positivity)
      (rpow_le_rpow (by positivity) (mul_le_mul_of_nonneg_left hdist ha.le) (by positivity))
  have hS : (∏ j ∈ S, weight (-a) (p j)/s) ≤ (1/s)^S.card := by
    rw [← Finset.prod_const]
    exact Finset.prod_le_prod₀ (fun j _ ↦ (hb j).1) (fun j _ ↦ (hb j).2.1)
  have hT : (∏ j ∈ T, weight (-a) (p j)/s) ≤ (C*s^(1/a : ℝ))^T.card := by
    rw [← Finset.prod_const]
    exact Finset.prod_le_prod₀ (fun j _ ↦ (hb j).1) hbound
  calc
    graphLikelihood (-a) s (m,p) =
        (∏ j ∈ S, weight (-a) (p j)/s)*(∏ j ∈ T, weight (-a) (p j)/s) :=
      (Finset.prod_filter_mul_prod_filter_not _ _ _).symm
    _ ≤ (1/s)^S.card * (C*s^(1/a : ℝ))^T.card :=
      mul_le_mul hS hT (Finset.prod_nonneg fun j _ ↦ (hb j).1) (by positivity)
    _ = C^T.card*s^e := by
      rw [← hcE, rpow_sub hs.1, rpow_natCast, div_pow, one_pow, mul_pow,
        ← rpow_mul_natCast hs.1.le]
      ring_nf
    _ < c := hlt ⟨hs.1,hs.2.trans_le (min_le_right d ε)⟩

private theorem positive_support_bound {n : ℕ} {x : Fin n → ℝ} {l s m : ℝ}
    (hl : 0 < l) (hs : 0 < s) {p : Fin n → ℝ} (hp : (m,p) ∈ heldScaleGraph x l s)
    (j : Fin n) : |x j-m| ≤ s/l := by
  have h := (hp j).1
  have h₁ := rpow_le_one h.1 h.2 hl.le
  have h₂ := rpow_le_one (sub_nonneg.mpr h.2) (by linarith [h.1]) hl.le
  have he := (hp j).2
  change m+s*((p j ^ l-(1-p j)^l)/l) = x j at he
  have he' : x j-m = (s/l)*(p j ^ l-(1-p j)^l) := by rw [← he]; ring
  rw [he',abs_mul,abs_of_pos (div_pos hs hl)]
  have h₃ : |p j ^ l-(1-p j)^l| ≤ 1 := abs_le.mpr ⟨by
    linarith [rpow_nonneg h.1 l],by linarith [rpow_nonneg (sub_nonneg.mpr h.2) l]⟩
  simpa using mul_le_mul_of_nonneg_left h₃ (div_pos hs hl).le

set_option maxHeartbeats 400000 in
/-- With strictly positive shape held, any nonconstant sample has a positive
location-scale maximum. Constant samples diverge at their common value. -/
private theorem held_positive_lambda_criterion {n : ℕ} (x : Fin n → ℝ) (i : Fin n)
    {l : ℝ} (hl : 0 < l) :
    (∃ s > 0, ∃ m : ℝ, ∃ p : Fin n → ℝ, (m,p) ∈ heldScaleGraph x l s ∧
      0 < graphLikelihood l s (m,p) ∧
      ∀ t > 0, ∀ q ∈ heldScaleGraph x l t,
        graphLikelihood l t q ≤ graphLikelihood l s (m,p)) ↔ ∃ j, x j ≠ x i := by
  constructor
  · rintro ⟨s,hs,m,p,hp,hpos,hmax⟩
    by_contra! hx
    obtain ⟨t,ht,q,hq,hgt⟩ :=
      held_lambda_divergent_collapse x i l (.inr ⟨hl.le,hx⟩)
        (graphLikelihood l s (m,p)) 1 zero_lt_one
    rw [graph,if_neg hl.not_ge] at hq
    exact hgt.not_ge (hmax t ht.1 (x i,q) hq)
  · rintro ⟨j,hj⟩
    let d := l*|x j-x i|/2
    have hd : 0 < d := half_pos (mul_pos hl (abs_pos.mpr (sub_ne_zero.mpr hj)))
    have hfloor {s m : ℝ} {p : Fin n → ℝ} (hs : 0 < s)
        (hp : (m,p) ∈ heldScaleGraph x l s) : d ≤ s := by
      have htri : |x j-x i| ≤ |x j-m|+|x i-m| := by
        rw [abs_sub_comm (x i) m]
        convert abs_add_le (x j-m) (m-x i) using 2
        ring
      have H := htri.trans (add_le_add (positive_support_bound hl hs hp j)
        (positive_support_bound hl hs hp i))
      dsimp [d]
      have h := mul_le_mul_of_nonneg_left H hl.le
      rw [mul_add,show l*(s/l)=s by field_simp] at h
      linarith
    let R := (∑ k, |x k-x i|)+1
    have hR : 0 < R := by dsimp [R]; positivity
    let s₀ := l*R
    have hs₀ : 0 < s₀ := mul_pos hl hR
    have hsrange : s₀/l = R := by dsimp [s₀]; field_simp [hl.ne']
    have hxrange : ∀ k, |x k-x i| < s₀/l := by
      intro k
      rw [hsrange]
      have hh := Finset.single_le_sum (f := fun a ↦ |x a-x i|)
        (fun a _ ↦ abs_nonneg _) (Finset.mem_univ k)
      dsimp [R]
      linarith
    obtain ⟨p₀,hp₀,hwitness⟩ :
        ∃ p, (x i,p) ∈ heldScaleGraph x l s₀ ∧ 0 < graphLikelihood l s₀ (x i,p) := by
      obtain ⟨p,hp,_⟩ := (held_positive_shape_scale_location_graph x hl hs₀ (x i)).mpr
        (fun k ↦ (hxrange k).le)
      refine ⟨p,hp,Finset.prod_pos fun k _ ↦ div_pos ?_ hs₀⟩
      have hk := (hp k).1
      have e := (hp k).2
      have hpi : p k ∈ Ioo (0 : ℝ) 1 := by
        refine ⟨hk.1.lt_of_ne ?_,hk.2.lt_of_ne ?_⟩
        · intro he
          have hz : p k = 0 := he.symm
          have hq : quantile l (p k) = -(1/l) := by
            simp [hz,quantile,zero_rpow hl.ne',neg_div]
          change x i+s₀*quantile l (p k)=x k at e
          rw [hq] at e
          have hd' : x k-x i = -(s₀/l) := by
            rw [← e]
            ring
          exact (hxrange k).not_ge (by rw [hd',abs_neg,abs_of_pos (div_pos hs₀ hl)])
        · intro he
          change p k = 1 at he
          have hq : quantile l (p k) = 1/l := by simp [he,quantile,zero_rpow hl.ne']
          change x i+s₀*quantile l (p k)=x k at e
          rw [hq] at e
          have hd' : x k-x i = s₀/l := by
            rw [← e]
            ring
          exact (hxrange k).not_ge (by rw [hd',abs_of_pos (div_pos hs₀ hl)])
      have hp₁ := hpi.1
      have hp₂ := sub_pos.mpr hpi.2
      unfold weight
      split_ifs <;> positivity
    let V (p : Fin n → ℝ) := ∏ k, weight l (p k)
    let P : Set (Fin n → ℝ) := Set.pi univ (fun _ ↦ Icc 0 1)
    have hP : IsCompact P := isCompact_univ_pi fun _ ↦ isCompact_Icc
    have hV : ContinuousOn V P := by
      unfold V
      apply continuousOn_finsetProd
      intro k _
      exact (weight_continuousOn l).comp (continuous_apply k).continuousOn
        (fun _ hp ↦ hp k (mem_univ k))
    obtain ⟨C,hC⟩ := (hP.image_of_continuousOn hV).bddAbove
    have hbnd {s m : ℝ} (hs : 0 < s) {p : Fin n → ℝ}
        (hp : (m,p) ∈ heldScaleGraph x l s) : graphLikelihood l s (m,p) ≤ C*(s⁻¹)^n := by
      have hp' : p ∈ P := fun k _ ↦ (hp k).1
      calc
        graphLikelihood l s (m,p) = V p*(s⁻¹)^n := by
          simp [graphLikelihood,V,div_eq_mul_inv,Finset.prod_mul_distrib]
        _ ≤ _ := mul_le_mul_of_nonneg_right (hC (mem_image_of_mem V hp')) (by positivity)
    have hn : n ≠ 0 := (Nat.zero_le i.val |>.trans_lt i.isLt).ne'
    have ht : Tendsto (fun s : ℝ ↦ C*(s⁻¹)^n) atTop (𝓝 0) := by
      simpa only [zero_pow hn,mul_zero] using
        ((tendsto_inv_atTop_zero (𝕜 := ℝ)).pow n).const_mul C
    obtain ⟨S,hS⟩ := eventually_atTop.mp (ht.eventually (Iio_mem_nhds hwitness))
    let U := max S s₀
    let K : Set (ℝ × ℝ × (Fin n → ℝ)) :=
      (Icc d U ×ˢ Icc (x i-U/l) (x i+U/l) ×ˢ P) ∩
        {q | ∀ k, q.2.1+q.1*quantile l (q.2.2 k) = x k}
    have hK : IsCompact K := by
      apply (isCompact_Icc.prod (isCompact_Icc.prod hP)).inter_right
      rw [show {q : ℝ × ℝ × (Fin n → ℝ) | ∀ k, q.2.1+q.1*quantile l (q.2.2 k)=x k}
        = ⋂ k, {q | q.2.1+q.1*quantile l (q.2.2 k)=x k} by ext; simp]
      apply isClosed_iInter
      intro k
      have hquant : Continuous (quantile l) := by
        unfold quantile
        exact ((continuous_rpow_const hl.le).sub
          ((continuous_rpow_const hl.le).comp (continuous_const.sub continuous_id))).div_const _
      exact isClosed_eq (continuous_fst.comp continuous_snd |>.add
        (continuous_fst.mul (hquant.comp ((continuous_apply k).comp
          (continuous_snd.comp continuous_snd))))) continuous_const
    have hmem {s m : ℝ} {p : Fin n → ℝ} (hs : 0 < s) (hU : s ≤ U)
        (hp : (m,p) ∈ heldScaleGraph x l s) : (s,m,p) ∈ K := by
      have hloc := (positive_support_bound hl hs hp i).trans (div_le_div_of_nonneg_right hU hl.le)
      obtain ⟨hlo,hhi⟩ := abs_le.mp hloc
      exact ⟨⟨⟨hfloor hs hp,hU⟩,⟨by linarith,by linarith⟩,fun k _ ↦ (hp k).1⟩,
        fun k ↦ (hp k).2⟩
    have hfeas {q : ℝ × ℝ × (Fin n → ℝ)} (hq : q ∈ K) :
        0 < q.1 ∧ q.2 ∈ heldScaleGraph x l q.1 :=
      ⟨hd.trans_le hq.1.1.1,fun k ↦ ⟨hq.1.2.2 k (mem_univ k), hq.2 k⟩⟩
    let f (q : ℝ × ℝ × (Fin n → ℝ)) := graphLikelihood l q.1 q.2
    have hf : ContinuousOn f K := by
      unfold f graphLikelihood
      apply continuousOn_finsetProd
      intro k _
      apply ContinuousOn.div _ continuous_fst.continuousOn
        (fun q hq ↦ (hfeas hq).1.ne')
      exact (weight_continuousOn l).comp
        ((continuous_apply k).comp (continuous_snd.comp continuous_snd)).continuousOn
        (fun q hq ↦ ((hfeas hq).2 k).1)
    have hm₀ : (s₀,x i,p₀) ∈ K := hmem hs₀ (le_max_right S s₀) hp₀
    obtain ⟨q,hq,hmax⟩ := hK.exists_isMaxOn ⟨_,hm₀⟩ hf
    have H : f (s₀,x i,p₀) ≤ f q := hmax hm₀
    have hpos : 0 < f q := (show 0 < f (s₀,x i,p₀) from hwitness).trans_le H
    refine ⟨q.1,(hfeas hq).1,q.2.1,q.2.2,(hfeas hq).2,hpos,?_⟩
    rintro t ht' ⟨m,p⟩ hu
    change f (t,m,p) ≤ f q
    by_cases htu : t ≤ U
    · have h : (t,m,p) ∈ K := hmem ht' htu hu
      exact hmax h
    · have h : f (t,m,p) ≤ C*(t⁻¹)^n := hbnd ht' hu
      have h' : C*(t⁻¹)^n < f (s₀,x i,p₀) :=
        hS t ((le_max_left S s₀).trans (lt_of_not_ge htu).le)
      exact h.trans (h'.le.trans H)

private theorem negative_modal {a p : ℝ} (ha : 0 < a) (hp : p ∈ Ioo (0 : ℝ) 1) :
    0 < weight (-a) (1/2) ∧ 0 ≤ weight (-a) p ∧ weight (-a) p ≤ weight (-a) (1/2) ∧
      (p ≠ 1/2 → weight (-a) p < weight (-a) (1/2)) := by
  let b := -a-1
  have hb : b < 0 := by dsimp [b]; linarith
  have hv : 0 < 1-p := sub_pos.mpr hp.2
  have wf {u : ℝ} (hu : u ∈ Ioo (0 : ℝ) 1) :
      weight (-a) u = 1/(u^b+(1-u)^b) := by
    rw [weight,if_pos (by linarith : -a < 1)]
    have e : 1 - -a = -b := by dsimp [b]; ring
    rw [e,rpow_neg hu.1.le,rpow_neg (sub_pos.mpr hu.2).le]
    have H := rpow_pos_of_pos hu.1 b
    have K := rpow_pos_of_pos (sub_pos.mpr hu.2) b
    field_simp [H.ne',K.ne',(add_pos H K).ne']
    <;> ring
  have hu := rpow_pos_of_pos hp.1 b
  have hv' := rpow_pos_of_pos hv b
  let D := (1/2 : ℝ)^b
  have hD : 0 < D := rpow_pos_of_pos (by norm_num) _
  have hprod : D^2 ≤ p^b*(1-p)^b := by
    calc
      D^2 = ((1/2 : ℝ)*(1/2))^b := by
        rw [mul_rpow (by norm_num : (0:ℝ) ≤ 1/2) (by norm_num : (0:ℝ) ≤ 1/2)]
        exact sq _
      _ ≤ (p*(1-p))^b := rpow_le_rpow_of_nonpos (mul_pos hp.1 hv)
        (by nlinarith [sq_nonneg (p-1/2)]) hb.le
      _ = _ := mul_rpow hp.1.le hv.le
  have hsum : 2*D ≤ p^b+(1-p)^b := by
    apply (sq_le_sq₀ (by positivity : 0 ≤ 2*D) (add_pos hu hv').le).mp
    nlinarith [sq_nonneg (p^b-(1-p)^b)]
  have hsum' (hne : p ≠ 1/2) : 2*D < p^b+(1-p)^b := by
    have hprod' : D^2 < p^b*(1-p)^b := by
      calc
        D^2 = ((1/2 : ℝ)*(1/2))^b := by
          rw [mul_rpow (by norm_num : (0:ℝ) ≤ 1/2) (by norm_num : (0:ℝ) ≤ 1/2)]
          exact sq _
        _ < (p*(1-p))^b := rpow_lt_rpow_of_neg (mul_pos hp.1 hv)
          (by nlinarith [sq_pos_of_ne_zero (sub_ne_zero.mpr hne)]) hb
        _ = _ := mul_rpow hp.1.le hv.le
    apply (sq_lt_sq₀ (by positivity : 0 ≤ 2*D) (add_pos hu hv').le).mp
    nlinarith [sq_nonneg (p^b-(1-p)^b)]
  rw [wf hp,wf (by norm_num : (1/2 : ℝ) ∈ Ioo 0 1),
    show (1 : ℝ)-1/2=1/2 by norm_num]
  refine ⟨by positivity,by positivity,?_,?_⟩
  · exact one_div_le_one_div_of_le (by positivity) (by dsimp [D] at hsum; linarith)
  · intro hne
    apply one_div_lt_one_div_of_lt (by positivity)
    have hh := hsum' hne
    dsimp [D] at hh
    linarith

private theorem shifted_tail {a s y p : ℝ} (ha : 0 < a) (hs : 0 < s)
    (hp : p ∈ Ioo (0 : ℝ) 1) (hq : Q (-a) p = y/s) :
    weight (-a) p/s < (1/(a*|y|+s)^((a+1)/a))*s^(1/a : ℝ) := by
  let u := min p (1-p)
  let v := max p (1-p)
  let r := (a+1)/a
  have hq' : 0 < 1-p := sub_pos.mpr hp.2
  have hu : 0 < u := lt_min hp.1 hq'
  have hv : 0 < v := hp.1.trans_le (le_max_left _ _)
  have hv₁ : v ≤ 1 := max_le hp.2.le (by linarith [hp.1])
  have hr : 0 < r := by dsimp [r]; positivity
  have he : u^(-a) = a*|Q (-a) p|+v^(-a) := by
    have h : a*|Q (-a) p| = |p^(-a)-(1-p)^(-a)| := by
      rw [Q,if_neg (neg_ne_zero.mpr ha.ne'),quantile,abs_div,abs_neg,abs_of_pos ha,
        mul_comm a,div_mul_cancel₀ _ ha.ne']
    rw [h]
    rcases le_total p (1-p) with hh | hh
    · simp only [u,v,min_eq_left hh,max_eq_right hh]
      rw [abs_of_nonneg (sub_nonneg.mpr (rpow_le_rpow_of_nonpos hp.1 hh (neg_nonpos.mpr ha.le)))]
      ring
    · simp only [u,v,min_eq_right hh,max_eq_left hh]
      rw [abs_of_nonpos (sub_nonpos.mpr (rpow_le_rpow_of_nonpos hq' hh (neg_nonpos.mpr ha.le)))]
      ring
  have hw : weight (-a) p = u^(1+a)*v^(1+a)/(u^(1+a)+v^(1+a)) := by
    rw [weight,if_pos (by linarith : -a < 1),sub_neg_eq_add]
    rcases le_total p (1-p) with h | h
    · simp [u,v,min_eq_left h,max_eq_right h]
    · simp only [u,v,min_eq_right h,max_eq_left h]
      rw [mul_comm (p^(1+a)),add_comm (p^(1+a))]
  have hwu : weight (-a) p < u^(1+a) := by
    rw [hw]
    have hu' := rpow_pos_of_pos hu (1+a)
    have hv' := rpow_pos_of_pos hv (1+a)
    apply (div_lt_iff₀ (add_pos hu' hv')).mpr
    nlinarith [sq_pos_of_pos hu']
  have hpow : u^(1+a) = 1/(u^(-a))^r := by
    rw [← rpow_mul hu.le,show (-a)*r=-(1+a) by dsimp [r]; field_simp; ring,
      rpow_neg hu.le,one_div,inv_inv]
  have hbase : a*|y|/s+1 ≤ u^(-a) := by
    rw [he,hq,abs_div,abs_of_pos hs,mul_div_assoc]
    have hh := rpow_le_rpow_of_nonpos hv hv₁ (neg_nonpos.mpr ha.le)
    simpa using add_le_add_right hh (a*|y|/s)
  have hbase' : 0 < a*|y|/s+1 := by positivity
  have H := one_div_le_one_div_of_le (rpow_pos_of_pos hbase' r)
    (rpow_le_rpow hbase'.le hbase hr.le)
  apply (div_lt_iff₀ hs).mpr
  calc
    weight (-a) p < 1/(u^(-a))^r := hpow ▸ hwu
    _ ≤ 1/(a*|y|/s+1)^r := H
    _ = ((1/(a*|y|+s)^r)*s^(1/a : ℝ))*s := by
      rw [show a*|y|/s+1=(a*|y|+s)/s by field_simp,div_rpow (by positivity) hs.le]
      have hh : s^r=s^(1/a : ℝ)*s := by
        dsimp [r]
        rw [show (a+1)/a = 1/a+1 by field_simp; ring,rpow_add hs,rpow_one]
      rw [hh]
      field_simp
      <;> ring

private theorem radial_modal_loss {a : ℝ} (ha : 0 < a) :
    ∃ W ∈ Ico 0 (weight (-a) (1/2)), ∀ p ∈ Ioo (0 : ℝ) 1,
      1/a ≤ |Q (-a) p| → weight (-a) p ≤ W := by
  have hQ : ContinuousAt (Q (-a)) (1/2) := by
    have h := AE4TukeyLambda.quantileExtended_analytic (-a) (1/2) (by norm_num)
    exact h.continuousAt.comp (continuousAt_const.prodMk continuousAt_id)
  have he : Q (-a) (1/2) = 0 := by
    rw [Q,if_neg (neg_ne_zero.mpr ha.ne'),quantile,
      show (1 : ℝ)-1/2=1/2 by norm_num,sub_self,zero_div]
  have hnear : ∀ᶠ p in 𝓝 (1/2 : ℝ), |Q (-a) p| < 1/a :=
    hQ.abs.eventually (Iio_mem_nhds (by change |Q (-a) (1/2)| < 1/a; rw [he,abs_zero]; positivity))
  obtain ⟨δ,hδ,hd⟩ := Metric.mem_nhds_iff.mp hnear
  let ε := min δ (1/4)
  have hε : 0 < ε := lt_min hδ (by norm_num)
  let K := Icc (0 : ℝ) 1 ∩ {p | ε ≤ |p-1/2|}
  have hK : IsCompact K := isCompact_Icc.inter_right
    (isClosed_le continuous_const ((continuous_id.sub continuous_const).abs))
  have h₀ : (0 : ℝ) ∈ K := by
    refine ⟨by norm_num,?_⟩
    change ε ≤ |(0:ℝ)-1/2|
    have h : ε ≤ 1/4 := min_le_right δ (1/4)
    norm_num
    linarith
  obtain ⟨p,hp,hm⟩ := hK.exists_isMaxOn ⟨0,h₀⟩ ((weight_continuousOn (-a)).mono inter_subset_left)
  have hzero (u : ℝ) (hu : u = 0 ∨ u = 1) : weight (-a) u = 0 := by
    rcases hu with rfl | rfl <;>
      simp [weight,show -a < 1 by linarith,zero_rpow (show (1:ℝ)+a ≠ 0 by linarith)]
  have hM : 0 < weight (-a) (1/2) := (negative_modal ha (show (1/2 : ℝ) ∈ Ioo 0 1 by norm_num)).1
  refine ⟨weight (-a) p,⟨(hzero 0 (.inl rfl)) ▸ hm h₀,?_⟩,?_⟩
  · by_cases hi : p ∈ Ioo (0:ℝ) 1
    · refine (negative_modal ha hi).2.2.2 ?_
      rintro rfl
      have h : ε ≤ |(1/2:ℝ)-1/2| := hp.2
      simp only [sub_self,abs_zero] at h
      exact hε.not_ge h
    · have he : p=0 ∨ p=1 := by
        by_contra! h
        exact hi ⟨hp.1.1.lt_of_ne h.1.symm,hp.1.2.lt_of_ne h.2⟩
      rw [hzero _ he]
      exact hM
  · intro u hu hq
    refine hm ⟨Ioo_subset_Icc_self hu,?_⟩
    change ε ≤ |u-1/2|
    by_contra! ht
    have hu' : u ∈ Metric.ball (1/2 : ℝ) δ := by
      simpa [Real.dist_eq] using ht.trans_le (min_le_left δ (1/4))
    exact hq.not_gt (hd hu')

/-- A held negative shape has a strict exclusion neighborhood around a
critical atom, at every positive scale, including for locations that move
by an amount comparable to scale. -/
private theorem held_negative_critical_collar {n : ℕ} (x : Fin n → ℝ) (t : ℝ) (hn : 0 < n)
    {a : ℝ} (ha : 0 < a) (he : ((n : ℝ)-TLCollapse.multiplicity x t)/a-TLCollapse.multiplicity x t = 0) :
    let B := ∏ j, if x j = t then weight (-a) (1/2) else 1/(a*|x j-t|)^((a+1)/a)
    ∃ δ > 0, ∀ m, |m-t| < δ → ∀ s > 0, ∀ p : Fin n → ℝ,
      (m,p) ∈ graph x (-a) s → graphLikelihood (-a) s (m,p) < B := by
  classical
  intro B
  let S := Finset.univ.filter (fun j : Fin n ↦ x j = t)
  let T := Finset.univ.filter (fun j : Fin n ↦ x j ≠ t)
  let M := weight (-a) (1/2)
  let r := (a+1)/a
  let C (m : ℝ) := ∏ j ∈ T, 1/(a*|x j-m|)^r
  have hM : 0 < M := (negative_modal ha (show (1/2 : ℝ) ∈ Ioo 0 1 by norm_num)).1
  have hB : B = M^S.card*C t := by
    dsimp [B,C,r]
    rw [← Finset.prod_filter_mul_prod_filter_not Finset.univ (fun j ↦ x j = t)]
    congr 1
    · rw [← Finset.prod_const]
      exact Finset.prod_congr rfl (fun j hj ↦ by simp [M,(Finset.mem_filter.mp hj).2])
    · exact Finset.prod_congr rfl (fun j hj ↦ by simp [(Finset.mem_filter.mp hj).2])
  have hcards : (S.card : ℝ)+T.card=n := by
    exact_mod_cast (show S.card+T.card=n from by
      simpa [S,T] using Finset.card_filter_add_card_filter_not
        (s := Finset.univ) (fun j : Fin n ↦ x j = t))
  have hcast : (0 : ℝ) < n := by exact_mod_cast hn
  have hcancel : (1/a : ℝ)*(T.card : ℝ) = S.card := by
    have hS : S.card = TLCollapse.multiplicity x t := rfl
    rw [← hS,show (n : ℝ) - S.card = T.card by linarith] at he
    linarith [show (1/a : ℝ)*(T.card : ℝ) = T.card/a by ring]
  have hS : S.card ≠ 0 := by
    intro h
    have h' : (S.card : ℝ) = 0 := by simp [h]
    rw [h'] at hcancel
    have hT' : (T.card : ℝ) = 0 :=
      (mul_eq_zero.mp hcancel).resolve_left (div_ne_zero one_ne_zero ha.ne')
    linarith
  have hT : T.Nonempty := by
    apply Finset.card_pos.mp
    by_contra! h
    have hz : (T.card : ℝ) = 0 := by
      have : T.card=0 := by omega
      simp [this]
    rw [hz,mul_zero] at hcancel
    linarith
  have hCt : 0 < C t := by
    apply Finset.prod_pos
    intro j hj
    have h := abs_pos.mpr (sub_ne_zero.mpr (Finset.mem_filter.mp hj).2)
    positivity
  have hC : ContinuousAt C t := by
    apply tendsto_finsetProd
    intro j hj
    have H : 0 < a*|x j-t| := mul_pos ha (abs_pos.mpr (sub_ne_zero.mpr (Finset.mem_filter.mp hj).2))
    exact (continuousAt_const.div
      (((continuousAt_const.sub continuousAt_id).abs.const_mul a).rpow_const (Or.inl H.ne'))
      (rpow_pos_of_pos H _).ne').tendsto
  obtain ⟨W,hW,hloss⟩ := radial_modal_loss ha
  have hBW : W^S.card*C t < B := by
    rw [hB]
    exact mul_lt_mul_of_pos_right (pow_lt_pow_left₀ hW.2 hW.1 hS) hCt
  have hnear : ∀ᶠ m in 𝓝 t, W^S.card*C m < B ∧ ∀ j ∈ T, x j ≠ m := by
    refine ((hC.const_mul _).eventually (Iio_mem_nhds hBW)).and ((eventually_all_finset T).mpr ?_)
    intro j hj
    have h : t ∈ ({x j} : Set ℝ)ᶜ := (Finset.mem_filter.mp hj).2.symm
    have hv : ∀ᶠ u in 𝓝 t, u ≠ x j := isClosed_singleton.isOpen_compl.mem_nhds h
    exact hv.mono (fun _ hp ↦ Ne.symm hp)
  obtain ⟨δ,hδ,hδ'⟩ := Metric.mem_nhds_iff.mp hnear
  refine ⟨δ,hδ,fun m hm s hs p hp ↦ ?_⟩
  have H := hδ' (show m ∈ Metric.ball t δ by simpa [Real.dist_eq] using hm)
  rw [graph,if_pos (neg_nonpos.mpr ha.le)] at hp
  have hq (j : Fin n) : Q (-a) (p j) = (x j-m)/s := (eq_div_iff hs.ne').mpr (by
    rw [mul_comm]
    have h := (hp j).2
    change m+s*Q (-a) (p j)=x j at h
    linarith)
  have hpos (j : Fin n) : 0 ≤ weight (-a) (p j)/s :=
    div_nonneg (negative_modal ha (hp j).1).2.1 hs.le
  have hmul (D : ℝ) (u : ℝ) :
      (D/s)^S.card * (∏ j ∈ T, (1/(a*|x j-u|)^r)*s^(1/a : ℝ)) = D^S.card*C u := by
    rw [Finset.prod_mul_distrib,Finset.prod_const,← rpow_mul_natCast hs.le,hcancel,
      rpow_natCast,div_pow]
    unfold C
    field_simp [hs.ne'] <;> ring
  rw [show graphLikelihood (-a) s (m,p) =
      (∏ j ∈ S, weight (-a) (p j)/s)*(∏ j ∈ T, weight (-a) (p j)/s) from
      (Finset.prod_filter_mul_prod_filter_not _ _ _).symm]
  by_cases h : a*|m-t| ≤ s
  · rw [hB,← hmul M t]
    have hcentral : (∏ j ∈ S, weight (-a) (p j)/s) ≤ (M/s)^S.card := by
      rw [← Finset.prod_const]
      exact Finset.prod_le_prod₀ (fun j _ ↦ hpos j) (fun j _ ↦
        div_le_div_of_nonneg_right (negative_modal ha (hp j).1).2.2.1 hs.le)
    have hremote :
        (∏ j ∈ T, weight (-a) (p j)/s) <
          ∏ j ∈ T, (1/(a*|x j-t|)^r)*s^(1/a : ℝ) := by
      apply Finset.prod_lt_prod_of_nonempty₀ _ _ hT
      · intro j _
        have h₁ := (hp j).1.1
        have h₂ := sub_pos.mpr (hp j).1.2
        rw [weight,if_pos (by linarith : -a < 1)]
        positivity
      · intro j hj
        refine (shifted_tail ha hs (hp j).1 (hq j)).trans_le ?_
        apply mul_le_mul_of_nonneg_right _ (rpow_nonneg hs.le _)
        have htri : |x j-t| ≤ |x j-m|+|m-t| := by
          convert abs_add_le (x j-m) (m-t) using 2
          ring
        have hc : a*|x j-t| ≤ a*|x j-m|+s := by
          nlinarith [mul_le_mul_of_nonneg_left htri ha.le]
        have hj' := abs_pos.mpr (sub_ne_zero.mpr (Finset.mem_filter.mp hj).2)
        exact one_div_le_one_div_of_le (rpow_pos_of_pos (mul_pos ha hj') _)
          (rpow_le_rpow (by positivity) hc (by dsimp [r]; positivity))
    exact (mul_le_mul_of_nonneg_right hcentral (Finset.prod_nonneg fun j _ ↦ hpos j)).trans_lt
      (mul_lt_mul_of_pos_left hremote (by positivity))
  · have hcentral : (∏ j ∈ S, weight (-a) (p j)/s) ≤ (W/s)^S.card := by
      rw [← Finset.prod_const]
      apply Finset.prod_le_prod₀ (fun j _ ↦ hpos j)
      intro j hj
      apply div_le_div_of_nonneg_right _ hs.le
      apply hloss (p j) (hp j).1
      rw [hq,abs_div,abs_of_pos hs,(Finset.mem_filter.mp hj).2,abs_sub_comm t m]
      exact (div_le_div_iff₀ ha hs).mpr (by linarith [lt_of_not_ge h])
    have hremote :
        (∏ j ∈ T, weight (-a) (p j)/s) ≤
          ∏ j ∈ T, (1/(a*|x j-m|)^r)*s^(1/a : ℝ) :=
      Finset.prod_le_prod₀ (fun j _ ↦ hpos j) (fun j hj ↦
        (fixed_negative_bounds ha hs (hp j).1 (hq j)).2.2 (sub_ne_zero.mpr (H.2 j hj)))
    have HH := mul_le_mul hcentral hremote (Finset.prod_nonneg fun j _ ↦ hpos j)
      (pow_nonneg (div_nonneg hW.1 hs.le) _)
    rw [hmul] at HH
    exact HH.trans_lt H.1

private theorem held_negative_critical_envelope {n : ℕ} (x : Fin n → ℝ) (t : ℝ) (hn : 0 < n)
    {a : ℝ} (ha : 0 < a) (he : ((n : ℝ)-TLCollapse.multiplicity x t)/a-TLCollapse.multiplicity x t = 0) :
    let B := ∏ j, if x j = t then weight (-a) (1/2) else 1/(a*|x j-t|)^((a+1)/a)
    (∀ c > B, ∃ δ > 0, ∀ s ∈ Ioo (0 : ℝ) δ, ∀ m, |m-t| < δ →
      ∀ p : Fin n → ℝ, (m,p) ∈ graph x (-a) s → graphLikelihood (-a) s (m,p) < c) ∧
    (∃ p : ℝ → Fin n → ℝ, (∀ s > 0, (t,p s) ∈ graph x (-a) s) ∧
      Tendsto (fun s ↦ graphLikelihood (-a) s (t,p s)) (𝓝[>] 0) (𝓝 B)) := by
  obtain ⟨δ,hδ,H⟩ := held_negative_critical_collar x t hn ha he
  refine ⟨fun c hc ↦ ⟨δ,hδ,fun s hs m hm p hp ↦ (H m hm s hs.1 p hp).trans hc⟩,?_⟩
  have h := (TLHeldLocation.held_shape_location_failure x t (-a) hn).2
  rw [if_pos (neg_lt_zero.mpr ha)] at h
  simpa only [neg_neg] using (h.2.2 (by simpa only [neg_neg] using he)).2.2

private noncomputable def logisticWeight (z : ℝ) : ℝ := 1 / (exp z+2+exp (-z))

private theorem logisticWeight_pos (z : ℝ) : 0 < logisticWeight z := by
  unfold logisticWeight
  positivity

private theorem logisticWeight_le (z : ℝ) : logisticWeight z ≤ exp (-|z|) := by
  unfold logisticWeight
  rw [exp_neg |z|,← one_div (exp |z|)]
  apply one_div_le_one_div_of_le (exp_pos _)
  rcases le_total 0 z with h | h
  · rw [abs_of_nonneg h]
    linarith [exp_pos (-z)]
  · rw [abs_of_nonpos h]
    linarith [exp_pos z]

private theorem logisticWeight_eq {p : ℝ} (hp : p ∈ Ioo (0 : ℝ) 1) :
    logisticWeight (Q 0 p) = weight 0 p := by
  have hp' : 0 < 1-p := sub_pos.mpr hp.2
  rw [Q,if_pos rfl,logisticWeight,exp_sub,neg_sub,exp_sub,exp_log hp.1,exp_log hp',
    weight,if_pos zero_lt_one,sub_zero,rpow_one,rpow_one,
    show p+(1-p)=1 by ring,div_one]
  field_simp [hp.1.ne',hp'.ne']
  <;> ring

private noncomputable def logisticLikelihood {n : ℕ} (x : Fin n → ℝ) (q : ℝ × ℝ) : ℝ :=
  ∏ j, logisticWeight ((x j-q.1)/q.2)/q.2

private theorem logistic_graph {n : ℕ} (x : Fin n → ℝ) (m s : ℝ) (hs : 0 < s) :
    ∃ p : Fin n → ℝ, (m,p) ∈ graph x 0 s := by
  choose p hp hq using fun j ↦ nonpositive_quantile_surjective (le_refl (0:ℝ)) ((x j-m)/s)
  refine ⟨p,?_⟩
  rw [graph,if_pos le_rfl]
  intro j
  refine ⟨hp j,?_⟩
  change m+s*Q 0 (p j)=x j
  rw [hq j,mul_comm,div_mul_cancel₀ _ hs.ne']
  ring

private theorem logistic_value {n : ℕ} {x : Fin n → ℝ} {m s : ℝ} (hs : 0 < s)
    {p : Fin n → ℝ} (hp : (m,p) ∈ graph x 0 s) :
    logisticLikelihood x (m,s) = graphLikelihood 0 s (m,p) := by
  rw [graph,if_pos le_rfl] at hp
  unfold logisticLikelihood graphLikelihood
  apply Finset.prod_congr rfl
  intro j _
  have hh := (hp j).2
  change m+s*Q 0 (p j)=x j at hh
  have hq : Q 0 (p j) = (x j-m)/s := (eq_div_iff hs.ne').mpr (by
    rw [mul_comm]
    linarith)
  rw [← hq,logisticWeight_eq (hp j).1]

private theorem logistic_small_scale_limit (n : ℕ) {D : ℝ} (hD : 0 < D) :
    Tendsto (fun s : ℝ ↦ s⁻¹ ^ n * exp (-D*s⁻¹)) (𝓝[>] 0) (𝓝 0) := by
  refine ((tendsto_rpow_mul_exp_neg_mul_atTop_nhds_zero n D hD).comp
    tendsto_inv_nhdsGT_zero).congr ?_
  intro s
  change (s⁻¹)^(n : ℝ)*exp (-D*s⁻¹) = (s⁻¹)^n*exp (-D*s⁻¹)
  rw [rpow_natCast]

private theorem logistic_remote_bound {n : ℕ} (x : Fin n → ℝ) {m s D : ℝ} (hs : 0 < s)
    (j : Fin n) (hj : D ≤ |x j-m|) :
    logisticLikelihood x (m,s) ≤ s⁻¹ ^ n * exp (-D*s⁻¹) := by
  classical
  calc
    logisticLikelihood x (m,s) = s⁻¹ ^ n * (∏ k, logisticWeight ((x k-m)/s)) := by
      simp only [logisticLikelihood,div_eq_mul_inv,Finset.prod_mul_distrib,Finset.prod_const,
        Finset.card_univ,Fintype.card_fin,mul_comm]
    _ ≤ s⁻¹ ^ n * (∏ k, if k=j then exp (-D*s⁻¹) else 1) := by
      apply mul_le_mul_of_nonneg_left _ (by positivity)
      apply Finset.prod_le_prod₀ (fun _ _ ↦ (logisticWeight_pos _).le)
      intro k _
      by_cases he : k=j
      · subst k
        rw [if_pos rfl]
        refine (logisticWeight_le _).trans (exp_le_exp.mpr ?_)
        rw [abs_div,abs_of_pos hs,div_eq_mul_inv,← neg_mul]
        exact mul_le_mul_of_nonneg_right (neg_le_neg hj) (inv_nonneg.mpr hs.le)
      · rw [if_neg he]
        exact (logisticWeight_le _).trans (exp_le_one_iff.mpr (neg_nonpos.mpr (abs_nonneg _)))
    _ = s⁻¹ ^ n * exp (-D*s⁻¹) := by simp

private theorem logistic_location_scale_max {n : ℕ} (x : Fin n → ℝ) (i j : Fin n)
    (h : x j ≠ x i) :
    ∃ s > 0, ∃ m : ℝ, ∃ p : Fin n → ℝ, (m,p) ∈ graph x 0 s ∧
      0 < graphLikelihood 0 s (m,p) ∧
      ∀ t > 0, ∀ q ∈ graph x 0 t, graphLikelihood 0 t q ≤ graphLikelihood 0 s (m,p) := by
  classical
  let D := |x j-x i|/2
  have hD : 0 < D := half_pos (abs_pos.mpr (sub_ne_zero.mpr h))
  let g := logisticLikelihood x
  let c := g (x i,1)
  have hc : 0 < c := Finset.prod_pos (fun k _ ↦ div_pos (logisticWeight_pos _) zero_lt_one)
  let b := min (1/2) (c/2)
  have hb : 0 < b := lt_min (by norm_num) (half_pos hc)
  have hb' : b ≤ 1/2 := min_le_left _ _
  have hn : n ≠ 0 := (Nat.zero_le i.val |>.trans_lt i.isLt).ne'
  have hbnd : b^n < c :=
    (pow_le_of_le_one hb.le (hb'.trans (by norm_num)) hn).trans_lt
      ((min_le_right _ _).trans_lt (half_lt_self hc))
  have hval {m s : ℝ} (hs : 0 < s) {V : ℝ}
      (h : ∀ k, logisticWeight ((x k-m)/s)/s ≤ V) : g (m,s) ≤ V^n := by
    unfold g logisticLikelihood
    rw [show V^n = ∏ _ : Fin n, V by simp]
    exact Finset.prod_le_prod₀
      (fun k _ ↦ (div_pos (logisticWeight_pos _) hs).le) (fun k _ ↦ h k)
  have huniv (z : ℝ) : logisticWeight z ≤ 1 :=
    (logisticWeight_le z).trans (exp_le_one_iff.mpr (neg_nonpos.mpr (abs_nonneg _)))
  have hlarge {m s : ℝ} (hs : 1/b < s) : g (m,s) < c := by
    have hs' := (by positivity : 0 < 1/b).trans hs
    refine (hval hs' (V := b) fun k ↦ ?_).trans_lt hbnd
    refine (div_le_div_of_nonneg_right (huniv _) hs'.le).trans ?_
    apply (div_le_iff₀ hs').mpr
    have H := (div_lt_iff₀ hb).mp hs
    linarith [mul_comm b s]
  let M := (∑ k, |x k|)+1/b+1
  have hm₀ : |x i| ≤ M := by
    have H := Finset.single_le_sum (f := fun k ↦ |x k|) (fun k _ ↦ abs_nonneg _) (Finset.mem_univ i)
    dsimp [M]
    linarith [div_pos zero_lt_one hb]
  have hwide {m s : ℝ} (hs : 0 < s) (hm : M < |m|) : g (m,s) < c := by
    refine (hval hs (V := b) fun k ↦ ?_).trans_lt hbnd
    have htri : |m| ≤ |x k|+|x k-m| := by
      rw [abs_sub_comm (x k) m]
      convert abs_add_le (x k) (m-x k) using 2
      ring
    have H := Finset.single_le_sum (f := fun j ↦ |x j|) (fun j _ ↦ abs_nonneg _) (Finset.mem_univ k)
    have hd : 1/b < |x k-m| := by dsimp [M] at hm; linarith
    have hd' := (by positivity : 0 < 1/b).trans hd
    refine (div_le_div_of_nonneg_right (logisticWeight_le _) hs.le).trans ?_
    rw [abs_div,abs_of_pos hs,exp_neg]
    have hden : 0 < |x k-m|/s := div_pos hd' hs
    have hexp : |x k-m|/s ≤ exp (|x k-m|/s) :=
      (le_add_of_nonneg_right zero_le_one).trans (add_one_le_exp _)
    calc
      (exp (|x k-m|/s))⁻¹/s ≤ (|x k-m|/s)⁻¹/s :=
        div_le_div_of_nonneg_right (inv_anti₀ hden hexp) hs.le
      _ = 1/|x k-m| := by field_simp
      _ ≤ b := by
        apply (div_le_iff₀ hd').mpr
        have H := (div_lt_iff₀ hb).mp hd
        linarith [mul_comm b |x k-m|]
  have hlower (m : ℝ) : ∃ k : Fin n, D ≤ |x k-m| := by
    by_cases hk : D ≤ |x i-m|
    · exact ⟨i,hk⟩
    · refine ⟨j,?_⟩
      have H : |x j-x i| ≤ |x j-m|+|x i-m| := by
        rw [← abs_sub_comm m (x i)]
        convert abs_add_le (x j-m) (m-x i) using 2
        ring
      dsimp [D] at hk ⊢
      linarith
  obtain ⟨d,hd,hsmall⟩ := mem_nhdsGT_iff_exists_Ioo_subset.mp
    (logistic_small_scale_limit n hD (Iio_mem_nhds hc))
  have hnear {m s : ℝ} (hs : s ∈ Ioo 0 d) : g (m,s) < c := by
    obtain ⟨k,hk⟩ := hlower m
    exact (logistic_remote_bound x hs.1 k hk).trans_lt (hsmall hs)
  let K := Icc (-M) M ×ˢ Icc (min d 1) (max (1/b) 1)
  have hK : IsCompact K := isCompact_Icc.prod isCompact_Icc
  have h₀ : (x i,1) ∈ K := ⟨abs_le.mp hm₀, min_le_right _ _,le_max_right _ _⟩
  have hpos {q : ℝ × ℝ} (hq : q ∈ K) : 0 < q.2 := (lt_min hd zero_lt_one).trans_le hq.2.1
  have hg : ContinuousOn g K := by
    unfold g logisticLikelihood
    apply continuousOn_finsetProd
    intro f _
    have hlog : Continuous logisticWeight := by
      unfold logisticWeight
      apply continuous_const.div (by fun_prop)
      intro z
      positivity
    apply ContinuousOn.div _ continuous_snd.continuousOn (fun _ hq ↦ (hpos hq).ne')
    apply hlog.continuousOn.comp _ (fun _ _ ↦ mem_univ _)
    exact (continuous_const.sub continuous_fst).continuousOn.div continuous_snd.continuousOn
      (fun _ hq ↦ (hpos hq).ne')
  obtain ⟨q,hq,hmax⟩ := hK.exists_isMaxOn ⟨_,h₀⟩ hg
  obtain ⟨p,hp⟩ := logistic_graph x q.1 q.2 (hpos hq)
  have hEq := logistic_value (hpos hq) hp
  refine ⟨q.2,hpos hq,q.1,p,hp,?_,?_⟩
  · rw [← hEq]
    exact hc.trans_le (hmax h₀)
  · intro s hs u hu
    have he := logistic_value hs hu
    rw [← hEq,← he]
    by_cases hl : |u.1| ≤ M
    · by_cases ht : s ≤ max (1/b) 1
      · by_cases hb : min d 1 ≤ s
        · exact hmax ⟨abs_le.mp hl,hb,ht⟩
        · exact (hnear ⟨hs,(lt_of_not_ge hb).trans_le (min_le_left _ _)⟩).le.trans (hmax h₀)
      · exact (hlarge ((le_max_left _ _).trans_lt (lt_of_not_ge ht))).le.trans (hmax h₀)
    · exact (hwide hs (lt_of_not_ge hl)).le.trans (hmax h₀)

/-- At every nonnegative held shape a positive location-scale maximum
exists exactly for samples with positive range. -/
private theorem held_nonnegative_lambda_criterion {n : ℕ} (x : Fin n → ℝ) (i : Fin n)
    {l : ℝ} (hl : 0 ≤ l) :
    (∃ s > 0, ∃ m : ℝ, ∃ p : Fin n → ℝ, (m,p) ∈ graph x l s ∧
      0 < graphLikelihood l s (m,p) ∧
      ∀ t > 0, ∀ q ∈ graph x l t, graphLikelihood l t q ≤ graphLikelihood l s (m,p)) ↔
    ∃ j, x j ≠ x i := by
  rcases hl.eq_or_lt with rfl | hl
  · constructor
    · rintro ⟨s,hs,m,p,hp,hpos,hmax⟩
      by_contra! hx
      obtain ⟨t,ht,q,hq,hgt⟩ :=
        held_lambda_divergent_collapse x i 0 (.inr ⟨le_rfl,hx⟩)
          (graphLikelihood 0 s (m,p)) 1 zero_lt_one
      exact hgt.not_ge (hmax t ht.1 (x i,q) hq)
    · rintro ⟨j,hj⟩
      exact logistic_location_scale_max x i j hj
  · simpa only [graph,if_neg hl.not_ge] using held_positive_lambda_criterion x i hl

private theorem q_mono {l : ℝ} (hl : l ≤ 0) :
    StrictMonoOn (Q l) (Ioo 0 1) := by
  intro u hu v hv huv
  have hq : 0 < 1-v := sub_pos.mpr hv.2
  have hp : 0 < 1-u := sub_pos.mpr hu.2
  have h' : 1-v < 1-u := sub_lt_sub_left huv 1
  by_cases h : l = 0
  · simp only [Q,h,ite_true]
    linarith [log_lt_log hu.1 huv,log_lt_log hq h']
  · have hn : l < 0 := lt_of_le_of_ne hl h
    simp only [Q,h,ite_false,quantile]
    rw [← neg_div_neg_eq (u^l-(1-u)^l) l,← neg_div_neg_eq (v^l-(1-v)^l) l]
    apply (div_lt_div_iff_of_pos_right (neg_pos.mpr hn)).mpr
    linarith [rpow_lt_rpow_of_neg hu.1 huv hn,rpow_lt_rpow_of_neg hq h' hn]

private noncomputable def pIso {l : ℝ} (hl : l ≤ 0) : Ioo (0 : ℝ) 1 ≃o ℝ :=
  StrictMono.orderIsoOfSurjective (fun p : Ioo (0 : ℝ) 1 ↦ Q l p) (q_mono hl).strictMono
    (by intro z; obtain ⟨p,hp,hq⟩ := nonpositive_quantile_surjective hl z; exact ⟨⟨p,hp⟩,hq⟩)

private noncomputable def prob {l : ℝ} (hl : l ≤ 0) (z : ℝ) : ℝ := (pIso hl).symm z

private theorem prob_mem {l : ℝ} (hl : l ≤ 0) (z : ℝ) : prob hl z ∈ Ioo 0 1 :=
  ((pIso hl).symm z).2

private theorem q_prob {l : ℝ} (hl : l ≤ 0) (z : ℝ) : Q l (prob hl z) = z :=
  (pIso hl).apply_symm_apply z

private theorem prob_cont {l : ℝ} (hl : l ≤ 0) : Continuous (prob hl) :=
  continuous_subtype_val.comp (pIso hl).symm.continuous

private noncomputable def physicalNegative {n : ℕ} (x : Fin n → ℝ) {a : ℝ}
    (ha : 0 < a) (q : ℝ × ℝ) : ℝ :=
  graphLikelihood (-a) q.2 (q.1,fun j ↦ prob (neg_nonpos.mpr ha.le) ((x j-q.1)/q.2))

private theorem physical_graph {n : ℕ} (x : Fin n → ℝ) {a m s : ℝ} (ha : 0 < a) (hs : 0 < s) :
    (m,fun j ↦ prob (neg_nonpos.mpr ha.le) ((x j-m)/s)) ∈ graph x (-a) s := by
  rw [graph,if_pos (neg_nonpos.mpr ha.le)]
  intro j
  refine ⟨prob_mem _ _,?_⟩
  change m+s*Q (-a) (prob (neg_nonpos.mpr ha.le) ((x j-m)/s)) = x j
  rw [q_prob,mul_comm,div_mul_cancel₀ _ hs.ne']
  ring

private theorem physical_eq {n : ℕ} {x : Fin n → ℝ} {a m s : ℝ} (ha : 0 < a) (hs : 0 < s)
    {p : Fin n → ℝ} (hp : (m,p) ∈ graph x (-a) s) :
    physicalNegative x ha (m,s) = graphLikelihood (-a) s (m,p) := by
  have h := hp
  rw [graph,if_pos (neg_nonpos.mpr ha.le)] at h
  have he : (fun j ↦ prob (neg_nonpos.mpr ha.le) ((x j-m)/s)) = p := by
    funext j
    apply (q_mono (neg_nonpos.mpr ha.le)).injOn (prob_mem _ _) (h j).1
    rw [q_prob]
    symm
    rw [eq_div_iff hs.ne',mul_comm]
    have H := (h j).2
    change m+s*Q (-a) (p j) = x j at H
    linarith
  dsimp [physicalNegative]
  rw [he]

private theorem physical_cont {n : ℕ} (x : Fin n → ℝ) {a : ℝ} (ha : 0 < a)
    {K : Set (ℝ × ℝ)} (hK : ∀ q ∈ K, 0 < q.2) : ContinuousOn (physicalNegative x ha) K := by
  unfold physicalNegative graphLikelihood
  apply continuousOn_finsetProd
  intro j _
  apply ContinuousOn.div _ continuous_snd.continuousOn (fun q hq ↦ (hK q hq).ne')
  apply (weight_continuousOn _).comp _ (fun q hq ↦ Ioo_subset_Icc_self (prob_mem _ _))
  exact (prob_cont (neg_nonpos.mpr ha.le)).comp_continuousOn
    ((continuous_const.sub continuous_fst).continuousOn.div continuous_snd.continuousOn
      (fun q hq ↦ (hK q hq).ne'))

private theorem negative_point_joint_bound {a s y p : ℝ} (ha : 0 < a) (hs : 0 < s)
    (hp : p ∈ Ioo (0 : ℝ) 1) (hq : Q (-a) p = y/s) (hy : y ≠ 0) :
    weight (-a) p/s ≤ max 1 (1/a^((a+1)/a))/|y| := by
  have hd : 0 < |y| := abs_pos.mpr hy
  have H := fixed_negative_bounds ha hs hp hq
  rcases le_total s |y| with h | h
  · refine (H.2.2 hy).trans ?_
    calc
      (1/(a*|y|)^((a+1)/a))*s^(1/a : ℝ) ≤
          (1/(a*|y|)^((a+1)/a))*|y|^(1/a : ℝ) :=
        mul_le_mul_of_nonneg_left (rpow_le_rpow hs.le h (by positivity)) (by positivity)
      _ = (1/a^((a+1)/a))/|y| := by
        rw [mul_rpow ha.le hd.le]
        have hh : |y|^((a+1)/a) = |y|^(1/a : ℝ)*|y| := by
          rw [show (a+1)/a=1/a+1 by field_simp; ring,rpow_add hd,rpow_one]
        rw [hh]
        field_simp [hd.ne', (rpow_pos_of_pos ha ((a+1)/a)).ne',
          (rpow_pos_of_pos hd (1/a : ℝ)).ne']
      _ ≤ _ := div_le_div_of_nonneg_right (le_max_right _ _) hd.le
  · exact H.2.1.trans ((one_div_le_one_div_of_le hd h).trans
      (div_le_div_of_nonneg_right (le_max_left _ _) hd.le))

private theorem negative_box_cutoffs {n : ℕ} (x : Fin n → ℝ) (i : Fin n)
    {a : ℝ} (ha : 0 < a) {c : ℝ} (hc : 0 < c)
    (hlocal : ∀ j, ∃ δ > 0, ∀ s ∈ Ioo (0 : ℝ) δ, ∀ m, |m-x j| < δ →
      ∀ p : Fin n → ℝ, (m,p) ∈ graph x (-a) s → graphLikelihood (-a) s (m,p) < c) :
    ∃ δ > 0, δ ≤ 1 ∧ ∃ S ≥ 1, ∃ M ≥ 1,
      ∀ (q : ℝ × ℝ), 0 < q.2 → q ∉ Icc (-M) M ×ˢ Icc δ S → physicalNegative x ha q < c := by
  classical
  let hn : 0 < n := (Nat.zero_le i.val |>.trans_lt i.isLt)
  let b := min (1/2) (c/2)
  have hb : 0 < b := lt_min (by norm_num) (half_pos hc)
  have hbnd : b^n < c := (pow_le_of_le_one hb.le ((min_le_left _ _).trans (by norm_num)) hn.ne').trans_lt
    ((min_le_right _ _).trans_lt (half_lt_self hc))
  let C := max 1 (1/a^((a+1)/a))
  have hC : 0 < C := zero_lt_one.trans_le (le_max_left _ _)
  let M := (∑ j, |x j|)+C/b+1
  have hM : 1 ≤ M := by
    dsimp [M]
    linarith [Finset.sum_nonneg (s := Finset.univ) (fun j _ ↦ abs_nonneg (x j)), div_pos hC hb]
  let S := max 1 (1/b)
  choose d hd hcut using hlocal
  obtain ⟨k,_,hk⟩ := (Finset.univ : Finset (Fin n)).exists_min_image d ⟨i,Finset.mem_univ i⟩
  let A := 1/(a*d k)^((a+1)/a)
  have hExp : 0 < (n : ℝ)/a := div_pos (by exact_mod_cast hn) ha
  have hLim : Tendsto (fun s : ℝ ↦ A^n*s^((n : ℝ)/a)) (𝓝[>] 0) (𝓝 0) := by
    simpa only [zero_rpow hExp.ne',mul_zero] using
      (((continuous_rpow_const hExp.le).continuousAt (x := (0:ℝ))).tendsto.mono_left
        nhdsWithin_le_nhds).const_mul (A^n)
  obtain ⟨e,he,hE⟩ := mem_nhdsGT_iff_exists_Ioo_subset.mp (hLim (Iio_mem_nhds hc))
  let δ := min (min (d k) e) 1
  have hδ : 0 < δ := lt_min (lt_min (hd k) he) zero_lt_one
  refine ⟨δ,hδ,min_le_right _ _,S,le_max_left _ _,M,hM,?_⟩
  rintro ⟨m,s⟩ hs hq
  have hs' : 0 < s := hs
  let p (j : Fin n) := prob (neg_nonpos.mpr ha.le) ((x j-m)/s)
  have hp : (m,p) ∈ graph x (-a) s := physical_graph x ha hs'
  rw [physical_eq ha hs' hp]
  have H (j : Fin n) := fixed_negative_bounds (p := p j) (y := x j-m) ha hs'
    (prob_mem (neg_nonpos.mpr ha.le) _) (q_prob (neg_nonpos.mpr ha.le) _)
  have hprod {v : ℝ} (hv : ∀ j, weight (-a) (p j)/s ≤ v) :
      graphLikelihood (-a) s (m,p) ≤ v^n := by
    unfold graphLikelihood
    rw [show v^n = ∏ _ : Fin n, v by simp]
    exact Finset.prod_le_prod₀ (fun j _ ↦ (H j).1) (fun j _ ↦ hv j)
  by_cases hloc : |m| ≤ M
  · by_cases hS : s ≤ S
    · have hsmall : s < δ := lt_of_not_ge (fun h ↦ hq ⟨abs_le.mp hloc,h,hS⟩)
      have hsk : s < d k := hsmall.trans_le ((min_le_left _ _).trans (min_le_left _ _))
      by_cases hnear : ∃ j, |m-x j| < d k
      · obtain ⟨j,hj⟩ := hnear
        exact hcut j s ⟨hs',hsk.trans_le (hk j (Finset.mem_univ j))⟩ m
          (hj.trans_le (hk j (Finset.mem_univ j))) p hp
      · have hh : graphLikelihood (-a) s (m,p) ≤ (A*s^(1/a : ℝ))^n := by
          apply hprod
          intro j
          have hj : d k ≤ |x j-m| := by
            rw [abs_sub_comm]; exact le_of_not_gt (fun H ↦ hnear ⟨j,H⟩)
          have hy := (hd k).trans_le hj
          apply ((H j).2.2 (abs_pos.mp hy)).trans
          apply mul_le_mul_of_nonneg_right _ (rpow_nonneg hs'.le _)
          have hbase : 0 < a*d k := mul_pos ha (hd k)
          exact one_div_le_one_div_of_le (rpow_pos_of_pos hbase _)
            (rpow_le_rpow hbase.le (mul_le_mul_of_nonneg_left hj ha.le) (by positivity))
        have heq : (A*s^(1/a : ℝ))^n = A^n*s^((n : ℝ)/a) := by
          rw [mul_pow,← rpow_mul_natCast hs'.le,show (1/a : ℝ)*(n : ℝ)=n/a by ring]
        exact hh.trans_lt (heq.symm ▸ hE ⟨hs',hsmall.trans_le
          ((min_le_left _ _).trans (min_le_right _ _))⟩)
    · refine (hprod fun j ↦ (H j).2.1.trans ?_).trans_lt hbnd
      apply (div_le_iff₀ hs').mpr
      have hsB := (le_max_right (1 : ℝ) (1/b)).trans_lt (lt_of_not_ge hS)
      have hh := (div_lt_iff₀ hb).mp hsB
      linarith [mul_comm b s]
  · refine (hprod fun j ↦ ?_).trans_lt hbnd
    have htri : |m| ≤ |x j|+|x j-m| := by
      rw [abs_sub_comm (x j) m]
      convert abs_add_le (x j) (m-x j) using 2
      ring
    have hsum := Finset.single_le_sum (f := fun k ↦ |x k|) (fun k _ ↦ abs_nonneg _) (Finset.mem_univ j)
    have hd : C/b < |x j-m| := by
      have h := lt_of_not_ge hloc
      dsimp [M] at h
      linarith
    have hd' := (div_pos hC hb).trans hd
    refine (negative_point_joint_bound ha hs' (prob_mem _ _) (q_prob _ _) (abs_pos.mp hd')).trans ?_
    apply (div_le_iff₀ hd').mpr
    have hh := (div_lt_iff₀ hb).mp hd
    linarith [mul_comm b |x j-m|]

private theorem physical_pos {n : ℕ} (x : Fin n → ℝ) {a : ℝ} (ha : 0 < a)
    {q : ℝ × ℝ} (hs : 0 < q.2) : 0 < physicalNegative x ha q := by
  unfold physicalNegative graphLikelihood
  apply Finset.prod_pos
  intro j _
  apply div_pos _ hs
  rw [weight,if_pos (show -a < 1 by linarith)]
  have h := prob_mem (neg_nonpos.mpr ha.le) ((x j-q.1)/q.2)
  have h₁ := h.1
  have h₂ := sub_pos.mpr h.2
  positivity

/-- Positive attainment on the ordinary free-location and free-scale
quantile graph at a fixed Tukey lambda shape. -/
def HeldShapeAttains {n : ℕ} (x : Fin n → ℝ) (l : ℝ) : Prop :=
  ∃ s > 0, ∃ m : ℝ, ∃ p : Fin n → ℝ, (m,p) ∈ graph x l s ∧
    0 < graphLikelihood l s (m,p) ∧
    ∀ t > 0, ∀ q ∈ graph x l t, graphLikelihood l t q ≤ graphLikelihood l s (m,p)

private theorem physical_attains {n : ℕ} (x : Fin n → ℝ) {a : ℝ} (ha : 0 < a) :
    HeldShapeAttains x (-a) ↔ ∃ q ∈ {u : ℝ × ℝ | 0 < u.2},
      IsMaxOn (physicalNegative x ha) {u : ℝ × ℝ | 0 < u.2} q := by
  constructor
  · rintro ⟨s,hs,m,p,hp,hpos,hm⟩
    refine ⟨(m,s),hs,?_⟩
    rintro ⟨u,t⟩ ht
    rw [physical_eq ha hs hp]
    exact hm t ht _ (physical_graph x ha ht)
  · rintro ⟨⟨m,s⟩,hs,hm⟩
    refine ⟨s,hs,m,_,physical_graph x ha hs,physical_pos x ha (q := (m,s)) hs,?_⟩
    rintro t ht ⟨u,p⟩ hp
    rw [← physical_eq ha ht hp]
    exact hm (show (u,t) ∈ {u : ℝ × ℝ | 0 < u.2} from ht)

private theorem negative_positive_exponents {n : ℕ} (x : Fin n → ℝ) (i : Fin n)
    {a : ℝ} (ha : 0 < a)
    (he : ∀ j, 0 < ((n : ℝ)-TLCollapse.multiplicity x (x j))/a-TLCollapse.multiplicity x (x j)) :
    HeldShapeAttains x (-a) := by
  let q₀ : ℝ × ℝ := (x i,1)
  let c := physicalNegative x ha q₀
  have hc : 0 < c := physical_pos x ha (q := q₀) zero_lt_one
  obtain ⟨δ,hδ,_,S,_,M,_,hout⟩ := negative_box_cutoffs x i ha hc
    (fun j ↦ held_negative_vanishes_at x (x j) ha (he j) c hc)
  let K := Icc (-M) M ×ˢ Icc δ S
  have hK : IsCompact K := isCompact_Icc.prod isCompact_Icc
  have h₀ : q₀ ∈ K := by
    by_contra hn
    exact (lt_irrefl c) (hout q₀ zero_lt_one hn)
  have hpos : ∀ q ∈ K, 0 < (q : ℝ × ℝ).2 := fun q hq ↦ hδ.trans_le hq.2.1
  obtain ⟨q,hq,hm⟩ := hK.exists_isMaxOn ⟨q₀,h₀⟩ (physical_cont x ha hpos)
  apply (physical_attains x ha).mpr
  refine ⟨q,hpos q hq,fun t ht ↦ ?_⟩
  by_cases ht' : t ∈ K
  · exact hm ht'
  · exact (hout t ht ht').le.trans (hm h₀)

/-- The fixed-shape location-scale criterion, including the exact compact
comparison in the negative critical case and its finite equality branch. -/
theorem held_lambda_criterion {n : ℕ} (x : Fin n → ℝ) (i : Fin n) (l : ℝ) :
    (0 ≤ l → (HeldShapeAttains x l ↔ ∃ j, x j ≠ x i)) ∧
    (l < 0 →
      let e (j : Fin n) := ((n : ℝ)-TLCollapse.multiplicity x (x j))/(-l)-TLCollapse.multiplicity x (x j)
      let B (j : Fin n) := ∏ k, if x k = x j then weight l (1/2)
        else 1/((-l)*|x k-x j|)^(((-l)+1)/(-l))
      ((∃ j, e j < 0) → ¬ HeldShapeAttains x l) ∧
      ((∀ j, 0 < e j) → HeldShapeAttains x l) ∧
      ((∀ j, 0 ≤ e j) → (∃ j, e j = 0) →
        ∃ j, e j = 0 ∧ (∀ k, e k = 0 → B k ≤ B j) ∧
        ∃ δ > 0, ∃ S, ∃ M, ∃ v ∈ Icc (-M) M ×ˢ Icc δ S,
          ∃ p : Fin n → ℝ, (v.1,p) ∈ graph x l v.2 ∧
          (∀ w ∈ Icc (-M) M ×ˢ Icc δ S, ∀ q : Fin n → ℝ, (w.1,q) ∈ graph x l w.2 →
            graphLikelihood l w.2 (w.1,q) ≤ graphLikelihood l v.2 (v.1,p)) ∧
          (∀ w : ℝ × ℝ, 0 < w.2 → w ∉ Icc (-M) M ×ˢ Icc δ S →
            ∀ q : Fin n → ℝ, (w.1,q) ∈ graph x l w.2 → graphLikelihood l w.2 (w.1,q) < B j) ∧
          (HeldShapeAttains x l ↔ B j ≤ graphLikelihood l v.2 (v.1,p)))) := by
  classical
  refine ⟨fun hl ↦ held_nonnegative_lambda_criterion x i hl,?_⟩
  intro hl
  let a := -l
  have ha : 0 < a := neg_pos.mpr hl
  have hal : -a = l := neg_neg _
  rw [← hal]
  simp (config := {zeta := false}) only [neg_neg]
  intro e B
  have hn : 0 < n := (Nat.zero_le i.val |>.trans_lt i.isLt)
  refine ⟨?_,negative_positive_exponents x i ha,?_⟩
  · rintro ⟨j,hj⟩ ⟨s,hs,m,p,hp,hpos,hm⟩
    obtain ⟨t,ht,q,hq,hgt⟩ :=
      negative_exponent_unbounded x (x j) ha hj (graphLikelihood (-a) s (m,p)) 1 zero_lt_one
    exact hgt.not_ge (hm t ht.1 (x j,q) hq)
  · intro he hcrit
    let T := Finset.univ.filter (fun j : Fin n ↦ e j = 0)
    have hT : T.Nonempty := by
      obtain ⟨j,hj⟩ := hcrit
      exact ⟨j,Finset.mem_filter.mpr ⟨Finset.mem_univ j,hj⟩⟩
    obtain ⟨j,hj,hmax⟩ := T.exists_max_image B hT
    have hj' := (Finset.mem_filter.mp hj).2
    have hBmax (k : Fin n) (hk : e k = 0) : B k ≤ B j :=
      hmax k (Finset.mem_filter.mpr ⟨Finset.mem_univ k,hk⟩)
    have hB : 0 < B j := by
      apply Finset.prod_pos
      intro k _
      split_ifs with h
      · exact (negative_modal ha (show (1/2 : ℝ) ∈ Ioo 0 1 by norm_num)).1
      · have hd := abs_pos.mpr (sub_ne_zero.mpr h)
        positivity
    have hlocal (k : Fin n) : ∃ δ > 0, ∀ s ∈ Ioo (0 : ℝ) δ, ∀ m, |m-x k| < δ →
        ∀ p : Fin n → ℝ, (m,p) ∈ graph x (-a) s →
          graphLikelihood (-a) s (m,p) < B j := by
      rcases (he k).eq_or_lt with hk | hk
      · obtain ⟨δ,hδ,H⟩ := held_negative_critical_collar x (x k) hn ha hk.symm
        exact ⟨δ,hδ,fun s hs m hm p hp ↦ (H m hm s hs.1 p hp).trans_le (hBmax k hk.symm)⟩
      · exact held_negative_vanishes_at x (x k) ha hk (B j) hB
    obtain ⟨δ,hδ,hδ',S,hS,M,hM,hout⟩ := negative_box_cutoffs x i ha hB hlocal
    let K := Icc (-M) M ×ˢ Icc δ S
    let D : Set (ℝ × ℝ) := {q | 0 < q.2}
    have hK : IsCompact K := isCompact_Icc.prod isCompact_Icc
    have hne : K.Nonempty := ⟨(0,1),⟨by constructor <;> linarith,hδ',hS⟩⟩
    have hsub : K ⊆ D := fun _ hq ↦ hδ.trans_le hq.2.1
    have hreach (v : ℝ) (hv : ∀ q ∈ D, physicalNegative x ha q ≤ v) : B j ≤ v := by
      obtain ⟨p,hp,hlim⟩ := (held_negative_critical_envelope x (x j) hn ha hj').2
      apply le_of_tendsto hlim
      filter_upwards [eventually_mem_nhdsWithin (s := Ioi (0 : ℝ))] with s hs
      have h := hv (x j,s) hs
      rwa [physical_eq ha hs (hp s hs)] at h
    obtain ⟨v,hv,hm,hcomparison,_,_⟩ := TL3CriticalBox.critical_box hK hne hsub
      (physical_cont x ha hsub).upperSemicontinuousOn (fun q hq ↦ hout q hq.1 hq.2) hreach
    have hv' : 0 < v.2 := hsub hv
    refine ⟨j,hj',hBmax,δ,hδ,S,M,v,hv,_,physical_graph x ha hv',?_,?_,?_⟩
    · intro w hw q hq
      rw [← physical_eq ha (hsub hw) hq]
      exact hm hw
    · intro w hw hk q hq
      rw [← physical_eq ha hw hq]
      exact hout w hw hk
    · exact (physical_attains x ha).trans hcomparison

private theorem held_graph_unit {n : ℕ} {x : Fin n → ℝ} {m l s : ℝ} {p : Fin n → ℝ}
    (hp : (m,p) ∈ graph x l s) (j : Fin n) : p j ∈ Icc 0 1 := by
  rw [graph] at hp
  split at hp
  · exact Ioo_subset_Icc_self (hp j).1
  · exact (hp j).1

private theorem held_large_scale {n : ℕ} (x : Fin n → ℝ) (l : ℝ) (hn : 0 < n) :
    ∀ c > 0, ∃ S > 0, ∀ s > S, ∀ m p, (m,p) ∈ graph x l s → graphLikelihood l s (m,p) < c := by
  let P : Set (Fin n → ℝ) := Set.pi univ fun _ ↦ Icc 0 1
  let V (p : Fin n → ℝ) := ∏ j, weight l (p j)
  have hP : IsCompact P := isCompact_univ_pi fun _ ↦ isCompact_Icc
  have hV : ContinuousOn V P := by
    apply continuousOn_finsetProd
    intro j _
    exact (weight_continuousOn l).comp (continuous_apply j).continuousOn
      (fun p hp ↦ hp j (mem_univ j))
  obtain ⟨C,hC⟩ := (hP.image_of_continuousOn hV).bddAbove
  have ht : Tendsto (fun s : ℝ ↦ C*(s⁻¹)^n) atTop (𝓝 0) := by
    simpa only [zero_pow hn.ne',mul_zero] using
      ((tendsto_inv_atTop_zero (𝕜 := ℝ)).pow n).const_mul C
  intro c hc
  obtain ⟨S,hS⟩ := eventually_atTop.mp (ht.eventually (Iio_mem_nhds hc))
  refine ⟨max S 1,zero_lt_one.trans_le (le_max_right _ _),fun s hs m p hp ↦ ?_⟩
  have hs' := zero_lt_one.trans_le ((le_max_right S 1).trans hs.le)
  calc
    graphLikelihood l s (m,p) = V p*(s⁻¹)^n := by
      simp only [graphLikelihood,V,div_eq_mul_inv,Finset.prod_mul_distrib,Finset.prod_const,
        Finset.card_univ,Fintype.card_fin]
    _ ≤ C*(s⁻¹)^n := mul_le_mul_of_nonneg_right
      (hC (mem_image_of_mem V (fun j _ ↦ held_graph_unit hp j))) (by positivity)
    _ < c := hS s ((le_max_left S 1).trans hs.le)

private theorem logistic_weight_joint {p y s : ℝ} (hs : 0 < s) (hy : y ≠ 0)
    (hp : p ∈ Ioo (0 : ℝ) 1) (he : Q 0 p = y/s) :
    0 ≤ weight 0 p/s ∧ weight 0 p/s ≤ 1/|y| := by
  have hd := abs_pos.mpr hy
  rw [← logisticWeight_eq hp,he]
  refine ⟨(div_pos (logisticWeight_pos _) hs).le,?_⟩
  refine (div_le_div_of_nonneg_right (logisticWeight_le _) hs.le).trans ?_
  rw [abs_div,abs_of_pos hs,exp_neg]
  have hz : 0 < |y|/s := div_pos hd hs
  have hz' : |y|/s ≤ exp (|y|/s) :=
    (le_add_of_nonneg_right zero_le_one).trans (add_one_le_exp _)
  calc
    (exp (|y|/s))⁻¹/s ≤ (|y|/s)⁻¹/s :=
      div_le_div_of_nonneg_right (inv_anti₀ hz hz') hs.le
    _ = _ := by field_simp

private theorem held_large_location {n : ℕ} (x : Fin n → ℝ) (l : ℝ) (i : Fin n) :
    ∀ c > 0, ∃ M > 0, ∀ m, M < |m| → ∀ s > 0, ∀ p : Fin n → ℝ,
      (m,p) ∈ graph x l s → graphLikelihood l s (m,p) < c := by
  have hn : 0 < n := (Nat.zero_le i.val |>.trans_lt i.isLt)
  intro c hc
  by_cases hl : 0 < l
  · obtain ⟨S,hS,H⟩ := held_large_scale x l hn c hc
    refine ⟨|x i|+S/l+1,by positivity,fun m hm s hs p hp ↦ ?_⟩
    have h := hp
    rw [graph,if_neg hl.not_ge] at h
    apply H s _ m p hp
    have htri : |m| ≤ |x i|+|x i-m| := by
      rw [abs_sub_comm (x i) m]
      convert abs_add_le (x i) (m-x i) using 2
      ring
    have H' := (lt_div_iff₀ hl).mp (show S/l < s/l by
      linarith [positive_support_bound hl hs h i])
    simpa [hl.ne'] using H'
  · have hl' : l ≤ 0 := le_of_not_gt hl
    let a := -l
    let C := max 1 (1/a^((a+1)/a))
    have hC : 0 < C := zero_lt_one.trans_le (le_max_left _ _)
    let b := min (1/2) (c/2)
    have hb : 0 < b := lt_min (by norm_num) (half_pos hc)
    have hbnd : b^n < c :=
      (pow_le_of_le_one hb.le ((min_le_left _ _).trans (by norm_num)) hn.ne').trans_lt
        ((min_le_right _ _).trans_lt (half_lt_self hc))
    refine ⟨(∑ j, |x j|)+C/b+1,by positivity,fun m hm s hs p hp ↦ ?_⟩
    rw [graph,if_pos hl'] at hp
    have H (j : Fin n) : 0 ≤ weight l (p j)/s ∧ weight l (p j)/s ≤ b := by
      have htri : |m| ≤ |x j|+|x j-m| := by
        rw [abs_sub_comm (x j) m]
        convert abs_add_le (x j) (m-x j) using 2
        ring
      have hsum := Finset.single_le_sum (f := fun k ↦ |x k|) (fun k _ ↦ abs_nonneg _) (Finset.mem_univ j)
      have hd : C/b < |x j-m| := by linarith
      have hd' := (div_pos hC hb).trans hd
      have hfactor (H : weight l (p j)/s ≤ C/|x j-m|) : weight l (p j)/s ≤ b := by
        apply H.trans
        apply (div_le_iff₀ hd').mpr
        linarith [(div_lt_iff₀ hb).mp hd, mul_comm b |x j-m|]
      have hp' := (hp j).1
      have hq : Q l (p j) = (x j-m)/s := (eq_div_iff hs.ne').mpr (by
        rw [mul_comm]
        have H := (hp j).2
        change m+s*Q l (p j)=x j at H
        linarith)
      rcases hl'.eq_or_lt with hzero | hneg
      · rw [hzero] at hq ⊢
        have H := logistic_weight_joint hs (abs_pos.mp hd') hp' hq
        refine ⟨H.1,?_⟩
        have h' : weight 0 (p j)/s ≤ C/|x j-m| :=
          H.2.trans (div_le_div_of_nonneg_right (le_max_left _ _) hd'.le)
        simpa only [hzero] using hfactor (by simpa only [hzero] using h')
      · have ha : 0 < a := neg_pos.mpr hneg
        have e : -a = l := neg_neg _
        have he : Q (-a) (p j) = (x j-m)/s := e.symm ▸ hq
        exact ⟨by simpa only [e] using (fixed_negative_bounds ha hs hp' he).1,
          hfactor (by simpa only [e] using negative_point_joint_bound ha hs hp' he (abs_pos.mp hd'))⟩
    apply lt_of_le_of_lt _ hbnd
    unfold graphLikelihood
    rw [show b^n = ∏ _ : Fin n, b by simp]
    exact Finset.prod_le_prod₀ (fun j _ ↦ (H j).1) (fun j _ ↦ (H j).2)

/-- At fixed shape, classify every zero-scale limit with moving location,
and exclude infinite location and infinite scale jointly. -/
theorem held_lambda_failure {n : ℕ} (x : Fin n → ℝ) (l : ℝ) (i : Fin n) :
    (∀ c > 0, ∃ S > 0, ∀ s > S, ∀ m p, (m,p) ∈ graph x l s →
      graphLikelihood l s (m,p) < c) ∧
    (∀ c > 0, ∃ M > 0, ∀ m, M < |m| → ∀ s > 0, ∀ p : Fin n → ℝ,
      (m,p) ∈ graph x l s → graphLikelihood l s (m,p) < c) ∧
    (∀ t : ℝ,
      let zero := ∀ c > 0, ∃ δ > 0, ∀ s ∈ Ioo (0 : ℝ) δ, ∀ m, |m-t| < δ →
        ∀ p : Fin n → ℝ, (m,p) ∈ graph x l s → graphLikelihood l s (m,p) < c
      let infinite := ∀ B : ℝ, ∀ δ > 0, ∃ s ∈ Ioo (0 : ℝ) δ, ∃ p : Fin n → ℝ,
        (t,p) ∈ graph x l s ∧ B < graphLikelihood l s (t,p)
      if l < 0 then
        let e := ((n : ℝ)-TLCollapse.multiplicity x t)/(-l)-TLCollapse.multiplicity x t
        (0 < e → zero) ∧ (e < 0 → infinite) ∧
        (e = 0 →
          let B := ∏ j, if x j = t then weight l (1/2) else 1/((-l)*|x j-t|)^(((-l)+1)/(-l))
          (∀ c > B, ∃ δ > 0, ∀ s ∈ Ioo (0 : ℝ) δ, ∀ m, |m-t| < δ →
            ∀ p : Fin n → ℝ, (m,p) ∈ graph x l s → graphLikelihood l s (m,p) < c) ∧
          (∃ p : ℝ → Fin n → ℝ, (∀ s > 0, (t,p s) ∈ graph x l s) ∧
            Tendsto (fun s ↦ graphLikelihood l s (t,p s)) (𝓝[>] 0) (𝓝 B)))
      else
        ((∀ j, x j = t) → infinite) ∧ ((∃ j, x j ≠ t) → zero)) := by
  classical
  have hn : 0 < n := (Nat.zero_le i.val |>.trans_lt i.isLt)
  refine ⟨held_large_scale x l hn,held_large_location x l i,?_⟩
  intro t
  by_cases hl : l < 0
  · simp only [if_pos hl]
    let a := -l
    have ha : 0 < a := neg_pos.mpr hl
    have he : -a = l := neg_neg _
    refine ⟨?_,?_,?_⟩
    · intro h
      simpa only [he] using held_negative_vanishes_at x t ha h
    · intro h
      simpa only [he] using negative_exponent_unbounded x t ha h
    · intro h
      simpa only [he] using held_negative_critical_envelope x t hn ha h
  · simp only [if_neg hl]
    constructor
    · intro h
      have H := (TLHeldLocation.held_shape_location_failure x t l hn).2
      rw [if_neg hl] at H
      exact H.2 h
    · rintro ⟨j,hj⟩ c hc
      let D := |x j-t|/2
      have hD : 0 < D := half_pos (abs_pos.mpr (sub_ne_zero.mpr hj))
      have hdist {m : ℝ} (hm : |m-t| < D) : D ≤ |x j-m| := by
        have H : |x j-t| ≤ |x j-m|+|m-t| := by
          convert abs_add_le (x j-m) (m-t) using 2
          ring
        dsimp [D] at hm ⊢
        linarith
      rcases (le_of_not_gt hl).eq_or_lt with hl' | hl'
      · subst l
        obtain ⟨d,hd,hcut⟩ := mem_nhdsGT_iff_exists_Ioo_subset.mp
          (logistic_small_scale_limit n hD (Iio_mem_nhds hc))
        refine ⟨min d D,lt_min hd hD,fun s hs m hm p hp ↦ ?_⟩
        rw [← logistic_value hs.1 hp]
        exact (logistic_remote_bound x hs.1 j (hdist (hm.trans_le (min_le_right d D)))).trans_lt
          (hcut ⟨hs.1,hs.2.trans_le (min_le_left d D)⟩)
      · refine ⟨min (l*D) D,lt_min (mul_pos hl' hD) hD,fun s hs m hm p hp ↦ ?_⟩
        rw [graph,if_neg hl'.not_ge] at hp
        have hd := (hdist (hm.trans_le (min_le_right _ _))).trans
          (positive_support_bound hl' hs.1 hp j)
        exact ((hs.2.trans_le (min_le_left _ _)).not_ge (by simpa only [mul_comm] using (le_div_iff₀ hl').mp hd)).elim

/-- The half-atom height bounds every joint zero-scale trace toward
shape minus one, including shape and location drifting with scale. -/
theorem fitted_half_atom_joint_upper {n : ℕ} (x : Fin n → ℝ) (t : ℝ)
    (hk : (n : ℝ) = 2*TLCollapse.multiplicity x t) (a m s : ℕ → ℝ) (p : ℕ → Fin n → ℝ)
    (ha : ∀ᶠ j in atTop, a j ∈ Ioc (0 : ℝ) 1) (hs : ∀ j, 0 < s j)
    (hp : ∀ j, (m j,p j) ∈ graph x (-(a j)) (s j))
    (hA : Tendsto a atTop (𝓝 1)) (hM : Tendsto m atTop (𝓝 t))
    (hS : Tendsto s atTop (𝓝 0)) :
    let B := ∏ j, if x j = t then weight (-1) (1/2) else 1/|x j-t|^2
    ∀ c > B, ∀ᶠ j in atTop, graphLikelihood (-(a j)) (s j) (m j,p j) < c := by
  classical
  intro B c hc
  let S := Finset.univ.filter (fun j : Fin n ↦ x j = t)
  let T := Finset.univ.filter (fun j : Fin n ↦ x j ≠ t)
  let C (j : ℕ) := (weight (-(a j)) (1/2))^S.card *
    (∏ k ∈ T, 1/(a j*|x k-m j|)^((a j+1)/(a j)))
  have hcard : (S.card : ℝ) + T.card = n := by
    exact_mod_cast (show S.card+T.card=n from by
      simpa [S,T] using Finset.card_filter_add_card_filter_not
        (s := Finset.univ) (fun j : Fin n ↦ x j = t))
  have hcard' : (S.card : ℝ) = T.card := by
    change (n : ℝ) = 2*(S.card : ℝ) at hk
    linarith
  have hw : Tendsto (fun j ↦ weight (-(a j)) (1/2)) atTop (𝓝 (weight (-1) (1/2))) := by
    have h₁ : Tendsto (fun j ↦ (1/2 : ℝ)^(1+a j)) atTop (𝓝 ((1/2 : ℝ)^(1+(1:ℝ)))) :=
      tendsto_const_nhds.rpow (tendsto_const_nhds.add hA) (Or.inl (by norm_num))
    have h₂ (v : ℝ) (hv : 0 < v) : weight (-v) (1/2) =
        (1/2 : ℝ)^(1+v)*(1/2 : ℝ)^(1+v)/((1/2 : ℝ)^(1+v)+(1/2 : ℝ)^(1+v)) := by
      rw [weight,if_pos (by linarith : -v < 1),sub_neg_eq_add,show (1:ℝ)-1/2=1/2 by norm_num]
    rw [h₂ 1 zero_lt_one]
    apply ((h₁.mul h₁).div (h₁.add h₁) (by positivity)).congr'
    filter_upwards [ha] with j hj
    rw [h₂ (a j) hj.1]
    rfl
  have htail (k : Fin n) (hk : k ∈ T) : Tendsto
      (fun j ↦ 1/(a j*|x k-m j|)^((a j+1)/(a j))) atTop (𝓝 (1/|x k-t|^2)) := by
    have hd := abs_pos.mpr (sub_ne_zero.mpr (Finset.mem_filter.mp hk).2)
    have hD : Tendsto (fun j ↦ a j*|x k-m j|) atTop (𝓝 (1*|x k-t|)) :=
      hA.mul ((tendsto_const_nhds (x := x k)).sub hM).abs
    have hR : Tendsto (fun j ↦ (a j+1)/(a j)) atTop (𝓝 (((1:ℝ)+1)/1)) :=
      (hA.add tendsto_const_nhds).div hA one_ne_zero
    have H := (tendsto_const_nhds (x := (1:ℝ))).div (hD.rpow hR (Or.inl (mul_pos zero_lt_one hd).ne'))
      (rpow_pos_of_pos (mul_pos zero_lt_one hd) _).ne'
    simpa only [Pi.div_def,one_mul,div_one,show (1 : ℝ)+1=2 by norm_num,rpow_two] using H
  have hBt : (weight (-1) (1/2))^S.card*(∏ k ∈ T, 1/|x k-t|^2) = B := by
    dsimp [B]
    rw [← Finset.prod_filter_mul_prod_filter_not Finset.univ (fun k ↦ x k = t)]
    congr 1
    · rw [← Finset.prod_const]
      exact Finset.prod_congr rfl (fun k hk ↦ by simp [(Finset.mem_filter.mp hk).2])
    · exact Finset.prod_congr rfl (fun k hk ↦ by simp [(Finset.mem_filter.mp hk).2])
  have hlim : Tendsto C atTop (𝓝 B) :=
    hBt ▸ (hw.pow S.card).mul (tendsto_finsetProd T htail)
  have hnear : ∀ᶠ j in atTop, ∀ k ∈ T, x k ≠ m j := by
    apply (eventually_all_finset T).mpr
    intro k hk
    have H : t ∈ ({x k} : Set ℝ)ᶜ := (Finset.mem_filter.mp hk).2.symm
    exact (hM.eventually (isClosed_singleton.isOpen_compl.mem_nhds H)).mono
      (fun j hj ↦ Ne.symm hj)
  filter_upwards [hlim.eventually (Iio_mem_nhds hc),hnear,hS.eventually
    (Iio_mem_nhds (show (0:ℝ) < 1 by norm_num)),ha] with j hj hnear hscale ha'
  let v := a j
  let σ := s j
  let μ := m j
  have hv : 0 < v := ha'.1
  have hσ : 0 < σ := hs j
  have hq := hp j
  rw [graph,if_pos (neg_nonpos.mpr hv.le)] at hq
  have hl (k : Fin n) : Q (-v) (p j k) = (x k-μ)/σ := (eq_div_iff hσ.ne').mpr (by
    have H := (hq k).2
    change μ+σ*Q (-v) (p j k)=x k at H
    rw [mul_comm]
    linarith)
  have hW (k : Fin n) := negative_modal hv (hq k).1
  have hf (k : Fin n) : 0 ≤ weight (-v) (p j k)/σ := div_nonneg (hW k).2.1 hσ.le
  have hx : 0 ≤ (T.card : ℝ)/v-S.card := by
    rw [hcard']
    apply sub_nonneg.mpr
    apply (le_div_iff₀ hv).mpr
    exact mul_le_of_le_one_right (by positivity) ha'.2
  calc
    graphLikelihood (-(a j)) (s j) (m j,p j) =
        (∏ k ∈ S, weight (-v) (p j k)/σ)*(∏ k ∈ T, weight (-v) (p j k)/σ) :=
      (Finset.prod_filter_mul_prod_filter_not _ _ _).symm
    _ ≤ ((weight (-v) (1/2))/σ)^S.card *
        (∏ k ∈ T, (1/(v*|x k-μ|)^((v+1)/v))*σ^(1/v : ℝ)) := by
      apply mul_le_mul
      · rw [← Finset.prod_const]
        exact Finset.prod_le_prod₀ (fun k _ ↦ hf k)
          (fun k _ ↦ div_le_div_of_nonneg_right (hW k).2.2.1 hσ.le)
      · exact Finset.prod_le_prod₀ (fun k _ ↦ hf k) (fun k hk ↦
          (fixed_negative_bounds hv hσ (hq k).1 (hl k)).2.2 (sub_ne_zero.mpr (hnear k hk)))
      · exact Finset.prod_nonneg (fun k _ ↦ hf k)
      · exact pow_nonneg (div_nonneg (negative_modal hv
          (show (1/2 : ℝ) ∈ Ioo 0 1 by norm_num)).1.le hσ.le) _
    _ = C j * σ^((T.card : ℝ)/v-S.card) := by
      rw [Finset.prod_mul_distrib,Finset.prod_const,← rpow_mul_natCast hσ.le,div_pow,
        rpow_sub hσ,rpow_natCast,show (1/v : ℝ)*(T.card : ℝ)=T.card/v by ring]
      dsimp [C,v,μ]
      ring
    _ ≤ C j := by
      have hC : 0 ≤ C j := mul_nonneg
        (pow_nonneg (negative_modal hv (show (1/2 : ℝ) ∈ Ioo 0 1 by norm_num)).1.le _)
        (Finset.prod_nonneg fun k _ ↦ by positivity)
      simpa only [mul_one] using mul_le_mul_of_nonneg_left
        (rpow_le_one hσ.le hscale.le hx) hC
    _ < c := hj

private theorem negative_mode_formula {a : ℝ} (ha : 0 < a) :
    weight (-a) (1/2) = (2:ℝ)^(-a-2) := by
  rw [weight,ite_eq_left (by linarith : -a < 1),sub_neg_eq_add,
    show (1:ℝ)-1/2=1/2 by norm_num]
  let z := (1/2 : ℝ)^(1+a)
  have hz : 0 < z := rpow_pos_of_pos (by norm_num) _
  change z*z/(z+z) = _
  have he : z*z/(z+z) = z/2 := by field_simp; ring
  rw [he]
  dsimp [z]
  rw [show (1/2 : ℝ)=(2:ℝ)⁻¹ by norm_num,inv_rpow (by norm_num : (0:ℝ) ≤ 2),
    ← rpow_neg (by norm_num : (0:ℝ) ≤ 2),
    show -a-2 = -(1+a) + (-1 : ℝ) by ring, rpow_add (by norm_num : (0:ℝ) < 2),
    rpow_neg_one,div_eq_mul_inv]

private theorem paired_tail_coefficient {a d s : ℝ} (ha₁ : 1/2 ≤ a) (ha₂ : a ≤ 1)
    (hd : 0 < d) (hs : 0 < s) (hcut : s/(a*d) ≤ exp (-(4+log 2))) :
    weight (-a) (1/2) * (1/(a*d)^((a+1)/a)) * s^(1/a-1) ≤
      weight (-1) (1/2) * (1/d^2) := by
  have ha : 0 < a := (by norm_num : (0:ℝ) < 1/2).trans_le ha₁
  let e := 1/a-1
  have heq : e = (1-a)/a := by dsimp [e]; field_simp
  have he : 1-a ≤ e := by
    rw [heq]
    apply (le_div_iff₀ ha).mpr
    exact mul_le_of_le_one_right (sub_nonneg.mpr ha₂) ha₂
  have he' : 0 ≤ e := (sub_nonneg.mpr ha₂).trans he
  have hlogA : -log a ≤ 2*(1-a) := by
    have h := log_le_sub_one_of_pos (inv_pos.mpr ha)
    rw [log_inv] at h
    have H : a⁻¹ - 1 ≤ 2*(1-a) := by
      rw [← one_div,show 1/a-1=(1-a)/a from heq]
      apply (div_le_iff₀ ha).mpr
      nlinarith [mul_nonneg (sub_nonneg.mpr ha₂) (show 0 ≤ 2*a-1 by linarith)]
    exact h.trans H
  have hk : 0 ≤ 4+log 2 := by linarith [log_pos (by norm_num : (1:ℝ) < 2)]
  have hrs := log_le_log (div_pos hs (mul_pos ha hd)) hcut
  rw [log_exp] at hrs
  have H : e*log (s/(a*d)) ≤ (1-a)*(-(4+log 2)) :=
    (mul_le_mul_of_nonneg_left hrs he').trans (mul_le_mul_of_nonpos_right he (neg_nonpos.mpr hk))
  rw [log_div hs.ne' (mul_pos ha hd).ne',log_mul ha.ne' hd.ne'] at H
  have hlog : (1-a)*log 2 - 2*log a + e*(log s-(log a+log d)) ≤ 0 := by
    linarith [H,hlogA]
  rw [negative_mode_formula ha,negative_mode_formula zero_lt_one]
  apply (log_le_log_iff (by positivity) (by positivity)).mp
  have hL₁ : log (1/(a*d)^((a+1)/a)) = -(((a+1)/a) * (log a+log d)) := by
    rw [log_div one_ne_zero (rpow_pos_of_pos (mul_pos ha hd) _).ne',log_one,zero_sub,
      log_rpow (mul_pos ha hd),log_mul ha.ne' hd.ne']
  have hL₂ : log (1/d^2) = -(2*log d) := by
    rw [log_div one_ne_zero (pow_pos hd _).ne',log_one,zero_sub,log_pow]
    norm_num
  rw [log_mul (by positivity : (2:ℝ)^(-a-2)*(1/(a*d)^((a+1)/a)) ≠ 0)
      (rpow_pos_of_pos hs _).ne',
    log_mul (rpow_pos_of_pos (by norm_num : (0:ℝ)<2) _).ne' (by positivity),
    hL₁,log_rpow (by norm_num : (0:ℝ)<2),log_rpow hs,
    log_mul (rpow_pos_of_pos (by norm_num : (0:ℝ)<2) _).ne' (by positivity),
    hL₂,log_rpow (by norm_num : (0:ℝ)<2)]
  have hr : (a+1)/a = 2+e := by dsimp [e]; field_simp; ring
  rw [hr]
  change (-a-2)*log 2 + -((2+e)*(log a+log d)) + e*log s ≤ (-(1:ℝ)-2)*log 2 + -(2*log d)
  linarith [hlog]

private theorem negative_weight_joint {a p : ℝ} (ha : 0 < a) (hp : p ∈ Icc 0 1) :
    ContinuousAt (fun z : ℝ × ℝ ↦ weight (-z.1) z.2) (a,p) := by
  have hA : Tendsto (fun z : ℝ × ℝ ↦ 1+z.1) (𝓝 (a,p)) (𝓝 (1+a)) :=
    tendsto_const_nhds.add continuousAt_fst
  have hp₁ : Tendsto Prod.snd (𝓝 (a,p)) (𝓝 p) := continuousAt_snd
  have hp₂ : Tendsto (fun z : ℝ × ℝ ↦ 1-z.2) (𝓝 (a,p)) (𝓝 (1-p)) :=
    tendsto_const_nhds.sub continuousAt_snd
  have u := hp₁.rpow hA (Or.inr (by positivity))
  have v := hp₂.rpow hA (Or.inr (by positivity))
  have hsum : 0 < p^(1+a)+(1-p)^(1+a) := by
    rcases hp.2.eq_or_lt with h | h
    · rw [h,one_rpow]; exact add_pos_of_pos_of_nonneg zero_lt_one (rpow_nonneg (by norm_num) _)
    · exact add_pos_of_nonneg_of_pos (rpow_nonneg hp.1 _) (rpow_pos_of_pos (sub_pos.mpr h) _)
  change Tendsto (fun z : ℝ × ℝ ↦ weight (-z.1) z.2) (𝓝 (a,p)) (𝓝 (weight (-a) p))
  rw [weight,ite_eq_left (by linarith : -a < 1),sub_neg_eq_add]
  apply ((u.mul v).div (u.add v) hsum.ne').congr'
  filter_upwards [continuousAt_fst.eventually (Ioi_mem_nhds ha)] with z hz
  rw [weight,ite_eq_left (by linarith : -z.1 < 1),sub_neg_eq_add]
  rfl

private theorem uniform_radial_loss_near_floor :
    ∃ δ > (0:ℝ), δ ≤ 1/2 ∧ ∃ α ∈ Ico (0:ℝ) 1,
      ∀ a ∈ Icc (1/2:ℝ) 1, |a-1| < δ → ∀ p ∈ Ioo (0:ℝ) 1,
        1/a ≤ |Q (-a) p| → weight (-a) p ≤ α*weight (-a) (1/2) := by
  have hQ : ContinuousAt (fun r : ℝ × ℝ ↦ Q (-r.1) r.2) (1,1/2) := by
    have H : ContinuousAt (fun z : ℝ × ℝ ↦ Q z.1 z.2) ((-1:ℝ),(1/2:ℝ)) :=
      (AE4TukeyLambda.quantileExtended_analytic (-1) (1/2) (by norm_num)).continuousAt
    have H' : ContinuousAt (fun z : ℝ × ℝ ↦ (-z.1,z.2)) ((1:ℝ),(1/2:ℝ)) :=
      continuousAt_fst.neg.prodMk continuousAt_snd
    exact H.comp (x := ((1:ℝ),(1/2:ℝ))) H'
  have hzero : Q (-1) (1/2) = 0 := by
    rw [Q,ite_eq_right (by norm_num : (-1:ℝ) ≠ 0),quantile,
      show (1:ℝ)-1/2=1/2 by norm_num,sub_self,zero_div]
  have hnear : ∀ᶠ z : ℝ × ℝ in 𝓝 (1,1/2), |Q (-z.1) z.2| < 1 :=
    hQ.abs.eventually (Iio_mem_nhds (by change |Q (-1) (1/2)| < 1; rw [hzero,abs_zero]; norm_num))
  obtain ⟨ε,hε,hball⟩ := Metric.mem_nhds_iff.mp hnear
  let δ := min ε (1/4)
  have hδ : 0 < δ := lt_min hε (by norm_num)
  let K := Icc (1/2:ℝ) 1 ×ˢ (Icc (0:ℝ) 1 ∩ {p | δ ≤ |p-1/2|})
  let R (z : ℝ × ℝ) := weight (-z.1) z.2 / weight (-z.1) (1/2)
  have hK : IsCompact K := isCompact_Icc.prod (isCompact_Icc.inter_right
    (isClosed_le continuous_const ((continuous_id.sub continuous_const).abs)))
  have h₀ : ((1:ℝ), (0:ℝ)) ∈ K := by
    refine ⟨by norm_num,by norm_num,?_⟩
    change δ ≤ |(0:ℝ)-1/2|
    norm_num
    exact (min_le_right ε (1/4)).trans (by norm_num)
  have hC : ContinuousOn R K := by
    intro z hz
    have ha : 0 < z.1 := (by norm_num : (0:ℝ) < 1/2).trans_le hz.1.1
    have hm := negative_modal ha (show (1/2:ℝ) ∈ Ioo 0 1 by norm_num)
    apply ContinuousAt.continuousWithinAt
    exact (negative_weight_joint ha hz.2.1).div
      ((negative_weight_joint ha (show (1/2:ℝ) ∈ Icc 0 1 by norm_num)).comp
        (f := fun z : ℝ × ℝ ↦ (z.1,(1/2:ℝ)))
        (continuousAt_fst.prodMk continuousAt_const)) hm.1.ne'
  obtain ⟨z,hz,hm⟩ := hK.exists_isMaxOn ⟨_,h₀⟩ hC
  have hwzero {a p : ℝ} (ha : 0 < a) (h : p=0 ∨ p=1) : weight (-a) p = 0 := by
    rcases h with rfl | rfl <;>
      simp [weight,show -a < 1 by linarith,zero_rpow (show (1:ℝ)+a≠0 by linarith)]
  have ha : 0 < z.1 := (by norm_num : (0:ℝ) < 1/2).trans_le hz.1.1
  have hM := (negative_modal ha (show (1/2:ℝ) ∈ Ioo 0 1 by norm_num)).1
  have hα₀ : 0 ≤ R z := by
    have h := hm h₀
    change weight (-1) 0 / weight (-1) (1/2) ≤ R z at h
    rwa [hwzero zero_lt_one (.inl rfl),zero_div] at h
  have hα₁ : R z < 1 := by
    by_cases h : z.2 ∈ Ioo (0:ℝ) 1
    · apply (div_lt_one hM).mpr
      apply (negative_modal ha h).2.2.2
      intro he
      have hh : δ ≤ |z.2-1/2| := hz.2.2
      exact hδ.not_ge (by simpa [he] using hh)
    · have he : z.2=0 ∨ z.2=1 := by
        by_contra! H
        exact h ⟨hz.2.1.1.lt_of_ne H.1.symm,hz.2.1.2.lt_of_ne H.2⟩
      change weight (-z.1) z.2 / weight (-z.1) (1/2) < 1
      rw [hwzero ha he,zero_div]
      exact zero_lt_one
  refine ⟨δ,hδ,(min_le_right ε (1/4)).trans (by norm_num),R z,⟨hα₀,hα₁⟩,?_⟩
  intro a ha hA p hp hP
  have ha' : 0 < a := (by norm_num : (0:ℝ) < 1/2).trans_le ha.1
  have hband : δ ≤ |p-1/2| := by
    by_contra! H
    have hmem : (a,p) ∈ Metric.ball (1,1/2) ε := by
      rw [Metric.mem_ball,Prod.dist_eq,Real.dist_eq,Real.dist_eq,max_lt_iff]
      exact ⟨hA.trans_le (min_le_left _ _),H.trans_le (min_le_left _ _)⟩
    have hlt : |Q (-a) p| < 1 := hball hmem
    have h1 : 1 ≤ 1/a := (le_div_iff₀ ha').mpr (by simpa using ha.2)
    exact hlt.not_ge (h1.trans hP)
  have H := hm (show (a,p) ∈ K from ⟨ha,Ioo_subset_Icc_self hp,hband⟩)
  exact (div_le_iff₀ (negative_modal ha' hp).1).mp H

/-- A uniform strict collar at a half atom near the fitted lower shape
endpoint. This treats center drift below and above the scale-dependent
threshold separately. -/
theorem fitted_half_floor_collar {n : ℕ} (x : Fin n → ℝ) (t : ℝ) (hn : 0 < n)
    (hk : (n:ℝ)=2*TLCollapse.multiplicity x t) :
    let B := ∏ j, if x j = t then weight (-1) (1/2) else 1/|x j-t|^2
    ∃ δ > 0, ∀ a ≤ 1, |a-1| < δ → ∀ s ∈ Ioo (0:ℝ) δ, ∀ m, |m-t| < δ →
      ∀ p : Fin n → ℝ, (m,p) ∈ graph x (-a) s → graphLikelihood (-a) s (m,p) < B := by
  classical
  intro B
  let S := Finset.univ.filter (fun j : Fin n ↦ x j = t)
  let T := Finset.univ.filter (fun j : Fin n ↦ x j ≠ t)
  have hcount : S.card+T.card=n := by
    simpa [S,T] using Finset.card_filter_add_card_filter_not
      (s := Finset.univ) (fun j : Fin n ↦ x j = t)
  have hcount' : n = 2*S.card := by exact_mod_cast hk
  have hk' : S.card=T.card := by omega
  have hT : T.Nonempty := Finset.card_pos.mp (by omega)
  have hB : B = ∏ j ∈ T, weight (-1) (1/2)*(1/|x j-t|^2) := by
    dsimp [B]
    rw [← Finset.prod_filter_mul_prod_filter_not Finset.univ (fun j ↦ x j = t),
      Finset.prod_mul_distrib,Finset.prod_const,← hk']
    congr 1
    · rw [← Finset.prod_const]
      exact Finset.prod_congr rfl (fun j hj ↦ by simp [(Finset.mem_filter.mp hj).2])
    · exact Finset.prod_congr rfl (fun j hj ↦ by simp [(Finset.mem_filter.mp hj).2])
  obtain ⟨i,hi,hmin⟩ := T.exists_min_image (fun j ↦ |x j-t|) hT
  let d := |x i-t|
  have hd : 0 < d := abs_pos.mpr (sub_ne_zero.mpr (Finset.mem_filter.mp hi).2)
  obtain ⟨ε,hε,hε₁,α,hα,hloss⟩ := uniform_radial_loss_near_floor
  let β := 1-(1-α)/4
  have hβ : 1/2 ≤ β := by dsimp [β]; linarith [hα.1,hα.2]
  have hβ' : α < β^2 := by dsimp [β]; nlinarith [hα.1,hα.2,sq_nonneg (1-α)]
  let η := d*(1-α)/4
  let τ := d/4*exp (-(4+log 2))
  let δ := min ε (min η τ)
  have hδ : 0 < δ := lt_min hε (lt_min
    (div_pos (mul_pos hd (sub_pos.mpr hα.2)) (by norm_num)) (by positivity))
  refine ⟨δ,hδ,fun a ha hA s hs m hm p hp ↦ ?_⟩
  have hδ₁ : δ ≤ ε := min_le_left _ _
  have hδ₂ : δ ≤ η := (min_le_right _ _).trans (min_le_left _ _)
  have hδ₃ : δ ≤ τ := (min_le_right _ _).trans (min_le_right _ _)
  have ha₁ : 1/2 ≤ a := by
    have H := (abs_lt.mp hA).1
    linarith
  have ha' : 0 < a := (by norm_num : (0:ℝ) < 1/2).trans_le ha₁
  have hs' := hs.1
  let W := weight (-a) (1/2)
  have hW : 0 < W := (negative_modal ha' (show (1/2:ℝ) ∈ Ioo 0 1 by norm_num)).1
  have hw₁ : 0 < weight (-1) (1/2) := (negative_modal zero_lt_one
    (show (1/2:ℝ) ∈ Ioo 0 1 by norm_num)).1
  rw [graph,ite_eq_left (neg_nonpos.mpr ha'.le)] at hp
  have hq (j : Fin n) : Q (-a) (p j)=(x j-m)/s := (eq_div_iff hs'.ne').mpr (by
    rw [mul_comm]
    have H := (hp j).2
    change m+s*Q (-a) (p j)=x j at H
    linarith)
  have hfac (j : Fin n) : 0 < weight (-a) (p j)/s := by
    have h₁ := (hp j).1.1
    have h₂ := sub_pos.mpr (hp j).1.2
    rw [weight,ite_eq_left (by linarith : -a < 1)]
    positivity
  let r := (a+1)/a
  have hr : 0 < r := by dsimp [r]; positivity
  have hcut {y : ℝ} (hy : d/2 ≤ y) : s/(a*y) ≤ exp (-(4+log 2)) := by
    have hy' : 0 < y := (half_pos hd).trans_le hy
    apply (div_le_iff₀ (mul_pos ha' hy')).mpr
    have hbase : d/4 ≤ a*y := by
      nlinarith [mul_le_mul ha₁ hy (half_pos hd).le ha'.le]
    have H : τ ≤ (a*y)*exp (-(4+log 2)) :=
      mul_le_mul_of_nonneg_right hbase (exp_pos _).le
    exact (hs.2.trans_le hδ₃).le.trans (H.trans_eq (mul_comm _ _))
  have hpack (w : ℝ) (y : Fin n → ℝ) :
      (w/s)^S.card*(∏ j ∈ T, (1/(a*y j)^r)*s^(1/a : ℝ)) =
        ∏ j ∈ T, w*(1/(a*y j)^r)*s^(1/a-1) := by
    simp only [Finset.prod_mul_distrib,Finset.prod_const,div_pow,rpow_sub hs',rpow_one,mul_pow,hk']
    ring
  have hsplit : graphLikelihood (-a) s (m,p) =
      (∏ j ∈ S, weight (-a) (p j)/s)*(∏ j ∈ T, weight (-a) (p j)/s) :=
    (Finset.prod_filter_mul_prod_filter_not _ _ _).symm
  rw [hB,hsplit]
  by_cases hslow : a*|m-t| ≤ s
  · have hcent : (∏ j ∈ S, weight (-a) (p j)/s) ≤ (W/s)^S.card := by
      rw [← Finset.prod_const]
      exact Finset.prod_le_prod₀ (fun j _ ↦ (hfac j).le) (fun j _ ↦
        div_le_div_of_nonneg_right (negative_modal ha' (hp j).1).2.2.1 hs'.le)
    have hremote : (∏ j ∈ T, weight (-a) (p j)/s) <
          ∏ j ∈ T, (1/(a*|x j-t|)^r)*s^(1/a : ℝ) := by
      apply Finset.prod_lt_prod_of_nonempty₀ (fun j _ ↦ hfac j) _ hT
      intro j hj
      have H := shifted_tail ha' hs' (hp j).1 (hq j)
      refine H.trans_le (mul_le_mul_of_nonneg_right ?_ (rpow_nonneg hs'.le _))
      have htri : |x j-t| ≤ |x j-m|+|m-t| := by
        convert abs_add_le (x j-m) (m-t) using 2
        ring
      have hc : a*|x j-t| ≤ a*|x j-m|+s := by
        nlinarith [mul_le_mul_of_nonneg_left htri ha'.le]
      have hj' : 0 < |x j-t| := hd.trans_le (hmin j hj)
      exact one_div_le_one_div_of_le (rpow_pos_of_pos (mul_pos ha' hj') _)
        (rpow_le_rpow (by positivity) hc hr.le)
    have H := (mul_le_mul_of_nonneg_right hcent (Finset.prod_nonneg fun j _ ↦ (hfac j).le)).trans_lt
      (mul_lt_mul_of_pos_left hremote (pow_pos (div_pos hW hs') _))
    rw [hpack W (fun j ↦ |x j-t|)] at H
    apply H.trans_le
    apply Finset.prod_le_prod₀ (fun j _ ↦ by positivity)
    intro j hj
    have hd' : 0 < |x j-t| := hd.trans_le (hmin j hj)
    exact paired_tail_coefficient ha₁ ha hd' hs' (hcut (by linarith [hmin j hj]))
  · have hcent : (∏ j ∈ S, weight (-a) (p j)/s) ≤ (α*W/s)^S.card := by
      rw [← Finset.prod_const]
      apply Finset.prod_le_prod₀ (fun j _ ↦ (hfac j).le)
      intro j hj
      apply div_le_div_of_nonneg_right _ hs'.le
      apply hloss a ⟨ha₁,ha⟩ (hA.trans_le hδ₁) (p j) (hp j).1
      rw [hq,abs_div,abs_of_pos hs',(Finset.mem_filter.mp hj).2,abs_sub_comm t m]
      exact (div_le_div_iff₀ ha' hs').mpr (by linarith [lt_of_not_ge hslow])
    have hdist (j : Fin n) (hj : j ∈ T) : β*|x j-t| ≤ |x j-m| := by
      have htri : |x j-t| ≤ |x j-m|+|m-t| := by
        convert abs_add_le (x j-m) (m-t) using 2
        ring
      have H := (hm.trans_le hδ₂).le.trans
        (div_le_div_of_nonneg_right (mul_le_mul_of_nonneg_right (hmin j hj)
          (sub_nonneg.mpr hα.2.le)) (by norm_num : (0:ℝ) ≤ 4))
      dsimp [β] at *
      linarith
    have hdist' (j : Fin n) (hj : j ∈ T) : d/2 ≤ |x j-m| := by
      have H := mul_le_mul hβ (hmin j hj) hd.le ((by norm_num : (0:ℝ) ≤ 1/2).trans hβ)
      linarith [hdist j hj]
    have hremote : (∏ j ∈ T, weight (-a) (p j)/s) ≤
          ∏ j ∈ T, (1/(a*|x j-m|)^r)*s^(1/a : ℝ) :=
      Finset.prod_le_prod₀ (fun j _ ↦ (hfac j).le) (fun j hj ↦
        (fixed_negative_bounds ha' hs' (hp j).1 (hq j)).2.2 (abs_pos.mp ((half_pos hd).trans_le (hdist' j hj))))
    have H := mul_le_mul hcent hremote (Finset.prod_nonneg fun j _ ↦ (hfac j).le)
      (pow_nonneg (div_nonneg (mul_nonneg hα.1 hW.le) hs'.le) _)
    rw [hpack (α*W) (fun j ↦ |x j-m|)] at H
    apply H.trans_lt
    by_cases hαz : α=0
    · rw [hαz,zero_mul]
      simp [zero_pow (Finset.card_pos.mpr hT).ne']
      apply Finset.prod_pos
      intro j hj
      exact mul_pos (by simpa only [one_div] using hw₁) (inv_pos.mpr
        (sq_pos_of_ne_zero (sub_ne_zero.mpr (Finset.mem_filter.mp hj).2)))
    · apply Finset.prod_lt_prod_of_nonempty₀ _ _ hT
      · intro j hj
        have hd' := (half_pos hd).trans_le (hdist' j hj)
        have hαp := hα.1.lt_of_ne (Ne.symm hαz)
        positivity
      · intro j hj
        have ht' := hd.trans_le (hmin j hj)
        have hm' := (half_pos hd).trans_le (hdist' j hj)
        calc
          _ = α*(W*(1/(a*|x j-m|)^r)*s^(1/a-1)) := by ring
          _ ≤ α*(weight (-1) (1/2)*(1/|x j-m|^2)) :=
            mul_le_mul_of_nonneg_left (paired_tail_coefficient ha₁ ha hm' hs' (hcut (hdist' j hj))) hα.1
          _ < _ := by
            have hden : α*|x j-t|^2 < |x j-m|^2 := by
              have H := mul_lt_mul_of_pos_right hβ' (sq_pos_of_pos ht')
              have H' := (sq_le_sq₀ (mul_nonneg (by linarith) ht'.le) hm'.le).mpr (hdist j hj)
              rw [mul_pow] at H'
              exact H.trans_le H'
            rw [← mul_assoc,mul_one_div,mul_one_div]
            apply (div_lt_div_iff₀ (sq_pos_of_pos hm') (sq_pos_of_pos ht')).mpr
            nlinarith [mul_lt_mul_of_pos_left hden hw₁]

end UnivariateML.TL3HeldLambda
end
