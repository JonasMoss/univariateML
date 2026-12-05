module

public import Asymptotics.Families.TukeyLambdaEdges
import all Asymptotics.Families.TukeyLambdaEdges
public import Asymptotics.Threshold.Uniform
import all Asymptotics.Threshold.Uniform
import all UnivariateML.Family.LocScaleTukeyLambda
import all UnivariateML.Family.AE10TukeyLambda
import Mathlib.Analysis.Calculus.MeanValue
import all UnivariateML.Family.Endpoint

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real

namespace Asymptotics.TukeyLambdaRegular
open UnivariateML.LocScaleTukeyLambda

/-- For every held shape above one, the product of quantile and
reciprocal derivative is strictly increasing, including the support
contacts. Thus a scale increase decreases the density at fixed
nonzero residual, even when the standardized density itself is
increasing towards the centre. -/
theorem quantile_weight_strictMono {l : ℝ} (hl : 1<l) :
    StrictMonoOn (fun u ↦ quantile l u*weight l u) (Icc 0 1) := by
  have hl0 : 0<l := by linarith
  apply strictMonoOn_of_deriv_pos (convex_Icc _ _)
  · exact (quantile_continuous hl0).continuousOn.mul (weight_continuousOn l)
  · intro u hu
    rw [interior_Icc] at hu
    let D := u^(l-1)+(1-u)^(l-1)
    let A := u^l-(1-u)^l
    let B := u^(l-2)-(1-u)^(l-2)
    have hu0 : 0<u := hu.1
    have hv0 : 0<1-u := sub_pos.mpr hu.2
    have hD : 0<D := add_pos (rpow_pos_of_pos hu0 _) (rpow_pos_of_pos hv0 _)
    have hq : HasDerivAt (quantile l) D u := by
      have h := UnivariateML.AE10TukeyLambda.quantile_deriv (l:=l) hu
      have he : UnivariateML.AE4TukeyLambda.quantileExtended l=quantile l := by
        funext t
        simp [UnivariateML.AE4TukeyLambda.quantileExtended,hl0.ne',quantile]
      rw [he] at h
      exact h
    have hd : HasDerivAt (fun t : ℝ ↦ t^(l-1)+(1-t)^(l-1)) ((l-1)*B) u := by
      have h1 := Real.hasDerivAt_rpow_const (x:=u) (p:=l-1) (Or.inl hu0.ne')
      have h2 := (Real.hasDerivAt_rpow_const (x:=1-u) (p:=l-1) (Or.inl hv0.ne')).comp u
        ((hasDerivAt_id u).const_sub 1)
      convert h1.add h2 using 1
      · rfl
      · dsimp [B]
        rw [show l-1-1=l-2 by ring]
        ring
    have hw : HasDerivAt (weight l) (-((l-1)*B)/D^2) u := by
      have H := hd.inv hD.ne'
      convert H using 1
      · funext t
        simp [weight,not_lt.mpr hl.le,hl.ne',one_div]
    have hF := hq.mul hw
    change 0<deriv (quantile l*weight l) u
    rw [hF.deriv]
    have hAlg : D^2-A*B = u^(l-2)*(1-u)^(l-2) := by
      have h1 (x : ℝ) (hx : 0<x) : x^(l-1)=x^(l-2)*x := by
        rw [show l-1=l-2+1 by ring,rpow_add hx,rpow_one]
      have h2 (x : ℝ) (hx : 0<x) : x^l=x^(l-2)*x^2 := by
        calc
          x^l = x^(l-2+2) := by congr 1; ring
          _ = _ := by rw [rpow_add hx]; norm_cast
      dsimp [D,A,B]
      rw [h1 u hu0,h1 (1-u) hv0,h2 u hu0,h2 (1-u) hv0]
      ring
    have hAB : 0<D^2-A*B := by rw [hAlg]; positivity
    have hwval : weight l u=D⁻¹ := by simp [weight,not_lt.mpr hl.le,hl.ne',D,one_div]
    have hqval : quantile l u=A/l := rfl
    rw [hwval,hqval,mul_inv_cancel₀ hD.ne']
    have he : 1 + A/l * (-((l-1)*B)/D^2) =
        (D^2+(l-1)*(D^2-A*B))/(l*D^2) := by field_simp; ring
    rw [he]
    exact div_pos (add_pos (sq_pos_of_pos hD) (mul_pos (sub_pos.mpr hl) hAB))
      (mul_pos hl0 (sq_pos_of_pos hD))


private theorem quantile_reflect (l u : ℝ) :
    quantile l (1-u) = -quantile l u := by
  unfold quantile
  rw [sub_sub_cancel]
  ring

private theorem weight_reflect (l u : ℝ) :
    weight l (1-u)=weight l u := by
  unfold weight
  rw [sub_sub_cancel]
  split_ifs <;> ring

/-- At all compatible held-location graph points, likelihood strictly
decreases with scale. This holds for every l>1, not just the U-shaped
range 1<l<2. -/
theorem graph_scale_strict {n : ℕ} (hn : 0<n) {l m s t : ℝ} (hl : 1<l)
    (hs : 0<s) (hst : s<t) (x : Fin n→ℝ) {p q : Fin n→ℝ}
    (hp : (m,p)∈heldScaleGraph x l s) (hq : (m,q)∈heldScaleGraph x l t) :
    graphLikelihood l t (m,q)<graphLikelihood l s (m,p) := by
  have hl0 : 0<l := by linarith
  have ht := hs.trans hst
  have hm := quantile_weight_strictMono hl
  have hw (u : ℝ) (hu : u∈Icc 0 1) : 0<weight l u :=
    (weight_pos hu).mpr (Or.inl (not_lt.mpr hl.le))
  have hmono := quantile_strictMonoOn hl0
  have hpos (u : ℝ) (hu : u∈Icc 0 1) : 0<weight l u/s := div_pos (hw u hu) hs
  have hlt (i : Fin n) : weight l (q i)/t < weight l (p i)/s := by
    have hpi := hp i
    have hqi := hq i
    change p i∈Icc 0 1 ∧ m+s*quantile l (p i)=x i at hpi
    change q i∈Icc 0 1 ∧ m+t*quantile l (q i)=x i at hqi
    rcases lt_trichotomy (x i) m with h | h | h
    · have hQp : quantile l (p i)<0 := by nlinarith [hpi.2]
      have hQq : quantile l (q i)<0 := by nlinarith [hqi.2]
      have hprod : quantile l (p i)<quantile l (q i) := by
        have he : quantile l (p i)=(x i-m)/s := (eq_div_iff hs.ne').mpr (by linarith [hpi.2])
        have he' : quantile l (q i)=(x i-m)/t := (eq_div_iff ht.ne').mpr (by linarith [hqi.2])
        rw [he,he']
        apply (div_lt_div_iff₀ hs ht).mpr
        exact mul_lt_mul_of_neg_left hst (sub_neg.mpr h)
      have hPQ : p i<q i := lt_of_not_ge (fun h ↦ hprod.not_ge (hmono.monotoneOn hqi.1 hpi.1 h))
      have hv := hm hpi.1 hqi.1 hPQ
      have he : quantile l (p i)*weight l (p i)=(x i-m)*(weight l (p i)/s) := by
        rw [show quantile l (p i)=(x i-m)/s from (eq_div_iff hs.ne').mpr (by linarith [hpi.2])]
        ring
      have he' : quantile l (q i)*weight l (q i)=(x i-m)*(weight l (q i)/t) := by
        rw [show quantile l (q i)=(x i-m)/t from (eq_div_iff ht.ne').mpr (by linarith [hqi.2])]
        ring
      dsimp only at hv
      rw [he,he'] at hv
      by_contra! hh
      exact hv.not_ge (mul_le_mul_of_nonpos_left hh (sub_nonpos.mpr h.le))
    · have hP : quantile l (p i)=0 := by
        have he : s*quantile l (p i)=0 := by linarith [hpi.2]
        exact (mul_eq_zero.mp he).resolve_left hs.ne'
      have hQ : quantile l (q i)=0 := by
        have he : t*quantile l (q i)=0 := by linarith [hqi.2]
        exact (mul_eq_zero.mp he).resolve_left ht.ne'
      have he := hmono.injOn hpi.1 hqi.1 (hP.trans hQ.symm)
      rw [he]
      exact div_lt_div_of_pos_left (hw _ hqi.1) hs hst
    · have hprod : quantile l (q i)<quantile l (p i) := by
        have he : quantile l (p i)=(x i-m)/s := (eq_div_iff hs.ne').mpr (by linarith [hpi.2])
        have he' : quantile l (q i)=(x i-m)/t := (eq_div_iff ht.ne').mpr (by linarith [hqi.2])
        rw [he,he']
        exact div_lt_div_of_pos_left (sub_pos.mpr h) hs hst
      have hQP : q i<p i := lt_of_not_ge (fun h ↦ hprod.not_ge (hmono.monotoneOn hpi.1 hqi.1 h))
      have hv := hm hqi.1 hpi.1 hQP
      have he : quantile l (p i)*weight l (p i)=(x i-m)*(weight l (p i)/s) := by
        rw [show quantile l (p i)=(x i-m)/s from (eq_div_iff hs.ne').mpr (by linarith [hpi.2])]
        ring
      have he' : quantile l (q i)*weight l (q i)=(x i-m)*(weight l (q i)/t) := by
        rw [show quantile l (q i)=(x i-m)/t from (eq_div_iff ht.ne').mpr (by linarith [hqi.2])]
        ring
      dsimp only at hv
      rw [he,he'] at hv
      exact (mul_lt_mul_iff_of_pos_left (sub_pos.mpr h)).mp hv
  unfold graphLikelihood
  exact Finset.prod_lt_prod_of_nonempty₀ (fun i _ ↦ div_pos (hw _ (hq i).1) ht)
    (fun i _ ↦ hlt i) ⟨⟨0,hn⟩,Finset.mem_univ _⟩

/-- For held l>1 and location, every global maximizer has the smallest
compatible scale (and this scale is attained by a unique graph point). -/
theorem held_location_scale_exact {n : ℕ} (hn : 0<n) {l m : ℝ} (hl : 1<l)
    (x : Fin n→ℝ) {j : Fin n} (hj : ∀ i, |x i-m| ≤ |x j-m|)
    (hpos : 0 < |x j-m|) :
    let s₀ := l * |x j-m|
    ∃ p : Fin n→ℝ, (m,p)∈heldScaleGraph x l s₀ ∧
      ∀ t>0, ∀ q : Fin n→ℝ, (m,q)∈heldScaleGraph x l t →
        graphLikelihood l t (m,q)≤graphLikelihood l s₀ (m,p) ∧
          (graphLikelihood l t (m,q)=graphLikelihood l s₀ (m,p) ↔ t=s₀ ∧ q=p) := by
  let s₀ := l * |x j-m|
  have hl0 : 0<l := by linarith
  have hs₀ : 0<s₀ := mul_pos hl0 hpos
  have he : s₀/l=|x j-m| := by dsimp [s₀]; field_simp
  obtain ⟨p,hp,huniq⟩ := (held_positive_shape_scale_location_graph x hl0 hs₀ m).mpr
    (by simpa [he] using hj)
  refine ⟨p,hp,?_⟩
  intro t ht q hq
  change graphLikelihood l t (m,q)≤graphLikelihood l s₀ (m,p) ∧
        (graphLikelihood l t (m,q)=graphLikelihood l s₀ (m,p) ↔ t=s₀ ∧ q=p)
  have hbound : ∀ i, |x i-m|≤t/l :=
    (held_positive_shape_scale_location_graph x hl0 ht m).mp ⟨q,hq,fun r hr ↦
      congrArg Prod.snd (graph_unique_quantiles hl0 ht hr hq rfl)⟩
  have ht0 : s₀≤t := by
    dsimp [s₀]
    rw [mul_comm]
    exact (le_div_iff₀ hl0).mp (hbound j)
  rcases ht0.eq_or_lt with rfl | hlt
  · have heq := huniq q hq
    subst q
    simp
  · have hstrict := graph_scale_strict hn hl hs₀ hlt x hp hq
    exact ⟨hstrict.le,by simp [hstrict.ne,hlt.ne']⟩


/-- The actual positive-shape distribution, defined by its quantile,
including held l>1 where the regular density wrapper is not used. -/
noncomputable def boundedQuantileLaw (m s l : ℝ) : Measure ℝ :=
  (Threshold.uniformLaw 0 1).map (fun u ↦ m+s*quantile l u)

theorem boundedQuantileLaw_probability (m s : ℝ) {l : ℝ} (hl : 0<l) :
    IsProbabilityMeasure (boundedQuantileLaw m s l) := by
  let := Threshold.uniformLaw_probability (by norm_num : (0:ℝ)<1)
  unfold boundedQuantileLaw
  exact Measure.isProbabilityMeasure_map_iff
    (((quantile_continuous hl).const_mul s).const_add m).measurable.aemeasurable |>.mpr inferInstance

noncomputable def scaleRadiusLaw (s l : ℝ) : Measure ℝ :=
  (Threshold.uniformLaw 0 1).map (fun u ↦ l*s*|quantile l u|)

theorem scaleRadiusLaw_probability (s : ℝ) {l : ℝ} (hl : 0<l) :
    IsProbabilityMeasure (scaleRadiusLaw s l) := by
  let := Threshold.uniformLaw_probability (by norm_num : (0:ℝ)<1)
  unfold scaleRadiusLaw
  exact Measure.isProbabilityMeasure_map_iff
    ((quantile_continuous hl).abs.const_mul (l*s)).measurable.aemeasurable |>.mpr inferInstance

noncomputable def edgeGap (s l u : ℝ) : ℝ :=
  l*s*(quantile l u+1/l)

private theorem edgeGap_zero (s : ℝ) {l : ℝ} (hl : 0<l) : edgeGap s l 0=0 := by
  rw [edgeGap,quantile_zero hl]
  ring

private theorem edgeGap_half (s : ℝ) {l : ℝ} (hl : 0<l) : edgeGap s l (1/2)=s := by
  rw [edgeGap,quantile_half]
  field_simp
  ring

private theorem edgeGap_strict {s l : ℝ} (hs : 0<s) (hl : 0<l) :
    StrictMonoOn (edgeGap s l) (Icc 0 1) := by
  intro u hu v hv huv
  unfold edgeGap
  exact mul_lt_mul_of_pos_left
    (add_lt_add_left (quantile_strictMonoOn hl hu hv huv) _) (mul_pos hl hs)

private theorem edgeGap_slope {s l : ℝ} (hl : 1<l) :
    Tendsto (fun u ↦ edgeGap s l u/u) (𝓝[>] 0) (𝓝 (l*s)) := by
  let p : V := WithLp.toLp 2 ![0,s,l]
  have h := superuniform_edge (p:=p) (by simpa [p] using hl)
  have ht := h.const_mul l
  have he : p 1=s := rfl
  rw [he] at ht
  apply ht.congr
  intro u
  unfold edgeGap
  have hq : UnivariateML.TLHeldScale.Q l u=quantile l u := by
    simp [UnivariateML.TLHeldScale.Q,show l≠0 by linarith]
  change l*((physical p u-lowerEndpoint p)/u)=_
  change l*((0+s*UnivariateML.TLHeldScale.Q l u-(0-s/l))/u)=_
  rw [hq]
  ring

/-- Exact two-edge tail mass in the scale-radius chart. -/
theorem scaleRadius_tail_at_quantile {s l u : ℝ} (hs : 0<s) (hl : 0<l)
    (hu : u∈Ioo (0:ℝ) (1/2)) :
    (scaleRadiusLaw s l).real (Ici (s-edgeGap s l u))=2*u := by
  let := scaleRadiusLaw_probability s hl
  let := Threshold.uniformLaw_probability (by norm_num : (0:ℝ)<1)
  let Q := quantile l
  let g := fun v ↦ l*s*|Q v|
  have hg : Measurable g := ((quantile_continuous hl).abs.const_mul (l*s)).measurable
  have hQneg : Q u<0 := by
    have hh := quantile_strictMonoOn hl (show u∈Icc (0:ℝ) 1 from ⟨hu.1.le,by linarith [hu.2]⟩)
      (by norm_num : (1/2:ℝ)∈Icc 0 1) hu.2
    rw [quantile_half] at hh
    exact hh
  have he : s-edgeGap s l u=(l*s)*(-Q u) := by
    unfold edgeGap Q
    field_simp
    ring
  have hset : g ⁻¹' Iio (s-edgeGap s l u) ∩ Ioo 0 1=Ioo u (1-u) := by
    ext v
    constructor
    · rintro ⟨hv,hv01⟩
      change l*s*|Q v|<s-edgeGap s l u at hv
      rw [he] at hv
      have hh : |Q v|< -Q u := (mul_lt_mul_iff_of_pos_left (mul_pos hl hs)).mp hv
      obtain ⟨hlo,hhi⟩ := abs_lt.mp hh
      change u<v ∧ v<1-u
      constructor
      · apply lt_of_not_ge
        intro h
        exact (show Q u<Q v by linarith).not_ge
          ((quantile_strictMonoOn hl).monotoneOn (Ioo_subset_Icc_self hv01)
            ⟨hu.1.le,by linarith [hu.2]⟩ h)
      · apply lt_of_not_ge
        intro h
        have H := (quantile_strictMonoOn hl).monotoneOn
          (show 1-u∈Icc (0:ℝ) 1 from ⟨by linarith [hu.2],by linarith [hu.1]⟩)
          (Ioo_subset_Icc_self hv01) h
        change Q (1-u)≤Q v at H
        rw [show Q (1-u)=-Q u from quantile_reflect l u] at H
        linarith
    · intro hv
      have hv01 : v∈Ioo (0:ℝ) 1 := ⟨hu.1.trans hv.1,by linarith [hv.2,hu.1]⟩
      refine ⟨?_,hv01⟩
      change l*s*|Q v|<s-edgeGap s l u
      rw [he]
      apply mul_lt_mul_of_pos_left _ (mul_pos hl hs)
      apply abs_lt.mpr
      have hlo := quantile_strictMonoOn hl (show u∈Icc (0:ℝ) 1 from ⟨hu.1.le,by linarith [hu.2]⟩)
        (Ioo_subset_Icc_self hv01) hv.1
      have hhi := quantile_strictMonoOn hl (Ioo_subset_Icc_self hv01)
        (show 1-u∈Icc (0:ℝ) 1 from ⟨by linarith [hu.2],by linarith [hu.1]⟩) hv.2
      change Q v<Q (1-u) at hhi
      rw [show Q (1-u)=-Q u from quantile_reflect l u] at hhi
      exact ⟨by simpa using hlo,hhi⟩
  rw [← compl_Iio,probReal_compl_eq_one_sub measurableSet_Iio,
    scaleRadiusLaw,measureReal_def,Measure.map_apply hg measurableSet_Iio,
    Threshold.uniformLaw]
  change 1-(((ENNReal.ofReal (1-0))⁻¹ • volume.restrict (Ioo (0:ℝ) 1))
    (g ⁻¹' Iio (s-edgeGap s l u))).toReal=_
  simp only [sub_zero,ENNReal.ofReal_one,inv_one,one_smul]
  rw [Measure.restrict_apply (hg measurableSet_Iio),hset,Real.volume_Ioo,
    ENNReal.toReal_ofReal (by linarith [hu.2])]
  ring

/-- The two inward edge intensities add in the held-location scale chart. -/
theorem scaleRadius_tail_slope {s l : ℝ} (hs : 0<s) (hl : 1<l) :
    Tendsto (fun t ↦ (scaleRadiusLaw s l).real (Ici (s-t))/t)
      (𝓝[>] 0) (𝓝 (2/(l*s))) := by
  have hl0 : 0<l := by linarith
  let g := edgeGap s l
  have hg : Continuous g := ((quantile_continuous hl0).add_const (1/l)).const_mul (l*s)
  have hmono : StrictMonoOn g (Icc 0 1) := edgeGap_strict hs hl0
  have hex (t : ℝ) (ht : t∈Ioo (0:ℝ) s) : ∃ u∈Ioo (0:ℝ) (1/2),g u=t := by
    have h := intermediate_value_Icc (show (0:ℝ)≤1/2 by norm_num) hg.continuousOn
    change Icc (g 0) (g (1/2)) ⊆ g '' Icc 0 (1/2) at h
    rw [show g 0=0 from edgeGap_zero s hl0,show g (1/2)=s from edgeGap_half s hl0] at h
    obtain ⟨u,hu,he⟩ := h (Ioo_subset_Icc_self ht)
    refine ⟨u,⟨hu.1.lt_of_ne ?_,hu.2.lt_of_ne ?_⟩,he⟩
    · intro hh
      rw [← hh,show g 0=0 from edgeGap_zero s hl0] at he
      exact ht.1.ne' he.symm
    · intro hh
      rw [hh,show g (1/2)=s from edgeGap_half s hl0] at he
      exact ht.2.ne he.symm
  classical
  let q (t : ℝ) := if ht : t∈Ioo (0:ℝ) s then (hex t ht).choose else 0
  have hq (t : ℝ) (ht : t∈Ioo (0:ℝ) s) : q t∈Ioo (0:ℝ) (1/2) ∧ g (q t)=t := by
    dsimp [q]
    rw [dite_eq_left ht]
    exact (hex t ht).choose_spec
  have hsmall : ∀ᶠ t : ℝ in 𝓝[>] (0:ℝ),t∈Ioo (0:ℝ) s := by
    filter_upwards [self_mem_nhdsWithin (s:=Ioi (0:ℝ)),
      eventually_nhdsWithin_of_eventually_nhds (Iio_mem_nhds hs)] with t ht ht'
    exact ⟨ht,ht'⟩
  have hq0 : Tendsto q (𝓝[>] 0) (𝓝 0) := by
    rw [Metric.tendsto_nhds]
    intro ε hε
    let d := min (ε/2) (1/2)
    have hd : 0<d := lt_min (half_pos hε) (by norm_num)
    have hd' : d≤1/2 := min_le_right _ _
    have hgd : 0<g d := by
      have H := hmono (by norm_num : (0:ℝ)∈Icc 0 1)
        (show d∈Icc (0:ℝ) 1 from ⟨hd.le,by linarith⟩) hd
      rw [show g 0=0 from edgeGap_zero s hl0] at H
      exact H
    filter_upwards [hsmall,eventually_nhdsWithin_of_eventually_nhds (Iio_mem_nhds hgd)] with t ht htd
    have H := hq t ht
    have hlt : q t<d := by
      by_contra! hh
      exact htd.not_ge (H.2 ▸ hmono.monotoneOn
        (show d∈Icc (0:ℝ) 1 from ⟨hd.le,by linarith⟩)
        (show q t∈Icc (0:ℝ) 1 from ⟨H.1.1.le,by linarith [H.1.2]⟩) hh)
    rw [Real.dist_eq,sub_zero,abs_of_pos H.1.1]
    exact hlt.trans_le (le_of_lt (by linarith [min_le_left (ε/2) (1/2)] : d<ε))
  have hqwithin : Tendsto q (𝓝[>] 0) (𝓝[>] 0) :=
    tendsto_nhdsWithin_iff.mpr ⟨hq0,hsmall.mono fun t ht ↦ (hq t ht).1.1⟩
  have H := ((edgeGap_slope (s:=s) hl).comp hqwithin).inv₀ (mul_ne_zero hl0.ne' hs.ne')
  have H' := H.const_mul 2
  apply H'.congr'
  filter_upwards [hsmall] with t ht
  have Hq := hq t ht
  change 2*(edgeGap s l (q t)/q t)⁻¹=(scaleRadiusLaw s l).real (Ici (s-t))/t
  have he : edgeGap s l (q t)=t := Hq.2
  have ht := scaleRadius_tail_at_quantile hs hl0 Hq.1
  rw [he] at ht
  rw [he,ht,inv_div]
  ring


variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

private theorem radius_map {m s l : ℝ} (hs : 0<s) (hl : 0<l) :
    (boundedQuantileLaw m s l).map (fun x ↦ l*|x-m|)=scaleRadiusLaw s l := by
  unfold boundedQuantileLaw scaleRadiusLaw
  rw [Measure.map_map (by fun_prop)
    (((quantile_continuous hl).const_mul s).const_add m).measurable]
  congr 1
  funext u
  simp [Function.comp_def,abs_mul,abs_of_pos hs]
  ring

noncomputable def radiusSample {m s l : ℝ} (hs : 0<s) (hl : 0<l)
    (sample : IIDSample P (boundedQuantileLaw m s l)) :
    IIDSample P (scaleRadiusLaw s l) :=
  let r := Threshold.mapSample sample (fun x ↦ l*|x-m|) (by fun_prop)
  ⟨r.obs,r.independent,fun i ↦ radius_map hs hl ▸ r.law i⟩

/-- The canonical reported-scale maximizer. -/
noncomputable def heldLocationScaleFit {m s l : ℝ} (hs : 0<s) (hl : 0<l)
    (sample : IIDSample P (boundedQuantileLaw m s l)) (n : ℕ) (ω : Ω) : ℝ :=
  Threshold.sampleMax (radiusSample hs hl sample) n ω

private theorem no_center_atom {m s l : ℝ} (hs : 0<s) (hl : 0<l) :
    boundedQuantileLaw m s l {m}=0 := by
  unfold boundedQuantileLaw Threshold.uniformLaw
  have hm : Measurable (fun u ↦ m+s*quantile l u) :=
    (((quantile_continuous hl).const_mul s).const_add m).measurable
  rw [Measure.map_apply hm (measurableSet_singleton m),smul_apply,
    Measure.restrict_apply (hm (measurableSet_singleton m))]
  have he : (fun u ↦ m+s*quantile l u) ⁻¹' {m}∩Ioo (0:ℝ) 1={1/2} := by
    ext u
    constructor
    · rintro ⟨hu,hu01⟩
      have hq : quantile l u=0 := by
        change m+s*quantile l u=m at hu
        have he : s*quantile l u=0 := by linarith
        exact (mul_eq_zero.mp he).resolve_left hs.ne'
      have hQ : quantile l (1/2)=0 := quantile_half l
      exact (quantile_strictMonoOn hl).injOn (Ioo_subset_Icc_self hu01)
        (by norm_num) (hq.trans hQ.symm)
    · intro hu
      have h : u=1/2 := hu
      subst u
      refine ⟨?_,by norm_num⟩
      change m+s*quantile l (1/2)=m
      rw [quantile_half l,mul_zero,add_zero]
  rw [he,measure_singleton,smul_zero]

/-- The actual graph likelihood reaches its unique global held-location
scale fit at the observed maximal absolute residual. -/
theorem held_location_fit_ae {m s l : ℝ} (hs : 0<s) (hl : 1<l)
    (sample : IIDSample P (boundedQuantileLaw m s l)) :
    ∀ᵐ ω ∂P, ∀ n : ℕ, ∀ hn : 0<n,
      let t := heldLocationScaleFit hs (show 0<l by linarith) sample n ω
      0<t ∧ ∃ p : Fin n→ℝ, (m,p)∈heldScaleGraph (fun i ↦ sample.obs i ω) l t ∧
        ∀ v>0, ∀ q : Fin n→ℝ,
          (m,q)∈heldScaleGraph (fun i ↦ sample.obs i ω) l v →
          graphLikelihood l v (m,q)≤graphLikelihood l t (m,p) ∧
            (graphLikelihood l v (m,q)=graphLikelihood l t (m,p) ↔ v=t ∧ q=p) := by
  have hl0 : 0<l := by linarith
  have hne : ∀ᵐ ω ∂P, ∀ i : ℕ,sample.obs i ω≠m := by
    apply ae_all_iff.mpr
    intro i
    exact ((sample.law i).ae_iff (p:=fun x ↦ x≠m) (by fun_prop)).mpr
      (by rw [ae_iff]; simpa using no_center_atom hs hl0 (m:=m))
  filter_upwards [hne] with ω hw
  intro n hn
  let x : Fin n→ℝ := fun i ↦ sample.obs i ω
  obtain ⟨j,_,hj⟩ := Finset.exists_max_image Finset.univ (fun i : Fin n ↦ |x i-m|)
    ⟨⟨0,hn⟩,Finset.mem_univ _⟩
  have hj' : ∀ i, |x i-m|≤|x j-m| := fun i ↦ hj i (Finset.mem_univ _)
  have hpos : 0 < |x j-m| := abs_pos.mpr (sub_ne_zero.mpr (hw j))
  have ht : heldLocationScaleFit hs hl0 sample n ω=l*|x j-m| := by
    unfold heldLocationScaleFit
    rw [Threshold.sampleMax_eq_fin _ hn]
    apply le_antisymm
    · unfold UnivariateML.Endpoint.sampleMax
      apply Finset.max'_le
      intro y hy
      obtain ⟨i,_,rfl⟩ := Finset.mem_image.mp hy
      change l*|x i-m|≤l*|x j-m|
      exact mul_le_mul_of_nonneg_left (hj' i) hl0.le
    · unfold UnivariateML.Endpoint.sampleMax
      exact Finset.le_max' (Finset.univ.image (fun i : Fin n ↦
        (radiusSample hs hl0 sample).obs i ω)) _ (Finset.mem_image.mpr ⟨j,Finset.mem_univ _,rfl⟩)
  dsimp only
  rw [ht]
  exact ⟨mul_pos hl0 hpos,held_location_scale_exact hn hl x hj' hpos⟩

/-- Joint inward contributions from the two jump edges give an
exponential scale error with rate 2/(lambda*sigma) in reported units.
There is no estimated bulk or location nuisance in this hold. -/
theorem held_location_jump_limit {m s l : ℝ} (hs : 0<s) (hl : 1<l)
    (sample : IIDSample P (boundedQuantileLaw m s l)) :
    let := isProbabilityMeasure_expMeasure (div_pos (by norm_num : (0:ℝ)<2)
      (mul_pos (show 0<l by linarith) hs))
    TendstoInDistribution (fun (n : ℕ) ω ↦ (n:ℝ)*(s-heldLocationScaleFit hs
      (show 0<l by linarith) sample n ω)) atTop id (fun _ ↦ P) (expMeasure (2/(l*s))) := by
  have hl0 : 0<l := by linarith
  let := scaleRadiusLaw_probability s hl0
  exact Threshold.upper_endpoint_limit (radiusSample hs hl0 sample)
    (div_pos (by norm_num : (0:ℝ)<2) (mul_pos hl0 hs)) (scaleRadius_tail_slope hs hl)

end Asymptotics.TukeyLambdaRegular
end
