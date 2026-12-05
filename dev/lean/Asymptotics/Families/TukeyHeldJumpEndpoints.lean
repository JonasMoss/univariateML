module

public import Asymptotics.Families.TukeyHeldLocationJump
import all Asymptotics.Families.TukeyHeldLocationJump
import all UnivariateML.Family.LocScaleTukeyLambda
import all UnivariateML.Family.AE10TukeyLambda
import Mathlib.Analysis.Convex.SpecificFunctions.Basic
import Mathlib.Analysis.Calculus.MeanValue
import Mathlib.Analysis.Calculus.Deriv.Inverse
import Mathlib.MeasureTheory.Integral.IntervalIntegral.FundThmCalculus
import Mathlib.MeasureTheory.Function.JacobianOneDim
import Asymptotics.Local.Uniform
import Mathlib.Topology.Homeomorph.Defs
import all Asymptotics.Threshold.Uniform
import all Asymptotics.Families.TukeyLambdaEdges
import all UnivariateML.Family.Endpoint

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
namespace Asymptotics.TukeyLambdaRegular
open UnivariateML.LocScaleTukeyLambda

/-- With the left endpoint fixed the density is strictly decreasing in
width for the U-shaped bounded Tukey laws (1 < lambda < 2). -/
theorem left_anchor_weight_strictMono {l : ℝ} (hl : 1<l) (h2 : l<2) :
    StrictMonoOn (fun u ↦ (quantile l u+1/l)*weight l u) (Icc 0 1) := by
  have hl0 : 0<l := by linarith
  apply strictMonoOn_of_deriv_pos (convex_Icc _ _)
  · exact ((quantile_continuous hl0).add_const (1/l)).continuousOn.mul (weight_continuousOn l)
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
    have hF := (hq.add_const (1/l)).mul hw
    change 0<deriv ((fun u ↦ quantile l u+1/l)*weight l) u
    rw [hF.deriv]
    have hwval : weight l u=D⁻¹ := by simp [weight,not_lt.mpr hl.le,hl.ne',D,one_div]
    have hqval : quantile l u=A/l := rfl
    rw [hwval,hqval,mul_inv_cancel₀ hD.ne']
    have hAB : 0<l*D^2-(l-1)*(A+1)*B := by
      have hA : 0≤A+1 := by
        dsimp [A]
        have h := Real.rpow_le_one (sub_nonneg.mpr hu.2.le) (by linarith : 1-u≤1) hl0.le
        linarith [Real.rpow_nonneg hu0.le l]
      by_cases hB : B≤0
      · nlinarith only [mul_nonpos_of_nonneg_of_nonpos
          (mul_nonneg (sub_pos.mpr hl).le hA) hB,mul_pos hl0 (sq_pos_of_pos hD)]
      have hB' : 0<B := lt_of_not_ge hB
      have huHalf : u≤1/2 := by
        by_contra! hh
        have ht := Real.rpow_lt_rpow_of_neg hv0 (show 1-u<u by linarith)
          (show l-2<0 by linarith)
        dsimp [B] at hB'
        linarith
      have hBern := one_add_mul_self_le_rpow_one_add (s:= -u)
        (by linarith [hu.2]) hl.le
      have hA' : A+1≤u^l+l*u := by
        dsimp [A]
        rw [show 1 + -u=1-u by ring] at hBern
        nlinarith only [hBern]
      have hB'' : B≤u^(l-2) := by dsimp [B]; linarith [Real.rpow_pos_of_pos hv0 (l-2)]
      have hAupper : (A+1)*B≤(u^l+l*u)*u^(l-2) :=
        mul_le_mul hA' hB'' hB'.le (by positivity)
      have hpow1 : u^(l-2)*u=u^(l-1) := by
        calc
          _ = u^(l-2)*u^(1:ℝ) := by rw [Real.rpow_one]
          _ = _ := by rw [← Real.rpow_add hu0]; congr 1; ring
      have hpow2 : u^l*u^(l-2)=(u^(l-1))^2 := by
        rw [pow_two,← Real.rpow_add hu0,← Real.rpow_add hu0]
        congr 1; ring
      have hAupper' : (A+1)*B≤(u^(l-1))^2+l*u^(l-1) := by
        refine hAupper.trans_eq ?_
        rw [add_mul,hpow2,mul_assoc,mul_comm u (u^(l-2)),hpow1]
      have hv : 1/2≤(1-u)^(l-1) := by
        have h := Real.rpow_le_rpow_of_exponent_ge hv0 (by linarith : 1-u≤1)
          (show l-1≤1 by linarith)
        rw [Real.rpow_one] at h
        linarith
      have hU : 0<u^(l-1) := Real.rpow_pos_of_pos hu0 _
      have hV : 0<(1-u)^(l-1) := Real.rpow_pos_of_pos hv0 _
      have hmult := mul_le_mul_of_nonneg_left hAupper' (sub_pos.mpr hl).le
      have hcross : (l-1)*l*u^(l-1) ≤ l*(2*u^(l-1)*(1-u)^(l-1)) := by
        have hh := mul_le_mul_of_nonneg_left (show l-1≤2*(1-u)^(l-1) by linarith) hU.le
        have h' := mul_le_mul_of_nonneg_left hh hl0.le
        nlinarith only [h']
      dsimp [D]
      nlinarith only [hmult,hcross,sq_nonneg (u^(l-1)),mul_pos hl0 (sq_pos_of_pos hV)]
    have he : 1 + (A/l+1/l)*(-((l-1)*B)/D^2) =
        (l*D^2-(l-1)*(A+1)*B)/(l*D^2) := by field_simp; ring
    rw [he]
    exact div_pos hAB (mul_pos hl0 (sq_pos_of_pos hD))


theorem reflect_quantile' (l u : ℝ) : quantile l (1-u) = -quantile l u := by
  unfold quantile
  rw [sub_sub_cancel]
  ring

theorem reflect_weight' (l u : ℝ) : weight l (1-u)=weight l u := by
  unfold weight
  rw [sub_sub_cancel]
  split_ifs <;> ring

theorem anchored_left_graph_strict {n : ℕ} (hn : 0<n) {l a s t : ℝ}
    (hl : 1<l) (h2 : l<2) (hs : 0<s) (hst : s<t) (x : Fin n→ℝ)
    {p q : Fin n→ℝ}
    (hp : (a+s/l,p)∈heldScaleGraph x l s)
    (hq : (a+t/l,q)∈heldScaleGraph x l t) :
    graphLikelihood l t (a+t/l,q)<graphLikelihood l s (a+s/l,p) := by
  have hl0 : 0<l := by linarith
  have ht := hs.trans hst
  have hmono := quantile_strictMonoOn hl0
  have hF := left_anchor_weight_strictMono hl h2
  have hw (u : ℝ) (hu : u∈Icc 0 1) : 0<weight l u :=
    (weight_pos hu).mpr (Or.inl (not_lt.mpr hl.le))
  have hzero : quantile l 0=-1/l := by simp [quantile,Real.zero_rpow hl0.ne']
  have hlt (i : Fin n) : weight l (q i)/t<weight l (p i)/s := by
    have hp' := hp i
    have hq' := hq i
    change p i∈Icc 0 1 ∧ a+s/l+s*quantile l (p i)=x i at hp'
    change q i∈Icc 0 1 ∧ a+t/l+t*quantile l (q i)=x i at hq'
    have hrel : quantile l (p i)+1/l=(x i-a)/s := by
      apply (eq_div_iff hs.ne').mpr
      have H := hp'.2
      rw [div_eq_mul_inv] at H
      rw [add_mul,one_div, mul_comm l⁻¹ s]
      linarith only [H]
    have hrel' : quantile l (q i)+1/l=(x i-a)/t := by
      apply (eq_div_iff ht.ne').mpr
      have H := hq'.2
      rw [div_eq_mul_inv] at H
      rw [add_mul,one_div,mul_comm l⁻¹ t]
      linarith only [H]
    have hx : a≤x i := by
      have h := hmono.monotoneOn (by norm_num : (0:ℝ)∈Icc 0 1) hp'.1 hp'.1.1
      rw [hzero] at h
      have hh := mul_le_mul_of_nonneg_left h hs.le
      have H := hp'.2
      simp only [div_eq_mul_inv,neg_mul,one_mul] at H hh
      linarith only [H,hh]
    rcases hx.eq_or_lt with he | he
    · have hqeq : quantile l (p i)=quantile l (q i) := by
        rw [← he,sub_self,zero_div] at hrel hrel'
        linarith
      rw [hmono.injOn hp'.1 hq'.1 hqeq]
      exact div_lt_div_of_pos_left (hw _ hq'.1) hs hst
    · have hh := div_lt_div_of_pos_left (sub_pos.mpr he) hs hst
      rw [← hrel,← hrel'] at hh
      have hqp : q i<p i := lt_of_not_ge fun h ↦ (not_lt_of_ge
        (hmono.monotoneOn hp'.1 hq'.1 h)) (by linarith)
      have hs' := hF hq'.1 hp'.1 hqp
      change (quantile l (q i)+1/l)*weight l (q i)<
        (quantile l (p i)+1/l)*weight l (p i) at hs'
      rw [hrel,hrel'] at hs'
      rw [div_mul_eq_mul_div,div_mul_eq_mul_div,mul_div_assoc,mul_div_assoc] at hs'
      exact (mul_lt_mul_iff_of_pos_left (sub_pos.mpr he)).mp hs'
  unfold graphLikelihood
  exact Finset.prod_lt_prod_of_nonempty₀ (fun i _ ↦ div_pos (hw _ (hq i).1) ht)
    (fun i _ ↦ hlt i) ⟨⟨0,hn⟩,Finset.mem_univ _⟩

theorem anchored_right_graph_strict {n : ℕ} (hn : 0<n) {l b s t : ℝ}
    (hl : 1<l) (h2 : l<2) (hs : 0<s) (hst : s<t) (x : Fin n→ℝ)
    {p q : Fin n→ℝ}
    (hp : (b-s/l,p)∈heldScaleGraph x l s)
    (hq : (b-t/l,q)∈heldScaleGraph x l t) :
    graphLikelihood l t (b-t/l,q)<graphLikelihood l s (b-s/l,p) := by
  have he (z : ℝ) (v : Fin n→ℝ) (hv : (b-z/l,v)∈heldScaleGraph x l z) :
      (-b+z/l,fun i ↦ 1-v i)∈heldScaleGraph (fun i ↦ -x i) l z := by
    intro i
    have h := hv i
    change v i∈Icc 0 1 ∧ b-z/l+z*quantile l (v i)=x i at h
    change 1-v i∈Icc 0 1 ∧ -b+z/l+z*quantile l (1-v i)= -x i
    refine ⟨⟨sub_nonneg.mpr h.1.2,by linarith [h.1.1]⟩,?_⟩
    rw [reflect_quantile']
    linarith only [h.2]
  have H := anchored_left_graph_strict hn hl h2 hs hst (fun i ↦ -x i)
    (he s p hp) (he t q hq)
  simpa only [graphLikelihood,reflect_weight'] using H

noncomputable def intervalParam (l a b : ℝ) : ℝ×ℝ := ((a+b)/2,l*(b-a)/2)

theorem interval_graph {n : ℕ} {l a b : ℝ} (hl : 0<l) (hab : a<b)
    (x : Fin n→ℝ) (hx : ∀ i,a≤x i ∧ x i≤b) :
    ∃ p, ((intervalParam l a b).1,p)∈heldScaleGraph x l (intervalParam l a b).2 := by
  have hs : 0<(intervalParam l a b).2 := by unfold intervalParam; dsimp; positivity
  apply ExistsUnique.exists ((held_positive_shape_scale_location_graph x hl hs _).mpr ?_)
  intro i
  apply abs_le.mpr
  unfold intervalParam
  dsimp
  rw [show l*(b-a)/2/l=(b-a)/2 by field_simp]
  exact ⟨by linarith only [(hx i).1],by linarith only [(hx i).2]⟩

theorem graph_bounds {n : ℕ} {l m s : ℝ} (hl : 0<l) (hs : 0<s)
    (x : Fin n→ℝ) {p : Fin n→ℝ} (hp : (m,p)∈heldScaleGraph x l s) :
    ∀ i,m-s/l≤x i ∧ x i≤m+s/l := by
  intro i
  have h := hp i
  change p i∈Icc 0 1 ∧ m+s*quantile l (p i)=x i at h
  have hmono := quantile_strictMonoOn hl
  have h0 := hmono.monotoneOn (by norm_num : (0:ℝ)∈Icc 0 1) h.1 h.1.1
  have h1 := hmono.monotoneOn h.1 (by norm_num : (1:ℝ)∈Icc 0 1) h.1.2
  have he : quantile l 0=-1/l := by simp [quantile,Real.zero_rpow hl.ne']
  have he' : quantile l 1=1/l := by simp [quantile,Real.zero_rpow hl.ne']
  rw [he] at h0
  rw [he'] at h1
  have h0' := mul_le_mul_of_nonneg_left h0 hs.le
  have h1' := mul_le_mul_of_nonneg_left h1 hs.le
  simp only [div_eq_mul_inv,neg_mul,one_mul] at h0' h1' ⊢
  constructor <;> linarith only [h.2,h0',h1']

/-- The exact global held-shape fit in the non-alias U-shaped range
has both contacts at the observed extrema. -/
theorem held_ushaped_exact {n : ℕ} (hn : 0<n) {l a b : ℝ}
    (hl : 1<l) (h2 : l<2) (hab : a<b) (x : Fin n→ℝ)
    (hx : ∀ i,a≤x i ∧ x i≤b) (ha : ∃ i,x i=a) (hb : ∃ i,x i=b) :
    ∃ p, ((intervalParam l a b).1,p)∈heldScaleGraph x l (intervalParam l a b).2 ∧
      ∀ (m t : ℝ), 0<t → ∀ q, (m,q)∈heldScaleGraph x l t →
        graphLikelihood l t (m,q) ≤
          graphLikelihood l (intervalParam l a b).2 ((intervalParam l a b).1,p) ∧
        (graphLikelihood l t (m,q) =
          graphLikelihood l (intervalParam l a b).2 ((intervalParam l a b).1,p) →
          (m,t)=intervalParam l a b) := by
  have hl0 : 0<l := by linarith
  obtain ⟨p,hp⟩ := interval_graph hl0 hab x hx
  refine ⟨p,hp,?_⟩
  intro m t ht q hq
  let A := m-t/l
  let B := m+t/l
  have hA : A≤a := by obtain ⟨i,hi⟩ := ha; rw [← hi]; exact (graph_bounds hl0 ht x hq i).1
  have hB : b≤B := by obtain ⟨i,hi⟩ := hb; rw [← hi]; exact (graph_bounds hl0 ht x hq i).2
  have hAb : A<b := hA.trans_lt hab
  let k := intervalParam l A b
  have hk : 0<k.2 := by unfold k intervalParam; dsimp; positivity
  obtain ⟨v,hv⟩ := interval_graph hl0 hAb x (fun i ↦ ⟨hA.trans (hx i).1,(hx i).2⟩)
  have hv' : (A+k.2/l,v)∈heldScaleGraph x l k.2 := by
    have he : A+k.2/l=k.1 := by dsimp [k,intervalParam]; field_simp; ring
    rw [he]
    exact hv
  have hq' : (A+t/l,q)∈heldScaleGraph x l t := by simpa [A] using hq
  have hkt : k.2≤t := by
    dsimp [k,intervalParam,A]
    have h := mul_le_mul_of_nonneg_left hB hl0.le
    dsimp [B] at h
    field_simp [hl0.ne'] at h ⊢
    nlinarith only [h]
  have hle1 : graphLikelihood l t (m,q)≤graphLikelihood l k.2 (k.1,v) := by
    rcases hkt.eq_or_lt with he|he
    · have hmk : m=k.1 := by
        change m=(A+b)/2
        change l*(b-A)/2=t at he
        dsimp [A] at he ⊢
        field_simp [hl0.ne'] at he ⊢
        nlinarith
      have hqq : q=v := by
        funext i
        have hq0 := hq i
        have hv0 := hv i
        rw [hmk,← he] at hq0
        exact (quantile_strictMonoOn hl0).injOn hq0.1 hv0.1
          ((mul_left_cancel₀ hk.ne') (by linarith only [hq0.2,hv0.2]))
      rw [hmk,← he,hqq]
    · have hh := anchored_left_graph_strict hn hl h2 hk he x hv' hq'
      have he1 : A+k.2/l=k.1 := by dsimp [k,intervalParam]; field_simp; ring
      simpa only [A,sub_add_cancel,he1] using hh.le
  have hS : 0<(intervalParam l a b).2 := by unfold intervalParam; dsimp; positivity
  have hSk : (intervalParam l a b).2≤k.2 := by
    dsimp [k,intervalParam]
    nlinarith only [mul_le_mul_of_nonneg_left hA hl0.le]
  have hp' : (b-(intervalParam l a b).2/l,p)∈heldScaleGraph x l (intervalParam l a b).2 := by
    rw [show b-(intervalParam l a b).2/l=(intervalParam l a b).1 by unfold intervalParam; dsimp; field_simp; ring]
    exact hp
  have hv'' : (b-k.2/l,v)∈heldScaleGraph x l k.2 := by
    rw [show b-k.2/l=k.1 by dsimp [k,intervalParam]; field_simp; ring]
    exact hv
  have hle2 : graphLikelihood l k.2 (k.1,v)≤
      graphLikelihood l (intervalParam l a b).2 ((intervalParam l a b).1,p) := by
    rcases hSk.eq_or_lt with he|he
    · have hAa : A=a := by
        change l*(b-a)/2=l*(b-A)/2 at he
        nlinarith only [he,hl0]
      have heq : k=intervalParam l a b := by simp [k,hAa]
      have hqp : v=p := by
        apply funext
        intro i
        have hv' := hv i
        have hp' := hp i
        change v i∈Icc 0 1 ∧ (intervalParam l A b).1+(intervalParam l A b).2*quantile l (v i)=x i at hv'
        rw [hAa] at hv'
        exact (quantile_strictMonoOn hl0).injOn hv'.1 hp'.1
          ((mul_left_cancel₀ hS.ne') (by linarith only [hv'.2,hp'.2]))
      simp [heq,hqp]
    · have hh := anchored_right_graph_strict hn hl h2 hS he x hp' hv''
      have he1 : b-k.2/l=k.1 := by dsimp [k,intervalParam]; field_simp; ring
      have he2 : b-(intervalParam l a b).2/l=(intervalParam l a b).1 := by
        unfold intervalParam; dsimp; field_simp; ring
      simpa only [he1,he2] using hh.le
  refine ⟨hle1.trans hle2,?_⟩
  intro he
  have hkt' : k.2=t := by
    by_contra h
    have hlt := lt_of_le_of_ne hkt h
    have hh := anchored_left_graph_strict hn hl h2 hk hlt x hv' hq'
    have he1 : A+k.2/l=k.1 := by dsimp [k,intervalParam]; field_simp; ring
    rw [he1,show A+t/l=m by simp [A]] at hh
    exact (hh.trans_le hle2).ne he
  have hSk' : (intervalParam l a b).2=k.2 := by
    by_contra h
    have hh := anchored_right_graph_strict hn hl h2 hS (lt_of_le_of_ne hSk h) x hp' hv''
    rw [show b-k.2/l=k.1 by dsimp [k,intervalParam]; field_simp; ring,
      show b-(intervalParam l a b).2/l=(intervalParam l a b).1 by unfold intervalParam; dsimp; field_simp; ring] at hh
    exact (hle1.trans_lt hh).ne he
  have hAa : A=a := by
    change l*(b-a)/2=l*(b-A)/2 at hSk'
    nlinarith only [hSk',hl0]
  have hparam : k=(m,t) := by
    apply Prod.ext
    · change (A+b)/2=m
      change l*(b-A)/2=t at hkt'
      dsimp [A] at hkt' ⊢
      field_simp [hl0.ne'] at hkt' ⊢
      nlinarith
    · exact hkt'
  rw [← hparam]
  simp [k,hAa]


/-- The two actual support edges, not just a single radial tail. -/
noncomputable def leftEdge (m s l : ℝ) : ℝ := m-s/l
noncomputable def rightEdge (m s l : ℝ) : ℝ := m+s/l

theorem bounded_support {m s l : ℝ} (hs : 0<s) (hl : 0<l) :
    ∀ᵐ x ∂boundedQuantileLaw m s l, x∈Ioo (leftEdge m s l) (rightEdge m s l) := by
  unfold boundedQuantileLaw
  apply (ae_map_iff (show AEMeasurable (fun u : ℝ ↦ m+s*quantile l u)
    (Threshold.uniformLaw 0 1) from (((quantile_continuous hl).const_mul s).const_add m).measurable.aemeasurable) measurableSet_Ioo).mpr
  have hu : ∀ᵐ u ∂Threshold.uniformLaw 0 1, u∈Ioo (0:ℝ) 1 := by
    rw [ae_iff,Threshold.uniformLaw]
    change ((ENNReal.ofReal (1-0))⁻¹ • volume.restrict (Ioo (0:ℝ) 1)) (Ioo (0:ℝ) 1)ᶜ=0
    rw [smul_apply,Measure.restrict_apply measurableSet_Ioo.compl]
    simp
  filter_upwards [hu] with u hu
  have hm := quantile_strictMonoOn hl
  have hlo := hm (by norm_num : (0:ℝ)∈Icc 0 1) (Ioo_subset_Icc_self hu) hu.1
  have hhi := hm (Ioo_subset_Icc_self hu) (by norm_num : (1:ℝ)∈Icc 0 1) hu.2
  have h0 : quantile l 0=-1/l := by simp [quantile,Real.zero_rpow hl.ne']
  have h1 : quantile l 1=1/l := by simp [quantile,Real.zero_rpow hl.ne']
  rw [h0] at hlo
  rw [h1] at hhi
  unfold leftEdge rightEdge
  change m-s/l < m+s*quantile l u ∧ m+s*quantile l u < m+s/l
  have hlo' := mul_lt_mul_of_pos_left hlo hs
  have hhi' := mul_lt_mul_of_pos_left hhi hs
  simp only [div_eq_mul_inv,neg_mul,one_mul] at hlo' hhi' ⊢
  constructor <;> linarith

theorem bounded_tail_at_quantile {m s l u : ℝ} (hs : 0<s) (hl : 0<l)
    (hu : u∈Ioo (0:ℝ) 1) :
    (boundedQuantileLaw m s l).real (Iic (m+s*quantile l u))=u ∧
    (boundedQuantileLaw m s l).real (Ici (m+s*quantile l (1-u)))=u := by
  let f := fun v : ℝ ↦ m+s*quantile l v
  have hf : Measurable f := ((quantile_continuous hl).const_mul s).const_add m |>.measurable
  have hm := quantile_strictMonoOn hl
  have hset : f ⁻¹' Iic (f u) ∩ Ioo 0 1=Ioc 0 u := by
    ext v
    constructor
    · rintro ⟨hv,hv01⟩
      refine ⟨hv01.1,?_⟩
      apply le_of_not_gt
      intro h
      have hq := hm (Ioo_subset_Icc_self hu) (Ioo_subset_Icc_self hv01) h
      have h := mul_lt_mul_of_pos_left hq hs
      have H : f v≤f u := hv
      dsimp [f] at H
      linarith only [H,h]
    · intro hv
      have hv01 : v∈Ioo (0:ℝ) 1 := ⟨hv.1,hv.2.trans_lt hu.2⟩
      refine ⟨?_,hv01⟩
      change f v≤f u
      dsimp [f]
      have H := mul_le_mul_of_nonneg_left (hm.monotoneOn (Ioo_subset_Icc_self hv01) (Ioo_subset_Icc_self hu) hv.2) hs.le
      linarith only [H]
  have hu' : 1-u∈Ioo (0:ℝ) 1 := ⟨by linarith [hu.2],by linarith [hu.1]⟩
  have hset' : f ⁻¹' Ici (f (1-u)) ∩ Ioo 0 1=Ico (1-u) 1 := by
    ext v
    constructor
    · rintro ⟨hv,hv01⟩
      refine ⟨?_,hv01.2⟩
      apply le_of_not_gt
      intro h
      have hq := hm (Ioo_subset_Icc_self hv01) (Ioo_subset_Icc_self hu') h
      have h := mul_lt_mul_of_pos_left hq hs
      have H : f (1-u)≤f v := hv
      dsimp [f] at H
      linarith only [H,h]
    · intro hv
      have hv01 : v∈Ioo (0:ℝ) 1 := ⟨hu'.1.trans_le hv.1,hv.2⟩
      refine ⟨?_,hv01⟩
      change f (1-u)≤f v
      dsimp [f]
      have H := mul_le_mul_of_nonneg_left (hm.monotoneOn (Ioo_subset_Icc_self hu') (Ioo_subset_Icc_self hv01) hv.1) hs.le
      linarith only [H]
  constructor
  · change ((Threshold.uniformLaw 0 1).map f).real (Iic (f u))=u
    rw [measureReal_def,Measure.map_apply hf measurableSet_Iic,Threshold.uniformLaw]
    simp only [sub_zero,ENNReal.ofReal_one,inv_one,one_smul]
    rw [Measure.restrict_apply (hf measurableSet_Iic),hset,Real.volume_Ioc,
      ENNReal.toReal_ofReal (by linarith [hu.1])]
    ring
  · change ((Threshold.uniformLaw 0 1).map f).real (Ici (f (1-u)))=u
    rw [measureReal_def,Measure.map_apply hf measurableSet_Ici,Threshold.uniformLaw]
    simp only [sub_zero,ENNReal.ofReal_one,inv_one,one_smul]
    rw [Measure.restrict_apply (hf measurableSet_Ici),hset',Real.volume_Ico,
      ENNReal.toReal_ofReal (by linarith [hu.1])]
    ring

private theorem gap_zero (s : ℝ) {l : ℝ} (hl : 0<l) : edgeGap s l 0=0 := by
  rw [edgeGap,show quantile l 0=-1/l by simp [quantile,Real.zero_rpow hl.ne']]
  ring

private theorem gap_half (s : ℝ) {l : ℝ} (hl : 0<l) : edgeGap s l (1/2)=s := by
  rw [edgeGap,show quantile l (1/2)=0 by unfold quantile; rw [show (1:ℝ)-1/2=1/2 by ring,sub_self,zero_div]]
  field_simp
  ring

private theorem gap_strict {s l : ℝ} (hs : 0<s) (hl : 0<l) :
    StrictMonoOn (edgeGap s l) (Icc 0 1) := by
  intro u hu v hv huv
  unfold edgeGap
  exact mul_lt_mul_of_pos_left
    (add_lt_add_left (quantile_strictMonoOn hl hu hv huv) _) (mul_pos hl hs)

private theorem gap_slope {s l : ℝ} (hl : 1<l) :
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



theorem bounded_tail_slopes {m s l : ℝ} (hs : 0<s) (hl : 1<l) :
    Tendsto (fun t ↦ (boundedQuantileLaw m s l).real (Iic (leftEdge m s l+t))/t)
      (𝓝[>] 0) (𝓝 (1/s)) ∧
    Tendsto (fun t ↦ (boundedQuantileLaw m s l).real (Ici (rightEdge m s l-t))/t)
      (𝓝[>] 0) (𝓝 (1/s)) := by
  have hl0 : 0<l := by linarith
  let g := edgeGap s l
  have hg : Continuous g := ((quantile_continuous hl0).add_const (1/l)).const_mul (l*s)
  have hmono : StrictMonoOn g (Icc 0 1) := gap_strict hs hl0
  have hex (t : ℝ) (ht : t∈Ioo (0:ℝ) s) : ∃ u∈Ioo (0:ℝ) (1/2),g u=t := by
    have h := intermediate_value_Icc (show (0:ℝ)≤1/2 by norm_num) hg.continuousOn
    change Icc (g 0) (g (1/2)) ⊆ g '' Icc 0 (1/2) at h
    rw [show g 0=0 from gap_zero s hl0,show g (1/2)=s from gap_half s hl0] at h
    obtain ⟨u,hu,he⟩ := h (Ioo_subset_Icc_self ht)
    refine ⟨u,⟨hu.1.lt_of_ne ?_,hu.2.lt_of_ne ?_⟩,he⟩
    · intro hh
      rw [← hh,show g 0=0 from gap_zero s hl0] at he
      exact ht.1.ne' he.symm
    · intro hh
      rw [hh,show g (1/2)=s from gap_half s hl0] at he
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
      rw [show g 0=0 from gap_zero s hl0] at H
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
  have H := ((gap_slope (s:=s) hl).comp hqwithin).inv₀ (mul_ne_zero hl0.ne' hs.ne')
  have H' : Tendsto (fun t ↦ (boundedQuantileLaw m s l).real (Iic (leftEdge m s l+t/l))/t)
      (𝓝[>] 0) (𝓝 ((l*s)⁻¹)) := by
    apply H.congr'
    filter_upwards [hsmall] with t ht
    have Hq := hq t ht
    have he : g (q t)=t := Hq.2
    have hobs : m+s*quantile l (q t)=leftEdge m s l+t/l := by
      unfold leftEdge
      dsimp [g,edgeGap] at he
      field_simp [hl0.ne'] at he ⊢
      nlinarith only [he]
    have hmass := (bounded_tail_at_quantile (m:=m) hs hl0
      (show q t∈Ioo (0:ℝ) 1 from ⟨Hq.1.1,Hq.1.2.trans (by norm_num)⟩)).1
    rw [hobs] at hmass
    change (edgeGap s l (q t)/q t)⁻¹=_
    change edgeGap s l (q t)=t at he
    rw [he,hmass,inv_div]
  have H'' : Tendsto (fun t ↦ (boundedQuantileLaw m s l).real (Ici (rightEdge m s l-t/l))/t)
      (𝓝[>] 0) (𝓝 ((l*s)⁻¹)) := by
    apply H.congr'
    filter_upwards [hsmall] with t ht
    have Hq := hq t ht
    have he : g (q t)=t := Hq.2
    have hobs : m+s*quantile l (1-q t)=rightEdge m s l-t/l := by
      rw [reflect_quantile']
      unfold rightEdge
      dsimp [g,edgeGap] at he
      field_simp [hl0.ne'] at he ⊢
      nlinarith only [he]
    have hmass := (bounded_tail_at_quantile (m:=m) hs hl0
      (show q t∈Ioo (0:ℝ) 1 from ⟨Hq.1.1,Hq.1.2.trans (by norm_num)⟩)).2
    rw [hobs] at hmass
    change (edgeGap s l (q t)/q t)⁻¹=_
    change edgeGap s l (q t)=t at he
    rw [he,hmass,inv_div]
  have hmul : Tendsto (fun t : ℝ ↦ l*t) (𝓝[>] 0) (𝓝[>] 0) := by
    refine tendsto_nhdsWithin_iff.mpr ⟨?_,?_⟩
    · simpa only [mul_zero,id_eq] using (((tendsto_id : Tendsto id (𝓝 (0:ℝ)) (𝓝 (0:ℝ))).mono_left nhdsWithin_le_nhds).const_mul l)
    · filter_upwards [self_mem_nhdsWithin (s:=Ioi (0:ℝ))] with t ht
      exact mul_pos hl0 ht
  constructor
  · have HH := (H'.comp hmul).const_mul l
    rw [show l*(l*s)⁻¹=1/s by field_simp] at HH
    apply HH.congr'
    filter_upwards [self_mem_nhdsWithin (s:=Ioi (0:ℝ))] with t ht
    change l*((boundedQuantileLaw m s l).real (Iic (leftEdge m s l+l*t/l))/(l*t))=_
    rw [show l*t/l=t by field_simp]
    field_simp
  · have HH := (H''.comp hmul).const_mul l
    rw [show l*(l*s)⁻¹=1/s by field_simp] at HH
    apply HH.congr'
    filter_upwards [self_mem_nhdsWithin (s:=Ioi (0:ℝ))] with t ht
    change l*((boundedQuantileLaw m s l).real (Ici (rightEdge m s l-l*t/l))/(l*t))=_
    rw [show l*t/l=t by field_simp]
    field_simp


open Threshold
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- A joint extreme-value theorem for a bounded law with positive
one-sided density limits at both endpoints. -/
theorem bounded_jump_joint {Q : Measure ℝ} [IsProbabilityMeasure Q]
    {a b c : ℝ} (hab : a<b) (hc : 0<c)
    (hsupport : ∀ᵐ x ∂Q,x∈Ioo a b)
    (hl : Tendsto (fun t : ℝ ↦ Q.real (Iic (a+t))/t) (𝓝[>] 0) (𝓝 c))
    (hr : Tendsto (fun t : ℝ ↦ Q.real (Ici (b-t))/t) (𝓝[>] 0) (𝓝 c))
    (s : IIDSample P Q) :
    let := isProbabilityMeasure_expMeasure hc
    TendstoInDistribution (fun (n : ℕ) ω ↦ ((n:ℝ)*(sampleMin s n ω-a),
      (n:ℝ)*(b-sampleMax s n ω))) atTop id (fun _ ↦ P)
      ((expMeasure c).prod (expMeasure c)) := by
  let := isProbabilityMeasure_expMeasure hc
  have hsupp : ∀ᵐ ω ∂P, ∀ i,s.obs i ω∈Ioo a b := by
    apply ae_all_iff.mpr
    intro i
    exact ((s.law i).ae_iff (p:=fun x ↦ x∈Ioo a b) measurableSet_Ioo.mem).mpr hsupport
  have hzero : Q (Ioo a b)ᶜ=0 := ae_iff.mp hsupport
  have hl0 : Q.real (Iic a)=0 := by
    have hsub : Iic a ⊆ (Ioo a b)ᶜ := by intro x hx h; exact not_lt_of_ge hx h.1
    have hz : Q (Iic a)=0 := measure_mono_null hsub hzero
    simp [measureReal_def,hz]
  have hr0 : Q.real (Ici b)=0 := by
    have hsub : Ici b ⊆ (Ioo a b)ᶜ := by intro x hx h; exact not_lt_of_ge hx h.2
    have hz : Q (Ici b)=0 := measure_mono_null hsub hzero
    simp [measureReal_def,hz]
  apply distribution_of_joint_tails
  · intro n
    exact (((aemeasurable_sampleMin s n).sub_const a).const_mul _).prodMk
      ((aemeasurable_const.sub (aemeasurable_sampleMin (reflectedSample s) n).neg).const_mul _)
  intro u v
  let L (n : ℕ) := a+max u 0/(n:ℝ)
  let R (n : ℕ) := b-max v 0/(n:ℝ)
  have hlimit (t : ℝ) (ht : 0≤t) (f : ℝ→ℝ)
      (h : Tendsto (fun x : ℝ ↦ f x/x) (𝓝[>] 0) (𝓝 c)) (hz : f 0=0) :
      Tendsto (fun n : ℕ ↦ (n:ℝ)*f (t/(n:ℝ))) atTop (𝓝 (c*t)) := by
    rcases ht.eq_or_lt with he|he
    · subst t
      simp [hz]
    have ht0 : Tendsto (fun n : ℕ ↦ t/(n:ℝ)) atTop (𝓝[>] 0) := by
      refine tendsto_nhdsWithin_iff.mpr ⟨?_,?_⟩
      · simpa [div_eq_mul_inv] using (tendsto_natCast_atTop_atTop (R:=ℝ)).inv_tendsto_atTop.const_mul t
      · filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
        exact div_pos he (Nat.cast_pos.mpr hn)
    have hh := (h.comp ht0).mul_const t
    apply hh.congr'
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    change f (t/(n:ℝ))/(t/(n:ℝ))*t=(n:ℝ)*f (t/(n:ℝ))
    field_simp [he.ne',show (n:ℝ)≠0 from Nat.cast_ne_zero.mpr hn.ne']
  have hL := hlimit (max u 0) (le_max_right _ _) (fun t ↦ Q.real (Iic (a+t))) hl (by simpa using hl0)
  have hR := hlimit (max v 0) (le_max_right _ _) (fun t ↦ Q.real (Ici (b-t))) hr (by simpa using hr0)
  have h := (Real.tendsto_one_add_pow_exp_of_tendsto
    (g:=fun n ↦ -(Q.real (Iic (L n))+Q.real (Ici (R n))))
    (t:= -(c*max u 0+c*max v 0)) (by simpa only [L,R,mul_neg,mul_add] using (hL.add hR).neg))
  rw [measureReal_prod_prod,exp_tail hc,exp_tail hc]
  have htgt (x : ℝ) : (if 0≤x then Real.exp (-(c*x)) else 1)=Real.exp (-(c*max x 0)) := by
    by_cases hx : 0≤x
    · simp [hx]
    · simp [hx,max_eq_right (le_of_not_ge hx)]
  rw [htgt,htgt,← Real.exp_add,← neg_add]
  apply h.congr'
  obtain ⟨N,hN⟩ := exists_nat_gt ((max u 0+max v 0)/(b-a))
  filter_upwards [eventually_gt_atTop (0:ℕ),eventually_ge_atTop N] with n hn hnN
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hlarge : max u 0+max v 0 < (n:ℝ)*(b-a) :=
    (div_lt_iff₀ (sub_pos.mpr hab)).mp (hN.trans_le (Nat.cast_le.mpr hnN))
  have hLR : L n<R n := by
    have hh := (div_lt_iff₀ hn').mpr (show max u 0+max v 0<(b-a)*(n:ℝ) by rwa [mul_comm])
    rw [add_div] at hh
    dsimp [L,R]
    linarith
  have hcongr : (fun ω ↦ ((n:ℝ)*(sampleMin s n ω-a),
      (n:ℝ)*(b-sampleMax s n ω))) ⁻¹' (Ioi u ×ˢ Ioi v)
      =ᵐ[P] {ω | ∀ i<n,s.obs i ω∈Ioo (L n) (R n)} := by
    filter_upwards [hsupp] with ω hw
    simp only [mem_preimage,mem_prod,mem_Ioi,mem_Ioo]
    rw [← div_lt_iff₀' hn',lt_sub_iff_add_lt,lt_sampleMin_iff _ hn,
      ← div_lt_iff₀' hn',lt_sub_iff_add_lt,add_comm (v/(n:ℝ)),
      ← lt_sub_iff_add_lt,sampleMax_lt_iff _ hn]
    constructor
    · rintro ⟨h1,h2⟩ i hi
      obtain ⟨ha,hb⟩ := hw i
      constructor
      · rcases le_total 0 u with hh|hh
        · simpa [L,max_eq_left hh,add_comm] using h1 i hi
        · simpa [L,max_eq_right hh] using ha
      · rcases le_total 0 v with hh|hh
        · simpa [R,max_eq_left hh] using h2 i hi
        · simpa [R,max_eq_right hh] using hb
    · intro h
      constructor
      · intro i hi
        have hh := (h i hi).1
        dsimp [L] at hh
        linarith [div_le_div_of_nonneg_right (le_max_left u 0) hn'.le]
      · intro i hi
        have hh := (h i hi).2
        dsimp [R] at hh
        linarith [div_le_div_of_nonneg_right (le_max_left v 0) hn'.le]
  rw [measureReal_def P,measure_congr hcongr,← measureReal_def P,
    all_mem_prob s n measurableSet_Ioo]
  congr 1
  have hdisj : Disjoint (Iic (L n)) (Ici (R n)) := by
    rw [Set.disjoint_left]
    intro x hx hy
    exact hLR.not_ge (hy.trans hx)
  have hset : (Ioo (L n) (R n))ᶜ=Iic (L n)∪Ici (R n) := by
    ext x
    change ¬(L n<x ∧ x<R n) ↔ x≤L n ∨ R n≤x
    rw [not_and_or,not_lt,not_lt]
  have he := probReal_compl_eq_one_sub (μ:=Q) (s:=Ioo (L n) (R n)) measurableSet_Ioo
  rw [hset,measureReal_union hdisj measurableSet_Ici] at he
  linarith

/-- Both extreme gaps in physical observation units have independent
rate 1/scale exponential limits. -/
theorem bounded_extreme_joint {m s l : ℝ} (hs : 0<s) (hl : 1<l)
    (sample : IIDSample P (boundedQuantileLaw m s l)) :
    let := isProbabilityMeasure_expMeasure (one_div_pos.mpr hs)
    TendstoInDistribution (fun (n : ℕ) ω ↦ ((n:ℝ)*(sampleMin sample n ω-leftEdge m s l),
      (n:ℝ)*(rightEdge m s l-sampleMax sample n ω))) atTop id (fun _ ↦ P)
      ((expMeasure (1/s)).prod (expMeasure (1/s))) := by
  let := boundedQuantileLaw_probability m s (show 0<l by linarith)
  have hab : leftEdge m s l<rightEdge m s l := by
    unfold leftEdge rightEdge
    linarith [div_pos hs (show 0<l by linarith)]
  obtain ⟨hL,hR⟩ := bounded_tail_slopes (m:=m) hs hl
  exact bounded_jump_joint hab (one_div_pos.mpr hs) (bounded_support hs (by linarith)) hL hR sample


theorem bounded_nullSingleton {m s l : ℝ} (hs : 0<s) (hl : 0<l) :
    NullSingletonClass (boundedQuantileLaw m s l) := by
  constructor
  intro x
  let f := fun v : ℝ ↦ m+s*quantile l v
  have hf : Measurable f := (((quantile_continuous hl).const_mul s).const_add m).measurable
  change ((Threshold.uniformLaw 0 1).map f) {x}=0
  rw [Measure.map_apply hf (measurableSet_singleton x),Threshold.uniformLaw,
    smul_apply,Measure.restrict_apply (hf (measurableSet_singleton x))]
  have hsub : (f ⁻¹' {x}∩Ioo 0 1).Subsingleton := by
    intro u hu v hv
    have he : f u=f v := by
      have h1 : f u=x := hu.1
      have h2 : f v=x := hv.1
      exact h1.trans h2.symm
    dsimp [f] at he
    exact (quantile_strictMonoOn hl).injOn (Ioo_subset_Icc_self hu.2) (Ioo_subset_Icc_self hv.2)
      (mul_left_cancel₀ hs.ne' (add_left_cancel he))
  rw [hsub.measure_zero volume,smul_zero]

/-- The exact estimator used in the preceding finite-sample theorem. -/
noncomputable def ushapedFit {m s l : ℝ} (sample : IIDSample P (boundedQuantileLaw m s l))
    (n : ℕ) (ω : Ω) : ℝ×ℝ := intervalParam l (sampleMin sample n ω) (sampleMax sample n ω)

theorem ushaped_fit_ae {m s l : ℝ} (hs : 0<s) (hl : 1<l) (h2 : l<2)
    (sample : IIDSample P (boundedQuantileLaw m s l)) {n : ℕ} (hn : 2≤n) :
    ∀ᵐ ω ∂P, let z := ushapedFit sample n ω
      0<z.2 ∧ ∃ p, (z.1,p)∈heldScaleGraph (fun i : Fin n ↦ sample.obs i ω) l z.2 ∧
        ∀ (v t : ℝ),0<t → ∀ q,(v,q)∈heldScaleGraph (fun i : Fin n ↦ sample.obs i ω) l t →
          graphLikelihood l t (v,q)≤graphLikelihood l z.2 (z.1,p) ∧
          (graphLikelihood l t (v,q)=graphLikelihood l z.2 (z.1,p) → (v,t)=z) := by
  let := bounded_nullSingleton (m:=m) hs (show 0<l by linarith)
  filter_upwards [ae_nonconstant sample hn] with ω hw
  have hn' : 0<n := by omega
  let x : Fin n→ℝ := fun i ↦ sample.obs i ω
  let a := UnivariateML.Endpoint.sampleMin hn' x
  let b := UnivariateML.Endpoint.sampleMax hn' x
  have hab : a<b := (UnivariateML.Endpoint.extrema_lt_iff hn' x).mpr hw
  have h := held_ushaped_exact hn' hl h2 hab x
    (fun i ↦ ⟨(UnivariateML.Endpoint.min_spec hn' x).1 i,(UnivariateML.Endpoint.max_spec hn' x).1 i⟩)
    (UnivariateML.Endpoint.min_spec hn' x).2 (UnivariateML.Endpoint.max_spec hn' x).2
  change 0<(ushapedFit sample n ω).2 ∧ _
  have he : ushapedFit sample n ω=intervalParam l a b := by
    unfold ushapedFit
    rw [sampleMin_eq_fin sample hn',sampleMax_eq_fin sample hn']
  rw [he]
  exact ⟨by unfold intervalParam; dsimp; positivity,h⟩

/-- Joint physical location/scale errors for the actual non-alias
U-shaped bounded Tukey MLE with shape held. -/
theorem ushaped_mle_limit {m s l : ℝ} (hs : 0<s) (hl : 1<l)
    (sample : IIDSample P (boundedQuantileLaw m s l)) :
    let := isProbabilityMeasure_expMeasure (one_div_pos.mpr hs)
    TendstoInDistribution (fun (n : ℕ) ω ↦
      ((n:ℝ)*((ushapedFit sample n ω).1-m),(n:ℝ)*(s-(ushapedFit sample n ω).2)))
      atTop id (fun _ ↦ P)
      (((expMeasure (1/s)).prod (expMeasure (1/s))).map
        (fun z : ℝ×ℝ ↦ ((z.1-z.2)/2,l*(z.1+z.2)/2))) := by
  let := isProbabilityMeasure_expMeasure (one_div_pos.mpr hs)
  let f : ℝ×ℝ→ℝ×ℝ := fun z ↦ ((z.1-z.2)/2,l*(z.1+z.2)/2)
  have hf : Continuous f := by unfold f; fun_prop
  let Q := ((expMeasure (1/s)).prod (expMeasure (1/s))).map f
  let : IsProbabilityMeasure Q := (Measure.isProbabilityMeasure_map_iff hf.measurable.aemeasurable).mpr inferInstance
  have h := (bounded_extreme_joint hs hl sample).continuous_comp hf
  have he : ∀ n : ℕ, (f ∘ fun ω ↦ ((n:ℝ)*(sampleMin sample n ω-leftEdge m s l),
      (n:ℝ)*(rightEdge m s l-sampleMax sample n ω))) =ᵐ[P]
        (fun ω ↦ ((n:ℝ)*((ushapedFit sample n ω).1-m),(n:ℝ)*(s-(ushapedFit sample n ω).2))) := by
    intro n
    exact ae_of_all _ fun ω ↦ by
      apply Prod.ext
      · simp [f,ushapedFit,intervalParam,leftEdge,rightEdge]; ring
      · simp [f,ushapedFit,intervalParam,leftEdge,rightEdge]; field_simp; ring
  have hg := h.congr he (ae_of_all _ fun _ ↦ rfl)
  refine ⟨hg.forall_aemeasurable,measurable_id.aemeasurable,?_⟩
  simpa only [Measure.map_id,Function.comp_id] using hg.tendsto


end Asymptotics.TukeyLambdaRegular
end
