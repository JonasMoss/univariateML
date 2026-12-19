module

public import Asymptotics.Edge.CriticalCurvature
public import Asymptotics.Families.GPDHeldScale
public import Asymptotics.Endpoint.GPDCritical
import all Asymptotics.Endpoint.GPDJoint
import all Asymptotics.Endpoint.PowerBeta
import all Asymptotics.Families.GPDHeldScale
import all Asymptotics.Families.GPDConfinement
import all UnivariateML.Family.Endpoint

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal
namespace Asymptotics.Endpoint.GPDJoint

/-- Negative-shape log-ratios and their endpoint score component. -/
noncomputable def logRatioSum {n : ℕ} (x : Fin n→ℝ) (b : ℝ) : ℝ :=
  ∑ i, Real.log ((b-x i)/b)

noncomputable def inverseRatioSum {n : ℕ} (x : Fin n→ℝ) (b : ℝ) : ℝ :=
  ∑ i,x i/(b-x i)

theorem logRatioSum_deriv {n : ℕ} (x : Fin n→ℝ) {b : ℝ}
    (hb : 0<b) (hf : ∀ i,x i<b) :
    HasDerivAt (logRatioSum x) (inverseRatioSum x b/b) b := by
  have h (i : Fin n) : HasDerivAt (fun b ↦ Real.log ((b-x i)/b))
      (x i/(b*(b-x i))) b := by
    have hh := (((hasDerivAt_id b).sub_const (x i)).div (hasDerivAt_id b) hb.ne').log
      (div_ne_zero (sub_pos.mpr (hf i)).ne' hb.ne')
    convert hh using 1
    · rfl
    · simp only [id_eq,Pi.div_apply]
      field_simp [(sub_pos.mpr (hf i)).ne']
      ring
  unfold logRatioSum inverseRatioSum
  rw [Finset.sum_div]
  apply HasDerivAt.fun_sum
  intro i _
  convert h i using 1
  field_simp [(sub_pos.mpr (hf i)).ne']

/-- The scale hold alpha*b=beta is exact. In this chart the log
likelihood is n log alpha+(beta-1) times the log-ratio sum. -/
theorem heldScale_log_eq {n : ℕ} (x : Fin n→ℝ) {α b : ℝ}
    (hα : 0<α) (hb : 0<b) (hf : ∀ i,x i<b) :
    jointLog x b (α*b)=(n:ℝ)*Real.log α+(α*b-1)*logRatioSum x b := by
  unfold jointLog logLik logRatioSum
  simp_rw [Real.log_div (sub_pos.mpr (hf _)).ne' hb.ne',Finset.sum_sub_distrib,
    Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,
    Real.log_mul hα.ne' hb.ne']
  ring

/-- A global feasible slice maximizer satisfies the restricted rather
than the two unconstrained score equations. -/
theorem heldScale_stationary {n : ℕ} (x : Fin n→ℝ) {α b : ℝ}
    (hα : 1<α) (hb : 0<b) (hβ : 1<α*b)
    (hx : ∀ i,0<x i ∧ x i<1)
    (hfit : ∀ t, 0<t → 1<α*t →
      fitLikelihood x (unchart t (α*t))≤fitLikelihood x (unchart b (α*b))) :
    (∀ i,x i<b) ∧ (α*b-1)*inverseRatioSum x b+α*b*logRatioSum x b=0 := by
  have hpos : 0<fitLikelihood x (unchart b (α*b)) := by
    apply (Real.exp_pos (jointLog x 1 (α*1))).trans_le
    rw [← fitLikelihood_chart x one_pos (by simpa using hα) (fun i ↦ (hx i).1.le) (fun i ↦ (hx i).2)]
    exact hfit 1 one_pos (by simpa using hα)
  have hf : ∀ i,x i<b := by
    intro i
    by_contra! h
    have hz := density_zero_of_contact hb hβ (hx i).1.le h
    have he : fitLikelihood x (unchart b (α*b))=0 := Finset.prod_eq_zero (Finset.mem_univ i) hz
    linarith
  refine ⟨hf,?_⟩
  let F (t : ℝ) := (n:ℝ)*Real.log α+(α*t-1)*logRatioSum x t
  have hloc : IsLocalMax F b := by
    have hfeas : ∀ᶠ t : ℝ in 𝓝 b, ∀ i : Fin n, x i<t := by
      rw [Filter.eventually_all]
      exact fun i ↦ Ioi_mem_nhds (hf i)
    have hshape : ∀ᶠ t : ℝ in 𝓝 b, 1<α*t :=
      (show ContinuousAt (fun t : ℝ ↦ α*t) b by fun_prop).eventually (Ioi_mem_nhds hβ)
    filter_upwards [Ioi_mem_nhds hb,hfeas,hshape] with t ht hft htβ
    have h := hfit t ht htβ
    rw [fitLikelihood_chart x ht htβ (fun i ↦ (hx i).1.le) hft,
      fitLikelihood_chart x hb hβ (fun i ↦ (hx i).1.le) hf,
      heldScale_log_eq x (by linarith) ht hft,heldScale_log_eq x (by linarith) hb hf] at h
    exact Real.exp_le_exp.mp h
  have hd : HasDerivAt F (α*logRatioSum x b+(α*b-1)*(inverseRatioSum x b/b)) b := by
    simpa [F,id_eq,Pi.mul_apply] using
      ((((hasDerivAt_id b).const_mul α).sub_const 1).mul (logRatioSum_deriv x hb hf)).const_add ((n:ℝ)*Real.log α)
  have hh := hloc.hasDerivAt_eq_zero hd
  have hm := congrArg (fun z : ℝ ↦ b*z) hh
  field_simp at hm
  linarith

theorem logRatioSum_diff_bound {n : ℕ} (x : Fin n→ℝ) {b : ℝ}
    (hb : 0<b) (hf : ∀ i,x i<b) (hx : ∀ i,x i<1) :
    |logRatioSum x b-logRatioSum x 1| ≤ |b-1| *
      ((∑ i,(b-x i)⁻¹)+(∑ i,(1-x i)⁻¹)+(n:ℝ)*(b⁻¹+1)) := by
  unfold logRatioSum
  rw [← Finset.sum_sub_distrib]
  calc
    _ ≤ ∑ i, |Real.log ((b-x i)/b)-Real.log ((1-x i)/1)| := Finset.abs_sum_le_sum_abs _ _
    _ ≤ ∑ i, |b-1| *((b-x i)⁻¹+(1-x i)⁻¹+(b⁻¹+1)) := by
      apply Finset.sum_le_sum
      intro i _
      rw [Real.log_div (sub_pos.mpr (hf i)).ne' hb.ne',div_one]
      rw [show Real.log (b-x i)-Real.log b-Real.log (1-x i)=
        (Real.log (b-x i)-Real.log (1-x i))-(Real.log b-Real.log 1) by simp; ring]
      have h := log_gap_bound (hf i) (hx i)
      have h' := log_gap_bound (x:=0) hb one_pos
      simp only [sub_zero,Real.log_one,inv_one] at h'
      calc
        _ ≤ |Real.log (b-x i)-Real.log (1-x i)|+|Real.log b| := by
          simpa only [Real.log_one,sub_zero] using (abs_sub (Real.log (b-x i)-Real.log (1-x i)) (Real.log b-Real.log 1))
        _ ≤ _ := by rw [mul_add]; exact add_le_add h h'
    _ = _ := by rw [←Finset.mul_sum,Finset.sum_add_distrib,Finset.sum_add_distrib]; simp; left; ring

/-- The actual restricted fit's fixed-shape score residual has only a
linear-in-endpoint ordinary-scale perturbation. -/
theorem heldScale_score_bound {n : ℕ} (x : Fin n→ℝ) {α b C : ℝ}
    (hα : 1<α) (hC : 0≤C)
    (hb : |b-1| ≤1/2) (hβ : 1<α*b)
    (hx : ∀ i,0<x i ∧ x i<1) (hf : ∀ i,x i<b)
    (hstat : (α*b-1)*inverseRatioSum x b+α*b*logRatioSum x b=0)
    (hV : (∑ i,(1-x i)⁻¹)≤C*(n:ℝ)) :
    let K := 10*(α+1)*(1+C+(α-1)⁻¹)
    |endpointScore α x b| ≤K*|b-1| *(|endpointScore α x b|+(n:ℝ))+
      2*α*|logRatioSum x 1+(n:ℝ)/α| := by
  let K := 10*(α+1)*(1+C+(α-1)⁻¹)
  let S := inverseRatioSum x b
  let E := endpointScore α x b
  let Z := logRatioSum x 1+(n:ℝ)/α
  let β := α*b
  have hb0 : 0<b := by linarith [(abs_le.mp hb).1]
  have hα0 : 0<α := by linarith
  have hβ0 : 0<β := by dsimp [β]; positivity
  have hβhi : β≤2*α := by
    dsimp [β]
    nlinarith [mul_le_mul_of_nonneg_left (show b≤2 by linarith [(abs_le.mp hb).2]) hα0.le]
  have hK : 0<K := by dsimp [K]; positivity
  have hS : 0≤S := Finset.sum_nonneg (fun i _ ↦ div_nonneg (hx i).1.le (sub_pos.mpr (hf i)).le)
  have hE : E=(α-1)*S-(n:ℝ) := rfl
  have hSbound : S≤(|E|+(n:ℝ))/(α-1) := by
    apply (le_div_iff₀ (sub_pos.mpr hα)).mpr
    linarith [le_abs_self E]
  have hsum : (∑ i,(b-x i)⁻¹)=(S+n)/b := by
    apply (eq_div_iff hb0.ne').mpr
    have he (i : Fin n) : (b-x i)⁻¹*b=x i/(b-x i)+1 := by
      field_simp [(sub_pos.mpr (hf i)).ne']; ring
    rw [Finset.sum_mul]
    simp_rw [he,Finset.sum_add_distrib,Finset.sum_const,Finset.card_univ,
      Fintype.card_fin,nsmul_eq_mul,mul_one]
    rfl
  have hbinv : b⁻¹≤2 := by
    rw [inv_eq_one_div]
    exact (div_le_iff₀ hb0).mpr (by linarith [(abs_le.mp hb).1])
  have hsum' : (∑ i,(b-x i)⁻¹)≤2*(S+n) := by
    rw [hsum,div_eq_mul_inv]
    nlinarith [mul_le_mul_of_nonneg_left hbinv (show 0≤S+(n:ℝ) by positivity)]
  have hL : |logRatioSum x b-logRatioSum x 1| ≤ |b-1| *(2*S+(C+5)*(n:ℝ)) := by
    apply (logRatioSum_diff_bound x hb0 hf (fun i ↦ (hx i).2)).trans
    apply mul_le_mul_of_nonneg_left _ (abs_nonneg _)
    nlinarith [mul_le_mul_of_nonneg_left hbinv (Nat.cast_nonneg n : 0≤(n:ℝ))]
  have he : E= -α*(b-1)*S-β*(logRatioSum x b-logRatioSum x 1)+(n:ℝ)*(b-1)-β*Z := by
    dsimp [β,Z] at *
    have hs : (α*b-1)*S+α*b*logRatioSum x b=0 := hstat
    have hh : α*b*((n:ℝ)/α)=b*n := by field_simp
    rw [hE]
    nlinarith only [hs,hh]
  have hbound : |E| ≤α*|b-1| *S+β*|logRatioSum x b-logRatioSum x 1|+
      (n:ℝ)*|b-1|+β*|Z| := by
    rw [he]
    calc
      _ ≤ |-α*(b-1)*S-β*(logRatioSum x b-logRatioSum x 1)+(n:ℝ)*(b-1)|+|β*Z| := abs_sub _ _
      _ ≤ (|-α*(b-1)*S-β*(logRatioSum x b-logRatioSum x 1)|+|(n:ℝ)*(b-1)|)+|β*Z| :=
        add_le_add_left (abs_add_le _ _) _
      _ ≤ _ := by
        have hh := abs_sub (-α*(b-1)*S) (β*(logRatioSum x b-logRatioSum x 1))
        simp only [abs_mul,abs_neg,abs_of_pos hα0,abs_of_nonneg hS,abs_of_pos hβ0] at hh
        simp only [abs_mul,abs_of_nonneg (Nat.cast_nonneg n : 0≤(n:ℝ)),abs_of_pos hβ0]
        linarith only [hh]
  have hpre : |E| ≤ |b-1| *(5*α*S+(2*α*(C+5)+1)*(n:ℝ))+2*α*|Z| := by
    have hβL := mul_le_mul_of_nonneg_left hL hβ0.le
    have hR : 0≤ |b-1| *(2*S+(C+5)*(n:ℝ)) := by positivity
    have hβL' := mul_le_mul_of_nonneg_right hβhi hR
    have hβZ := mul_le_mul_of_nonneg_right hβhi (abs_nonneg Z)
    nlinarith only [hbound,hβL,hβL',hβZ]
  have hKbound : 5*α*S+(2*α*(C+5)+1)*(n:ℝ)≤K*(|E|+(n:ℝ)) := by
    have hK1 : 5*α/(α-1)+2*α*(C+5)+1≤K := by
      dsimp [K]
      have ha : 0≤(α-1)⁻¹ := by positivity
      have hα1 : 0≤α-1 := by linarith
      rw [div_eq_mul_inv]
      nlinarith [mul_nonneg hα0.le ha,mul_nonneg hα0.le hC]
    have hh := mul_le_mul_of_nonneg_left hSbound (show 0≤5*α by positivity)
    have hhn : (n:ℝ)≤ |E|+(n:ℝ) := by linarith [abs_nonneg E]
    have hhh := mul_le_mul_of_nonneg_left hhn (show 0≤2*α*(C+5)+1 by positivity)
    have hK' := mul_le_mul_of_nonneg_right hK1 (show 0≤ |E|+(n:ℝ) by positivity)
    rw [div_eq_mul_inv] at hh hK'
    nlinarith only [hh,hhh,hK']
  exact hpre.trans (by
    have hh := mul_le_mul_of_nonneg_left hKbound (abs_nonneg (b-1))
    nlinarith only [hh])


/-- Difference of the fixed-shape scores along two feasible endpoints. -/
theorem heldScale_score_secant {n : ℕ} (x : Fin n→ℝ) {α a b : ℝ}
    (hα : 1<α) (hx : ∀ i,0<x i) (ha : ∀ i,x i<a) (hb : ∀ i,x i<b)
    (hB : endpointScore α x b=0) :
    |endpointScore α x a|=(α-1)*|a-b| *
      (∑ i,x i/((a-x i)*(b-x i))) := by
  have he : endpointScore α x a-endpointScore α x b=(α-1)*(b-a)*
      ∑ i,x i/((a-x i)*(b-x i)) := by
    unfold endpointScore
    rw [show (α-1)*(∑ i,x i/(a-x i))-(n:ℝ)-
        ((α-1)*(∑ i,x i/(b-x i))-(n:ℝ)) =
        (α-1)*((∑ i,x i/(a-x i))-(∑ i,x i/(b-x i))) by ring,
      ← Finset.sum_sub_distrib,mul_assoc]
    simp_rw [Finset.mul_sum]
    apply Finset.sum_congr rfl
    intro i _
    field_simp [(sub_pos.mpr (ha i)).ne',(sub_pos.mpr (hb i)).ne']
    ring
  rw [hB,sub_zero] at he
  rw [he,abs_mul,abs_mul,abs_of_pos (sub_pos.mpr hα),abs_sub_comm b a,
    abs_of_nonneg (Finset.sum_nonneg fun i _ ↦ div_nonneg (hx i).le
      (mul_nonneg (sub_nonneg.mpr (ha i).le) (sub_nonneg.mpr (hb i).le)))]

/-- The shape-only global fit inherits ordinary tightness from the
fixed-shape oracle, even though the endpoint direction has infinite
Fisher information. This is an absorption bound, not a localization
assumption. -/
theorem heldScale_absorb {n : ℕ} (hn : 0<n) (x : Fin n→ℝ)
    {α a b K : ℝ} (hα : 1<α) (hK : 0<K)
    (hx : ∀ i,0<x i) (ha : ∀ i,x i<a) (hb : ∀ i,x i<b)
    (hB : endpointScore α x b=0)
    (hE : |endpointScore α x a| ≤ 2*K*(n:ℝ)*|a-1|+4*α*|logRatioSum x 1+(n:ℝ)/α|)
    (hQ : 4*K*(n:ℝ)/(α-1)≤∑ i,x i/((a-x i)*(b-x i))) :
    |a-b| ≤ |b-1|+2*α/K*(|logRatioSum x 1+(n:ℝ)/α|/(n:ℝ)) ∧
    |endpointScore α x a| ≤ 4*K*(n:ℝ)*|b-1|+8*α*|logRatioSum x 1+(n:ℝ)/α| := by
  have hn0 : 0<(n:ℝ) := by exact_mod_cast hn
  let Z := |logRatioSum x 1+(n:ℝ)/α|
  have hsec := heldScale_score_secant x hα hx ha hb hB
  have hlow : 4*K*(n:ℝ)*|a-b| ≤ |endpointScore α x a| := by
    rw [hsec]
    have h := mul_le_mul_of_nonneg_left hQ (mul_nonneg (sub_pos.mpr hα).le (abs_nonneg (a-b)))
    calc
      _ = (α-1)*|a-b| *(4*K*(n:ℝ)/(α-1)) := by field_simp [(sub_pos.mpr hα).ne']
      _ ≤ _ := h
  have htri : |a-1| ≤ |a-b|+|b-1| := abs_sub_le _ _ _
  have hh := mul_le_mul_of_nonneg_left htri (show 0≤2*K*(n:ℝ) by positivity)
  have hD : |a-b| ≤ |b-1|+2*α/K*(Z/(n:ℝ)) := by
    apply (mul_le_mul_iff_of_pos_left (show 0<2*K*(n:ℝ) by positivity)).mp
    have he : 2*K*(n:ℝ)*(|b-1|+2*α/K*(Z/(n:ℝ)))=
        2*K*(n:ℝ)*|b-1|+4*α*Z := by field_simp [hK.ne',hn0.ne']; ring
    rw [he]
    change _ ≤ 2*K*(n:ℝ)*|b-1|+4*α*Z
    linarith only [hlow,hE,hh]
  refine ⟨hD,?_⟩
  have h := mul_le_mul_of_nonneg_left hD (show 0≤2*K*(n:ℝ) by positivity)
  have he : 2*K*(n:ℝ)*(|b-1|+2*α/K*(Z/(n:ℝ)))=
      2*K*(n:ℝ)*|b-1|+4*α*Z := by field_simp [hK.ne',hn0.ne']; ring
  rw [he] at h
  linarith only [hE,hh,h]

/-- A single extreme observation upgrades an ordinary score bound to
the fractional oracle rate. -/
theorem heldScale_fractional_error_bound {n : ℕ} (x : Fin n→ℝ) {α a b r N R C : ℝ}
    (hα : 1<α) (hr : 0<r) (hN : 0≤N) (hR : 0<R) (hC : 0<C)
    (hx : ∀ i,0<x i) (ha : ∀ i,x i<a) (hb : ∀ i,x i<b)
    (hB : endpointScore α x b=0)
    (hE : |endpointScore α x a| ≤(α-1)*C*N)
    (j : Fin n) (hj : 1/2≤x j) (hgap : r*(b-x j)≤R)
    (hsmall : 2*C*N*R/r≤1/2) :
    r*|a-b| ≤4*C*R^2*(N/r) := by
  let d := b-x j
  let D := |a-b|
  have hd : 0<d := sub_pos.mpr (hb j)
  have hD : 0≤D := abs_nonneg _
  have he := heldScale_score_secant x hα hx ha hb hB
  have hsum : x j/((a-x j)*d) ≤ ∑ i,x i/((a-x i)*(b-x i)) :=
    Finset.single_le_sum (fun i _ ↦ div_nonneg (hx i).le
      (mul_nonneg (sub_nonneg.mpr (ha i).le) (sub_nonneg.mpr (hb i).le))) (Finset.mem_univ j)
  have hsum' := mul_le_mul_of_nonneg_left hsum (mul_nonneg (sub_pos.mpr hα).le hD)
  have h1 : D*(x j/((a-x j)*d))≤C*N := by
    apply (mul_le_mul_iff_of_pos_left (sub_pos.mpr hα)).mp
    rw [← mul_assoc]
    exact hsum'.trans (by rw [← he]; simpa only [mul_assoc] using hE)
  have hprod : D*x j≤C*N*((a-x j)*d) := by
    apply (div_le_iff₀ (mul_pos (sub_pos.mpr (ha j)) hd)).mp
    rwa [← mul_div_assoc] at h1
  have hjgap : a-x j≤d+D := by dsimp [d,D]; linarith [le_abs_self (a-b)]
  have hRd : d≤R/r := (le_div_iff₀ hr).mpr (by simpa [mul_comm] using hgap)
  have hCNd : C*N*d≤1/4 := by
    have h := mul_le_mul_of_nonneg_left hRd (mul_nonneg hC.le hN)
    have he : C*N*(R/r)= (2*C*N*R/r)/2 := by ring
    rw [he] at h
    linarith
  have hprod' : D/2≤C*N*((d+D)*d) := by
    have hh := mul_le_mul_of_nonneg_right hjgap hd.le
    exact (show D/2≤D*x j by nlinarith [mul_le_mul_of_nonneg_left hj hD]).trans
      (hprod.trans (mul_le_mul_of_nonneg_left hh (mul_nonneg hC.le hN)))
  have hD' : D≤4*C*N*d^2 := by
    nlinarith only [hprod',mul_le_mul_of_nonneg_right hCNd hD]
  have hd2 := pow_le_pow_left₀ hd.le hRd 2
  have hh := mul_le_mul_of_nonneg_left (hD'.trans
    (mul_le_mul_of_nonneg_left hd2 (show 0≤4*C*N by positivity))) hr.le
  convert hh using 1
  field_simp


variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {α : ℝ}

def HeldScaleFitsNormalized (s : IIDSample P (powerBetaLaw α))
    (m : EstimatorSequence Ω (ℝ×ℝ)) : Prop :=
  Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω∈shapeOnlyDomain (1/α) ∧
    IsMaxOn (fitLikelihood (fun i : Fin n ↦ s.obs i ω))
      (shapeOnlyDomain (1/α)) (m.estimate n ω))}) atTop (𝓝 0)

theorem heldScale_consistency (hα : 1<α) (s : IIDSample P (powerBetaLaw α))
    (m : EstimatorSequence Ω (ℝ×ℝ)) (hm : HeldScaleFitsNormalized s m) :
    Consistent P (endpointEstimate m) 1 ∧ Consistent P (shapeEstimate m) α := by
  have he : scaledTruthLaw 1 α=powerBetaLaw α := by
    unfold scaledTruthLaw
    simp [one_mul,Measure.map_id']
  have hL := scaledTruthLaw_density (by norm_num : (0:ℝ)<1) hα
  rw [he] at hL
  change powerBetaLaw α=fittedLaw (unchart 1 α) at hL
  let s' : IIDSample P (fittedLaw (unchart 1 α)) :=
    ⟨s.obs,s.independent,fun i ↦ by rw [←hL]; exact s.law i⟩
  have hp : unchart 1 α∈fitDomain := unchart_mem one_pos hα
  have hc := fitted_consistent_slice hp s' (S:=shapeOnlyDomain (1/α))
    (fun q hq ↦ hq.1) ⟨hp,rfl⟩ m (show ProductFitsInProbability s' _ m from hm)
  exact chart_consistent hα m hc

private theorem heldScale_fit_stationary (hα : 1<α)
    (s : IIDSample P (powerBetaLaw α)) (m : EstimatorSequence Ω (ℝ×ℝ))
    (n : ℕ) :
    ∀ᵐ ω ∂P, (m.estimate n ω∈shapeOnlyDomain (1/α) ∧
      IsMaxOn (fitLikelihood (fun i : Fin n ↦ s.obs i ω))
        (shapeOnlyDomain (1/α)) (m.estimate n ω)) →
      1<shapeEstimate m n ω →
    let a := endpointEstimate m n ω
    let x : Fin n→ℝ := fun i ↦ s.obs i ω
    0<a ∧ 1<α*a ∧ (∀ i,0<x i ∧ x i<1) ∧ (∀ i,x i<a) ∧
      (α*a-1)*inverseRatioSum x a+α*a*logRatioSum x a=0 := by
  have hpos : ∀ᵐ ω ∂P, ∀ i : Fin n,0<s.obs i ω ∧ s.obs i ω<1 := by
    apply ae_all_iff.mpr
    intro i
    exact ((s.law i).ae_iff (p:=fun x ↦ 0<x ∧ x<1) (by fun_prop)).mpr
      (powerBetaLaw_support (by linarith))
  filter_upwards [hpos] with ω hx
  intro hfit hb
  let q := m.estimate n ω
  let a := endpointEstimate m n ω
  let β := shapeEstimate m n ω
  have hβ : 1<β := hb
  have hξ : q.2<0 := by
    by_contra! h
    have hh : -1/q.2≤0 := div_nonpos_of_nonpos_of_nonneg (by norm_num) h
    change 1< -1/q.2 at hβ
    linarith
  have hq1 : q.1=1/α := hfit.1.2
  have ha : 0<a := by dsimp [a,endpointEstimate,chart,q] at *; exact div_pos_of_neg_of_neg (neg_neg_of_pos hfit.1.1.1) hξ
  have hβa : β=α*a := by
    change -1/q.2=α*(-q.1/q.2)
    rw [hq1]
    field_simp [hξ.ne',show α≠0 by linarith]
  have hq : unchart a (α*a)=q := by
    rw [← hβa]
    exact unchart_chart hξ.ne
  have hfit' : ∀ t, 0<t → 1<α*t →
      fitLikelihood (fun i : Fin n ↦ s.obs i ω) (unchart t (α*t))≤
        fitLikelihood (fun i : Fin n ↦ s.obs i ω) (unchart a (α*a)) := by
    intro t ht htβ
    rw [hq]
    apply hfit.2
    refine ⟨unchart_mem ht htβ,?_⟩
    change t/(α*t)=1/α
    field_simp [ht.ne',show α≠0 by linarith]
  have h := heldScale_stationary (fun i : Fin n ↦ s.obs i ω) hα ha (hβa ▸ hβ)
    hx hfit'
  exact ⟨ha,hβa ▸ hβ,hx,h⟩

private theorem centeredLog_tight (hα : 1<α) (s : IIDSample P (powerBetaLaw α)) :
    BoundedInProbability P (fun n ω ↦
      (logRatioSum (fun i : Fin n ↦ s.obs i ω) 1+(n:ℝ)/α)/Real.sqrt (n:ℝ)) := by
  have h := (Threshold.exponential_mean_limit (show 0<α by linarith) (logSample s)).continuous_comp
    (g:=fun x : ℝ ↦ -x) continuous_neg
  apply boundedInProbability_of_limit (h.congr (fun n ↦ ae_of_all _ fun ω ↦ ?_)
    (ae_of_all _ fun _ ↦ rfl))
  by_cases hn : n=0
  · simp [hn,rootNError,logRatioSum]
  · have hn0 : 0<(n:ℝ) := Nat.cast_pos.mpr (Nat.pos_of_ne_zero hn)
    unfold rootNError empiricalMean logRatioSum
    simp only [smul_eq_mul,logSample,id_eq,div_one,Function.comp_apply]
    rw [← Fin.sum_univ_eq_sum_range]
    simp only [Finset.sum_neg_distrib]
    field_simp [Real.sqrt_pos.mpr hn0 |>.ne',show α≠0 by linarith]
    rw [Real.sq_sqrt hn0.le]
    ring

private theorem truthInverse_bound (hα : 1<α) (s : IIDSample P (powerBetaLaw α))
    (C : ℝ) (hC : α/(α-1)<C) :
    Tendsto (fun (n : ℕ) ↦ P {ω | C*(n:ℝ)<∑ i : Fin n,(1-s.obs i ω)⁻¹}) atTop (𝓝 0) := by
  let G (n : ℕ) := {ω | (∑ i : Fin n,(1-s.obs i ω)⁻¹)≤C*(n:ℝ)}
  have h : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) := by
    apply nullEvent_failure (P:=P) (G:=G)
    · intro n
      exact nullMeasurableSet_le (Finset.aemeasurable_fun_sum _ fun i : Fin n ↦ fun _ ↦
        (aemeasurable_const.sub (s.law i).aemeasurable).inv) aemeasurable_const
    · filter_upwards [truth_inverse_lln hα s] with ω hw
      filter_upwards [hw.eventually (Iio_mem_nhds hC),eventually_gt_atTop (0:ℕ)] with n hn hn0
      have hnR : 0<(n:ℝ) := by exact_mod_cast hn0
      unfold empiricalMean at hn
      simp only [smul_eq_mul] at hn
      rw [← Fin.sum_univ_eq_sum_range,← div_eq_inv_mul] at hn
      exact ((div_lt_iff₀ hnR).mp hn).le
  refine h.congr fun n ↦ ?_
  congr 1
  ext ω
  simp [G]


private theorem union_zero {A B : ℕ→Set Ω}
    (hA : Tendsto (fun n ↦ P (A n)) atTop (𝓝 0))
    (hB : Tendsto (fun n ↦ P (B n)) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P (A n∪B n)) atTop (𝓝 0) := by
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds
    (by simpa using hA.add hB) (fun _ ↦ bot_le) (fun n ↦ measure_union_le _ _)

private theorem heldScale_good (hα : 1<α) (s : IIDSample P (powerBetaLaw α))
    (m : EstimatorSequence Ω (ℝ×ℝ)) (hm : HeldScaleFitsNormalized s m)
    {C δ : ℝ} (hC : α/(α-1)<C) (hδ : 0<δ) :
    let K := 10*(α+1)*(1+C+(α-1)⁻¹)
    ∃ G : ℕ→Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n,∀ᵐ ω ∂P, ω∈G n →
      let a := endpointEstimate m n ω
      let x : Fin n→ℝ := fun i ↦ s.obs i ω
      |a-1| ≤ δ ∧ (∀ i,0<x i ∧ x i<1) ∧ (∀ i,x i<a) ∧
      |endpointScore α x a| ≤ 2*K*(n:ℝ)*|a-1|+4*α*|logRatioSum x 1+(n:ℝ)/α| := by
  let K := 10*(α+1)*(1+C+(α-1)⁻¹)
  have hC0 : 0≤C := (div_pos (by linarith : 0<α) (sub_pos.mpr hα)).le.trans hC.le
  have hK : 0<K := by dsimp [K]; positivity
  let ρ := min δ (min (1/2:ℝ) (1/(2*K)))
  have hρ : 0<ρ := lt_min hδ (lt_min (by norm_num) (by positivity))
  let A (n : ℕ) := {ω | ρ< |endpointEstimate m n ω-1|}
  let B (n : ℕ) := {ω | shapeEstimate m n ω≤1}
  let D (n : ℕ) := {ω | C*(n:ℝ)<∑ i : Fin n,(1-s.obs i ω)⁻¹}
  let E (n : ℕ) := {ω | ¬ (m.estimate n ω∈shapeOnlyDomain (1/α) ∧
    IsMaxOn (fitLikelihood (fun i : Fin n ↦ s.obs i ω))
      (shapeOnlyDomain (1/α)) (m.estimate n ω))}
  obtain ⟨ha,hb⟩ := heldScale_consistency hα s m hm
  have hA : Tendsto (fun n ↦ P (A n)) atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds
      ((tendstoInMeasure_iff_norm.mp ha) ρ hρ) (fun _ ↦ bot_le)
    intro n
    apply measure_mono
    intro ω h
    change ρ< |endpointEstimate m n ω-1| at h
    simpa [Real.norm_eq_abs] using h.le
  have hB : Tendsto (fun n ↦ P (B n)) atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds
      ((tendstoInMeasure_iff_norm.mp hb) (α-1) (sub_pos.mpr hα)) (fun _ ↦ bot_le)
    intro n
    apply measure_mono
    intro ω h
    change shapeEstimate m n ω≤1 at h
    change α-1≤‖shapeEstimate m n ω-α‖
    rw [Real.norm_eq_abs,abs_of_nonpos (by linarith)]
    linarith
  have hD : Tendsto (fun n ↦ P (D n)) atTop (𝓝 0) := truthInverse_bound hα s C hC
  have hE : Tendsto (fun n ↦ P (E n)) atTop (𝓝 0) := hm
  let G (n : ℕ) := ((A n∪B n)∪(D n∪E n))ᶜ
  refine ⟨G,by simpa [G] using union_zero (union_zero hA hB) (union_zero hD hE),?_⟩
  intro n
  filter_upwards [heldScale_fit_stationary hα s m n] with ω hstat
  intro hw
  have hfit : m.estimate n ω∈shapeOnlyDomain (1/α) ∧
    IsMaxOn (fitLikelihood (fun i : Fin n ↦ s.obs i ω))
      (shapeOnlyDomain (1/α)) (m.estimate n ω) :=
    not_not.mp fun h ↦ hw (Or.inr (Or.inr h))
  have hβ : 1<shapeEstimate m n ω := lt_of_not_ge fun h ↦ hw (Or.inl (Or.inr h))
  have hnear : |endpointEstimate m n ω-1| ≤ρ := le_of_not_gt fun h ↦ hw (Or.inl (Or.inl h))
  have hV : (∑ i : Fin n,(1-s.obs i ω)⁻¹)≤C*(n:ℝ) :=
    le_of_not_gt fun h ↦ hw (Or.inr (Or.inl h))
  obtain ⟨ha,hβa,hx,hf,hstationary⟩ := hstat hfit hβ
  let a := endpointEstimate m n ω
  let x : Fin n→ℝ := fun i ↦ s.obs i ω
  have hnear' : |a-1| ≤1/2 := hnear.trans ((min_le_right _ _).trans (min_le_left _ _))
  have hb := heldScale_score_bound x hα hC0 hnear' hβa hx hf hstationary hV
  change |endpointScore α x a| ≤K*|a-1| *(|endpointScore α x a|+(n:ℝ))+
    2*α*|logRatioSum x 1+(n:ℝ)/α| at hb
  have hsmall : K*|a-1| ≤1/2 := by
    have h := hnear.trans ((min_le_right _ _).trans (min_le_right _ _))
    have h' := mul_le_mul_of_nonneg_left h hK.le
    have he : K*(1/(2*K))=1/2 := by field_simp
    rwa [he] at h'
  refine ⟨hnear.trans (min_le_left _ _),hx,hf,?_⟩
  have h := mul_le_mul_of_nonneg_right hsmall (abs_nonneg (endpointScore α x a))
  nlinarith only [hb,h]

set_option maxHeartbeats 600000 in
/-- The actual held-scale, held-threshold fit has the same fractional
endpoint law as the fixed-shape endpoint oracle. -/
theorem heldScale_fractional_oracle_error (hα : 1<α) (h2 : α<2)
    (s : IIDSample P (powerBetaLaw α)) (m : EstimatorSequence Ω (ℝ×ℝ))
    (hm : HeldScaleFitsNormalized s m) :
    TendstoInMeasure P (fun n ω ↦ endpointScale α n*
      (endpointEstimate m n ω-(endpointOracle s).estimate n ω)) atTop (fun _ ↦ 0) := by
  let C := α/(α-1)+1
  have hC : α/(α-1)<C := by dsimp [C]; linarith
  let K := 10*(α+1)*(1+C+(α-1)⁻¹)
  have hK : 0<K := by dsimp [K,C]; positivity
  obtain ⟨δ,hδ,Gc,hGc,hcross⟩ := uniform_cross_gap_good hα h2 s (4*K/(α-1))
  obtain ⟨G,hG,hgood⟩ := heldScale_good hα s m hm hC hδ
  let A (n : ℕ) := (G n)ᶜ∪(Gc n)ᶜ
  have hA : Tendsto (fun n ↦ P (A n)) atTop (𝓝 0) := union_zero hG hGc
  let r := endpointScale α
  let b := (endpointOracle s).estimate
  let a := endpointEstimate m
  let N (n : ℕ) := Real.sqrt (n:ℝ)
  let X n ω := r n*(b n ω-1)
  let Y n ω := (logRatioSum (fun i : Fin n ↦ s.obs i ω) 1+(n:ℝ)/α)/N n
  let T n ω := r n*Threshold.sampleMin (distanceSample s) n ω
  let := poissonLaw_probability α
  let := Threshold.weibullExtremeLaw_probability (α:=α) (c:=1) (by norm_num)
  have hX : BoundedInProbability P X := boundedInProbability_of_limit (endpointOracle_limit hα h2 s)
  have hY : BoundedInProbability P Y := centeredLog_tight hα s
  have hT : BoundedInProbability P T := boundedInProbability_of_limit (distance_min_limit hα s)
  have hrInf : Tendsto r atTop atTop := endpointScale_tendsto_atTop (by linarith)
  have hratio : Tendsto (fun n ↦ N n/r n) atTop (𝓝 0) := sqrt_div_endpointScale_limit hα h2
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  refine tendsto_order.2 ⟨fun z hz ↦ Eventually.of_forall fun _ ↦ hz.trans_le bot_le,?_⟩
  intro η hη
  have hη4 : 0<η/2/2 := ENNReal.half_pos (ENNReal.half_pos hη.ne').ne'
  obtain ⟨RX,hRX,hXt⟩ := hX _ hη4
  obtain ⟨RY,hRY,hYt⟩ := hY _ hη4
  obtain ⟨RT,hRT,hTt⟩ := hT _ hη4
  let R := RX+RY+RT+1
  have hR : 0<R := by dsimp [R]; linarith
  let D := (4*K+8*α)*R/(α-1)
  have hD : 0<D := by dsimp [D]; positivity
  have hsmall : Tendsto (fun n ↦ 2*D*(N n/r n)*(2*R)) atTop (𝓝 0) := by
    simpa using (hratio.const_mul (2*D)).mul_const (2*R)
  have hrem : Tendsto (fun n ↦ 4*D*(2*R)^2*(N n/r n)) atTop (𝓝 0) := by
    simpa using hratio.const_mul (4*D*(2*R)^2)
  filter_upwards [hA.eventually (Iio_mem_nhds hη4),hXt,hYt,hTt,
    eventually_gt_atTop (0:ℕ),hrInf.eventually (eventually_gt_atTop (max (R/δ) (2*R))),
    hratio.eventually (Iio_mem_nhds (show (0:ℝ)<1 by norm_num)),
    hsmall.eventually (Iio_mem_nhds (show (0:ℝ)<1/2 by norm_num)),
    hrem.eventually (Iio_mem_nhds hε)] with n hAt hXt hYt hTt hn hrlarge hratio' hsmall' hrem'
  let B := {ω | RX<‖X n ω‖}
  let F := {ω | RY<‖Y n ω‖}
  let H := {ω | RT<‖T n ω‖}
  refine (measure_mono_ae (t:=(A n∪B)∪(F∪H)) ?_).trans_lt
    ((measure_union_le _ _).trans_lt (by
      have hAB := (measure_union_le (A n) B).trans_lt (ENNReal.add_lt_add hAt hXt)
      have hFH := (measure_union_le F H).trans_lt (ENNReal.add_lt_add hYt hTt)
      simpa only [ENNReal.add_halves] using ENNReal.add_lt_add hAB hFH))
  filter_upwards [hgood n,hcross n,endpointOracle_root hα s hn] with ω hg hc horr
  intro hfail
  by_contra hbad
  have hG' : ω∈G n := by by_contra h; exact hbad (Or.inl (Or.inl (Or.inl h)))
  have hGc' : ω∈Gc n := by by_contra h; exact hbad (Or.inl (Or.inl (Or.inr h)))
  have hX' : ‖X n ω‖≤RX := le_of_not_gt fun h ↦ hbad (Or.inl (Or.inr h))
  have hY' : ‖Y n ω‖≤RY := le_of_not_gt fun h ↦ hbad (Or.inr (Or.inl h))
  have hT' : ‖T n ω‖≤RT := le_of_not_gt fun h ↦ hbad (Or.inr (Or.inr h))
  obtain ⟨ha,hx,hfa,hE⟩ := hg hG'
  obtain ⟨hfb,hB⟩ := horr
  have hr : 0<r n := Real.rpow_pos_of_pos (Nat.cast_pos.mpr hn) _
  have hnR : 0<(n:ℝ) := by exact_mod_cast hn
  have hN : 0<N n := Real.sqrt_pos.mpr hnR
  have hNr : N n≤r n := by simpa only [one_mul] using ((div_lt_iff₀ hr).mp hratio').le
  have hbor : r n*|b n ω-1| ≤R := by
    have hh := hX'.trans (show RX≤R by dsimp [R]; linarith)
    simpa [X,Real.norm_eq_abs,abs_mul,abs_of_pos hr] using hh
  have hbn : |b n ω-1| ≤δ := by
    have h := (div_lt_iff₀ hδ).mp ((le_max_left _ _).trans_lt hrlarge)
    exact (le_of_lt (lt_of_mul_lt_mul_left (by nlinarith only [hbor,h]) hr.le))
  have hz : |logRatioSum (fun i : Fin n ↦ s.obs i ω) 1+(n:ℝ)/α| ≤R*N n := by
    have hh := hY'.trans (show RY≤R by dsimp [R]; linarith)
    rw [Real.norm_eq_abs] at hh
    dsimp [Y] at hh
    rw [abs_div,abs_of_pos hN] at hh
    exact (div_le_iff₀ hN).mp hh
  have hQ := hc hGc' (a n ω) (b n ω) ha hbn hfa hfb
  have hQ' : 4*K*(n:ℝ)/(α-1)≤∑ i : Fin n,s.obs i ω/((a n ω-s.obs i ω)*(b n ω-s.obs i ω)) := by
    convert hQ using 1
    ring
  have hh := (heldScale_absorb hn (fun i : Fin n ↦ s.obs i ω) hα hK
    (fun i ↦ (hx i).1) hfa hfb hB hE hQ').2
  have hboN : (n:ℝ)*|b n ω-1| ≤R*N n := by
    have h := mul_le_mul_of_nonneg_right hNr (abs_nonneg (b n ω-1))
    have h' := mul_le_mul_of_nonneg_right (h.trans hbor) hN.le
    have hN2 : (N n)^2=(n:ℝ) := Real.sq_sqrt hnR.le
    calc
      _ = (N n)^2*|b n ω-1| := by rw [hN2]
      _ = N n*|b n ω-1| *N n := by ring
      _ ≤ _ := h'
  have hE' : |endpointScore α (fun i : Fin n ↦ s.obs i ω) (a n ω)| ≤(α-1)*D*N n := by
    have he : (α-1)*D=(4*K+8*α)*R := by dsimp [D]; field_simp
    rw [he]
    nlinarith only [hh,mul_le_mul_of_nonneg_left hboN (show 0≤4*K by positivity),
      mul_le_mul_of_nonneg_left hz (show 0≤8*α by positivity)]
  obtain ⟨j,hj⟩ := (UnivariateML.Endpoint.min_spec hn
    (fun i : Fin n ↦ (distanceSample s).obs i ω)).2
  have hj' : Threshold.sampleMin (distanceSample s) n ω=1-s.obs j ω := by
    rw [Threshold.sampleMin_eq_fin _ hn]
    exact hj.symm
  have hTbound : r n*|1-s.obs j ω| ≤R := by
    have hh := hT'.trans (show RT≤R by dsimp [R]; linarith)
    rw [show T n ω=r n*(1-s.obs j ω) by simp [T,hj'],Real.norm_eq_abs,abs_mul,abs_of_pos hr] at hh
    exact hh
  have hjhalf : 1/2≤s.obs j ω := by
    have h := (le_max_right _ _).trans_lt hrlarge
    have hd : r n*(1-s.obs j ω)≤R := (mul_le_mul_of_nonneg_left (le_abs_self _) hr.le).trans hTbound
    by_contra! hbad
    nlinarith only [h,hd,mul_lt_mul_of_pos_left (show 1/2<1-s.obs j ω by linarith) hr]
  have hgap : r n*(b n ω-s.obs j ω)≤2*R := by
    nlinarith only [hbor,hTbound,mul_le_mul_of_nonneg_left (le_abs_self (b n ω-1)) hr.le,
      mul_le_mul_of_nonneg_left (le_abs_self (1-s.obs j ω)) hr.le]
  have hsm : 2*D*N n*(2*R)/r n≤1/2 := by
    convert hsmall'.le using 1 <;> ring
  have hfin := heldScale_fractional_error_bound (fun i : Fin n ↦ s.obs i ω) hα hr hN.le
    (show 0<2*R by positivity) hD (fun i ↦ (hx i).1) hfa hfb hB hE' j hjhalf hgap hsm
  change ε≤‖r n*(a n ω-b n ω)-0‖ at hfail
  rw [sub_zero,Real.norm_eq_abs,abs_mul,abs_of_pos hr] at hfail
  exact (lt_of_le_of_lt hfin hrem').not_ge hfail


theorem heldScale_fractional_limit (hα : 1<α) (h2 : α<2)
    (s : IIDSample P (powerBetaLaw α)) (m : EstimatorSequence Ω (ℝ×ℝ))
    (hm : HeldScaleFitsNormalized s m) :
    let := poissonLaw_probability α
    TendstoInDistribution (fun n ω ↦ endpointScale α n*(endpointEstimate m n ω-1))
      atTop (poissonRoot α) (fun _ ↦ P) (poissonLaw α) := by
  let := poissonLaw_probability α
  apply limit_of_sub_tendstoInMeasure (endpointOracle_limit hα h2 s)
    (fun n ↦ ((endpointEstimate_measurable m n).sub_const 1).const_mul _ |>.aemeasurable)
  apply (heldScale_fractional_oracle_error hα h2 s m hm).congr
    (fun n ↦ ae_of_all _ fun ω ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  ring

/-- A coarse cutoff at n^(-1/4). It is larger than every bounded
ordinary-rate displacement, but retains half the logarithmically
diverging critical curvature. -/
noncomputable def coarseCut (n : ℕ) : ℝ :=
  if 0<n then (Real.sqrt (Real.sqrt (n:ℝ)))⁻¹ else 1

private theorem coarseCut_pos (n : ℕ) : 0<coarseCut n := by
  unfold coarseCut
  split_ifs with hn
  · exact inv_pos.mpr (Real.sqrt_pos.mpr (Real.sqrt_pos.mpr (Nat.cast_pos.mpr hn)))
  · norm_num

private theorem coarseCut_le_one (n : ℕ) : coarseCut n≤1 := by
  unfold coarseCut
  split_ifs with hn
  · have hn1 : (1:ℝ)≤n := by exact_mod_cast hn
    have h : (1:ℝ)≤Real.sqrt (Real.sqrt (n:ℝ)) := by
      exact (by simpa using Real.sqrt_le_sqrt (show (1:ℝ)≤Real.sqrt (n:ℝ) by simpa using Real.sqrt_le_sqrt hn1))
    exact inv_le_one_of_one_le₀ h
  · norm_num

private theorem coarseCut_tendsto : Tendsto coarseCut atTop (𝓝 0) := by
  apply ((Real.tendsto_sqrt_atTop.comp (Real.tendsto_sqrt_atTop.comp
    tendsto_natCast_atTop_atTop)).inv_tendsto_atTop).congr'
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  simp [coarseCut,hn]

private theorem coarseCut_scaled : Tendsto (fun n : ℕ ↦ Real.sqrt (n:ℝ)*coarseCut n) atTop atTop := by
  apply (Real.tendsto_sqrt_atTop.comp (Real.tendsto_sqrt_atTop.comp
    tendsto_natCast_atTop_atTop)).congr'
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  have h := Real.sqrt_pos.mpr (Real.sqrt_pos.mpr (Nat.cast_pos.mpr hn : 0<(n:ℝ)))
  rw [coarseCut,if_pos hn]
  field_simp
  change Real.sqrt (Real.sqrt (n:ℝ))*Real.sqrt (Real.sqrt (n:ℝ))=Real.sqrt (n:ℝ)
  rw [← pow_two,Real.sq_sqrt (Real.sqrt_nonneg _)]

private theorem coarseCut_log {n : ℕ} (hn : 0<n) :
    -2*Real.log (coarseCut n)=Real.log (n:ℝ)/2 := by
  rw [coarseCut,if_pos hn,Real.log_inv,Real.log_sqrt (Real.sqrt_nonneg _),
    Real.log_sqrt (Nat.cast_nonneg _)]
  ring

set_option maxHeartbeats 400000 in
/-- Critical empirical curvature with a coarser, ordinary-rate safe
cutoff. Both the logarithmic mean and row variance are controlled. -/
theorem coarse_critical_derivative_lln (s : IIDSample P (powerBetaLaw 2)) :
    TendstoInMeasure P (fun n ω ↦ (∑ i : Fin n,
      truncatedDerivative (coarseCut n) (1-s.obs i ω))/(criticalRate n)^2)
      atTop (fun _ ↦ (1/2:ℝ)) := by
  let X (n i : ℕ) (ω : Ω) := (criticalRate n ^ 2)⁻¹ *
    truncatedDerivative (coarseCut n) (1-s.obs i ω)
  let W (n : ℕ) (ω : Ω) := ∑ i ∈ Finset.range n, X n i ω
  have hmf (n : ℕ) : Measurable (truncatedDerivative (coarseCut n)) :=
    ((measurable_tailInverse _).pow_const 2).sub (measurable_tailInverse _)
  have hX (n i : ℕ) : MemLp (X n i) 2 P :=
    ((powerBeta_distance_law s i).memLp_fun_comp
      (truncatedDerivative_memLp (coarseCut_pos n))).const_mul _
  have hind (n : ℕ) : iIndepFun (X n) P := by
    exact s.independent.comp
      (fun _ x ↦ (criticalRate n ^ 2)⁻¹*truncatedDerivative (coarseCut n) (1-x))
      (fun _ ↦ ((hmf n).comp (by fun_prop)).const_mul _)
  have hW (n : ℕ) : MemLp (W n) 2 P := by
    rw [show W n = ∑ i ∈ Finset.range n, X n i by funext ω; simp only [W,Finset.sum_apply]]
    exact memLp_finsetSum' (Finset.range n) (fun i _ ↦ hX n i)
  have hlog := Real.tendsto_log_atTop.comp tendsto_natCast_atTop_atTop
  have hmean : Tendsto (fun n ↦ ∫ ω, W n ω ∂P) atTop (𝓝 (1/2:ℝ)) := by
    have h := tendsto_const_nhds (x:=(1/2:ℝ)) |>.sub
      (((tendsto_const_nhds (x:=(1:ℝ))).sub coarseCut_tendsto).const_mul 2 |>.mul hlog.inv_tendsto_atTop)
    simp only [mul_zero,sub_zero] at h
    refine h.congr' ?_
    filter_upwards [eventually_gt_atTop (1:ℕ)] with n hn
    have hn' : (1:ℝ) < n := by exact_mod_cast hn
    have hn0 : 0 < (n:ℝ) := by linarith
    have hl := Real.log_pos hn'
    have hr : criticalRate n ^ 2 = (n:ℝ)*Real.log n :=
      Real.sq_sqrt (mul_nonneg hn0.le hl.le)
    have he (i : ℕ) : (∫ ω, X n i ω ∂P) =
        (criticalRate n ^ 2)⁻¹ * (-2*Real.log (coarseCut n)-2*(1-coarseCut n)) := by
      unfold X
      rw [integral_const_mul]
      congr 1
      exact ((powerBeta_distance_law s i).integral_comp (hmf n).aestronglyMeasurable).trans
        (truncatedDerivative_mean (coarseCut_pos n) (coarseCut_le_one n))
    unfold W
    rw [integral_finsetSum _ (fun i _ ↦ (hX n i).integrable one_le_two)]
    simp_rw [he, Finset.sum_const, Finset.card_range, nsmul_eq_mul, hr,
      coarseCut_log (show 0<n by omega)]
    simp only [Pi.inv_apply,Function.comp_apply]
    field_simp [hn0.ne',hl.ne']
  have hvar : Tendsto (fun n ↦ Var[W n; P]) atTop (𝓝 0) := by
    have h := (hlog.inv_tendsto_atTop.pow 2).const_mul 4
    simp only [zero_pow (by norm_num : (2:ℕ)≠0),mul_zero] at h
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds h
    · exact Filter.Eventually.of_forall fun n ↦ variance_nonneg _ _
    · filter_upwards [eventually_gt_atTop (1:ℕ)] with n hn
      have hn' : (1:ℝ)<n := by exact_mod_cast hn
      have hn0 : 0<(n:ℝ) := by linarith
      have hl := Real.log_pos hn'
      have hr : criticalRate n^2=(n:ℝ)*Real.log n := Real.sq_sqrt (mul_nonneg hn0.le hl.le)
      have hcut : (coarseCut n)⁻¹^2=Real.sqrt (n:ℝ) := by
        rw [coarseCut,if_pos (show 0<n by omega),inv_inv,Real.sq_sqrt (Real.sqrt_nonneg _)]
      have hsqrt : Real.sqrt (n:ℝ)≤(n:ℝ) := by
        have hsq := Real.sq_sqrt hn0.le
        by_contra! hh
        nlinarith [Real.sqrt_nonneg (n:ℝ)]
      have hlogn : Real.log (n:ℝ)≤(n:ℝ) := (Real.log_le_sub_one_of_pos hn0).trans (by linarith)
      rw [show W n = ∑ i ∈ Finset.range n, X n i by funext ω; simp only [W,Finset.sum_apply]]
      rw [IndepFun.variance_sum (fun i _ ↦ hX n i) (fun i _ j _ hij ↦ (hind n).indepFun hij)]
      have he (i : ℕ) : Var[X n i; P] ≤ ((criticalRate n ^ 2)⁻¹)^2*(4*(n:ℝ)) := by
        unfold X
        rw [variance_const_mul]
        apply mul_le_mul_of_nonneg_left _ (sq_nonneg _)
        have hlaw := powerBeta_distance_law s i
        have heq : Var[truncatedDerivative (coarseCut n); scaledDistanceLaw 2 1] =
            Var[fun ω ↦ truncatedDerivative (coarseCut n) (1-s.obs i ω); P] := by
          rw [← hlaw.map_eq, variance_map (hmf n).aemeasurable hlaw.aemeasurable]
          rfl
        rw [← heq]
        apply (truncatedDerivative_variance_bound (coarseCut_pos n) (coarseCut_le_one n)).trans
        rw [hcut,coarseCut_log (show 0<n by omega)]
        linarith
      calc
        _ ≤ ∑ i ∈ Finset.range n, ((criticalRate n ^ 2)⁻¹)^2*(4*(n:ℝ)) :=
          Finset.sum_le_sum fun i _ ↦ he i
        _ = _ := by
          rw [Finset.sum_const,Finset.card_range,nsmul_eq_mul,hr]
          change _=4*((Real.log (n:ℝ))⁻¹)^2
          field_simp [hn0.ne',hl.ne']
  have hconv : TendstoInMeasure P W atTop (fun _ ↦ (1/2:ℝ)) := by
    rw [tendstoInMeasure_iff_measureReal_norm]
    intro ε hε
    have hv := hvar.div_const ((ε/2)^2)
    rw [zero_div] at hv
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hv
    · exact Filter.Eventually.of_forall fun _ ↦ measureReal_nonneg
    · filter_upwards [(Metric.tendsto_nhds.mp hmean) (ε/2) (by linarith)] with n hn
      have hn' : |(∫ ω, W n ω ∂P)-1/2| < ε/2 := by simpa only [Real.dist_eq] using hn
      apply le_trans (measureReal_mono (show {ω | ε ≤ ‖W n ω-1/2‖} ⊆
          {ω | ε/2 ≤ |W n ω-(∫ ω, W n ω ∂P)|} from ?_)) (by
          have hh := meas_ge_le_variance_div_sq (hW n) (show 0 < ε/2 by linarith)
          exact (ENNReal.toReal_mono ENNReal.ofReal_lt_top.ne hh).trans_eq
            (ENNReal.toReal_ofReal (div_nonneg (variance_nonneg _ _) (sq_nonneg _))))
      intro ω hω
      change ε ≤ ‖W n ω-1/2‖ at hω
      rw [Real.norm_eq_abs] at hω
      have hh := abs_add_le (W n ω-(∫ ω, W n ω ∂P)) ((∫ ω, W n ω ∂P)-1/2)
      rw [sub_add_sub_cancel] at hh
      change ε/2 ≤ |W n ω-(∫ ω, W n ω ∂P)|
      linarith
  apply hconv.congr (fun n ↦ ae_of_all _ fun ω ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  unfold W X
  rw [← Finset.mul_sum, Fin.sum_univ_eq_sum_range
      (fun i ↦ truncatedDerivative (coarseCut n) (1-s.obs i ω))]
  ring


/-- Feasible endpoint secant curvature retains at least a quarter of
the truth's truncated negative derivative when both endpoints are
within the cutoff. -/
theorem heldScale_cutoff_secant {n : ℕ} (x : Fin n→ℝ) {a b δ : ℝ}
    (hδ : 0<δ) (ha : |a-1| ≤δ) (hb : |b-1| ≤δ)
    (hx : ∀ i,0<x i ∧ x i<1) (hfa : ∀ i,x i<a) (hfb : ∀ i,x i<b) :
    (∑ i,truncatedDerivative δ (1-x i))/4 ≤
      ∑ i,x i/((a-x i)*(b-x i)) := by
  rw [Finset.sum_div]
  apply Finset.sum_le_sum
  intro i _
  let d := 1-x i
  have hd : 0<d := sub_pos.mpr (hx i).2
  by_cases h : δ<d
  · have htr : tailInverse δ (1-x i)=d⁻¹ := indicator_of_mem h _
    have he : truncatedDerivative δ (1-x i)/4=x i/(4*d^2) := by
      rw [truncatedDerivative,htr]
      dsimp [d]
      field_simp [hd.ne']
      <;> ring
    rw [he]
    have ha' : a-x i≤2*d := by dsimp [d] at *; linarith [(abs_le.mp ha).2]
    have hb' : b-x i≤2*d := by dsimp [d] at *; linarith [(abs_le.mp hb).2]
    apply div_le_div_of_nonneg_left (hx i).1.le
      (mul_pos (sub_pos.mpr (hfa i)) (sub_pos.mpr (hfb i)))
    have hh := mul_le_mul ha' hb' (sub_nonneg.mpr (hfb i).le) (by positivity : 0≤2*d)
    nlinarith
  · have htr : tailInverse δ (1-x i)=0 :=
      indicator_of_notMem (fun hh : 1-x i∈Ioi δ ↦ h hh) _
    rw [truncatedDerivative,htr]
    simp only [zero_pow (by norm_num : (2:ℕ)≠0),sub_zero,zero_div]
    exact div_nonneg (hx i).1.le
      (mul_nonneg (sub_nonneg.mpr (hfa i).le) (sub_nonneg.mpr (hfb i).le))

/-- Fixed truncated critical curvature can dominate any multiple of n.
This supplies the uniform ordinary-rate absorption step. -/
private theorem critical_fixed_cross_good (s : IIDSample P (powerBetaLaw 2))
    (K C : ℝ) (hK : 0<K) (hC : 2<C) :
    ∃ δ>0, ∃ G : ℕ→Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n,∀ᵐ ω ∂P, ω∈G n → ∀ a b : ℝ,
        |a-1| ≤δ → |b-1| ≤δ →
        (∀ i : Fin n,0<s.obs i ω ∧ s.obs i ω<1) →
        (∀ i : Fin n,s.obs i ω<a) → (∀ i : Fin n,s.obs i ω<b) →
        4*K*(n:ℝ)≤∑ i : Fin n,s.obs i ω/((a-s.obs i ω)*(b-s.obs i ω)) := by
  let := distanceLaw_probability (by norm_num : (0:ℝ)<2)
  let B := 4*K+C+1
  have hB : 0<B := by dsimp [B]; linarith
  obtain ⟨δ,hδ,hcut⟩ := Edge.Gaussian.fixed_curvature_cutoff
    (Edge.powerBeta_edge (by norm_num : (1:ℝ)<2))
    (Edge.powerBeta_density (by norm_num : (1:ℝ)<2)) (distanceSample s) B hB
  let A (n : ℕ) := {ω | (∑ i : Fin n,(tailInverse δ (1-s.obs i ω))^2)<4*B*(n:ℝ)}
  let D (n : ℕ) := {ω | C*(n:ℝ)<∑ i : Fin n,(1-s.obs i ω)⁻¹}
  have hA : Tendsto (fun n ↦ P (A n)) atTop (𝓝 0) := by
    refine hcut.congr fun n ↦ ?_
    congr 1
    ext ω
    change (∑ i ∈ Finset.range n,(tailInverse δ (1-s.obs i ω))^2)<4*B*(n:ℝ) ↔ _
    rw [← Fin.sum_univ_eq_sum_range]
    rfl
  have hD : Tendsto (fun n ↦ P (D n)) atTop (𝓝 0) :=
    truthInverse_bound (by norm_num) s C (by norm_num; linarith)
  let G (n : ℕ) := (A n∪D n)ᶜ
  refine ⟨δ,hδ,G,by simpa [G] using union_zero hA hD,?_⟩
  intro n
  apply ae_of_all
  intro ω hw a b ha hb hx hfa hfb
  have hsq : 4*B*(n:ℝ)≤∑ i : Fin n,(tailInverse δ (1-s.obs i ω))^2 :=
    le_of_not_gt fun h ↦ hw (Or.inl h)
  have hV : (∑ i : Fin n,(1-s.obs i ω)⁻¹)≤C*(n:ℝ) :=
    le_of_not_gt fun h ↦ hw (Or.inr h)
  have htail : (∑ i : Fin n,tailInverse δ (1-s.obs i ω))≤C*(n:ℝ) := by
    apply le_trans _ hV
    apply Finset.sum_le_sum
    intro i _
    unfold tailInverse
    by_cases h : 1-s.obs i ω∈Ioi δ
    · rw [indicator_of_mem h]
    · rw [indicator_of_notMem h]
      exact inv_nonneg.mpr (sub_nonneg.mpr (hx i).2.le)
  have hQ := heldScale_cutoff_secant (fun i : Fin n ↦ s.obs i ω) hδ ha hb hx hfa hfb
  unfold truncatedDerivative at hQ
  rw [Finset.sum_sub_distrib] at hQ
  dsimp [B] at hsq
  nlinarith only [hQ,hsq,htail,mul_nonneg (show 0≤C by linarith) (Nat.cast_nonneg n : 0≤(n:ℝ)),
    (Nat.cast_nonneg n : 0≤(n:ℝ))]

set_option maxHeartbeats 700000 in
/-- Critical held-scale endpoint oracle equivalence. The first, ordinary
rate bootstrap is followed by the wide truncated curvature LLN. -/
theorem heldScale_critical_oracle_error (s : IIDSample P (powerBetaLaw 2))
    (m : EstimatorSequence Ω (ℝ×ℝ)) (hm : HeldScaleFitsNormalized s m) :
    TendstoInMeasure P (fun n ω ↦ criticalRate n*
      (endpointEstimate m n ω-(endpointOracle s).estimate n ω)) atTop (fun _ ↦ 0) := by
  let C : ℝ := 3
  let K : ℝ := 10*(2+1)*(1+C+(2-1)⁻¹)
  have hK : 0<K := by norm_num [K,C]
  obtain ⟨δ,hδ,Gc,hGc,hcross⟩ := critical_fixed_cross_good s K C hK (by norm_num [C])
  obtain ⟨G,hG,hgood⟩ := heldScale_good (by norm_num : (1:ℝ)<2) s m hm
    (C:=C) (by norm_num [C]) hδ
  let r := criticalRate
  let a := endpointEstimate m
  let b := (endpointOracle s).estimate
  let N (n : ℕ) := Real.sqrt (n:ℝ)
  let X n ω := r n*(b n ω-1)
  let Y n ω := (logRatioSum (fun i : Fin n ↦ s.obs i ω) 1+(n:ℝ)/2)/N n
  let Q (n : ℕ) := {ω | (∑ i : Fin n,truncatedDerivative (coarseCut n) (1-s.obs i ω))/(r n)^2 < 1/4}
  have hQ : Tendsto (fun n ↦ P (Q n)) atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds
      ((tendstoInMeasure_iff_norm.mp (coarse_critical_derivative_lln s)) (1/4) (by norm_num)) (fun _ ↦ bot_le)
    intro n
    apply measure_mono
    intro ω h
    change (∑ i : Fin n,truncatedDerivative (coarseCut n) (1-s.obs i ω))/(r n)^2 < 1/4 at h
    change (1:ℝ)/4≤‖(∑ i : Fin n,truncatedDerivative (coarseCut n) (1-s.obs i ω))/(r n)^2-1/2‖
    rw [Real.norm_eq_abs,abs_of_nonpos (by linarith)]
    linarith
  let A (n : ℕ) := (G n)ᶜ∪((Gc n)ᶜ∪Q n)
  have hA : Tendsto (fun n ↦ P (A n)) atTop (𝓝 0) := union_zero hG (union_zero hGc hQ)
  have hX : BoundedInProbability P X := boundedInProbability_of_limit (critical_endpointOracle_limit s)
  have hY : BoundedInProbability P Y := centeredLog_tight (by norm_num) s
  have hratio : Tendsto (fun n ↦ N n/r n) atTop (𝓝 0) := critical_sqrt_ratio
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  refine tendsto_order.2 ⟨fun z hz ↦ Eventually.of_forall fun _ ↦ hz.trans_le bot_le,?_⟩
  intro η hη
  have hη2 : 0<η/2 := ENNReal.half_pos hη.ne'
  have hη4 : 0<η/2/2 := ENNReal.half_pos hη2.ne'
  obtain ⟨RX,hRX,hXt⟩ := hX _ hη4
  obtain ⟨RY,hRY,hYt⟩ := hY _ hη4
  let R := RX+RY+1
  have hR : 0<R := by dsimp [R]; linarith
  let M := (2+4/K)*R
  have hM : 0<M := by dsimp [M]; positivity
  let D := (4*K+16)*R
  have hD : 0<D := by dsimp [D]; positivity
  have hrem : Tendsto (fun n ↦ 16*D*(N n/r n)) atTop (𝓝 0) := by
    simpa using hratio.const_mul (16*D)
  filter_upwards [hA.eventually (Iio_mem_nhds hη2),hXt,hYt,
    eventually_gt_atTop (1:ℕ),criticalRate_atTop.eventually (eventually_gt_atTop (R/δ)),
    hratio.eventually (Iio_mem_nhds (show (0:ℝ)<1 by norm_num)),
    coarseCut_scaled.eventually (eventually_gt_atTop M),
    hrem.eventually (Iio_mem_nhds hε)] with n hAt hXt hYt hn hrlarge hratio' hcut hrem'
  let B := {ω | RX<‖X n ω‖}
  let F := {ω | RY<‖Y n ω‖}
  refine (measure_mono_ae (t:=A n∪(B∪F)) ?_).trans_lt
    ((measure_union_le _ _).trans_lt (by
      have hBF := (measure_union_le B F).trans_lt (ENNReal.add_lt_add hXt hYt)
      simpa only [ENNReal.add_halves] using ENNReal.add_lt_add hAt hBF))
  filter_upwards [hgood n,hcross n,endpointOracle_root (by norm_num : (1:ℝ)<2) s (by omega : 0<n)] with ω hg hc horr
  intro hfail
  by_contra hbad
  have hG' : ω∈G n := by by_contra h; exact hbad (Or.inl (Or.inl h))
  have hGc' : ω∈Gc n := by by_contra h; exact hbad (Or.inl (Or.inr (Or.inl h)))
  have hQ' : (1:ℝ)/4≤(∑ i : Fin n,truncatedDerivative (coarseCut n) (1-s.obs i ω))/(r n)^2 :=
    le_of_not_gt fun h ↦ hbad (Or.inl (Or.inr (Or.inr h)))
  have hX' : ‖X n ω‖≤RX := le_of_not_gt fun h ↦ hbad (Or.inr (Or.inl h))
  have hY' : ‖Y n ω‖≤RY := le_of_not_gt fun h ↦ hbad (Or.inr (Or.inr h))
  obtain ⟨ha,hx,hfa,hE⟩ := hg hG'
  obtain ⟨hfb,hB⟩ := horr
  have hnR : 0<(n:ℝ) := by exact_mod_cast (show 0<n by omega)
  have hr : 0<r n := Real.sqrt_pos.mpr (mul_pos hnR (Real.log_pos (by exact_mod_cast hn)))
  have hN : 0<N n := Real.sqrt_pos.mpr hnR
  have hNr : N n≤r n := by simpa only [one_mul] using ((div_lt_iff₀ hr).mp hratio').le
  have hbor : r n*|b n ω-1| ≤R := by
    have hh := hX'.trans (show RX≤R by dsimp [R]; linarith)
    simpa [X,Real.norm_eq_abs,abs_mul,abs_of_pos hr] using hh
  have hbn : |b n ω-1| ≤δ := by
    have h := (div_lt_iff₀ hδ).mp hrlarge
    exact (le_of_lt (lt_of_mul_lt_mul_left (by nlinarith only [hbor,h]) hr.le))
  have hz : |logRatioSum (fun i : Fin n ↦ s.obs i ω) 1+(n:ℝ)/2| ≤R*N n := by
    have hh := hY'.trans (show RY≤R by dsimp [R]; linarith)
    rw [Real.norm_eq_abs] at hh
    dsimp [Y] at hh
    rw [abs_div,abs_of_pos hN] at hh
    exact (div_le_iff₀ hN).mp hh
  have hQc := hc hGc' (a n ω) (b n ω) ha hbn hx hfa hfb
  have hQc' : 4*K*(n:ℝ)/((2:ℝ)-1)≤∑ i : Fin n,s.obs i ω/((a n ω-s.obs i ω)*(b n ω-s.obs i ω)) := by rw [show (2:ℝ)-1=1 by norm_num,div_one]; exact hQc
  obtain ⟨hD1,hD2⟩ := heldScale_absorb (by omega : 0<n) (fun i : Fin n ↦ s.obs i ω)
    (by norm_num : (1:ℝ)<2) hK (fun i ↦ (hx i).1) hfa hfb hB hE hQc'
  have hbN : N n*|b n ω-1| ≤R := (mul_le_mul_of_nonneg_right hNr (abs_nonneg _)).trans hbor
  have hN2 : (N n)^2=(n:ℝ) := Real.sq_sqrt hnR.le
  have hboN : (n:ℝ)*|b n ω-1| ≤R*N n := by
    calc
      _ = (N n)^2*|b n ω-1| := by rw [hN2]
      _ = N n*|b n ω-1| *N n := by ring
      _ ≤ _ := mul_le_mul_of_nonneg_right hbN hN.le
  have hD2' : |endpointScore 2 (fun i : Fin n ↦ s.obs i ω) (a n ω)| ≤
    4*K*(n:ℝ)*|b n ω-1|+16*|logRatioSum (fun i : Fin n ↦ s.obs i ω) 1+(n:ℝ)/2| := by
    convert hD2 using 1 <;> ring
  have hE' : |endpointScore 2 (fun i : Fin n ↦ s.obs i ω) (a n ω)| ≤ D*N n := by
    apply hD2'.trans
    calc
      _ = (4*K)*((n:ℝ)*|b n ω-1|)+16*|logRatioSum (fun i : Fin n ↦ s.obs i ω) 1+(n:ℝ)/2| := by ring
      _ ≤ (4*K)*(R*N n)+16*(R*N n) := add_le_add
        (mul_le_mul_of_nonneg_left hboN (by positivity))
        (mul_le_mul_of_nonneg_left hz (by norm_num))
      _ = _ := by dsimp [D]; ring
  have hDN : N n*|a n ω-b n ω| ≤(1+4/K)*R := by
    have h := mul_le_mul_of_nonneg_left hD1 hN.le
    have hz' : N n*(|logRatioSum (fun i : Fin n ↦ s.obs i ω) 1+(n:ℝ)/2|/(n:ℝ))≤R := by
      have h := mul_le_mul_of_nonneg_left hz hN.le
      rw [←mul_div_assoc]
      apply (div_le_iff₀ hnR).mpr
      have he : N n*(R*N n)=R*(n:ℝ) := by
        calc _=R*(N n)^2 := by ring
             _=_ := by rw [hN2]
      exact h.trans_eq he
    have hz'' := mul_le_mul_of_nonneg_left hz' (show 0≤4/K by positivity)
    nlinarith only [h,hbN,hz'']
  have haN : N n*|a n ω-1| ≤M := by
    have htri := abs_sub_le (a n ω) (b n ω) 1
    have h := mul_le_mul_of_nonneg_left htri hN.le
    dsimp [M]
    nlinarith only [h,hDN,hbN]
  have haCut : |a n ω-1| ≤coarseCut n :=
    le_of_lt (lt_of_mul_lt_mul_left (haN.trans_lt hcut) hN.le)
  have hbCut : |b n ω-1| ≤coarseCut n := by
    have hRM : R≤M := by dsimp [M]; nlinarith [mul_nonneg (show 0≤4/K by positivity) hR.le]
    exact le_of_lt (lt_of_mul_lt_mul_left ((hbN.trans hRM).trans_lt hcut) hN.le)
  have hQlow := heldScale_cutoff_secant (fun i : Fin n ↦ s.obs i ω) (coarseCut_pos n)
    haCut hbCut hx hfa hfb
  have hQlow' : (r n)^2/16≤∑ i : Fin n,s.obs i ω/((a n ω-s.obs i ω)*(b n ω-s.obs i ω)) := by
    have h := (le_div_iff₀ (sq_pos_of_pos hr)).mp hQ'
    linarith only [h,hQlow]
  have hsec := heldScale_score_secant (fun i : Fin n ↦ s.obs i ω) (by norm_num : (1:ℝ)<2)
    (fun i ↦ (hx i).1) hfa hfb hB
  norm_num at hsec
  have hbound : r n*|a n ω-b n ω| ≤16*D*(N n/r n) := by
    have h := mul_le_mul_of_nonneg_left hQlow' (abs_nonneg (a n ω-b n ω))
    rw [← hsec] at h
    have hh := h.trans hE'
    apply (mul_le_mul_iff_of_pos_right hr).mp
    have he : 16*D*(N n/r n)*r n=16*D*N n := by field_simp
    rw [he]
    nlinarith only [hh]
  change ε≤‖r n*(a n ω-b n ω)-0‖ at hfail
  rw [sub_zero,Real.norm_eq_abs,abs_mul,abs_of_pos hr] at hfail
  exact (hbound.trans_lt hrem').not_ge hfail


theorem heldScale_critical_limit (s : IIDSample P (powerBetaLaw 2))
    (m : EstimatorSequence Ω (ℝ×ℝ)) (hm : HeldScaleFitsNormalized s m) :
    TendstoInDistribution (fun n ω ↦ criticalRate n*(endpointEstimate m n ω-1))
      atTop id (fun _ ↦ P) (gaussianReal 0 1) := by
  apply limit_of_sub_tendstoInMeasure (critical_endpointOracle_limit s)
    (fun n ↦ ((endpointEstimate_measurable m n).sub_const 1).const_mul _ |>.aemeasurable)
  apply (heldScale_critical_oracle_error s m hm).congr
    (fun n ↦ ae_of_all _ fun ω ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  ring

/-- The normalized endpoint parameter and the reported shape are
smoothly related on the fitted slice. This rate-independent Slutsky
transfer remains valid at the two nonstandard endpoint rates. -/
theorem heldScale_reportedShape_transfer {T : Type*} [MeasurableSpace T]
    {ν : Measure T} [IsProbabilityMeasure ν] {Z : T→ℝ}
    (hα : 1<α) (s : IIDSample P (powerBetaLaw α)) (m : EstimatorSequence Ω (ℝ×ℝ))
    (hm : HeldScaleFitsNormalized s m) (r : ℕ→ℝ)
    (h : TendstoInDistribution (fun n ω ↦ r n*(endpointEstimate m n ω-1))
      atTop Z (fun _ ↦ P) ν) :
    TendstoInDistribution (fun n ω ↦ r n*((m.estimate n ω).2+1/α))
      atTop (fun z ↦ Z z/α) (fun _ ↦ P) ν := by
  have hc := (heldScale_consistency hα s m hm).1
  have hi : Consistent P (fun n ω ↦ (endpointEstimate m n ω)⁻¹) 1 := by
    simpa using consistent_map_real hc (continuousAt_inv₀ (by norm_num : (1:ℝ)≠0))
  have hl := h.continuous_comp_prodMk_of_tendstoInMeasure_const
    (g:=fun p : ℝ×ℝ ↦ p.1*p.2/α) (by fun_prop) hi
    (fun n ↦ (endpointEstimate_measurable m n).inv.aemeasurable)
  have hl' : TendstoInDistribution
      (fun n ω ↦ (r n*(endpointEstimate m n ω-1))*(endpointEstimate m n ω)⁻¹/α)
      atTop (fun z ↦ Z z/α) (fun _ ↦ P) ν := by
    simpa only [Function.comp_def,mul_one] using hl
  apply limit_of_sub_tendstoInMeasure hl'
    (fun n ↦ ((m.measurable_estimate n).snd.add_const (1/α)).const_mul _ |>.aemeasurable)
  unfold HeldScaleFitsNormalized at hm
  let E (n : ℕ) := {ω | ¬ (m.estimate n ω∈shapeOnlyDomain (1/α) ∧
    IsMaxOn (fitLikelihood (fun i : Fin n ↦ s.obs i ω))
      (shapeOnlyDomain (1/α)) (m.estimate n ω))}
  let F (n : ℕ) := {ω | (1:ℝ)/2≤‖endpointEstimate m n ω-1‖}
  have hF : Tendsto (fun n ↦ P (F n)) atTop (𝓝 0) :=
    (tendstoInMeasure_iff_norm.mp hc) (1/2) (by norm_num)
  have hEF := union_zero (show Tendsto (fun n ↦ P (E n)) atTop (𝓝 0) from hm) hF
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hEF (fun _ ↦ bot_le)
  intro n
  apply measure_mono
  intro ω hw
  by_contra hh
  have hfit : m.estimate n ω∈shapeOnlyDomain (1/α) ∧
    IsMaxOn (fitLikelihood (fun i : Fin n ↦ s.obs i ω))
      (shapeOnlyDomain (1/α)) (m.estimate n ω) :=
    not_not.mp fun h ↦ hh (Or.inl h)
  have hnear : ‖endpointEstimate m n ω-1‖<1/2 := lt_of_not_ge fun h ↦ hh (Or.inr h)
  let a := endpointEstimate m n ω
  let ξ := (m.estimate n ω).2
  have ha0 : a≠0 := by
    intro hz
    change ‖a-1‖<1/2 at hnear
    rw [hz] at hnear
    norm_num at hnear
  have hξ0 : ξ≠0 := by
    intro hz
    apply ha0
    change -(m.estimate n ω).1/ξ=0
    rw [hz,div_zero]
  have hqa : (m.estimate n ω).1=1/α := hfit.1.2
  have he : a=-(1/α)/ξ := by
    change -(m.estimate n ω).1/ξ=_
    rw [hqa]
  have hξ : ξ = -1/(α*a) := by
    rw [he]
    field_simp [hξ0,show α≠0 by linarith]
  have hzero : r n*(ξ+1/α)-r n*(a-1)*a⁻¹/α=0 := by
    rw [hξ]
    field_simp [ha0,show α≠0 by linarith]
    ring
  change ε≤‖r n*(ξ+1/α)-r n*(a-1)*a⁻¹/α-0‖ at hw
  rw [hzero,sub_zero,norm_zero] at hw
  exact hε.not_ge hw

theorem heldScale_fractional_reportedShape_limit (hα : 1<α) (h2 : α<2)
    (s : IIDSample P (powerBetaLaw α)) (m : EstimatorSequence Ω (ℝ×ℝ))
    (hm : HeldScaleFitsNormalized s m) :
    let := poissonLaw_probability α
    TendstoInDistribution (fun n ω ↦ endpointScale α n*((m.estimate n ω).2+1/α))
      atTop (fun z ↦ poissonRoot α z/α) (fun _ ↦ P) (poissonLaw α) := by
  let := poissonLaw_probability α
  exact heldScale_reportedShape_transfer hα s m hm _
    (heldScale_fractional_limit hα h2 s m hm)

theorem heldScale_critical_reportedShape_limit (s : IIDSample P (powerBetaLaw 2))
    (m : EstimatorSequence Ω (ℝ×ℝ)) (hm : HeldScaleFitsNormalized s m) :
    TendstoInDistribution (fun n ω ↦ criticalRate n*((m.estimate n ω).2+1/2))
      atTop (fun z : ℝ ↦ z/2) (fun _ ↦ P) (gaussianReal 0 1) :=
  heldScale_reportedShape_transfer (by norm_num) s m hm _
    (heldScale_critical_limit s m hm)

end Asymptotics.Endpoint.GPDJoint
end
