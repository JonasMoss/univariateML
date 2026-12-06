module

public import Asymptotics.Families.LeftEWPowerRate
public import Asymptotics.Families.LeftGammaRace

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.LeftEWPowerTight
open WeibullClan ExpWeibull LeftEWPowerRate
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

noncomputable def sharp {n : ℕ} (y : Fin n→ℝ) (A v : ℝ) := ∑ i,(log A+A*(y i-v))
noncomputable def F {n : ℕ} (y : Fin n→ℝ) (q : ExpWeibull.Param) := ∑ i,logChartDensity (y i) q

theorem chart_point (y : ℝ) {q : ExpWeibull.Param} (hq : q∈chartDomain) :
    logChartDensity y q=ExpWeibull.logDensity (exp y) (q.1,exp q.2.1,q.2.2)+y := by
  have h := expweibull_log_sum hq (fun _ : Fin 1 ↦ y)
  rw [← ExpWeibull.sum_logDensity_eq (fun _ : Fin 1 ↦ exp y) (q.1,exp q.2.1,q.2.2)] at h
  simpa only [Fin.sum_univ_one] using h

theorem sharp_dominated {n : ℕ} (hn : 0<n) (y : Fin n→ℝ)
    {u : ℝ} (hu : u∈upperBounds (F y '' chartDomain)) {A M : ℝ}
    (hA : 0<A) (hM : ∀ i,y i≤M) : sharp y A M≤u := by
  have hM' (v : ℝ) (hv : M<v) : sharp y A v≤u := by
    have H (i : Fin n) : Tendsto (fun b : ℝ ↦ logChartDensity (y i) (b,v,A/b)) atTop
        (𝓝 (log A+A*(y i-v))) := by
      have h := (ExpWeibullLayer.held_path (exp_pos v) hA (exp_pos (y i))
        (exp_lt_exp.mpr ((hM i).trans_lt hv))).add_const (y i)
      simp only [log_div (exp_ne_zero _) (exp_ne_zero _),log_exp] at h
      have he : log A-y i+A*(y i-v)+y i=log A+A*(y i-v) := by ring
      rw [he] at h
      apply h.congr'
      filter_upwards [eventually_gt_atTop (0:ℝ)] with b hb
      exact (chart_point (y i) (q:=(b,v,A/b)) ⟨hb,div_pos hA hb⟩).symm
    apply le_of_tendsto (tendsto_finsetSum Finset.univ fun i _ ↦ H i)
    filter_upwards [eventually_gt_atTop (0:ℝ)] with b hb
    exact hu ⟨(b,v,A/b),⟨hb,div_pos hA hb⟩,rfl⟩
  have hc : Continuous (sharp y A) := by unfold sharp; fun_prop
  apply le_of_tendsto (hc.continuousAt.tendsto.mono_left (nhdsWithin_le_nhds (s:=Ioi M)))
  filter_upwards [self_mem_nhdsWithin] with v hv
  exact hM' v hv

def competitive {n : ℕ} (y : Fin n→ℝ) (q : ExpWeibull.Param) : Prop :=
  q∈chartDomain ∧ ∀ A>0,∀ M, (∀ i,y i≤M) → sharp y A M≤F y q

theorem finite_competitive {n : ℕ} (hn : 0<n) (y : Fin n→ℝ)
    {q : ExpWeibull.Param} (hq : q∈chartDomain) (hfit : IsMaxOn (F y) chartDomain q) :
    competitive y q :=
  ⟨hq,fun A hA M hM ↦ sharp_dominated hn y (by rintro _ ⟨p,hp,rfl⟩; exact hfit hp) hA hM⟩

noncomputable def contact {n : ℕ} (y : Fin n→ℝ) := maxObs y

theorem loss_identity (y : ℝ) {q : ExpWeibull.Param} (hq : q∈chartDomain) :
    logChartDensity y q=log (q.1*q.2.2)+q.1*q.2.2*(y-q.2.1)-
      (exp (q.1*(y-q.2.1))-(q.2.2-1)*ExpWeibullLayer.error (exp (q.1*(y-q.2.1)))) := by
  rw [chart_point y hq,ExpWeibullLayer.split hq.1 (exp_pos _) hq.2 (exp_pos _)]
  simp only [log_div (exp_ne_zero _) (exp_ne_zero _),log_exp]
  rw [mul_comm (y-q.2.1) q.1]
  ring

theorem contact_offset {n : ℕ} (hn : 0<n) (y : Fin n→ℝ) {q : ExpWeibull.Param}
    (hq : competitive y q) :
    let z := q.1*(contact y-q.2.1)
    0<z ∧ exp z/2≤(n:ℝ)*q.2.2*z ∧ 1<(n:ℝ)*q.2.2 := by
  let z := q.1*(contact y-q.2.1)
  obtain ⟨j,hj⟩ := maxObs_attained hn y
  have hA := mul_pos hq.1.1 hq.1.2
  have hw := hq.2 _ hA (contact y) (le_maxObs y)
  have hs (i : Fin n) := loss_identity (y i) hq.1
  let loss (i : Fin n) := exp (q.1*(y i-q.2.1))-(q.2.2-1)*ExpWeibullLayer.error (exp (q.1*(y i-q.2.1)))
  have hp (i : Fin n) : 0<loss i := (ExpWeibullLayer.contact_bounds (z:=q.1*(y i-q.2.1)) hq.1.2).1
  have hsum : ∑ i,loss i≤(n:ℝ)*q.2.2*z := by
    unfold F sharp at hw
    simp_rw [hs] at hw
    change (∑ i,(log (q.1*q.2.2)+q.1*q.2.2*(y i-contact y)))≤
      ∑ i,(log (q.1*q.2.2)+q.1*q.2.2*(y i-q.2.1)-loss i) at hw
    simp only [Finset.sum_add_distrib,Finset.sum_sub_distrib,Finset.sum_const,
      Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,← Finset.mul_sum] at hw
    unfold z
    nlinarith only [hw]
  have hsingle : loss j≤∑ i,loss i := Finset.single_le_sum (fun i _ ↦ (hp i).le) (Finset.mem_univ j)
  have hz : 0<z := by
    by_contra! h
    have H := mul_nonpos_of_nonneg_of_nonpos (mul_nonneg (Nat.cast_nonneg n) hq.1.2.le) h
    linarith [hsingle,hsum,hp j]
  have hB : exp z/2≤(n:ℝ)*q.2.2*z := by
    have H := PowerLayerContactClearance.ew_loss_lower hq.1.2 z
    have he : loss j=exp z-(q.2.2-1)*ExpWeibullLayer.error (exp z) := by unfold loss z contact; rw [hj]
    linarith
  have hnC : 1<(n:ℝ)*q.2.2 := by
    have H := PowerLayerContactClearance.ew_loss_contact hq.1.2 z
    have he : loss j=exp z-(q.2.2-1)*ExpWeibullLayer.error (exp z) := by unfold loss z contact; rw [hj]
    rw [max_eq_left hz.le] at H
    by_contra! h
    nlinarith only [hsingle,hsum,H,he,mul_le_mul_of_nonneg_right h hz.le]
  exact ⟨hz,hB,hnC⟩

theorem width_endpoint_bound {n : ℕ} (hn : 0<n) (y : Fin n→ℝ) {q : ExpWeibull.Param}
    (hq : competitive y q) {L Amax : ℝ} (hL : 0<L) (hAmax : 0<Amax)
    (hw : (n:ℝ)*q.1⁻¹≤L) (hA : q.1*q.2.2≤Amax) :
    (n:ℝ)*q.2.2≤Amax*L ∧
    (n:ℝ)*|contact y-q.2.1|≤4*Amax*L^2 := by
  obtain ⟨hz,hex,hThin⟩ := contact_offset hn y hq
  have hq1 := hq.1.1
  have hC : (n:ℝ)*q.2.2≤Amax*L := by
    have H := mul_le_mul hA hw (by positivity : 0≤(n:ℝ)*q.1⁻¹) hAmax.le
    have he : q.1*q.2.2*((n:ℝ)*q.1⁻¹)=(n:ℝ)*q.2.2 := by field_simp
    rwa [he] at H
  refine ⟨hC,?_⟩
  let z := q.1*(contact y-q.2.1)
  change 0<z at hz
  have hz' : z≤4*Amax*L := by
    have H := pow_div_factorial_le_exp z hz.le 2
    norm_num at H
    have H' : z/4≤(n:ℝ)*q.2.2 := by
      apply (le_of_mul_le_mul_right (a:=z) _ hz)
      nlinarith only [H,hex]
    linarith
  have hpos : 0<contact y-q.2.1 := (mul_pos_iff_of_pos_left hq1).mp hz
  rw [abs_of_pos hpos]
  have H := mul_le_mul hw hz' hz.le hL.le
  have he : (n:ℝ)*q.1⁻¹*z=(n:ℝ)*(contact y-q.2.1) := by unfold z; field_simp
  rw [he] at H
  nlinarith only [H]

/-- Uniform tightness of scaled inverse shape over all finite
competitors beating every sharp trace; no random-fit hypothesis. -/
theorem uniform_width {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a)) :
    ∀ η:ℝ≥0∞,0<η → ∃ L>0,∀ᶠ n in atTop,
      P {ω | ∃ q : ExpWeibull.Param, competitive (fun i : Fin n ↦ -s.obs i ω) q ∧ L<(n:ℝ)*q.1⁻¹}<η := by
  intro η hη
  have hη2 : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  have htail : Tendsto (fun L : ℝ ↦ ENNReal.ofReal (8400/(a*L))) atTop (𝓝 0) := by
    have ht : Tendsto (fun L : ℝ ↦ 8400/(a*L)) atTop (𝓝 0) := by
      refine (show Tendsto (fun L : ℝ ↦ 8400/a*L⁻¹) atTop (𝓝 0) from by
        simpa using tendsto_inv_atTop_zero.const_mul (8400/a)).congr (fun L ↦ by ring)
    simpa [Function.comp_def] using ENNReal.continuous_ofReal.continuousAt.tendsto.comp ht
  obtain ⟨L,hL,hLt⟩ := ((eventually_gt_atTop (0:ℝ)).and
    (htail.eventually (Iio_mem_nhds hη2))).exists
  obtain ⟨G,hG,hB⟩ := free_competitors_near ha s (a/10) (20*a) (by positivity) (by positivity)
  obtain ⟨H,hH,hObs⟩ := GenGammaFreePowerConfine.mean_event ha s (e:=1) one_pos
  let J (n : ℕ) := G n∩H n
  have hJ := GenGammaFreePowerConfine.failure_inter hG hH
  refine ⟨L,hL,?_⟩
  filter_upwards [eventually_gt_atTop (0:ℕ),hJ.eventually (Iio_mem_nhds hη2)] with n hn hnJ
  let Bad : Set Ω := {ω | ∃ b c σ M : ℝ, 0<b ∧ 0<c ∧ 0<σ ∧ M≤0 ∧
    L/(n:ℝ)≤b⁻¹ ∧ a*b⁻¹≤1/20 ∧ b*c≤11*a/10 ∧
    (∑ i : Fin n,(log (b*c)+s.obs i ω+(b*c)*(-s.obs i ω-M)))≤
      UnivariateML.ShapeFacesExpWeibull.logLik (fun i : Fin n ↦ exp (-s.obs i ω)) b σ c}
  have hsub : {ω | ∃ q : ExpWeibull.Param, competitive (fun i : Fin n ↦ -s.obs i ω) q ∧ L<(n:ℝ)*q.1⁻¹}⊆(J n)ᶜ∪Bad := by
    intro ω hω
    by_cases hw : ω∈J n
    · right
      obtain ⟨q,hq,hbig⟩ := hω
      let y : Fin n→ℝ := fun i ↦ -s.obs i ω
      let M := contact y
      have hobs := (hObs n ω hw.2).1
      have hM : M≤0 := by
        obtain ⟨j,hj⟩ := maxObs_attained hn y
        unfold M contact
        rw [← hj]
        exact neg_nonpos.mpr (hobs j).le
      have hfit := hq.2 a ha 0 (fun i ↦ neg_nonpos.mpr (hobs i).le)
      have hnear := hB n ω hn hw.1 q hq.1 (by simpa only [sharp,F,y,sub_zero,mul_neg,sub_eq_add_neg,neg_zero,add_zero] using hfit)
      have hrate : q.1*q.2.2≤11*a/10 := by linarith [(abs_lt.mp hnear.2.2).2]
      have hwidth : a*q.1⁻¹≤1/20 := by
        have H := (inv_le_inv₀ hq.1.1 (show 0<20*a by positivity)).mpr hnear.1.le
        have H' := mul_le_mul_of_nonneg_left H ha.le
        have he : a*(20*a)⁻¹=1/20 := by field_simp
        rwa [he] at H'
      have hw' : L/(n:ℝ)≤q.1⁻¹ := (div_le_iff₀ (by exact_mod_cast hn)).mpr (by linarith [hbig])
      have hwin := hq.2 _ (mul_pos hq.1.1 hq.1.2) M (le_maxObs y)
      refine ⟨q.1,q.2.2,exp q.2.1,M,hq.1.1,hq.1.2,exp_pos _,hM,hw',hwidth,hrate,?_⟩
      have H := expweibull_log_sum hq.1 y
      unfold F sharp at hwin
      simp only [y] at H hwin
      rw [H] at hwin
      simp only [Finset.sum_add_distrib,Finset.sum_neg_distrib] at hwin ⊢
      linarith
    · exact Or.inl hw
  apply lt_of_le_of_lt ((measure_mono hsub).trans (measure_union_le _ _))
  have hb := PowerLayerContactClearance.ew_collar_width_tail ha hL s hn
  change P (J n)ᶜ+P Bad<η
  exact (add_le_add le_rfl hb).trans_lt (by
    by_cases ht : η=⊤
    · rw [ht] at hnJ hLt ⊢
      exact ENNReal.add_lt_top.mpr ⟨by simpa using hnJ,by simpa using hLt⟩
    · have H := ENNReal.add_lt_add hnJ hLt
      rwa [ENNReal.add_halves] at H)

#print axioms uniform_width
#print axioms contact_offset
#print axioms width_endpoint_bound
end Asymptotics.LeftEWPowerTight
