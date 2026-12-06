module

public import Asymptotics.Families.PGWConsistency
public import Asymptotics.Families.PGWLayer

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.PGWGompertzFaceConfine
open WeibullClan
local notation "D" => UnivariateML.PGWEnvelope.chartDomain

noncomputable def law (p : PGW.Param) : Measure ℝ :=
  volume.withDensity (fun y ↦ ENNReal.ofReal (exp (PGW.closedLog y p)))

theorem law_probability {p : PGW.Param} (hp : p∈D) : IsProbabilityMeasure (law p) := by
  constructor
  rw [law,withDensity_apply _ MeasurableSet.univ,Measure.restrict_univ,
    ← ofReal_integral_eq_lintegral_ofReal (PGW.closedLog_integrable hp)
      (ae_of_all _ fun _ ↦ (exp_pos _).le),PGW.closedLog_integral hp,ENNReal.ofReal_one]

def liftH (p : PGW.Param) (u : ℝ) : PGW.Param := (p.1,p.2.1,p.2.2+u)

theorem liftH_mem {p : PGW.Param} (hp : p∈D) {u : ℝ} (hu : 0<u) :
    liftH p u∈D := ⟨hp.1,hp.2.1,(add_pos_of_nonneg_of_pos hp.2.2 hu).le⟩

theorem liftH_limit (p : PGW.Param) : Tendsto (liftH p) (𝓝[>] (0:ℝ)) (𝓝 p) := by
  have H : Continuous (liftH p) := by unfold liftH; fun_prop
  simpa [liftH] using (H.continuousAt (x:=0)).tendsto.mono_left nhdsWithin_le_nhds

theorem closedLog_lift_limit {p : PGW.Param} (hp : p∈D) (y : ℝ) :
    Tendsto (fun u ↦ PGW.closedLog y (liftH p u)) (𝓝[>] (0:ℝ)) (𝓝 (PGW.closedLog y p)) := by
  apply (PGW.closedLog_continuousOn y p hp).tendsto.comp
  rw [tendsto_nhdsWithin_iff]
  exact ⟨liftH_limit p,by filter_upwards [self_mem_nhdsWithin] with u hu; exact liftH_mem hp hu⟩

theorem closedLog_concave {p : PGW.Param} (hp : p∈D) :
    ConcaveOn ℝ univ (fun y ↦ PGW.closedLog y p) := by
  refine ⟨convex_univ,?_⟩
  intro x _ y _ a b ha hb hab
  have h₁ := ((closedLog_lift_limit hp x).const_mul a).add ((closedLog_lift_limit hp y).const_mul b)
  have h₂ := closedLog_lift_limit hp (a*x+b*y)
  simp only [smul_eq_mul]
  apply le_of_tendsto_of_tendsto h₁ h₂
  filter_upwards [self_mem_nhdsWithin] with u (hu : 0<u)
  have hq := liftH_mem hp hu
  have hh : 0<(liftH p u).2.2 := add_pos_of_nonneg_of_pos hp.2.2 hu
  have H := (PGW.logChartDensity_concave (inv_pos.mpr hh).le
    (p:=PGW.closedBack (liftH p u))).2 (mem_univ x) (mem_univ y) ha hb hab
  simp only [smul_eq_mul] at H
  simpa only [PGW.closedLog_back hq hh] using H

theorem truth_integrable {p : PGW.Param} (hp : p∈D) :
    Integrable (fun y ↦ PGW.closedLog y p) (law p) :=
  concave_log_entropy_integrable (closedLog_concave hp) (PGW.closedLog_continuous hp)
    (PGW.closedLog_integrable hp) (PGW.closedLog_upper hp)

theorem large_shape_trace (n : ℕ) (hn : 2≤n) (y : Fin n → ℝ) (hy : Function.Injective y)
    (ε : ℝ) (hε : 0<ε) :
    ∃ B>0, ∀ p∈D, B<p.1 → (∑ i,PGW.closedLog (y i) p)/n≤lowerTrace n y+ε := by
  obtain ⟨B,hB,H⟩ := pgw_large_shape_trace n hn y hy ε hε
  refine ⟨B,hB,fun p hp hb ↦ ?_⟩
  have ht := (tendsto_finsetSum Finset.univ (fun i _ ↦ closedLog_lift_limit hp (y i))).div_const (n:ℝ)
  apply le_of_tendsto ht
  filter_upwards [self_mem_nhdsWithin] with u (hu : 0<u)
  have hq := liftH_mem hp hu
  have hh : 0<(liftH p u).2.2 := add_pos_of_nonneg_of_pos hp.2.2 hu
  simp_rw [PGW.closedLog_back hq hh]
  exact H _ (PGW.closedBack_mem hq hh) hb

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem large_shape_excludes {p : PGW.Param} (hp : p∈D) (s : IIDSample P (law p)) :
    ∃ B>0, ∃ δ>0, Excludes P (meanGap s PGW.closedLog p) (D∩{q | B<q.1}) δ := by
  let ν := law p
  letI : IsProbabilityMeasure ν := law_probability hp
  have hν (x : ℝ) : ν {x}=0 := withDensity_absolutelyContinuous volume _ (measure_singleton x)
  have hsp : Integrable (fun x : ℝ × ℝ ↦ GenGamma.spike (x.2-x.1)) (ν.prod ν) :=
    NIGDistinctEscape.pair_spike_integrable (PGW.closedLog_continuous hp).measurable.exp
      (fun x ↦ (exp_pos _).le)
      (fun x ↦ (exp_le_exp.mpr (PGW.closedLog_upper hp x)).trans_eq (exp_log hp.1)) rfl
  have hinterval {a b : ℝ} (h : a<b) : 0<ν (Ioo a b) :=
    density_interval_pos (PGW.closedLog_continuous hp).measurable h
  let T := ∫ y,PGW.closedLog y p ∂ν
  have hbad := lowerTrace_bad_tendsto s
    (fun a ↦ (hinterval (show a-1<a by linarith)).trans_le
      (measure_mono (fun _ hx ↦ hx.2)))
    ((hinterval (show (0:ℝ)<1 by norm_num)).trans_le
      (measure_mono (fun _ hx ↦ hx.1.le))) (T-2)
  obtain ⟨n,hn,B,hB,g,hg,hgi,hbound,hgap⟩ :=
    expected_large_shape_envelope (domain:=D) (b:=fun q ↦ q.1) (L:=PGW.closedLog)
      (fun q hq ↦ hq.1) (fun q hq ↦ closedLog_concave hq)
      (fun q hq ↦ PGW.closedLog_continuous hq) (fun q hq ↦ PGW.closedLog_integrable hq)
      (fun q hq ↦ PGW.closedLog_integral hq) PGW.closedLog_continuousOn
      hν hsp lowerTrace lowerTrace_measurable T hbad large_shape_trace
  have hnR : (0:ℝ)<n := by exact_mod_cast (show 0<n by omega)
  refine ⟨B,hB,?_⟩
  apply excludes_of_block_envelope s (show 0<n by omega)
    (PGW.closedLog_continuous hp).measurable (truth_integrable hp)
    (hg.const_mul (n:ℝ)) (hgi.const_mul (n:ℝ)) ?_ ?_
  · filter_upwards [hbound] with y hy q hq
    unfold finLogLikelihood
    have H := (div_le_iff₀ hnR).mp (hy q hq.1 hq.2)
    linarith
  · rw [integral_const_mul]
    exact mul_lt_mul_of_pos_left hgap hnR


theorem closedChart_back {p : PGW.Param} (hp : p∈D) (hh : 0<p.2.2) :
    PGW.closedChart (PGW.closedBack p)=p := by
  have hb := hp.1.ne'
  have hr := hp.2.1
  unfold PGW.closedChart PGW.closedBack
  simp only [Prod.mk.injEq, true_and, inv_inv]
  rw [show -p.1*(-log (p.2.2*p.2.1)/p.1)=log (p.2.2*p.2.1) by field_simp,
    exp_log (mul_pos hh hr)]
  field_simp

theorem point_bound {p : PGW.Param} (hp : p∈D) {B M : ℝ}
    (hB : p.1≤B) (y : ℝ) (hM : M+1≤PGW.closedLog y p) :
    let C := log B-M
    p∈ Icc (exp M) B ×ˢ
      (Icc (exp (-C-B*|y|)) (exp (C+B*|y|)*exp (exp (2*C))) ×ˢ Icc 0 (B/exp M)) := by
  intro C
  have hclosed : IsClosed (Icc (exp M) B ×ˢ
      (Icc (exp (-C-B*|y|)) (exp (C+B*|y|)*exp (exp (2*C))) ×ˢ Icc 0 (B/exp M))) :=
    isClosed_Icc.prod (isClosed_Icc.prod isClosed_Icc)
  apply hclosed.mem_of_tendsto (liftH_limit p)
  filter_upwards [self_mem_nhdsWithin,
    (closedLog_lift_limit hp y).eventually (Ioi_mem_nhds (by linarith : M<PGW.closedLog y p))]
    with u (hu : 0<u) hm
  have hq := liftH_mem hp hu
  have hh : 0<(liftH p u).2.2 := add_pos_of_nonneg_of_pos hp.2.2 hu
  rw [PGW.closedLog_back hq hh] at hm
  have H := PGW.point_chart_bound (PGW.closedBack_mem hq hh) hB y (le_of_lt hm)
  rw [closedChart_back hq hh] at H
  exact H

theorem bounded_shape_excludes {p : PGW.Param} (hp : p∈D) (s : IIDSample P (law p))
    {B : ℝ} (hB : 0<B) :
    ∃ K : Set PGW.Param, IsCompact K ∧ K⊆D ∧ ∃ δ>0,
      Excludes P (meanGap s PGW.closedLog p) ({q∈D | q.1≤B}\K) δ := by
  let ν := law p
  let := law_probability hp
  let T := ∫ y,PGW.closedLog y p ∂ν
  let M := min (T-2) (log B-2)
  let C := log B-M
  let E := {q∈D | q.1≤B}
  let score (q : PGW.Param) := 1+|log q.2.1|+q.2.2
  have hm : 0<C := by dsimp [C,M]; linarith [min_le_right (T-2) (log B-2)]
  have hscore (q : PGW.Param) (hq : q∈E) : 0<score q := by
    unfold score
    have hh : 0≤q.2.2 := hq.1.2.2
    linarith [hh,abs_nonneg (log q.2.1)]
  have hlim : ∀ᵐ y ∂ν,∀ ε>0, ∃ W∈𝓝 (0:ℝ),
      ∀ q∈E∩(fun q ↦ (score q)⁻¹) ⁻¹' W, PGW.closedLog y q≤M+1+ε := by
    apply ae_of_all
    intro y ε hε
    let R := 1+C+B*|y|+exp (2*C)+B/exp M+1
    have hR : 0<R := by unfold R; positivity
    refine ⟨Iio R⁻¹,Iio_mem_nhds (inv_pos.mpr hR),?_⟩
    intro q hq
    by_contra! h
    have hh := point_bound hq.1.1 hq.1.2 y (by linarith : M+1≤PGW.closedLog y q)
    dsimp only at hh
    have hrpos := hq.1.1.2.1
    have hlo := log_le_log (exp_pos _) hh.2.1.1
    rw [log_exp] at hlo
    have hhi := log_le_log hrpos hh.2.1.2
    rw [log_mul (exp_pos _).ne' (exp_pos _).ne',log_exp,log_exp] at hhi
    have habs : |log q.2.1|≤C+B*|y|+exp (2*C) := by
      rw [abs_le]
      constructor <;> dsimp [C] at * <;> linarith [exp_pos (2*(log B-M))]
    have hsc : score q<R := by unfold score R; linarith [hh.2.2.2]
    have h' : (score q)⁻¹<R⁻¹ := hq.2
    have hcontra := (inv_lt_inv₀ (hscore q hq.1) hR).mp h'
    linarith
  have hgap : (∫ y : ℝ,M+1 ∂ν)<T := by
    rw [integral_const]
    simp [Measure.real]
    dsimp [M]
    linarith [min_le_left (T-2) (log B-2)]
  obtain ⟨U,g,hU,hU0,hmg,hig,hbg,hg⟩ :=
    exists_integrable_neighborhood_envelope (ν:=ν) (target:=T) (domain:=E)
      (embed:=fun q ↦ (score q)⁻¹) (L:=PGW.closedLog)
      (floor:=fun _ ↦ M+1) (upper:=fun _ ↦ log B)
      (fun q hq ↦ (PGW.closedLog_continuous hq.1).measurable)
      (fun y ↦ (PGW.closedLog_continuousOn y).mono (fun q hq ↦ hq.1))
      measurable_const (integrable_const _) (integrable_const (log B))
      (ae_of_all _ fun y q hq ↦ (PGW.closedLog_upper hq.1 y).trans (log_le_log hq.1.1 hq.2))
      hlim hgap
  obtain ⟨r,hr,hrU⟩ := Metric.isOpen_iff.mp hU 0 hU0
  let R := r⁻¹
  let K := Icc (exp M) B ×ˢ (Icc (exp (-R)) (exp R) ×ˢ Icc 0 R)
  have hK : IsCompact K := isCompact_Icc.prod (isCompact_Icc.prod isCompact_Icc)
  have hKD : K⊆D := fun q hq ↦
    ⟨(exp_pos _).trans_le hq.1.1,(exp_pos _).trans_le hq.2.1.1,hq.2.2.1⟩
  let S₁ := {q∈E | R<score q}
  let S₂ := {q∈E | q.1<exp M}
  have hbound₁ : ∀ᵐ y ∂ν,∀ q∈S₁, PGW.closedLog y q≤g y := by
    filter_upwards [hbg] with y hy
    intro q hq
    apply hy q
    refine ⟨hq.1,hrU ?_⟩
    rw [Metric.mem_ball,Real.dist_eq,sub_zero,abs_of_pos (inv_pos.mpr (hscore q hq.1))]
    have H := (inv_lt_inv₀ (hscore q hq.1) (inv_pos.mpr hr)).mpr hq.2
    simpa [R] using H
  have hbound₂ : ∀ᵐ y ∂ν,∀ q∈S₂, PGW.closedLog y q≤M+1 := by
    apply ae_of_all
    intro y q hq
    have H := log_lt_log hq.1.1.1 hq.2
    rw [log_exp] at H
    linarith [PGW.closedLog_upper hq.1.1 y]
  have ht := (PGW.closedLog_continuous hp).measurable
  have hi := truth_integrable hp
  obtain ⟨δ₁,hδ₁,H₁⟩ := excludes_of_envelope s ht hi hmg hig hbound₁ hg
  obtain ⟨δ₂,hδ₂,H₂⟩ := excludes_of_envelope s ht hi measurable_const (integrable_const _) hbound₂ hgap
  refine ⟨K,hK,hKD,min δ₁ δ₂,lt_min hδ₁ hδ₂,(H₁.union H₂).mono ?_ le_rfl⟩
  intro q hq
  by_contra! h
  have hE : q∈E := hq.1
  have hs : score q≤R := le_of_not_gt (fun h' ↦ h (Or.inl ⟨hE,h'⟩))
  have hb : exp M≤q.1 := le_of_not_gt (fun h' ↦ h (Or.inr ⟨hE,h'⟩))
  have hh : 0≤q.2.2 := hE.1.2.2
  have hpos : 0<q.2.1 := hE.1.2.1
  have hlog : |log q.2.1|≤R := by unfold score at hs; linarith
  have hrange : exp (-R)≤q.2.1 ∧ q.2.1≤exp R := by
    obtain ⟨hlo,hhi⟩ := abs_le.mp hlog
    exact ⟨by rw [← exp_log hpos]; exact exp_le_exp.mpr hlo,
      by rw [← exp_log hpos]; exact exp_le_exp.mpr hhi⟩
  apply hq.2
  exact ⟨⟨hb,hE.2⟩,hrange,⟨hh,by unfold score at hs; linarith [abs_nonneg (log q.2.1)]⟩⟩

theorem full_domain_excludes {p : PGW.Param} (hp : p∈D) (s : IIDSample P (law p))
    {ε : ℝ} (hε : 0<ε) :
    ∃ δ>0, Excludes P (meanGap s PGW.closedLog p) (D∩{q | ε≤dist q p}) δ := by
  let := law_probability hp
  obtain ⟨B,hB,δ₁,hδ₁,H₁⟩ := large_shape_excludes hp s
  obtain ⟨K,hK,hKD,δ₂,hδ₂,H₂⟩ := bounded_shape_excludes hp s hB
  let A := K∩{q | ε≤dist q p}
  have hA : IsCompact A := hK.inter_right (isClosed_le continuous_const (continuous_id.dist continuous_const))
  have hAt : p∉A := by simp [A,hε.not_ge]
  obtain ⟨U,hU⟩ := hK.bddAbove_image (f:=Prod.fst) continuous_fst.continuousOn
  have hupper (y : ℝ) (q : PGW.Param) (hq : q∈K) : PGW.closedLog y q≤log (max 1 U) :=
    (PGW.closedLog_upper (hKD hq) y).trans (log_le_log (hKD hq).1 ((hU ⟨q,hq,rfl⟩).trans (le_max_right _ _)))
  let : IsProbabilityMeasure (volume.withDensity (fun x ↦ ENNReal.ofReal (exp (PGW.closedLog x p)))) := law_probability hp
  obtain ⟨δ₃,hδ₃,H₃⟩ := compact_log_excludes hp s hKD hA inter_subset_left hAt
    (fun q hq ↦ PGW.closedLog_continuous hq) PGW.closedLog_continuousOn
    (fun q hq ↦ PGW.closedLog_integrable hq) (fun q hq ↦ PGW.closedLog_integral hq)
    (fun q hq hn ↦ by by_contra! h; exact hn (PGW.closedLog_identifiable hq hp (fun x ↦ (h x).symm)))
    (truth_integrable hp) (integrable_const (log (max 1 U))) hupper
  refine ⟨min (min δ₁ δ₂) δ₃,lt_min (lt_min hδ₁ hδ₂) hδ₃,((H₁.union H₂).union H₃).mono ?_ le_rfl⟩
  intro q hq
  by_cases hb : B<q.1
  · exact Or.inl (Or.inl ⟨hq.1,hb⟩)
  · by_cases hKq : q∈K
    · exact Or.inr ⟨hKq,hq.2⟩
    · exact Or.inl (Or.inr ⟨⟨hq.1,le_of_not_gt hb⟩,hKq⟩)

theorem mle_consistent {p : PGW.Param} (hp : p∈D) (s : IIDSample P (law p))
    (m : EstimatorSequence Ω PGW.Param) (hm : MaximizesInProbability s PGW.closedLog D m) :
    Consistent P m.estimate p := by
  apply consistent_of_positive_excludes m (K:=D)
    (C:=meanGap s PGW.closedLog p) (domain:=D) (slack:=fun _ _ ↦ 0) ?_ ?_ ?_ ?_
  · exact ⟨1,one_pos,fun _ ↦ univ,by simp,fun _ _ _ _ hq ↦ False.elim (hq.2 hq.1)⟩
  · exact fun ε hε ↦ full_domain_excludes hp s hε
  · rw [tendstoInMeasure_iff_dist]
    intro ε hε
    simp [hε.not_ge]
  · apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    exact Eventually.of_forall fun n ↦ measure_mono (fun w hw hgood ↦ by
      apply hw
      refine ⟨hgood.1,?_⟩
      apply sub_nonpos.mpr
      exact mul_le_mul_of_nonneg_left (hgood.2 hp) (by positivity))


/-- A concrete integrable square envelope for all three score cores at
the standard Gompertz face. The tail is doubly exponential in exp y,
not the exponentially decaying finite-PGW tail. -/
noncomputable def scoreEnvelope (y : ℝ) :=
  4*(1+|y|)^2*exp (6*exp y)

theorem core_square_bounds (y : ℝ) :
    (PGWLayer.bulkScore y)^2≤scoreEnvelope y ∧
    (y*PGWLayer.bulkScore y)^2≤scoreEnvelope y ∧
    (PGWLayer.shapeScore y)^2≤scoreEnvelope y := by
  let t := exp y
  have ht : 0<t := exp_pos _
  have hEt : 1≤exp t := one_le_exp_iff.mpr ht.le
  have hte : t≤exp t := by linarith [add_one_le_exp t]
  have hB : |PGWLayer.bulkScore y|≤2*exp (2*t) := by
    unfold PGWLayer.bulkScore
    change |1+t*(1-exp t)|≤_
    apply (abs_add_le _ _).trans
    rw [abs_one,abs_mul,abs_of_pos ht,abs_of_nonpos (by linarith : 1-exp t≤0)]
    have he : exp (2*t)=exp t*exp t := by rw [← exp_add]; ring_nf
    rw [he]
    nlinarith only [mul_le_mul_of_nonneg_right hte (exp_pos t).le,
      mul_le_mul_of_nonneg_left hEt (exp_pos t).le, hEt,ht]
  have hS : |PGWLayer.shapeScore y|≤2*exp (3*t) := by
    unfold PGWLayer.shapeScore
    change |-t+(exp t-1)*t^2/2|≤_
    apply (abs_add_le _ _).trans
    rw [abs_neg,abs_of_pos ht,abs_of_nonneg (show 0≤(exp t-1)*t^2/2 by positivity [sub_nonneg.mpr hEt])]
    have hsq := pow_le_pow_left₀ ht.le hte 2
    have H := mul_le_mul (show exp t-1≤exp t by linarith) hsq (sq_nonneg t) (exp_pos t).le
    have he : exp (3*t)=exp t*(exp t)^2 := by rw [pow_two,← exp_add,← exp_add]; ring_nf
    rw [he]
    have h1 : t≤exp t*(exp t)^2 := hte.trans (le_mul_of_one_le_right (exp_pos t).le (one_le_pow₀ hEt))
    nlinarith only [H,h1,mul_nonneg (exp_pos t).le (sq_nonneg (exp t))]
  have hB' := hB.trans (mul_le_mul_of_nonneg_left (exp_le_exp.mpr (by linarith : 2*t≤3*t)) (by norm_num))
  have hP : 1≤1+|y| := by linarith [abs_nonneg y]
  have hA : |PGWLayer.bulkScore y|≤2*(1+|y|)*exp (3*t) := by
    nlinarith only [hB',mul_le_mul_of_nonneg_right hP (exp_pos (3*t)).le]
  have hAB : |y*PGWLayer.bulkScore y|≤2*(1+|y|)*exp (3*t) := by
    rw [abs_mul]
    nlinarith only [mul_le_mul_of_nonneg_left hB' (abs_nonneg y),exp_pos (3*t)]
  have hAS : |PGWLayer.shapeScore y|≤2*(1+|y|)*exp (3*t) := by
    nlinarith only [hS,mul_le_mul_of_nonneg_right hP (exp_pos (3*t)).le]
  have he : (2*(1+|y|)*exp (3*t))^2=scoreEnvelope y := by
    unfold scoreEnvelope
    change _=4*(1+|y|)^2*exp (6*t)
    rw [mul_pow,mul_pow,← exp_nat_mul]
    norm_num <;> ring_nf <;> simp
  have hs (f : ℝ) (hf : |f|≤2*(1+|y|)*exp (3*t)) : f^2≤scoreEnvelope y := by
    have H := pow_le_pow_left₀ (abs_nonneg _) hf 2
    rw [sq_abs,he] at H
    exact H
  exact ⟨hs _ hA,hs _ hAB,hs _ hAS⟩

theorem standard_law_score_envelope :
    Integrable scoreEnvelope (law (1,1,0)) := by
  have hp : (1,1,0)∈D := by change 0<(1:ℝ) ∧ 0<(1:ℝ) ∧ 0≤(0:ℝ); norm_num
  have hlog (y : ℝ) : PGW.closedLog y (1,1,0)=y+exp y+1-exp (exp y) := by
    rw [PGW.closedLog_zero rfl hp]
    unfold UnivariateML.PGWEnvelope.loss
    norm_num
    ring
  rw [law,integrable_withDensity_iff_integrable_smul'
    (PGW.closedLog_continuous hp).measurable.exp.ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp only [ENNReal.toReal_ofReal (exp_pos _).le,smul_eq_mul]
  rw [← integrableOn_univ,← Iic_union_Ioi (a:=(0:ℝ)),integrableOn_union]
  have hm : Measurable (fun y ↦ exp (PGW.closedLog y (1,1,0))*scoreEnvelope y) := by
    exact ((PGW.closedLog_continuous hp).measurable.exp).mul (by unfold scoreEnvelope; fun_prop)
  constructor
  · refine ((integrableOn_exp_mul_Iic (show 0<(1/2:ℝ) by norm_num) 0).const_mul
      (32*exp (13/2))).mono' hm.aestronglyMeasurable ?_
    filter_upwards [ae_restrict_mem measurableSet_Iic] with y (hy : y≤0)
    have ht : exp y≤1 := exp_le_one_iff.mpr hy
    have hL : PGW.closedLog y (1,1,0)≤y := by
      rw [hlog]
      linarith [add_one_le_exp (exp y)]
    have hPoly : (1+|y|)^2≤8*exp ((1+|y|)/2) := by
      have H := quadratic_le_exp_of_nonneg (show 0≤(1+|y|)/2 by positivity)
      nlinarith only [H,show 0≤(1+|y|)/2 by positivity]
    have hG : 0≤scoreEnvelope y := by unfold scoreEnvelope; positivity
    rw [Real.norm_of_nonneg (mul_nonneg (exp_pos _).le hG)]
    unfold scoreEnvelope
    calc
      _ ≤ exp y*(4*(8*exp ((1+|y|)/2))*exp 6) := by
        apply mul_le_mul (exp_le_exp.mpr hL) _ (by positivity) (exp_pos _).le
        gcongr <;> linarith
      _ = 32*exp (13/2)*exp ((1/2)*y) := by
        rw [abs_of_nonpos hy]
        rw [show (13/2:ℝ)=1/2+6 by norm_num,exp_add]
        calc
          _ = 32*exp (y+(1+-y)/2+6) := by rw [exp_add,exp_add]; ring
          _ = _ := by rw [show y+(1+-y)/2+6=1/2+6+(1/2)*y by ring,exp_add,exp_add]; ring
  · refine ((integrableOn_exp_mul_Ioi (show (-1:ℝ)<0 by norm_num) 0).const_mul
      (4*exp 62)).mono' hm.aestronglyMeasurable ?_
    filter_upwards [ae_restrict_mem measurableSet_Ioi] with y (hy : 0<y)
    have hTy : y≤exp y := by linarith [add_one_le_exp y]
    have ht : 0<exp y := exp_pos _
    have hE : 11*exp y-61≤exp (exp y) := by
      nlinarith only [quadratic_le_exp_of_nonneg ht.le,sq_nonneg (exp y-11)]
    have hLog : PGW.closedLog y (1,1,0)+2*y+6*exp y≤62-y := by
      rw [hlog]
      nlinarith only [hTy,hE]
    have hpoly : (1+|y|)^2≤exp (2*y) := by
      rw [abs_of_pos hy,show 2*y=y+y by ring,exp_add,← pow_two]
      exact pow_le_pow_left₀ (by linarith) (by simpa [add_comm] using add_one_le_exp y) 2
    rw [Real.norm_of_nonneg (by unfold scoreEnvelope; positivity)]
    unfold scoreEnvelope
    calc
      _ ≤ exp (PGW.closedLog y (1,1,0))*(4*exp (2*y)*exp (6*exp y)) := by
        gcongr
      _ = 4*exp (PGW.closedLog y (1,1,0)+2*y+6*exp y) := by rw [exp_add,exp_add]; ring
      _ ≤ 4*exp (62-y) := mul_le_mul_of_nonneg_left (exp_le_exp.mpr hLog) (by norm_num)
      _ = _ := by rw [sub_eq_add_neg,exp_add]; ring

theorem standard_scores_memLp :
    MemLp PGWLayer.bulkScore 2 (law (1,1,0)) ∧
    MemLp (fun y ↦ y*PGWLayer.bulkScore y) 2 (law (1,1,0)) ∧
    MemLp PGWLayer.shapeScore 2 (law (1,1,0)) := by
  have H := standard_law_score_envelope
  have hmem (f : ℝ→ℝ) (hm : Measurable f) (hb : ∀ y,f y^2≤scoreEnvelope y) :
      MemLp f 2 (law (1,1,0)) := by
    apply (memLp_two_iff_integrable_sq hm.aestronglyMeasurable).2
    apply H.mono' (hm.pow_const 2).aestronglyMeasurable
    exact ae_of_all _ fun y ↦ by rw [Real.norm_of_nonneg (sq_nonneg _)]; exact hb y
  exact ⟨hmem _ (by unfold PGWLayer.bulkScore; fun_prop) (fun y ↦ (core_square_bounds y).1),
    hmem _ (by unfold PGWLayer.bulkScore; fun_prop) (fun y ↦ (core_square_bounds y).2.1),
    hmem _ (by unfold PGWLayer.shapeScore; fun_prop) (fun y ↦ (core_square_bounds y).2.2)⟩


/-- Strictly positive directional covariance information in the
standardized face chart. The z*bulkScore plus constant and ordinary
bulkScore span the two physical nuisance scores. -/
theorem standard_information_pos (u v w : ℝ) (hne : u≠0 ∨ v≠0 ∨ w≠0) :
    0 < Var[(fun z ↦ u*z*PGWLayer.bulkScore z+v*PGWLayer.bulkScore z+
       w*PGWLayer.shapeScore z);law (1,1,0)] := by
  have hp : (1,1,0)∈D := by change 0<(1:ℝ) ∧ 0<(1:ℝ) ∧ 0≤(0:ℝ); norm_num
  let := law_probability hp
  let f (z : ℝ) := u*z*PGWLayer.bulkScore z+v*PGWLayer.bulkScore z+w*PGWLayer.shapeScore z
  obtain ⟨hB,hzB,hS⟩ := standard_scores_memLp
  have hf : MemLp f 2 (law (1,1,0)) := by
    have H := ((hzB.const_mul u).add (hB.const_mul v)).add (hS.const_mul w)
    exact MemLp.ae_eq (ae_of_all _ fun z ↦ by simp [f,Pi.add_apply,mul_assoc]) H
  change 0<Var[f;law (1,1,0)]
  apply (variance_nonneg _ _).lt_of_ne'
  intro h0
  have hae := ae_eq_integral_of_variance_eq_zero hf h0
  have hac : (volume : Measure ℝ) ≪ law (1,1,0) := by
    apply withDensity_absolutelyContinuous'
    · exact (PGW.closedLog_continuous hp).measurable.exp.ennreal_ofReal.aemeasurable
    · exact Eventually.of_forall fun _ ↦ (ENNReal.ofReal_pos.mpr (exp_pos _)).ne'
  have hc : Continuous f := by unfold f PGWLayer.bulkScore PGWLayer.shapeScore; fun_prop
  have he := Measure.eq_of_ae_eq (hac.ae_eq hae) hc continuous_const
  have hz := PGWLayer.gompertz_score_rank (u:=u) (v:=v) (w:=w) (fun z ↦ congrFun he z)
  rcases hne with h|h|h
  · exact h hz.1
  · exact h hz.2.1
  · exact h hz.2.2

end Asymptotics.PGWGompertzFaceConfine
