module

public import Asymptotics.Families.GB2UniformMode
public import Asymptotics.Families.GB2SmallPower
public import Asymptotics.Families.GB2GammaCompletion
public import Asymptotics.Inference.Wald
import all Asymptotics.Families.BurrSeamConfine
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Ring

set_option linter.style.header false

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Matrix Real
open scoped ENNReal
namespace Asymptotics.GB2
noncomputable section
open GB2GammaCompletion

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- A deterministic compact collar in the reported variables, assembled
from the power, mode, and the smaller shape restrictions. -/
theorem excludes_middle_geometry {p : Parameter} (hp : p∈GB2.domain)
    (s : IIDSample P (law p)) {a A : ℝ} (ha : 0<a) (hA : 0<A) :
    ∃ B>0,∃ M≥0,∃ δ>0,Excludes P (meanGap s GB2.logDensity p)
      {q∈GB2.domain | a≤q 0 ∧ q 0≤A ∧ (B<min (q 1) (q 2) ∨ M < |logMode q|)} δ := by
  let := law_isProbabilityMeasure hp
  let c := (∫ y,GB2.logDensity y p ∂law p)-1
  obtain ⟨B,hB,G,hG,hg⟩ := min_shape_event hp s ha hA c
  obtain ⟨D,M₀,H,hH,hh⟩ := empirical_mode_bound hp s c
  let M := max M₀ 0
  refine ⟨B,hB,M,le_max_right _ _,?_⟩
  apply excludes_of_mean_bound s (t:=fun y ↦ GB2.logDensity y p) (g:=fun _ ↦ c)
    (GB2LogLaw.measurable_logDensity _ _ _ _) (integrable_logDensity hp hp)
    measurable_const (integrable_const _) (by simp [c]) (fun n ↦ G n∩H n)
    (BurrSeamConfine.intersect_event hG hH)
  intro n w hw q hq
  have hn := (hg n w hw.1).1
  have hbad : empiricalMean s (fun y ↦ GB2.logDensity y q) n w<c := by
    by_contra! hc
    have hb := (hg n w hw.1).2 q hq.1 hq.2.1 hq.2.2.1 hc
    have hm := ((hh n w hw.2).2 q hq.1 hc).2.2
    rcases hq.2.2.2 with h|h
    · exact h.not_ge hb
    · exact h.not_ge (hm.trans (le_max_left _ _))
  have he : empiricalMean s (fun _ ↦ c) n w=c := by
    simpa using BurrSeamConfine.mean_affine s (w:=w) hn c 0 (fun _ ↦ 0)
  rw [he]
  unfold meanGap
  linarith

def interiorBox (a A b C M : ℝ) : Set Chart :=
  Icc a A ×ˢ (Icc b C ×ˢ (Icc (-M) M ×ˢ Icc C⁻¹ b⁻¹))

theorem interiorBox_compact (a A b C M : ℝ) : IsCompact (interiorBox a A b C M) :=
  isCompact_Icc.prod (isCompact_Icc.prod (isCompact_Icc.prod isCompact_Icc))

theorem interiorBox_domain {a A b C M : ℝ} (ha : 0<a) (hb : 0<b) (hC : 0<C)
    {z : Chart} (hz : z∈interiorBox a A b C M) :
    z∈GB2GammaCompletion.domain ∧ 0<z.2.2.2 :=
  ⟨⟨ha.trans_le hz.1.1,hb.trans_le hz.2.1.1,
    (inv_pos.mpr hC).le.trans hz.2.2.2.1⟩,(inv_pos.mpr hC).trans_le hz.2.2.2.1⟩

theorem finiteParam_continuousOn {a A b C M : ℝ} (ha : 0<a) (hb : 0<b) (hC : 0<C) :
    ContinuousOn finiteParam (interiorBox a A b C M) := by
  intro z hz
  obtain ⟨hd,ht⟩ := interiorBox_domain ha hb hC hz
  apply ContinuousAt.continuousWithinAt
  unfold finiteParam
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 4 ↦ ℝ)).continuousAt.comp
  apply continuousAt_pi.mpr
  intro i
  fin_cases i <;> fun_prop (disch := first | exact hd.1.ne' | exact ht.ne' | exact (mul_pos hd.2.1 ht).ne')

/-- Whole-domain confinement for every interior four-parameter GB2 truth.
No upper power or shape cap is imposed on the estimator. -/
theorem confines {p : Parameter} (hp : p∈GB2.domain) (s : IIDSample P (law p)) :
    ∃ K : Set Parameter,IsCompact K ∧ K⊆GB2.domain ∧ p∈K ∧
      ∃ δ>0,Excludes P (meanGap s GB2.logDensity p) (GB2.domain\K) δ := by
  obtain ⟨a,ha,d₁,hd₁,h₁⟩ := excludes_small_power hp s
  obtain ⟨A,hA,d₂,hd₂,h₂⟩ := excludes_large_power hp s
  obtain ⟨c,hc,d₃,hd₃,h₃⟩ := excludes_small_tail_rates hp s
  obtain ⟨B,hB,M,hM,d₄,hd₄,h₄⟩ := excludes_middle_geometry hp s ha hA
  let b := c/A
  have hb : 0<b := div_pos hc hA
  let T := min ((p 1)⁻¹/2) (min ((p 2)⁻¹/2) (B+1)⁻¹)
  have hT : 0<T := lt_min (half_pos (inv_pos.mpr hp.2.1))
    (lt_min (half_pos (inv_pos.mpr hp.2.2.1)) (inv_pos.mpr (by linarith)))
  have hT₁ : T<(p 1)⁻¹ := by
    exact (min_le_left _ _).trans_lt (half_lt_self (inv_pos.mpr hp.2.1))
  have hT₂ : T<(p 2)⁻¹ := by
    exact ((min_le_right _ _).trans (min_le_left _ _)).trans_lt (half_lt_self (inv_pos.mpr hp.2.2.1))
  let C := T⁻¹
  have hC : 0<C := inv_pos.mpr hT
  have hBC : B≤C := by
    have hh : T≤(B+1)⁻¹ := (min_le_right _ _).trans (min_le_right _ _)
    have h := (inv_le_inv₀ (inv_pos.mpr (by linarith : 0<B+1)) hT).mpr hh
    rw [inv_inv] at h
    exact (by linarith : B≤B+1).trans h
  obtain ⟨d₅,hd₅,h₅⟩ := excludes_gamma_collar hp s (M:=M) (T:=T) ha hb hA hB hT₂
  obtain ⟨d₆,hd₆,h₆⟩ := excludes_reflected_gamma_collar hp s (M:=M) (T:=T) ha hb hA hB hT₁
  let K₀ := finiteParam '' interiorBox a A b C M
  let K := K₀∪{p}
  have hK₀ : IsCompact K₀ := (interiorBox_compact a A b C M).image_of_continuousOn
    (finiteParam_continuousOn ha hb hC)
  have hK₀D : K₀⊆GB2.domain := by
    rintro q ⟨z,hz,rfl⟩
    obtain ⟨hd,ht⟩ := interiorBox_domain ha hb hC hz
    exact finite_mem hd ht
  refine ⟨K,hK₀.union isCompact_singleton,union_subset hK₀D (by simpa using hp),Or.inr rfl,
    min (min (min (min (min d₁ d₂) d₃) d₄) d₅) d₆,
    lt_min (lt_min (lt_min (lt_min (lt_min hd₁ hd₂) hd₃) hd₄) hd₅) hd₆,?_⟩
  apply (((((h₁.union h₂).union h₃).union h₄).union h₅).union h₆).mono _ le_rfl
  intro q hq
  have hqd : q∈GB2.domain := hq.1
  by_cases hsmall : q 0≤a
  · exact Or.inl (Or.inl (Or.inl (Or.inl (Or.inl ⟨hqd,hsmall⟩))))
  by_cases hlarge : A≤q 0
  · exact Or.inl (Or.inl (Or.inl (Or.inl (Or.inr ⟨hqd,hlarge⟩))))
  by_cases htail : q 0*q 1≤c ∨ q 0*q 2≤c
  · exact Or.inl (Or.inl (Or.inl (Or.inr ⟨hqd,htail⟩)))
  have hqa : a≤q 0 := le_of_lt (lt_of_not_ge hsmall)
  have hqA : q 0≤A := le_of_lt (lt_of_not_ge hlarge)
  push Not at htail
  have hqb₁ : b≤q 1 := (div_le_iff₀ hA).mpr
    (htail.1.le.trans (mul_le_mul_of_nonneg_right hqA hqd.2.1.le) |>.trans_eq (mul_comm _ _))
  have hqb₂ : b≤q 2 := (div_le_iff₀ hA).mpr
    (htail.2.le.trans (mul_le_mul_of_nonneg_right hqA hqd.2.2.1.le) |>.trans_eq (mul_comm _ _))
  by_cases hgeom : B<min (q 1) (q 2) ∨ M < |logMode q|
  · exact Or.inl (Or.inl (Or.inr ⟨hqd,hqa,hqA,hgeom⟩))
  push Not at hgeom
  have hmode : (encode q).2.2.1∈Icc (-M) M := abs_le.mp hgeom.2
  by_cases hq₂ : C<q 2
  · have hq₁ : q 1≤B := by
      by_contra! hh
      exact (lt_min hh (hBC.trans_lt hq₂)).not_ge hgeom.1
    have ht : (q 2)⁻¹≤T := by
      have hh := (inv_le_inv₀ hqd.2.2.1 hC).mpr hq₂.le
      simpa [C] using hh
    exact Or.inl (Or.inr ⟨hqd,⟨hqa,hqA⟩,⟨hqb₁,hq₁⟩,hmode,
      ⟨(inv_pos.mpr hqd.2.2.1).le,ht⟩⟩)
  by_cases hq₁ : C<q 1
  · have hq₂' : q 2≤B := by
      by_contra! hh
      exact (lt_min (hBC.trans_lt hq₁) hh).not_ge hgeom.1
    have ht : (q 1)⁻¹≤T := by
      have hh := (inv_le_inv₀ hqd.2.1 hC).mpr hq₁.le
      simpa [C] using hh
    refine Or.inr ⟨hqd,?_⟩
    rw [reflect_encode hqd]
    exact ⟨⟨hqa,hqA⟩,⟨hqb₂,hq₂'⟩,⟨by linarith [hmode.2],by linarith [hmode.1]⟩,
      ⟨(inv_pos.mpr hqd.2.1).le,ht⟩⟩
  exfalso
  have hz : encode q∈interiorBox a A b C M := by
    refine ⟨⟨hqa,hqA⟩,⟨hqb₁,le_of_not_gt hq₁⟩,hmode,?_⟩
    exact ⟨(inv_le_inv₀ hC hqd.2.2.1).mpr (le_of_not_gt hq₂),
      (inv_le_inv₀ hqd.2.2.1 hb).mpr hqb₂⟩
  exact hq.2 (Or.inl ⟨encode q,hz,finite_encode hqd⟩)

theorem consistent {p : Parameter} (hp : p∈GB2.domain) (s : IIDSample P (law p))
    (m : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability s GB2.logDensity GB2.domain m) :
    Consistent P m.estimate p := by
  obtain ⟨K,hK,hKd,hpK,δ,hδ,hconf⟩ := confines hp s
  apply consistent_of_positive_excludes m (K:=K) (domain:=GB2.domain)
    (C:=meanGap s GB2.logDensity p) (slack:=fun _ _ ↦ 0) ⟨δ,hδ,hconf⟩ ?_ ?_ ?_
  · intro ε hε
    let A := K∩{q | ε≤dist q p}
    have hA : IsCompact A := hK.inter_right (isClosed_le continuous_const (continuous_id.dist continuous_const))
    have hpA : p∉A := by
      intro h
      have hh := h.2
      change ε≤dist p p at hh
      rw [dist_self] at hh
      exact hε.not_ge hh
    exact compact_excludes hp s hK hKd hpK hA inter_subset_left hpA
  · exact tendstoInMeasure_of_tendsto_ae (fun _ ↦ aestronglyMeasurable_const)
      (ae_of_all _ fun _ ↦ tendsto_const_nhds)
  · apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro w hw hg
    apply hw
    refine ⟨hg.1,?_⟩
    have hh := hg.2 hp
    change sampleLogLikelihood s GB2.logDensity n w p≤sampleLogLikelihood s GB2.logDensity n w (m.estimate n w) at hh
    unfold meanGap empiricalMean
    exact sub_nonpos.mpr (mul_le_mul_of_nonneg_left hh (by positivity : 0≤(n:ℝ)⁻¹))

theorem mle_limit {p : Parameter} (hp : p∈GB2.domain) (s : IIDSample P (law p))
    (m : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability s GB2.logDensity GB2.domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) := by
  let op := Matrix.toEuclideanCLM (𝕜:=ℝ) (n:=Fin 4)
  have hJ := (scoreMoments hp).posDef
  have hunit := (Matrix.isUnit_iff_isUnit_det (information p)).mp hJ.isUnit
  have hmid (x : Parameter) : op (information p) (op (information p)⁻¹ x)=x := by
    rw [← mul_apply_eq_comp,← map_mul,Matrix.mul_nonsing_inv _ hunit,map_one]
    rfl
  have hleft (x : Parameter) : op (information p)⁻¹ (op (information p) x)=x := by
    rw [← mul_apply_eq_comp,← map_mul,Matrix.nonsing_inv_mul _ hunit,map_one]
    rfl
  let J : Parameter≃L[ℝ]Parameter :=
    ContinuousLinearEquiv.equivOfInverse (op (information p)) (op (information p)⁻¹) hleft hmid
  have H : WaldLocalLikelihood (Q:=multivariateGaussian 0 (information p)⁻¹)
      s (LocalDensity.interior regularDensity p hp) GB2.logDensity (fun y ↦ score y p) J id := by
    refine ⟨fun m hm ↦ consistent hp s m hm,score,hessian,rfl,localLikelihood hp,mean_hessian hp,?_⟩
    exact (scoreMoments hp).inverse_information_clt s
  have h := H.mle_limit m hm
  exact ⟨h.2.1,hJ,h.2.2⟩

end
end Asymptotics.GB2
end
