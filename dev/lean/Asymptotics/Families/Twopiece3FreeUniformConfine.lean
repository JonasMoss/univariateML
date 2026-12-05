module
public import Asymptotics.Families.Twopiece2MovingUniformConfine
public import Asymptotics.Families.Twopiece2MovingUniformPeel
import all UnivariateML.Family.TwoPieceGED

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.Twopiece3FreeUniformConfine
open Threshold
open Twopiece2HeldUniformConfine (integrable_uniform_continuous)
open Twopiece2MovingUniformPeel
open UnivariateML.TwoPieceGED

/-- At uniform truth, any positive finite shape has a strict
population likelihood gap: its normalized density leaks outside the
fixed interval. No Gamma inequality comparing shape scores is needed. -/
theorem population_strict {μ ρ : ℝ} (hρ : 0<ρ) {p : Ged.Parameter} (hp : p∈Ged.domain) :
    (∫ x,Ged.logDensity x p ∂uniformLaw (μ-ρ) (μ+ρ))< -log (2*ρ) := by
  let S := Ioo (μ-ρ) (μ+ρ)
  have hwidth : μ-ρ<μ+ρ := by linarith
  let ν := uniformLaw (μ-ρ) (μ+ρ)
  let _ : IsProbabilityMeasure ν := uniformLaw_probability hwidth
  let _ : IsProbabilityMeasure (Ged.law p) := Ged.law_isProbabilityMeasure hp
  let f := Ged.density p
  have hF : Continuous f := (Ged.continuous_logDensity_obs hp).rexp
  have hf : Integrable f := Integrable.of_integral_ne_zero ((Ged.integral_density hp).trans_ne one_ne_zero)
  have hcomp : Ged.law p Sᶜ≠0 := by
    intro hz
    have hzero := (Ged.law_null_iff p Sᶜ).mp hz
    have hs : Ioo (μ+ρ) (μ+ρ+1)⊆Sᶜ := by
      intro x hx
      change x∉Ioo (μ-ρ) (μ+ρ)
      exact fun h ↦ (not_lt_of_ge hx.1.le) h.2
    have hh := measure_mono (μ:=volume) hs
    rw [hzero] at hh
    simp at hh
  have hmass : (Ged.law p).real S<1 := by
    have hm : 0<(Ged.law p).real Sᶜ := ENNReal.toReal_pos hcomp (measure_ne_top _ _)
    rw [probReal_compl_eq_one_sub measurableSet_Ioo] at hm
    linarith
  have hint : ∫ x in S,f x=(Ged.law p).real S := by
    rw [measureReal_def,Ged.law,withDensity_apply _ measurableSet_Ioo,
      ← ofReal_integral_eq_lintegral_ofReal hf.integrableOn (ae_of_all _ fun _ ↦ (exp_pos _).le),
      ENNReal.toReal_ofReal (integral_nonneg (f:=f) fun _ ↦ (exp_pos _).le)]
  have hratio : (∫ x,2*ρ*f x ∂ν)<1 := by
    rw [GedUniformExperiment.uniform_integral _ _ hwidth,integral_const_mul,
      show μ+ρ-(μ-ρ)=2*ρ by ring,inv_mul_cancel_left₀ (by positivity : (2*ρ:ℝ)≠0)]
    exact hint ▸ hmass
  have hi : Integrable (fun x ↦ Ged.logDensity x p) ν :=
    integrable_uniform_continuous hwidth (Ged.continuous_logDensity_obs hp)
  have hfi : Integrable (fun x ↦ 2*ρ*f x) ν := integrable_uniform_continuous hwidth (hF.const_mul _)
  have hlog (x : ℝ) : Ged.logDensity x p+log (2*ρ)≤2*ρ*f x-1 := by
    have h := log_le_sub_one_of_pos (show 0<2*ρ*f x from mul_pos (by positivity) (exp_pos _))
    rw [log_mul (by positivity : (2*ρ:ℝ)≠0) (show f x≠0 from (exp_pos _).ne'),show log (f x)=Ged.logDensity x p from log_exp _] at h
    exact (le_of_eq (add_comm _ _)).trans h
  have hm := integral_mono (hi.add (integrable_const _)) (hfi.sub (integrable_const _)) hlog
  change (∫ x,Ged.logDensity x p+log (2*ρ) ∂ν)≤∫ x,2*ρ*f x-1 ∂ν at hm
  rw [integral_add hi (integrable_const _),integral_sub hfi (integrable_const _)] at hm
  simp only [integral_const,probReal_univ,one_smul] at hm
  have hres : (∫ x,Ged.logDensity x p ∂ν)< -log (2*ρ) := by linarith
  exact hres



/-- Use a sentinel shape zero as the constant uniform truth on its support. -/
noncomputable def ell (ρ x : ℝ) (p : Ged.Parameter) :=
  if p.2.2=0 then -log (2*ρ) else Ged.logDensity x p

theorem compact_exclusion {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {μ ρ a b V : ℝ} (hρ : 0<ρ) (ha : 0<a)
    (s : IIDSample P (uniformLaw (μ-ρ) (μ+ρ))) :
    ∃ δ>0, Excludes P (meanGap s (ell ρ) (μ,ρ,0))
      (Icc (μ-ρ) (μ+ρ) ×ˢ Icc a b ×ˢ Icc (1:ℝ) V) δ := by
  have hwidth : μ-ρ<μ+ρ := by linarith
  let _ := uniformLaw_probability hwidth
  let K := Icc (μ-ρ) (μ+ρ) ×ˢ Icc a b ×ˢ Icc (1:ℝ) V
  have hK : IsCompact K := isCompact_Icc.prod (isCompact_Icc.prod isCompact_Icc)
  have hdom : K⊆Ged.domain := fun p hp ↦ ⟨ha.trans_le hp.2.1.1,hp.2.2.1⟩
  obtain ⟨c,hc,hG⟩ := Ged.exists_normalizer_lower
  have he (p : Ged.Parameter) (hp : p∈K) (x : ℝ) : ell ρ x p=Ged.logDensity x p :=
    ite_eq_right (zero_lt_one.trans_le hp.2.2.1).ne'
  have hB (x : ℝ) (p : Ged.Parameter) (hp : p∈K) : ell ρ x p≤ -log (2*c*a) := by
    rw [he p hp]
    exact (Ged.logDensity_le hc hG (hdom hp) x).trans
      (neg_le_neg (log_le_log (by positivity) (mul_le_mul_of_nonneg_left hp.2.1.1 (by positivity))))
  apply compact_excludes_of_continuous s hK Subset.rfl (by simp [K]) (by simp [ell]) (by simp [ell])
    (fun p hp ↦ by
      rw [show (fun x ↦ ell ρ x p)=(fun x ↦ Ged.logDensity x p) from funext (he p hp)]
      exact (Ged.continuous_logDensity_obs (hdom hp)).measurable)
    (fun p hp ↦ (integrable_uniform_continuous hwidth (Ged.continuous_logDensity_obs (hdom hp))).congr
      (ae_of_all _ fun x ↦ (he p hp x).symm))
    (fun x ↦ ((Ged.continuousOn_logDensity_param x).mono hdom).congr (fun p hp ↦ he p hp x)) ?_ ?_
  · intro z hz
    exact ⟨univ,fun _ ↦ -log (2*c*a),isOpen_univ,mem_univ _,integrable_const _,
      ae_of_all _ fun x p hp ↦ hB x p hp.1⟩
  · intro p hp _
    have h := population_strict (μ:=μ) hρ (hdom hp)
    simp only [ell,ite_eq_right (zero_lt_one.trans_le hp.2.2.1).ne',ite_true,integral_const,
      probReal_univ,one_smul]
    exact h

/-- Clipping location is independent of the trial scale. -/
theorem clip_improves {n : ℕ} {μ ρ v m b : ℝ} (hρ : 0<ρ) (hb : 0<b)
    (hv : 0<v) (x : Fin n → ℝ) (hx : ∀ i,x i∈Icc (μ-ρ) (μ+ρ)) :
    kernelLogLik v x m b≤kernelLogLik v x (max (μ-ρ) (min m (μ+ρ))) b := by
  unfold kernelLogLik
  apply sub_le_sub_left
  apply Finset.sum_le_sum
  intro i _
  apply rpow_le_rpow (by positivity) _ hv.le
  apply div_le_div_of_nonneg_right _ hb.le
  obtain ⟨hl,hu⟩ := hx i
  change μ-ρ≤x i at hl
  change x i≤μ+ρ at hu
  by_cases hm : m<μ-ρ
  · rw [min_eq_left (by linarith : m≤μ+ρ),max_eq_left hm.le,
      abs_of_nonneg (by linarith : 0≤x i-(μ-ρ)),abs_of_nonneg (by linarith : 0≤x i-m)]
    linarith
  · by_cases hm' : μ+ρ<m
    · rw [min_eq_right hm'.le,max_eq_right (by linarith : μ-ρ≤μ+ρ),
        abs_of_nonpos (by linarith : x i-(μ+ρ)≤0),abs_of_nonpos (by linarith : x i-m≤0)]
      linarith
    · rw [min_eq_left (le_of_not_gt hm'),max_eq_right (le_of_not_gt hm)]

noncomputable def width {n : ℕ} (x : Fin n → ℝ) (v m : ℝ) :=
  (v*UnivariateML.Ged.residualSum v x m/n)^v⁻¹

/-- Both one-sided sums at the upper finite shape provide a uniform
positive lower bound on the profiled width; clipping supplies an upper bound. -/
theorem profile_width_bounds {n : ℕ} (hn : 0<n) (x : Fin n → ℝ)
    {μ ρ V v m : ℝ} (hρ : 0<ρ) (hv : 1≤v) (hvV : v≤V)
    (hm : m∈Icc (μ-ρ) (μ+ρ)) (hx : ∀ i,x i∈Ioo (μ-ρ) (μ+ρ))
    (hside : ∀ r : Bool,(n:ℝ)/(4*(V+1))≤∑ i,(sideRadial r μ ρ (x i))^V) :
    (∃ i,x i≠m) ∧ width x v m∈Icc (ρ/(4*(V+1))) (2*ρ*V) := by
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hV : 1≤V := hv.trans hvV
  let r := decide (m≤μ)
  have hr : if r then m≤μ else μ≤m := by
    dsimp [r]
    by_cases h : m≤μ
    · simp [h]
    · simp [h,le_of_not_ge h]
  have hlow : (n:ℝ)/(4*(V+1))≤∑ i,(|x i-m|/ρ)^v := (hside r).trans
    (Finset.sum_le_sum fun i _ ↦
      (rpow_le_rpow_of_exponent_ge' (side_nonneg r μ ρ _) (side_le_one r hρ (hx i))
        (by linarith : 0≤v) hvV).trans
      (rpow_le_rpow (side_nonneg r μ ρ _) (side_le_trial hρ r hr) (by linarith)))
  have hne : ∃ i,x i≠m := by
    by_contra! h
    have hz : (∑ i,(|x i-m|/ρ)^v)=0 := by simp [h,zero_rpow (by linarith : v≠0)]
    rw [hz] at hlow
    linarith [show 0<(n:ℝ)/(4*(V+1)) by positivity]
  refine ⟨hne,?_⟩
  let S := ∑ i,(|x i-m|/ρ)^v
  let a := 1/(4*(V+1))
  have ha : 0<a := by dsimp [a]; positivity
  have ha1 : a≤1 := by dsimp [a]; apply (div_le_one (by positivity)).2; linarith
  have hSv : (n:ℝ)*a≤S := by dsimp [a,S]; convert hlow using 1 <;> ring
  have hS : 0<S := (mul_pos hn' ha).trans_le hSv
  have hres : UnivariateML.Ged.residualSum v x m=S*ρ^v := by
    dsimp [S,UnivariateML.Ged.residualSum]
    simp_rw [div_rpow (abs_nonneg _) hρ.le]
    rw [← Finset.sum_div]
    field_simp [(rpow_pos_of_pos hρ v).ne']
  have hvp : 0<v := by linarith
  have hb : width x v m=ρ*(v*S/n)^v⁻¹ := by
    unfold width
    rw [hres,show v*(S*ρ^v)/(n:ℝ)=ρ^v*(v*S/n) by ring,
      mul_rpow (rpow_nonneg hρ.le v) (by positivity),← rpow_mul hρ.le,mul_inv_cancel₀ hvp.ne',rpow_one]
  have hab : a≤v*S/n := (le_div_iff₀' hn').2 (hSv.trans (le_mul_of_one_le_left hS.le hv))
  have hSupper : S≤(n:ℝ)*(2:ℝ)^v := by
    dsimp [S]
    calc
      _ ≤ ∑ _i : Fin n,(2:ℝ)^v := by
        apply Finset.sum_le_sum
        intro i _
        apply rpow_le_rpow (by positivity) _ hvp.le
        apply (div_le_iff₀ hρ).2
        exact abs_le.mpr ⟨by linarith [(hx i).1,hm.2],by linarith [(hx i).2,hm.1]⟩
      _ = _ := by simp [nsmul_eq_mul]
  have hupper : v*S/n≤(2*V)^v := by
    calc
      _ ≤ v*(n*(2:ℝ)^v)/n := div_le_div_of_nonneg_right (mul_le_mul_of_nonneg_left hSupper hvp.le) hn'.le
      _ = v*(2:ℝ)^v := by field_simp [hn'.ne']
      _ ≤ V^v*(2:ℝ)^v := mul_le_mul_of_nonneg_right (hvV.trans (self_le_rpow_of_one_le hV hv)) (rpow_nonneg (by norm_num) _)
      _ = _ := by rw [← mul_rpow (by linarith : 0≤V) (by norm_num)]; ring_nf
  have hinv : 0<v⁻¹ := inv_pos.mpr hvp
  rw [hb]
  constructor
  · have hlow' : a≤(v*S/n)^v⁻¹ := (self_le_rpow_of_le_one ha.le ha1 (inv_le_one_of_one_le₀ hv)).trans (rpow_le_rpow ha.le hab hinv.le)
    have hh := mul_le_mul_of_nonneg_left hlow' hρ.le
    dsimp [a] at hh
    convert hh using 1 <;> ring
  · have hh := mul_le_mul_of_nonneg_left (rpow_le_rpow (by positivity : 0≤v*S/n) hupper hinv.le) hρ.le
    rw [← rpow_mul (by positivity),mul_inv_cancel₀ hvp.ne',rpow_one] at hh
    convert hh using 1 <;> ring

/-- No finite bounded-shape region is competitive under uniform truth,
even when both location and scale may be freely fitted. -/
theorem finite_shape_probability {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {μ ρ : ℝ} (hρ : 0<ρ) {V : ℝ} (hV : 1≤V)
    (s : IIDSample P (uniformLaw (μ-ρ) (μ+ρ))) :
    Tendsto (fun n : ℕ ↦ P {w | ∃ m b v : ℝ, 0<b ∧ v∈Icc (1:ℝ) V ∧
      0≤kernelLogLik v (fun i : Fin n ↦ s.obs i w) m b+(n:ℝ)*log (2*ρ)}) atTop (𝓝 0) := by
  have ha : 0<ρ/(4*(V+1)) := by positivity
  obtain ⟨δ,hδ,G,hG,hsep⟩ := compact_exclusion (b:=2*ρ*V) (V:=V) hρ ha s
  let bad (r : Bool) (n : ℕ) := {w | sideSum r s n V w<(n:ℝ)/(4*(V+1))}
  have hbad (r : Bool) : Tendsto (fun n : ℕ ↦ P (bad r n)) atTop (𝓝 0) := by
    have hlim : Tendsto (fun n : ℕ ↦ ENNReal.ofReal (8*(V+1)/(n:ℝ))) atTop (𝓝 0) := by
      have h := ((tendsto_inv_atTop_zero.comp (tendsto_natCast_atTop_atTop (R:=ℝ))).const_mul (8*(V+1)))
      simp only [mul_zero,← div_eq_mul_inv] at h
      simpa [Function.comp_def,div_eq_mul_inv] using ENNReal.continuous_ofReal.continuousAt.tendsto.comp h
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hlim (Eventually.of_forall fun _ ↦ bot_le)
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    exact sideSum_lower_tail r hρ s hn (zero_lt_one.trans_le hV)
  have hupper : Tendsto (fun n : ℕ ↦ P (G n)ᶜ+P (bad false n)+P (bad true n)) atTop (𝓝 0) := by
    simpa using (hG.add (hbad false)).add (hbad true)
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hupper (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  refine (measure_mono_ae (t:=((G n)ᶜ∪bad false n)∪bad true n) ?_).trans
    ((measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _))
  have hobs (i : ℕ) : ∀ᵐ w ∂P, s.obs i w∈Ioo (μ-ρ) (μ+ρ) :=
    ((s.law i).ae_iff (measurableSet_Ioo.mem : Measurable (fun x : ℝ ↦ x∈Ioo (μ-ρ) (μ+ρ)))).mpr
      (Twopiece2HeldUniformPeel.uniform_support hρ)
  filter_upwards [ae_all_iff.mpr hobs] with w hw
  rintro ⟨m,b,v,hb,hv,hcomp⟩
  by_contra! hnot
  have hnG : w∉(G n)ᶜ := fun h ↦ hnot (Or.inl (Or.inl h))
  have hnF : w∉bad false n := fun h ↦ hnot (Or.inl (Or.inr h))
  have hnT : w∉bad true n := fun h ↦ hnot (Or.inr h)
  let m' := max (μ-ρ) (min m (μ+ρ))
  have hm' : m'∈Icc (μ-ρ) (μ+ρ) :=
    ⟨le_max_left _ _,max_le (by linarith) (min_le_right _ _)⟩
  let x : Fin n → ℝ := fun i ↦ s.obs i w
  have hside (r : Bool) : (n:ℝ)/(4*(V+1))≤∑ i,(sideRadial r μ ρ (x i))^V := by
    dsimp [x]
    rw [Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ (sideRadial r μ ρ (s.obs i w))^V) n]
    change (n:ℝ)/(4*(V+1))≤sideSum r s n V w
    cases r
    · exact le_of_not_gt hnF
    · exact le_of_not_gt hnT
  obtain ⟨hne,hwidth⟩ := profile_width_bounds hn x hρ hv.1 hv.2 hm' (fun i ↦ hw i) hside
  have hvp := zero_lt_one.trans_le hv.1
  obtain ⟨hb',he,hmax⟩ := freeSdProfile_scales hn hvp hne
  change freeSdProfile x (v,m')=kernelLogLik v x m' (width x v m') at he
  have hclip := clip_improves hρ hb hvp x (fun i ↦ ⟨(hw i).1.le,(hw i).2.le⟩) (m:=m)
  have hcomp' : 0≤kernelLogLik v x m' (width x v m')+(n:ℝ)*log (2*ρ) := by
    have hh := hmax b hb
    rw [he] at hh
    linarith only [hcomp,hclip,hh]
  have h := hsep n w (not_not.mp hnG) (m',width x v m',v) ⟨hm',hwidth,hv⟩
  unfold meanGap empiricalMean at h
  simp only [ell,ite_true,ite_eq_right hvp.ne',Finset.sum_const,Finset.card_range,nsmul_eq_mul,smul_eq_mul] at h
  have he' : (∑ i∈Finset.range n,Ged.logDensity (s.obs i w) (m',width x v m',v))=
      kernelLogLik v x m' (width x v m') := by
    rw [← Fin.sum_univ_eq_sum_range]
    exact Ged.finLogLikelihood_eq x _
  rw [he'] at h
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hh := mul_nonneg (inv_nonneg.mpr hn'.le) hcomp'
  rw [← mul_assoc,inv_mul_cancel₀ hn'.ne',one_mul] at h
  rw [mul_add,← mul_assoc,inv_mul_cancel₀ hn'.ne',one_mul] at hh
  linarith

end Asymptotics.Twopiece3FreeUniformConfine
