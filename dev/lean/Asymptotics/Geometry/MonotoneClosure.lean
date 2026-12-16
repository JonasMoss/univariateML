module

public import Mathlib.MeasureTheory.Measure.Portmanteau
public import Mathlib.MeasureTheory.Integral.Average
public import TauCeti.MeasureTheory.Integral.Scheffe
import Mathlib.Topology.Instances.EReal.Lemmas
import Mathlib.Analysis.Real.Sqrt
import Mathlib.MeasureTheory.Covering.OneDim
public import Mathlib.MeasureTheory.Measure.WithDensity
set_option linter.style.header false
/-!
# Weak and Hellinger convergence with a bounded number of monotonicity intervals

Take any subsequence and extract convergent cuts in the extended real line.
Away from their limits the density value is trapped between the two adjacent
interval averages, irrespective of the direction of monotonicity. Portmanteau
controls each fixed average and Lebesgue differentiation shrinks the intervals.
Scheffé then upgrades almost everywhere convergence to convergence in L¹.

## Deviations

The cut bound is an input. Convergence in the strong distances assumes
a limiting density. The singular support statement drops this assumption.
The density versions need only be monotone off their cuts.
The squared Hellinger quantity here is the integral of the squared
difference of square roots, with no factor of one half.
-/

public section

open Filter Topology MeasureTheory Set
open scoped ENNReal
open IsUnifLocDoublingMeasure
namespace Asymptotics.MonotoneClosure

/-- Monotonicity on the intervals between at most `m` cuts. The cuts
need not be ordered or distinct and may include either infinity. -/
@[expose] def MonotoneBetween {m : ℕ} (f : ℝ → ℝ) (c : Fin m → EReal) : Prop :=
  ∀ a b : ℝ, (∀ i, c i < (a : EReal) ∨ (b : EReal) < c i) →
    MonotoneOn f (Icc a b) ∨ AntitoneOn f (Icc a b)

/-- A Lebesgue density for the specified probability measure. -/
structure DensityOf (μ : ProbabilityMeasure ℝ) (f : ℝ → ℝ) : Prop where
  integrable : Integrable f
  nonneg : 0 ≤ᵐ[volume] f
  law : (μ : Measure ℝ) = volume.withDensity (fun x ↦ ENNReal.ofReal (f x))

variable {μ : ProbabilityMeasure ℝ} {f : ℝ → ℝ}
  {μs : ℕ → ProbabilityMeasure ℝ} {fs : ℕ → ℝ → ℝ} {m : ℕ}

theorem DensityOf.setIntegral (hf : DensityOf μ f) {s : Set ℝ} (hs : MeasurableSet s) :
    ∫ x in s, f x = (μ : Measure ℝ).real s := by
  rw [measureReal_def, hf.law, withDensity_apply _ hs]
  exact integral_eq_lintegral_of_nonneg_ae (ae_restrict_of_ae hf.nonneg)
    hf.integrable.integrableOn.aestronglyMeasurable

theorem DensityOf.integral_one (hf : DensityOf μ f) : ∫ x, f x = 1 := by
  simpa using hf.setIntegral MeasurableSet.univ

theorem tendsto_interval_average (hf : DensityOf μ f) (hfs : ∀ n, DensityOf (μs n) (fs n))
    (hw : Tendsto μs atTop (𝓝 μ)) {a b : ℝ} (hab : a ≤ b) :
    Tendsto (fun n ↦ ⨍ x in Icc a b, fs n x) atTop (𝓝 (⨍ x in Icc a b, f x)) := by
  have hb : (μ : Measure ℝ) (frontier (Icc a b)) = 0 := by
    rw [hf.law, frontier_Icc hab]
    apply withDensity_absolutelyContinuous
    exact (finite_singleton b |>.insert a).measure_zero _
  have h := ProbabilityMeasure.tendsto_measure_of_null_frontier_of_tendsto' hw hb
  have hn (n : ℕ) : ∫ x in Icc a b, fs n x = (μs n : Measure ℝ).real (Icc a b) :=
    (hfs n).setIntegral measurableSet_Icc
  simp only [setAverage_eq, hf.setIntegral measurableSet_Icc,
    hn, measureReal_def, smul_eq_mul]
  exact ((ENNReal.tendsto_toReal (measure_ne_top _ _)).comp h).const_mul _

private theorem between_averages (hf : Integrable f) {a x b : ℝ} (ha : a < x) (hb : x < b)
    (hm : MonotoneOn f (Icc a b) ∨ AntitoneOn f (Icc a b))
    {l u : ℝ} (hl : (⨍ y in Icc a x, f y) ∈ Ioo l u)
    (hr : (⨍ y in Icc x b, f y) ∈ Ioo l u) : f x ∈ Ioo l u := by
  have hL : volume (Icc a x) ≠ 0 := by
    rw [Real.volume_Icc]; exact ENNReal.ofReal_ne_zero_iff.mpr (sub_pos.mpr ha)
  have hR : volume (Icc x b) ≠ 0 := by
    rw [Real.volume_Icc]; exact ENNReal.ofReal_ne_zero_iff.mpr (sub_pos.mpr hb)
  have hfin (s t : ℝ) : volume (Icc s t) ≠ ∞ := by
    rw [Real.volume_Icc]; exact ENNReal.ofReal_ne_top
  have hx : x ∈ Icc a b := ⟨ha.le, hb.le⟩
  have hls : Icc a x ⊆ Icc a b := Icc_subset_Icc le_rfl hb.le
  have hrs : Icc x b ⊆ Icc a b := Icc_subset_Icc ha.le le_rfl
  rcases hm with hm | hm
  · obtain ⟨y,hy,hfy⟩ := exists_setAverage_le hL (hfin _ _) hf.integrableOn
    obtain ⟨z,hz,hfz⟩ := exists_le_setAverage hR (hfin _ _) hf.integrableOn
    exact ⟨hl.1.trans_le (hfy.trans (hm (hls hy) hx hy.2)),
      lt_of_le_of_lt ((hm hx (hrs hz) hz.1).trans hfz) hr.2⟩
  · obtain ⟨y,hy,hfy⟩ := exists_le_setAverage hL (hfin _ _) hf.integrableOn
    obtain ⟨z,hz,hfz⟩ := exists_setAverage_le hR (hfin _ _) hf.integrableOn
    exact ⟨hr.1.trans_le (hfz.trans (hm hx (hrs hz) hz.1)),
      lt_of_le_of_lt ((hm (hls hy) hx hy.2).trans hfy) hl.2⟩

private theorem avoiding_cuts {c : Fin m → EReal} {x : ℝ}
    (hx : ∀ i, c i ≠ (x : EReal)) :
    (∀ᶠ a : ℝ in 𝓝[<] x, ∀ i, c i < (x : EReal) → c i < (a : EReal)) ∧
    (∀ᶠ b : ℝ in 𝓝[>] x, ∀ i, (x : EReal) < c i → (b : EReal) < c i) := by
  constructor
  · apply eventually_all.mpr
    intro i
    rcases lt_or_gt_of_ne (hx i) with h|h
    · exact (((continuous_coe_real_ereal.tendsto x).mono_left nhdsWithin_le_nhds).eventually
         (lt_mem_nhds h)).mono fun _ hy _ ↦ hy
    · exact Eventually.of_forall fun _ h' ↦ absurd h' h.not_gt
  · apply eventually_all.mpr
    intro i
    rcases lt_or_gt_of_ne (hx i) with h|h
    · exact Eventually.of_forall fun _ h' ↦ absurd h' h.not_gt
    · exact (((continuous_coe_real_ereal.tendsto x).mono_left nhdsWithin_le_nhds).eventually
         (gt_mem_nhds h)).mono fun _ hy _ ↦ hy

private theorem eventually_monotone {cs : ℕ → Fin m → EReal} {c : Fin m → EReal}
    (hm : ∀ n, MonotoneBetween (fs n) (cs n)) (hc : Tendsto cs atTop (𝓝 c))
    {x a b : ℝ} (hx : ∀ i, c i ≠ (x : EReal))
    (hca : ∀ i, c i < (x : EReal) → c i < (a : EReal))
    (hcb : ∀ i, (x : EReal) < c i → (b : EReal) < c i) :
    ∀ᶠ n in atTop, MonotoneOn (fs n) (Icc a b) ∨ AntitoneOn (fs n) (Icc a b) := by
  have he : ∀ᶠ n in atTop, ∀ i, cs n i < (a : EReal) ∨ (b : EReal) < cs n i := by
    apply eventually_all.mpr
    intro i
    have hi := tendsto_pi_nhds.mp hc i
    rcases lt_or_gt_of_ne (hx i) with h|h
    · exact (hi.eventually (gt_mem_nhds (hca i h))).mono fun _ hn ↦ Or.inl hn
    · exact (hi.eventually (lt_mem_nhds (hcb i h))).mono fun _ hn ↦ Or.inr hn
  exact he.mono fun n hn ↦ hm n a b hn

/-- A sequence of probability densities converges almost everywhere if it
converges weakly to a density and its finite list of cuts converges. -/
theorem ae_tendsto_of_cuts (hf : DensityOf μ f) (hfs : ∀ n, DensityOf (μs n) (fs n))
    (hw : Tendsto μs atTop (𝓝 μ)) {cs : ℕ → Fin m → EReal} {c : Fin m → EReal}
    (hm : ∀ n, MonotoneBetween (fs n) (cs n)) (hc : Tendsto cs atTop (𝓝 c)) :
    ∀ᵐ x, Tendsto (fun n ↦ fs n x) atTop (𝓝 (f x)) := by
  have hcuts : ∀ᵐ x : ℝ, ∀ i, c i ≠ (x : EReal) := by
    apply ae_all_iff.mpr
    intro i
    have h : ∀ᵐ x : ℝ, x ≠ (c i).toReal := by simp [ae_iff]
    filter_upwards [h] with x hx
    intro he
    exact hx (by rw [he, EReal.toReal_coe])
  filter_upwards [hcuts,
    (vitaliFamily volume 1).ae_tendsto_average hf.integrable.locallyIntegrable] with x hx hd
  have hl := hd.comp (Real.tendsto_Icc_vitaliFamily_left x)
  have hr := hd.comp (Real.tendsto_Icc_vitaliFamily_right x)
  obtain ⟨hL,hR⟩ := avoiding_cuts hx
  intro U hU
  obtain ⟨l,u,hlu,hsub⟩ := mem_nhds_iff_exists_Ioo_subset.mp hU
  have hI := isOpen_Ioo.mem_nhds hlu
  have lt_x : ∀ᶠ a in 𝓝[<] x, a < x := self_mem_nhdsWithin
  have gt_x : ∀ᶠ b in 𝓝[>] x, x < b := self_mem_nhdsWithin
  obtain ⟨a,ha, hca,hla⟩ := (lt_x.and (hL.and (hl.eventually_mem hI))).exists
  obtain ⟨b,hb, hcb,hrb⟩ := (gt_x.and (hR.and (hr.eventually_mem hI))).exists
  have he := eventually_monotone hm hc hx hca hcb
  have hA := tendsto_interval_average hf hfs hw ha.le
  have hB := tendsto_interval_average hf hfs hw hb.le
  change ∀ᶠ n in atTop, fs n x ∈ U
  filter_upwards [he, hA.eventually_mem (isOpen_Ioo.mem_nhds hla),
    hB.eventually_mem (isOpen_Ioo.mem_nhds hrb)] with n hn hnA hnB
  exact hsub (between_averages (hfs n).integrable ha hb hn hnA hnB)

/-- Weak convergence to a density implies L¹ convergence with any fixed
finite bound on the number of cuts. The cuts may move or coalesce. -/
theorem tendsto_L1 (hf : DensityOf μ f) (hfs : ∀ n, DensityOf (μs n) (fs n))
    (hw : Tendsto μs atTop (𝓝 μ)) (hm : ∀ n, ∃ c : Fin m → EReal, MonotoneBetween (fs n) c) :
    Tendsto (fun n ↦ ∫ x, ‖fs n x - f x‖) atTop (𝓝 0) := by
  choose cs hcs using hm
  apply tendsto_of_subseq_tendsto
  intro φ hφ
  obtain ⟨c,ψ,hψ,hc⟩ := CompactSpace.tendsto_subseq (cs ∘ φ)
  refine ⟨ψ,?_⟩
  let σ := φ ∘ ψ
  have ha := ae_tendsto_of_cuts hf (fun n ↦ hfs (σ n))
    (hw.comp (hφ.comp hψ.tendsto_atTop)) (fun n ↦ hcs (σ n)) hc
  apply tendsto_integral_norm_sub_of_tendsto_integral (fun n ↦ (hfs (σ n)).integrable)
    hf.integrable (fun n ↦ (hfs (σ n)).nonneg) ha
  simp_rw [hf.integral_one, fun n ↦ (hfs (σ n)).integral_one]
  exact tendsto_const_nhds

/-- Total variation convergence, written as uniform convergence on all
Borel events. -/
theorem tendsto_TV (hf : DensityOf μ f) (hfs : ∀ n, DensityOf (μs n) (fs n))
    (hw : Tendsto μs atTop (𝓝 μ)) (hm : ∀ n, ∃ c : Fin m → EReal, MonotoneBetween (fs n) c) :
    ∀ ε > (0 : ℝ), ∀ᶠ n in atTop, ∀ s, MeasurableSet s →
      |(μs n : Measure ℝ).real s - (μ : Measure ℝ).real s| < ε := by
  intro ε hε
  filter_upwards [(tendsto_L1 hf hfs hw hm).eventually (gt_mem_nhds hε)] with n hn
  intro s hs
  rw [← (hfs n).setIntegral hs, ← hf.setIntegral hs, ← integral_sub
    (hfs n).integrable.integrableOn hf.integrable.integrableOn, ← Real.norm_eq_abs]
  apply lt_of_le_of_lt _ hn
  exact (norm_integral_le_integral_norm _).trans
    (setIntegral_le_integral ((hfs n).integrable.sub hf.integrable).norm
      (Eventually.of_forall fun _ ↦ norm_nonneg _))

private theorem sqrt_sub_sq_le {a b : ℝ} (ha : 0 ≤ a) (hb : 0 ≤ b) :
    (√a - √b)^2 ≤ ‖a - b‖ := by
  rw [Real.norm_eq_abs]
  rcases le_total a b with h|h
  · rw [abs_of_nonpos (sub_nonpos.mpr h)]
    nlinarith [Real.sq_sqrt ha, Real.sq_sqrt hb,
      mul_le_mul_of_nonneg_left (Real.sqrt_le_sqrt h) (Real.sqrt_nonneg a)]
  · rw [abs_of_nonneg (sub_nonneg.mpr h)]
    nlinarith [Real.sq_sqrt ha, Real.sq_sqrt hb,
      mul_le_mul_of_nonneg_left (Real.sqrt_le_sqrt h) (Real.sqrt_nonneg b)]

/-- The squared Hellinger integral converges to zero under the same hypotheses. -/
theorem tendsto_hellinger_sq (hf : DensityOf μ f) (hfs : ∀ n, DensityOf (μs n) (fs n))
    (hw : Tendsto μs atTop (𝓝 μ)) (hm : ∀ n, ∃ c : Fin m → EReal, MonotoneBetween (fs n) c) :
    Tendsto (fun n ↦ ∫ x, (√(fs n x) - √(f x))^2) atTop (𝓝 0) := by
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds
    (tendsto_L1 hf hfs hw hm) (fun n ↦ integral_nonneg fun _ ↦ sq_nonneg _) ?_
  intro n
  have hi := ((hfs n).integrable.sub hf.integrable).norm
  have hle : ∀ᵐ x, (√(fs n x) - √(f x))^2 ≤ ‖fs n x - f x‖ := by
    filter_upwards [(hfs n).nonneg, hf.nonneg] with x ha hb
    exact sqrt_sub_sq_le ha hb
  apply integral_mono_ae _ hi hle
  apply hi.mono'
  · have h1 := (hfs n).integrable.aemeasurable
    have h2 := hf.integrable.aemeasurable
    fun_prop
  · filter_upwards [hle] with x hx
    rw [Real.norm_of_nonneg (sq_nonneg _)]
    exact hx

/-! ## Singular weak limits

No regularity of the limiting law is needed for the next results. -/

private theorem avg_upper (hf : DensityOf μ f) {a b : ℝ} (hab : a < b) :
    ∃ x ∈ Icc a b, f x ≤ (b - a)⁻¹ := by
  obtain ⟨x,hx,h⟩ := exists_le_setAverage
    (show volume (Icc a b) ≠ 0 by
      rw [Real.volume_Icc]; exact ENNReal.ofReal_ne_zero_iff.mpr (sub_pos.mpr hab))
    (by rw [Real.volume_Icc]; exact ENNReal.ofReal_ne_top) hf.integrable.integrableOn
  rw [setAverage_eq, Real.volume_real_Icc_of_le hab.le, smul_eq_mul,
    hf.setIntegral measurableSet_Icc] at h
  exact ⟨x,hx,h.trans (mul_le_of_le_one_right (inv_nonneg.mpr (sub_nonneg.mpr hab.le))
    measureReal_le_one)⟩

private theorem local_bound (hfs : ∀ n, DensityOf (μs n) (fs n))
    {cs : ℕ → Fin m → EReal} {c : Fin m → EReal}
    (hm : ∀ n, MonotoneBetween (fs n) (cs n)) (hc : Tendsto cs atTop (𝓝 c))
    {x : ℝ} (hx : ∀ i, c i ≠ (x : EReal)) :
    ∃ U ∈ 𝓝 x, IsOpen U ∧ ∃ C : ℝ, ∀ᶠ n in atTop, ∀ y ∈ U, fs n y ≤ C := by
  obtain ⟨hL,hR⟩ := avoiding_cuts hx
  have lt_x : ∀ᶠ a in 𝓝[<] x, a < x := self_mem_nhdsWithin
  have gt_x : ∀ᶠ b in 𝓝[>] x, x < b := self_mem_nhdsWithin
  obtain ⟨a,ha,hca⟩ := (lt_x.and hL).exists
  obtain ⟨b,hb,hcb⟩ := (gt_x.and hR).exists
  have he := eventually_monotone hm hc hx hca hcb
  obtain ⟨l,hal,hlx⟩ := exists_between ha
  obtain ⟨r,hxr,hrb⟩ := exists_between hb
  refine ⟨Ioo l r, Ioo_mem_nhds hlx hxr, isOpen_Ioo, max (l - a)⁻¹ (b - r)⁻¹, ?_⟩
  filter_upwards [he] with n hn
  intro y hy
  have hy' : y ∈ Icc a b := ⟨(hal.trans hy.1).le, (hy.2.trans hrb).le⟩
  rcases hn with h|h
  · obtain ⟨z,hz,hz'⟩ := avg_upper (hfs n) hrb
    have hyz := hy.2.le.trans hz.1
    exact le_max_of_le_right ((h hy' ⟨hy'.1.trans hyz,hz.2⟩ hyz).trans hz')
  · obtain ⟨z,hz,hz'⟩ := avg_upper (hfs n) hal
    have hzy := hz.2.trans hy.1.le
    exact le_max_of_le_left ((h ⟨hz.1,hzy.trans hy'.2⟩ hy' hzy).trans hz')

private theorem null_of_local_bound (hfs : ∀ n, DensityOf (μs n) (fs n))
    (hw : Tendsto μs atTop (𝓝 μ)) {U : Set ℝ} (ho : IsOpen U) {C : ℝ}
    (hu : ∀ᶠ n in atTop, ∀ y ∈ U, fs n y ≤ C)
    {A : Set ℝ} (ha : volume A = 0) : (μ : Measure ℝ) (A ∩ U) = 0 := by
  have ht : Tendsto (fun ε : ℝ≥0∞ ↦ ENNReal.ofReal C * ε) (𝓝[>] 0) (𝓝 0) := by
    simpa using ENNReal.Tendsto.const_mul
      (a := ENNReal.ofReal C) (tendsto_id.mono_left (nhdsWithin_le_nhds :
        𝓝[>] (0 : ℝ≥0∞) ≤ 𝓝 0)) (Or.inr ENNReal.ofReal_ne_top)
  apply nonpos_iff_eq_zero.mp
  apply ge_of_tendsto ht
  have hp : ∀ᶠ ε in 𝓝[>] (0 : ℝ≥0∞), 0 < ε := self_mem_nhdsWithin
  filter_upwards [hp] with ε hε
  obtain ⟨G,hAG,hG,hvol⟩ := A.exists_isOpen_le_add volume hε.ne'
  rw [ha, zero_add] at hvol
  apply (measure_mono (inter_subset_inter hAG (Subset.refl U))).trans
  apply (ProbabilityMeasure.le_liminf_measure_open_of_tendsto hw (hG.inter ho)).trans
  apply (liminf_le_limsup).trans
  refine limsup_le_of_le (h := ?_)
  filter_upwards [hu] with n hn
  rw [(hfs n).law, withDensity_apply _ (hG.inter ho).measurableSet]
  have hle : ∀ᵐ y ∂volume.restrict (G ∩ U), ENNReal.ofReal (fs n y) ≤ ENNReal.ofReal C :=
    (ae_restrict_mem (hG.inter ho).measurableSet).mono
      fun y hy ↦ ENNReal.ofReal_le_ofReal (hn y hy.2)
  exact (lintegral_mono_ae hle).trans (by
    rw [setLIntegral_const]
    exact mul_le_mul_right ((measure_mono inter_subset_left).trans hvol) _)

/-- Any weak limit of laws with at most `m` cuts is absolutely continuous
off a set of at most `m` points. In particular there is no singular
continuous part. The points listed may coincide or carry zero mass. -/
theorem absolutelyContinuous_off_finite (hfs : ∀ n, DensityOf (μs n) (fs n))
    (hw : Tendsto μs atTop (𝓝 μ)) (hm : ∀ n, ∃ c : Fin m → EReal, MonotoneBetween (fs n) c) :
    ∃ d : Fin m → ℝ, (μ : Measure ℝ).restrict (range d)ᶜ ≪ volume := by
  choose cs hcs using hm
  obtain ⟨c,φ,hφ,hc⟩ := CompactSpace.tendsto_subseq cs
  let d (i : Fin m) := (c i).toReal
  refine ⟨d,?_⟩
  intro A ha
  rw [Measure.restrict_apply' (finite_range d).measurableSet.compl]
  apply measure_null_of_locally_null
  intro x hx
  have hcut (i) : c i ≠ (x : EReal) := by
    intro he
    apply hx.2
    exact ⟨i, by simp [d, he]⟩
  obtain ⟨U,hU,ho,C,hb⟩ := local_bound (fun n ↦ hfs (φ n)) (fun n ↦ hcs (φ n)) hc hcut
  refine ⟨A ∩ U, ?_, null_of_local_bound (fun n ↦ hfs (φ n))
    (hw.comp hφ.tendsto_atTop) ho hb ha⟩
  exact inter_mem (mem_of_superset self_mem_nhdsWithin inter_subset_left)
    (mem_nhdsWithin_of_mem_nhds hU)

/-- With a uniform cut bound, any weak limit without atoms is absolutely
continuous. -/
theorem absolutelyContinuous_of_noAtoms (hfs : ∀ n, DensityOf (μs n) (fs n))
    (hw : Tendsto μs atTop (𝓝 μ)) (hm : ∀ n, ∃ c : Fin m → EReal, MonotoneBetween (fs n) c)
    [NullSingletonClass (μ : Measure ℝ)] : (μ : Measure ℝ) ≪ volume := by
  obtain ⟨d,hd⟩ := absolutelyContinuous_off_finite hfs hw hm
  intro A hA
  have h := hd hA
  rw [Measure.restrict_apply' (finite_range d).measurableSet.compl] at h
  exact measure_mono_null (show A ⊆ (A ∩ (range d)ᶜ) ∪ range d by grind)
    (measure_union_null h ((finite_range d).measure_zero _))

end Asymptotics.MonotoneClosure

end
