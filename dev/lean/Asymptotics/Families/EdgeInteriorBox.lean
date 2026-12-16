module

public import Asymptotics.Families.EdgeShapeWald
public import Asymptotics.Basic.ProductArgmax

set_option linter.style.header false

/-! # A measurable global fit in the physical free-shape chart

A fixed compact neighborhood of the truth excludes both zero broad
width and infinite shape. The box witnesses attainment
with probability tending to one. A single data-only rule maximizes on
the entire closed shape chart whenever the supremum is attained.

## Deviations

The selector is in oriented units. Only the proof of attainment
uses a neighborhood of the finite true shape. A zero likelihood loses to the positive truth
and is omitted when comparing log gains.
-/

@[expose] public section

open Set Filter Topology Real MeasureTheory

namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {L : ℝ → ℝ} {K : ℝ → ℝ → ℝ} {v c m : ℝ} {n : ℕ}

def ShapeOptimal (K : ℝ → ℝ → ℝ) (L : ℝ → ℝ) (c m : ℝ)
    (x : Fin n → ℝ) (z : ShapeTrial) : Prop :=
  ValidShape m z ∧ 0 < z.2.2.1 ∧ 0 < z.2.2.2 ∧ (∀ i, 0 < shapeDensity K (x i) z) ∧
    ∀ y, ValidShape m y → (∀ i, 0 < shapeDensity K (x i) y) →
      ∑ i, log (shapeDensity K (x i) y / halfDensity L c (x i)) ≤
        ∑ i, log (shapeDensity K (x i) z / halfDensity L c (x i))

def ShapeRule (K : ℝ → ℝ → ℝ) (m : ℝ)
    (f : ∀ n : ℕ, (Fin n → ℝ) → ShapeTrial) : Prop :=
  ∀ n, Measurable (f n) ∧ ∀ x, ValidShape m (f n x) ∧
    ((∃ y, ValidShape m y ∧
      IsMaxOn (fun z ↦ ∏ i, shapeDensity K (x i) z) {z | ValidShape m z} y) →
     IsMaxOn (fun z ↦ ∏ i, shapeDensity K (x i) z) {z | ValidShape m z} (f n x))

theorem ShapeKernel.fit_rule (k : ShapeKernel K m) : ∃ f, ShapeRule K m f := by
  let S := {z | ValidShape m z}
  have hS : IsLocallyClosed S := by
    let B : Set ShapeTrial := univ ×ˢ Ici 0 ×ˢ Ici 0 ×ˢ Icc 0 m⁻¹
    have hB : IsClosed B := isClosed_univ.prod
      (isClosed_Ici.prod (isClosed_Ici.prod isClosed_Icc))
    have hU : IsOpen {z : ShapeTrial | 0 < z.2.1 + z.2.2.1} :=
      isOpen_lt continuous_const (by fun_prop)
    rw [show S = B ∩ {z : ShapeTrial | 0 < z.2.1 + z.2.2.1} by
      ext z
      simp only [S, B, ValidShape, mem_ofPred_eq, mem_inter_iff, mem_prod,
        mem_univ, mem_Ici]
      tauto]
    exact hB.isLocallyClosed.inter hU.isLocallyClosed
  let := hS.locallyCompactSpace
  have hσ : IsSigmaCompact S := isSigmaCompact_iff_sigmaCompactSpace.mpr inferInstance
  have hne : S.Nonempty :=
    ⟨(0, 0, 1, 0), le_rfl, zero_le_one, by norm_num, le_rfl, (inv_pos.mpr k.min_pos).le⟩
  choose f hf hmax using exists_measurable_product_argmax_when_attained hσ hne
    (fun _ h x ↦ (k.density_bounds h x).1)
    (k.density_usc k.peak_cont (fun _ h ↦ k.peak_pos h))
  exact ⟨f, fun n ↦ ⟨hf n, hmax n⟩⟩

private theorem log_gain_eq (hc : 0 < c) (x : Fin n → ℝ) (z : ShapeTrial)
    (hp : ∀ i, 0 < shapeDensity K (x i) z) :
    ∑ i, log (shapeDensity K (x i) z / halfDensity L c (x i)) =
      log ((∏ i, shapeDensity K (x i) z) / ∏ i, halfDensity L c (x i)) := by
  rw [← Finset.prod_div_distrib]
  exact (Real.log_prod (fun i _ ↦ (div_pos (hp i) (mul_pos hc (exp_pos _))).ne')).symm

private theorem box_optimal (k : ShapeKernel K m) (hc : 0 < c)
    {x : Fin n → ℝ} {S : Set ShapeTrial} {z : ShapeTrial}
    (hv : ValidShape m z) (hb : 0 < z.2.2.1) (ht : 0 < z.2.2.2)
    (hmax : IsMaxOn (fun y ↦ ∏ i, shapeDensity K (x i) y) S z)
    (htruth : ∃ y ∈ S, ∀ i, shapeDensity K (x i) y = halfDensity L c (x i))
    (hbox : ∀ y, ValidShape m y → (∀ i, 0 < shapeDensity K (x i) y) →
      0 ≤ ∑ i, log (shapeDensity K (x i) y / halfDensity L c (x i)) → y ∈ S) :
    ShapeOptimal K L c m x z := by
  obtain ⟨y, hy, he⟩ := htruth
  have hd : 0 < ∏ i, halfDensity L c (x i) :=
    Finset.prod_pos fun _ _ ↦ mul_pos hc (exp_pos _)
  have hle : (∏ i, halfDensity L c (x i)) ≤ ∏ i, shapeDensity K (x i) z := by
    simp_rw [← he]
    exact hmax hy
  have hp (i : Fin n) : 0 < shapeDensity K (x i) z := by
    refine lt_of_le_of_ne (k.density_bounds hv _).1 fun e ↦ ?_
    exact (hd.trans_le hle).ne' (Finset.prod_eq_zero (Finset.mem_univ i) e.symm)
  refine ⟨hv, hb, ht, hp, ?_⟩
  intro w hw hq
  rw [log_gain_eq hc x z hp]
  by_cases hs : w ∈ S
  · rw [log_gain_eq hc x w hq]
    exact log_le_log (div_pos (Finset.prod_pos fun i _ ↦ hq i) hd)
      (div_le_div_of_nonneg_right (hmax hs) hd.le)
  exact (not_le.mp (fun h ↦ hs (hbox w hw hq h))).le.trans
    (log_nonneg ((one_le_div hd).mpr hle))

private theorem shape_attain (k : ShapeKernel K m) (hc : 0 < c)
    {f : ∀ j : ℕ, (Fin j → ℝ) → ShapeTrial} (hf : ShapeRule K m f)
    {x : Fin n → ℝ} {S : Set ShapeTrial} (hs : IsCompact S)
    (hd : ∀ z ∈ S, ValidShape m z)
    (htruth : ∃ y ∈ S, ∀ i, shapeDensity K (x i) y = halfDensity L c (x i))
    (hbox : ∀ y, ValidShape m y → (∀ i, 0 < shapeDensity K (x i) y) →
      0 ≤ ∑ i, log (shapeDensity K (x i) y / halfDensity L c (x i)) → y ∈ S) :
    f n x ∈ S ∧ IsMaxOn (fun z ↦ ∏ i, shapeDensity K (x i) z) S (f n x) := by
  obtain ⟨y, hy, he⟩ := htruth
  let p := fun z ↦ ∏ i, shapeDensity K (x i) z
  have hu := (k.density_usc k.peak_cont (fun _ h ↦ k.peak_pos h)).mono
    (show univ ×ˢ S ⊆ univ ×ˢ {z | ValidShape m z} from fun _ h ↦ ⟨h.1, hd _ h.2⟩)
  obtain ⟨a, _, ha⟩ := exists_measurable_product_argmax hs ⟨_, hy⟩
    (fun z hz t ↦ (k.density_bounds (hd z hz) t).1) hu n
  have hs' : S ⊆ {z | ValidShape m z} := fun z hz ↦ hd z hz
  have hgap (z) (hz : z ∈ {z | ValidShape m z} \ S) : ∃ w ∈ S, p z < p w := by
    refine ⟨y, hy, ?_⟩
    by_contra! h
    have ht : 0 < ∏ i, halfDensity L c (x i) := Finset.prod_pos fun _ _ ↦ mul_pos hc (exp_pos _)
    have hle : (∏ i, halfDensity L c (x i)) ≤ p z := by simp_rw [← he]; exact h
    have hp (i) : 0 < shapeDensity K (x i) z := by
      refine lt_of_le_of_ne (k.density_bounds hz.1 _).1 fun e ↦ ?_
      exact (ht.trans_le hle).ne' (Finset.prod_eq_zero (Finset.mem_univ i) e.symm)
    apply hz.2 (hbox z hz.1 hp ?_)
    rw [log_gain_eq hc x z hp]
    exact log_nonneg ((one_le_div ht).mpr hle)
  obtain ⟨hz, hmax⟩ := (isMaxOn_iff_of_exterior hs' hgap (a x)).mpr (ha x)
  exact (isMaxOn_iff_of_exterior hs' hgap (f n x)).mp
    ⟨((hf n).2 x).1, ((hf n).2 x).2 ⟨_, hz, hmax⟩⟩

theorem ShapeRule.physical_fit {s : IIDSample P (halfLaw L c)}
    {f : ∀ j : ℕ, (Fin j → ℝ) → ShapeTrial} (hf : ShapeRule K m f)
    (hl : ShapeLocalized s K v m) (k : ShapeKernel K m) (hc : 0 < c) (hv : m ≤ v)
    (he : ∀ x > 0, shapeDensity K x (0, 0, 1, v⁻¹) = halfDensity L c x) :
    Tendsto (fun n ↦ P {ω | ¬ ShapeOptimal K L c m
      (fun i : Fin n ↦ s.obs i ω) (f n (fun i ↦ s.obs i ω))}) atTop (𝓝 0) := by
  have hv' := k.min_pos.trans_le hv
  have ht : 0 < v⁻¹ / 2 := by positivity
  let S : Set ShapeTrial := Icc (-1) 1 ×ˢ Icc 0 1 ×ˢ Icc (1/2) 2 ×ˢ Icc (v⁻¹/2) m⁻¹
  let U : Set ShapeTrial := Ioo (-1) 1 ×ˢ Ioo (-1) 1 ×ˢ Ioo (1/2) 2 ×ˢ Ioi (v⁻¹/2)
  have hs : IsCompact S := isCompact_Icc.prod
    (isCompact_Icc.prod (isCompact_Icc.prod isCompact_Icc))
  have hu : IsOpen U := isOpen_Ioo.prod (isOpen_Ioo.prod (isOpen_Ioo.prod isOpen_Ioi))
  have hu₀ : (0, 0, 1, v⁻¹) ∈ U := by
    have : v⁻¹ / 2 < v⁻¹ := half_lt_self (inv_pos.mpr hv')
    norm_num [U, this]
  have hsub (z : ShapeTrial) (hz : ValidShape m z) (hu : z ∈ U) : z ∈ S :=
    ⟨⟨hu.1.1.le, hu.1.2.le⟩, ⟨hz.1, hu.2.1.2.le⟩,
      ⟨hu.2.2.1.1.le, hu.2.2.1.2.le⟩, le_of_lt hu.2.2.2, hz.2.2.2.2⟩
  have hs₀ := hsub _ ⟨le_rfl, zero_le_one, by norm_num, (inv_pos.mpr hv').le,
    inv_anti₀ k.min_pos hv⟩ hu₀
  have hb (z) (hz : z ∈ S) : 0 < z.2.2.1 := lt_of_lt_of_le (by norm_num) hz.2.2.1.1
  have hd (z) (hz : z ∈ S) : ValidShape m z :=
    ⟨hz.2.1.1, (hb z hz).le, add_pos_of_nonneg_of_pos hz.2.1.1 (hb z hz),
      ht.le.trans hz.2.2.2.1, hz.2.2.2.2⟩
  obtain ⟨γ, hγ, hloc⟩ := hl U hu hu₀
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hloc (fun _ ↦ bot_le) ?_
  intro j
  apply measure_mono_ae
  filter_upwards [sample_pos s] with ω hx hbad hgood
  let x := fun i : Fin j ↦ s.obs i ω
  have hbox (y) (hy : ValidShape m y) (hp : ∀ i, 0 < shapeDensity K (x i) y)
      (hg : 0 ≤ ∑ i, log (shapeDensity K (x i) y / halfDensity L c (x i))) : y ∈ S :=
    hsub y hy (hgood y hy hp ((mul_nonpos_of_nonpos_of_nonneg
      (neg_nonpos.mpr (Nat.cast_nonneg j)) hγ.le).trans hg))
  have htruth : ∃ y ∈ S, ∀ i, shapeDensity K (x i) y = halfDensity L c (x i) :=
    ⟨_, hs₀, fun i ↦ he _ (hx i)⟩
  obtain ⟨hz, hm⟩ := shape_attain k hc hf hs hd htruth hbox
  exact hbad (box_optimal k hc (hd _ hz) (hb _ hz) (ht.trans_le hz.2.2.2.1) hm htruth hbox)

end Asymptotics.ThinEdge
