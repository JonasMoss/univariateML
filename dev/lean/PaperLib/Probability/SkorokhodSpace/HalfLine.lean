module

public import Mathlib.MeasureTheory.Function.ConvergenceInDistribution
public import Mathlib.MeasureTheory.Integral.IntervalIntegral.Basic
public import Mathlib.Topology.Order.Cadlag

import Mathlib.MeasureTheory.Function.Floor

/-!
# The Skorokhod Space $D([0, \infty), E)$ and Weak-Convergence Transfer

Formalizes the Skorokhod space $D([0, \infty), E)$ (`ProbabilityTheory.SkorokhodSpace`) of càdlàg
paths $\mathbb{R}_{\ge 0} \to E$ on Mathlib's `IsCadlag` and `IsRightContinuous`, its Skorokhod
$J_1$ uniformity and Borel $\sigma$-algebra, $J_1$-continuity of the continuous-path embedding,
continuous linear pushforwards, and the unit-interval Bochner integral functional, and Portmanteau
weak-convergence transfer theorems from $C(\mathbb{R}_{\ge 0}, E)$ to $D([0, \infty), E)$.

## Main declarations

- **Càdlàg helpers**: `ProbabilityTheory.isCadlag_comp_continuous_strictMono`,
  `ProbabilityTheory.isCadlag_floor_mul`, `ProbabilityTheory.isCadlag_floor_rpow`,
  `ProbabilityTheory.isBounded_image_Iic_of_isCadlag`,
  `ProbabilityTheory.stronglyMeasurable_of_isRightContinuous`,
  `ProbabilityTheory.isCadlag_indicator_Ici_one`,
  `ProbabilityTheory.not_isCadlag_indicator_Ioi_one`.
- **Skorokhod space $D([0, \infty), E)$**: `ProbabilityTheory.SkorokhodSpace`,
  `ProbabilityTheory.SkorokhodSpace.const`, `ProbabilityTheory.SkorokhodSpace.ofContinuous`,
  `ProbabilityTheory.SkorokhodSpace.map`, `ProbabilityTheory.SkorokhodSpace.instNontrivial`,
  `ProbabilityTheory.SkorokhodSpace.exists_not_continuous_skorokhodSpace`.
- **Skorokhod $J_1$ uniformity**: `ProbabilityTheory.SkorokhodSpace.TimeChange`,
  `ProbabilityTheory.SkorokhodSpace.timeDistortion`, `ProbabilityTheory.SkorokhodSpace.distSupAt`,
  `ProbabilityTheory.SkorokhodSpace.skorokhodCostAt`,
  `ProbabilityTheory.SkorokhodSpace.skorokhodEntourage`,
  `ProbabilityTheory.SkorokhodSpace.instUniformSpace`,
  `ProbabilityTheory.SkorokhodSpace.uniformity_hasBasis`,
  `ProbabilityTheory.SkorokhodSpace.uniformity_hasBasis_nat`,
  `ProbabilityTheory.SkorokhodSpace.instIsCountablyGeneratedUniformity`,
  `ProbabilityTheory.SkorokhodSpace.instMeasurableSpace`,
  `ProbabilityTheory.SkorokhodSpace.instBorelSpace`,
  `ProbabilityTheory.SkorokhodSpace.nhds_hasBasis`, `ProbabilityTheory.SkorokhodSpace.mem_nhds_iff`,
  `ProbabilityTheory.SkorokhodSpace.isOpen_iff`,
  `ProbabilityTheory.SkorokhodSpace.tendsto_iff_forall_skorokhodCostAt`,
  `ProbabilityTheory.SkorokhodSpace.tendsto_of_uniformOn_Iic`,
  `ProbabilityTheory.SkorokhodSpace.continuous_ofContinuous`.
- **Continuous functionals**: `ProbabilityTheory.SkorokhodSpace.continuous_map_of_lipschitzWith`,
  `ProbabilityTheory.SkorokhodSpace.mapCLM`, `ProbabilityTheory.SkorokhodSpace.continuous_mapCLM`,
  `MeasureTheory.TendstoInDistribution.skorokhodMapCLM`,
  `ProbabilityTheory.SkorokhodSpace.exists_finset_delta_dist_le`,
  `ProbabilityTheory.SkorokhodSpace.integrableOn_Ioc_of_skorokhod`,
  `ProbabilityTheory.SkorokhodSpace.intervalIntegrable`,
  `ProbabilityTheory.SkorokhodSpace.integralUnitInterval`,
  `ProbabilityTheory.SkorokhodSpace.integralUnitInterval_eq_setIntegral`,
  `ProbabilityTheory.SkorokhodSpace.integralUnitInterval_const`,
  `ProbabilityTheory.SkorokhodSpace.continuous_integralUnitInterval`,
  `MeasureTheory.TendstoInDistribution.integralUnitInterval`.
- **Weak-convergence transfer**:
  `ProbabilityTheory.tendstoInDistribution_skorokhod_of_cutoff_approx`,
  `ProbabilityTheory.tendstoInDistribution_skorokhod_of_continuous_approx`.
-/

@[expose] public section

open Filter Set MeasureTheory TopologicalSpace
open scoped NNReal ENNReal Topology Uniformity

namespace ProbabilityTheory

/-! ### Càdlàg path helpers on $\mathbb{R}_{\ge 0}$ -/

section CadlagHelpers

variable {E : Type*} [TopologicalSpace E]

private lemma nhdsLT_zero_nnreal : (𝓝[<] (0 : ℝ≥0)) = ⊥ := by
  rw [show Iio (0 : ℝ≥0) = ∅ by ext x; simp, nhdsWithin_empty]

/-- Pre-composing a càdlàg path on $\mathbb{R}_{\ge 0}$ with a continuous strictly increasing map
$\varphi : \mathbb{R}_{\ge 0} \to \mathbb{R}_{\ge 0}$ preserves the càdlàg property. -/
lemma isCadlag_comp_continuous_strictMono {f : ℝ≥0 → E} (hf : IsCadlag f)
    {φ : ℝ≥0 → ℝ≥0} (hφ_cont : Continuous φ) (hφ_mono : StrictMono φ) :
    IsCadlag (f ∘ φ) where
  isRightContinuous t := (hf.isRightContinuous (φ t)).comp
    hφ_cont.continuousAt.continuousWithinAt fun _ hs ↦ hφ_mono hs
  tendsto_nhdsLT t := by
    rcases eq_or_lt_of_le (zero_le : (0 : ℝ≥0) ≤ t) with rfl | _
    · exact ⟨f (φ 0), by rw [nhdsLT_zero_nnreal]; exact tendsto_bot⟩
    · obtain ⟨l, hl⟩ := hf.tendsto_nhdsLT (φ t)
      exact ⟨l, hl.comp (tendsto_nhdsWithin_of_tendsto_nhds_of_eventually_within _
        hφ_cont.continuousAt.continuousWithinAt (by
          filter_upwards [self_mem_nhdsWithin] with s hs; exact hφ_mono hs))⟩

private lemma isCadlag_nat_floor (x : ℕ → E) :
    IsCadlag (fun t : ℝ≥0 ↦ x ⌊(t : ℝ)⌋₊) where
  isRightContinuous t := by
    refine tendsto_const_nhds.congr' ?_
    filter_upwards [Ioo_mem_nhdsGT (by exact_mod_cast Nat.lt_floor_add_one (t : ℝ))] with s hs
    exact congrArg x ((Nat.floor_eq_iff (NNReal.coe_nonneg s)).mpr
      ⟨(Nat.floor_le (NNReal.coe_nonneg t)).trans (NNReal.coe_le_coe.mpr hs.1.le),
        by exact_mod_cast hs.2⟩).symm
  tendsto_nhdsLT t := by
    rcases eq_or_lt_of_le (zero_le : (0 : ℝ≥0) ≤ t) with rfl | ht
    · exact ⟨x 0, by rw [nhdsLT_zero_nnreal]; exact tendsto_bot⟩
    · rcases eq_or_lt_of_le (by exact_mod_cast Nat.floor_le (NNReal.coe_nonneg t) :
          (⌊(t : ℝ)⌋₊ : ℝ≥0) ≤ t) with h_eq | h_lt
      · have hpos : 0 < ⌊(t : ℝ)⌋₊ := by
          by_contra! h0; rw [Nat.le_zero.mp h0, Nat.cast_zero] at h_eq; exact ht.ne h_eq
        let m : ℕ := ⌊(t : ℝ)⌋₊ - 1
        have hm : (m : ℝ≥0) + 1 = t := by
          simpa using (by exact_mod_cast Nat.sub_add_cancel hpos :
            ((m + 1 : ℕ) : ℝ≥0) = (⌊(t : ℝ)⌋₊ : ℝ≥0)).trans h_eq
        refine ⟨x m, tendsto_const_nhds.congr' ?_⟩
        filter_upwards [Ioo_mem_nhdsLT (by rw [← hm]; exact lt_add_one (m : ℝ≥0))] with s hs
        exact congrArg x ((Nat.floor_eq_iff (NNReal.coe_nonneg s)).mpr
          ⟨by exact_mod_cast hs.1.le,
            by exact_mod_cast (by simpa [hm] using hs.2 : s < m + 1)⟩).symm
      · refine ⟨x ⌊(t : ℝ)⌋₊, tendsto_const_nhds.congr' ?_⟩
        filter_upwards [Ioo_mem_nhdsLT h_lt] with s hs
        exact congrArg x ((Nat.floor_eq_iff (NNReal.coe_nonneg s)).mpr
          ⟨by exact_mod_cast hs.1.le,
            (NNReal.coe_lt_coe.mpr hs.2).trans (Nat.lt_floor_add_one (t : ℝ))⟩).symm

/-- For any sequence $x : \mathbb{N} \to E$ and $c \ge 0$, the step path
$t \mapsto x_{\lfloor c t \rfloor}$ is càdlàg on $\mathbb{R}_{\ge 0}$. -/
lemma isCadlag_floor_mul (x : ℕ → E) {c : ℝ} (hc : 0 ≤ c) :
    IsCadlag (fun t : ℝ≥0 ↦ x ⌊c * (t : ℝ)⌋₊) := by
  rcases eq_or_lt_of_le hc with rfl | hc_pos
  · simp
  · let c₀ : ℝ≥0 := ⟨c, hc⟩
    have hc₀ : 0 < c₀ := hc_pos
    change IsCadlag ((fun s : ℝ≥0 ↦ x ⌊(s : ℝ)⌋₊) ∘ (fun t : ℝ≥0 ↦ c₀ * t))
    exact isCadlag_comp_continuous_strictMono (isCadlag_nat_floor x)
      (continuous_const.mul continuous_id) (fun _ _ hst ↦ mul_lt_mul_of_pos_left hst hc₀)

/-- For any sequence $x : \mathbb{N} \to E$ and $n \ge 1$, the exponential-time step path
$t \mapsto x_{\lfloor n^t \rfloor}$ is càdlàg on $\mathbb{R}_{\ge 0}$. -/
lemma isCadlag_floor_rpow (x : ℕ → E) {n : ℕ} (hn : 1 ≤ n) :
    IsCadlag (fun t : ℝ≥0 ↦ x ⌊(n : ℝ) ^ (t : ℝ)⌋₊) := by
  rcases eq_or_lt_of_le hn with rfl | hn_gt
  · simp
  · have hn1 : (1 : ℝ) < (n : ℝ) := by exact_mod_cast hn_gt
    let φ : ℝ≥0 → ℝ≥0 := fun t ↦ Real.toNNReal ((n : ℝ) ^ (t : ℝ))
    have hcomp : (fun t : ℝ≥0 ↦ x ⌊(n : ℝ) ^ (t : ℝ)⌋₊) =
        (fun s : ℝ≥0 ↦ x ⌊(s : ℝ)⌋₊) ∘ φ := by
      ext t; change x ⌊(n : ℝ) ^ (t : ℝ)⌋₊ = x ⌊((φ t : ℝ≥0) : ℝ)⌋₊
      rw [Real.coe_toNNReal _ (by positivity)]
    rw [hcomp]
    refine isCadlag_comp_continuous_strictMono (isCadlag_nat_floor x)
      (continuous_real_toNNReal.comp (Continuous.rpow continuous_const NNReal.continuous_coe
        fun _ ↦ Or.inl (by positivity))) fun s t hst ↦ ?_
    have hpos : 0 < (n : ℝ) ^ (s : ℝ) := Real.rpow_pos_of_pos (by positivity) _
    have hlt := Real.rpow_lt_rpow_of_exponent_lt hn1 (NNReal.coe_lt_coe.mpr hst)
    exact (Real.toNNReal_lt_toNNReal_iff (hpos.trans hlt)).mpr hlt

/-- Every càdlàg function from $\mathbb{R}_{\ge 0}$ into a pseudometric space has bounded image on
$[0, T]$ for every $T \in \mathbb{R}_{\ge 0}$. -/
lemma isBounded_image_Iic_of_isCadlag {F : Type*} [PseudoMetricSpace F]
    {f : ℝ≥0 → F} (hf : IsCadlag f) (T : ℝ≥0) :
    Bornology.IsBounded (f '' Set.Iic T) := by
  have hIic : Set.Iic T = Set.Icc 0 T := by ext x; simp
  rw [hIic]; exact isBounded_image_of_isCadlag_of_isCompact hf isCompact_Icc

private noncomputable def approxRightIndex (m : ℕ) (t : ℝ≥0) : ℝ≥0 :=
  ((⌊(t : ℝ) * (2 : ℝ) ^ m⌋₊ : ℝ≥0) + 1) / (2 : ℝ≥0) ^ m

private lemma tendsto_approxRightIndex (t : ℝ≥0) :
    Tendsto (fun m : ℕ ↦ approxRightIndex m t) atTop (𝓝[>] t) := by
  have hlt : ∀ m, t < approxRightIndex m t := fun m ↦ by
    rw [← NNReal.coe_lt_coe, approxRightIndex]; push_cast
    rw [lt_div_iff₀ (by positivity)]; exact Nat.lt_floor_add_one ((t : ℝ) * (2 : ℝ) ^ m)
  refine tendsto_nhdsWithin_of_tendsto_nhds_of_eventually_within _ ?_ (Eventually.of_forall hlt)
  rw [← NNReal.tendsto_coe]
  refine tendsto_iff_dist_tendsto_zero.mpr <|
    squeeze_zero (g := fun m : ℕ ↦ (1 / 2 : ℝ) ^ m) (fun _ ↦ dist_nonneg) (fun m ↦ ?_)
      (tendsto_pow_atTop_nhds_zero_of_lt_one (by positivity) (by norm_num))
  have h1 : (t : ℝ) ≤ (approxRightIndex m t : ℝ) := NNReal.coe_le_coe.mpr (hlt m).le
  have h2 : (approxRightIndex m t : ℝ) ≤ (t : ℝ) + (1 / 2 : ℝ) ^ m := by
    simp only [approxRightIndex, NNReal.coe_div, NNReal.coe_add, NNReal.coe_natCast,
      NNReal.coe_one, NNReal.coe_pow, NNReal.coe_ofNat, one_div, inv_pow]
    rw [add_div, one_div]; gcongr; rw [div_le_iff₀ (by positivity)]
    exact Nat.floor_le (by positivity)
  rw [Real.dist_eq, abs_of_nonneg (sub_nonneg.mpr h1)]; linarith

/-- Every right-continuous function from $\mathbb{R}_{\ge 0}$ into a pseudometrizable topological
space is strongly measurable. -/
lemma stronglyMeasurable_of_isRightContinuous [PseudoMetrizableSpace E]
    {f : ℝ≥0 → E} (hf : IsRightContinuous f) :
    StronglyMeasurable f :=
  stronglyMeasurable_of_tendsto atTop (f := fun m t ↦ f (approxRightIndex m t))
    (fun m ↦ StronglyMeasurable.of_discrete.comp_measurable
      (f := fun k : ℕ ↦ f (((k : ℝ≥0) + 1) / (2 : ℝ≥0) ^ m))
      (Nat.measurable_floor.comp (by fun_prop)))
    (tendsto_pi_nhds.mpr fun t ↦ (hf t).tendsto.comp (tendsto_approxRightIndex t))

/-- Positive non-vacuity witness: the step indicator $\mathbf{1}_{[1, \infty)}$ is càdlàg. -/
theorem isCadlag_indicator_Ici_one :
    IsCadlag (fun t : ℝ≥0 ↦ if (1 : ℝ≥0) ≤ t then (1 : ℝ) else 0) := by
  have heq : (fun t : ℝ≥0 ↦ if (1 : ℝ≥0) ≤ t then (1 : ℝ) else 0) =
      fun t : ℝ≥0 ↦ (fun k : ℕ ↦ if 1 ≤ k then (1 : ℝ) else 0) ⌊(1 : ℝ) * (t : ℝ)⌋₊ := by
    ext t; simp [Nat.one_le_floor_iff]
  rw [heq]; exact isCadlag_floor_mul (fun k : ℕ ↦ if 1 ≤ k then (1 : ℝ) else 0) zero_le_one

/-- Negative witness: $\mathbf{1}_{(1, \infty)}$ fails right-continuity at $t = 1$. -/
theorem not_isCadlag_indicator_Ioi_one :
    ¬ IsCadlag (fun t : ℝ≥0 ↦ if (1 : ℝ≥0) < t then (1 : ℝ) else 0) := by
  intro h
  let seq : ℕ → ℝ≥0 := fun n ↦ 1 + 1 / ((n : ℝ≥0) + 1)
  have hgt : ∀ n, (1 : ℝ≥0) < seq n := fun n ↦ lt_add_of_pos_right 1 (by positivity)
  have hseq : Tendsto seq atTop (𝓝[>] (1 : ℝ≥0)) :=
    tendsto_nhdsWithin_of_tendsto_nhds_of_eventually_within _ (by
      rw [← NNReal.tendsto_coe]
      simpa [seq] using tendsto_const_nhds.add (tendsto_one_div_add_atTop_nhds_zero_nat (𝕜 := ℝ)))
      (Eventually.of_forall hgt)
  have hlim := (h.isRightContinuous 1).tendsto.comp hseq
  have h1 : (fun n ↦ if (1 : ℝ≥0) < seq n then (1 : ℝ) else 0) = fun _ ↦ 1 :=
    funext fun n ↦ by simp [hgt n]
  simp only [Function.comp_def, h1, lt_irrefl, ↓reduceIte] at hlim
  exact zero_ne_one (tendsto_nhds_unique hlim tendsto_const_nhds)

end CadlagHelpers

/-! ### The Skorokhod Space $D([0, \infty), E)$ -/

/-- The Skorokhod space $D([0, \infty), E)$ of càdlàg functions $\mathbb{R}_{\ge 0} \to E$. -/
structure SkorokhodSpace (E : Type*) [TopologicalSpace E] where
  /-- The underlying càdlàg function $\mathbb{R}_{\ge 0} \to E$. -/
  toFun : ℝ≥0 → E
  /-- Proof that the path is càdlàg. -/
  isCadlag' : IsCadlag toFun

namespace SkorokhodSpace

section BasicAPI

variable {E F G : Type*} [TopologicalSpace E] [TopologicalSpace F] [TopologicalSpace G]

/-- Coercion of `SkorokhodSpace E` to functions $\mathbb{R}_{\ge 0} \to E$. -/
instance instFunLike : FunLike (SkorokhodSpace E) ℝ≥0 E where
  coe := toFun
  coe_injective f g h := by cases f; cases g; congr

@[simp] lemma toFun_eq_coe (f : SkorokhodSpace E) : f.toFun = f := rfl
@[simp] lemma coe_mk (f : ℝ≥0 → E) (hf : IsCadlag f) : ⇑(⟨f, hf⟩ : SkorokhodSpace E) = f := rfl
@[ext] lemma ext {f g : SkorokhodSpace E} (h : ∀ t : ℝ≥0, f t = g t) : f = g :=
  DFunLike.ext f g h
lemma isCadlag (f : SkorokhodSpace E) : IsCadlag f := f.isCadlag'
lemma isRightContinuous (f : SkorokhodSpace E) : IsRightContinuous f :=
  f.isCadlag.isRightContinuous

/-- Constant càdlàg path equal to `c` everywhere on $\mathbb{R}_{\ge 0}$. -/
def const (c : E) : SkorokhodSpace E := ⟨fun _ ↦ c, IsCadlag.const⟩
@[simp, grind =] lemma const_apply (c : E) (t : ℝ≥0) : const c t = c := rfl

/-- `SkorokhodSpace E` is inhabited by the constant path at `default` whenever `E` is inhabited. -/
instance instInhabited [Inhabited E] : Inhabited (SkorokhodSpace E) := ⟨const default⟩

/-- `SkorokhodSpace E` is nontrivial whenever `E` is nontrivial (via constant paths). -/
instance instNontrivial [Nontrivial E] : Nontrivial (SkorokhodSpace E) := by
  obtain ⟨x, y, hxy⟩ := exists_pair_ne E
  exact ⟨⟨const x, const y, fun h ↦ hxy (DFunLike.congr_fun h 0)⟩⟩

/-- Canonical inclusion of continuous paths $C(\mathbb{R}_{\ge 0}, E)$ into
`SkorokhodSpace E`. -/
def ofContinuous (f : C(ℝ≥0, E)) : SkorokhodSpace E := ⟨f, f.continuous.isCadlag⟩
@[simp, grind =] lemma ofContinuous_apply (f : C(ℝ≥0, E)) (t : ℝ≥0) :
    ofContinuous f t = f t := rfl
lemma coe_ofContinuous (f : C(ℝ≥0, E)) : ⇑(ofContinuous f) = ⇑f := rfl

/-- Non-surjectivity witness: `SkorokhodSpace ℝ` strictly contains
$C(\mathbb{R}_{\ge 0}, \mathbb{R})$ via $\mathbf{1}_{[1, \infty)}$. -/
theorem exists_not_continuous_skorokhodSpace : ∃ x : SkorokhodSpace ℝ, ¬ Continuous x := by
  refine ⟨⟨fun t ↦ if (1 : ℝ≥0) ≤ t then (1 : ℝ) else 0, isCadlag_indicator_Ici_one⟩, fun hc ↦ ?_⟩
  let seq : ℕ → ℝ≥0 := fun n ↦ Real.toNNReal (1 - 1 / ((n : ℝ) + 2))
  have hlt : ∀ n, seq n < 1 := fun n ↦ by
    rw [show seq n = Real.toNNReal (1 - 1 / ((n : ℝ) + 2)) from rfl,
      ← Real.toNNReal_one, Real.toNNReal_lt_toNNReal_iff zero_lt_one]
    linarith [show (0 : ℝ) < 1 / ((n : ℝ) + 2) by positivity]
  have h0 : Tendsto (fun n : ℕ ↦ 1 / ((n : ℝ) + 2)) atTop (𝓝 0) := by
    have heq : (fun n : ℕ ↦ 1 / ((n : ℝ) + 2)) =
        (fun m : ℕ ↦ 1 / ((m : ℝ) + 1)) ∘ (fun n : ℕ ↦ n + 1) := by ext n; simp; ring
    rw [heq]
    exact (tendsto_one_div_add_atTop_nhds_zero_nat (𝕜 := ℝ)).comp (tendsto_add_atTop_nat 1)
  have hseq : Tendsto seq atTop (𝓝 (1 : ℝ≥0)) := by
    simpa [seq, Function.comp_def] using continuous_real_toNNReal.continuousAt.tendsto.comp
      (show Tendsto (fun n : ℕ ↦ 1 - 1 / ((n : ℝ) + 2)) atTop (𝓝 1) by
        simpa using tendsto_const_nhds.sub h0)
  have hlim := (hc.continuousAt (x := 1)).tendsto.comp hseq
  have hval : (fun n ↦ if (1 : ℝ≥0) ≤ seq n then (1 : ℝ) else 0) = fun _ ↦ 0 :=
    funext fun n ↦ by simp [not_le.mpr (hlt n)]
  simp only [coe_mk, Function.comp_def, hval, le_refl, ↓reduceIte] at hlim
  exact one_ne_zero (tendsto_nhds_unique hlim tendsto_const_nhds)

/-- Pushforward of a càdlàg path along a continuous map $g : E \to F$. -/
def map (g : E → F) (hg : Continuous g) (f : SkorokhodSpace E) : SkorokhodSpace F :=
  ⟨g ∘ f, f.isCadlag.continuous_comp hg⟩
@[simp, grind =] lemma map_apply (g : E → F) (hg : Continuous g) (f : SkorokhodSpace E)
    (t : ℝ≥0) : f.map g hg t = g (f t) := rfl
@[simp] lemma map_id (f : SkorokhodSpace E) : f.map id continuous_id = f := rfl
lemma map_comp (h : F → G) (hh : Continuous h) (g : E → F) (hg : Continuous g)
    (f : SkorokhodSpace E) : (f.map g hg).map h hh = f.map (h ∘ g) (hh.comp hg) := rfl

/-- Pointwise zero element of `SkorokhodSpace E`. -/
instance instZero [Zero E] : Zero (SkorokhodSpace E) := ⟨const 0⟩
@[simp, grind =] lemma zero_apply [Zero E] (t : ℝ≥0) : (0 : SkorokhodSpace E) t = 0 := rfl

/-- Pointwise addition on `SkorokhodSpace E` when addition on `E` is continuous. -/
instance instAdd [Add E] [ContinuousAdd E] : Add (SkorokhodSpace E) :=
  ⟨fun f g ↦ ⟨fun t ↦ f t + g t, f.isCadlag.add g.isCadlag⟩⟩
@[simp, grind =] lemma add_apply [Add E] [ContinuousAdd E] (f g : SkorokhodSpace E) (t : ℝ≥0) :
    (f + g) t = f t + g t := rfl

/-- Pointwise negation on `SkorokhodSpace E` when negation on `E` is continuous. -/
instance instNeg [Neg E] [ContinuousNeg E] : Neg (SkorokhodSpace E) :=
  ⟨fun f ↦ ⟨fun t ↦ -f t, f.isCadlag.continuous_comp continuous_neg⟩⟩
@[simp, grind =] lemma neg_apply [Neg E] [ContinuousNeg E] (f : SkorokhodSpace E) (t : ℝ≥0) :
    (-f) t = -f t := rfl

/-- Pointwise subtraction on `SkorokhodSpace E` when subtraction on `E` is continuous. -/
instance instSub [Sub E] [ContinuousSub E] : Sub (SkorokhodSpace E) :=
  ⟨fun f g ↦ ⟨fun t ↦ f t - g t, f.isCadlag.sub g.isCadlag⟩⟩
@[simp, grind =] lemma sub_apply [Sub E] [ContinuousSub E] (f g : SkorokhodSpace E) (t : ℝ≥0) :
    (f - g) t = f t - g t := rfl

/-- Pointwise scalar multiplication on `SkorokhodSpace E` for a continuous scalar action. -/
instance instSMul {R : Type*} [SMul R E] [ContinuousConstSMul R E] :
    SMul R (SkorokhodSpace E) :=
  ⟨fun c f ↦ ⟨fun t ↦ c • f t, f.isCadlag.const_smul c⟩⟩
@[simp, grind =] lemma smul_apply {R : Type*} [SMul R E] [ContinuousConstSMul R E]
    (c : R) (f : SkorokhodSpace E) (t : ℝ≥0) : (c • f) t = c • f t := rfl

/-- Pointwise additive commutative monoid structure on `SkorokhodSpace E`. -/
instance instAddCommMonoid [AddCommMonoid E] [ContinuousAdd E] :
    AddCommMonoid (SkorokhodSpace E) :=
  DFunLike.coe_injective.addCommMonoid _ rfl (fun _ _ ↦ rfl) (fun _ _ ↦ rfl)

/-- Pointwise additive commutative group structure on `SkorokhodSpace E`. -/
instance instAddCommGroup [AddCommGroup E] [IsTopologicalAddGroup E] :
    AddCommGroup (SkorokhodSpace E) :=
  DFunLike.coe_injective.addCommGroup _ rfl (fun _ _ ↦ rfl) (fun _ ↦ rfl)
    (fun _ _ ↦ rfl) (fun _ _ ↦ rfl) (fun _ _ ↦ rfl)

/-- Pointwise `R`-module structure on `SkorokhodSpace E`. -/
instance instModule {R : Type*} [Semiring R] [AddCommMonoid E]
    [ContinuousAdd E] [Module R E] [ContinuousConstSMul R E] :
    Module R (SkorokhodSpace E) :=
  DFunLike.coe_injective.module R ⟨⟨_, rfl⟩, fun _ _ ↦ rfl⟩ (fun _ _ ↦ rfl)

end BasicAPI

/-! ### Time Changes and the Skorokhod $J_1$ Uniformity -/

/-- The group of time changes on $[0, \infty)$: order-preserving bijections
$\gamma : \mathbb{R}_{\ge 0} \simeq_o \mathbb{R}_{\ge 0}$. -/
abbrev TimeChange : Type := ℝ≥0 ≃o ℝ≥0

section Uniformity

variable {E F : Type*} [PseudoMetricSpace E] [PseudoMetricSpace F]

/-- Every path in `SkorokhodSpace E` has bounded image on $[0, T]$. -/
lemma isBounded_image_Iic (x : SkorokhodSpace E) (T : ℝ≥0) :
    Bornology.IsBounded (x '' Set.Iic T) :=
  isBounded_image_Iic_of_isCadlag x.isCadlag T

/-- The supremum time distortion $\sup_{t \in [0, T]} |\gamma(t) - t|$ on $[0, T]$. -/
noncomputable def timeDistortion (γ : TimeChange) (T : ℝ≥0) : ℝ :=
  ⨆ t : Iic T, |(γ t.1 : ℝ) - (t.1 : ℝ)|
lemma timeDistortion_def (γ : TimeChange) (T : ℝ≥0) :
    timeDistortion γ T = ⨆ t : Iic T, |(γ t.1 : ℝ) - (t.1 : ℝ)| := rfl

/-- The supremum distance $\sup_{t \in [0, T]} \mathrm{dist}(x(\gamma(t)), y(t))$ on $[0, T]$. -/
noncomputable def distSupAt (x y : SkorokhodSpace E) (γ : TimeChange) (T : ℝ≥0) : ℝ :=
  ⨆ t : Iic T, dist (x (γ t.1)) (y t.1)
lemma distSupAt_def (x y : SkorokhodSpace E) (γ : TimeChange) (T : ℝ≥0) :
    distSupAt x y γ T = ⨆ t : Iic T, dist (x (γ t.1)) (y t.1) := rfl

/-- The Skorokhod $J_1$ cost of a time change $\gamma$ between `x` and `y` on $[0, T]$. -/
noncomputable def skorokhodCostAt (x y : SkorokhodSpace E) (T : ℝ≥0) (γ : TimeChange) : ℝ :=
  max (timeDistortion γ T) (distSupAt x y γ T)
lemma skorokhodCostAt_def (x y : SkorokhodSpace E) (T : ℝ≥0) (γ : TimeChange) :
    skorokhodCostAt x y T γ = max (timeDistortion γ T) (distSupAt x y γ T) := rfl

/-- Basic entourage of the Skorokhod $J_1$ uniformity on $D([0, \infty), E)$. -/
def skorokhodEntourage (T : ℝ≥0) (ε : ℝ) : Set (SkorokhodSpace E × SkorokhodSpace E) :=
  {p | ∃ γ : TimeChange, skorokhodCostAt p.1 p.2 T γ < ε}
lemma skorokhodEntourage_def (T : ℝ≥0) (ε : ℝ) :
    skorokhodEntourage (E := E) T ε = {p | ∃ γ : TimeChange, skorokhodCostAt p.1 p.2 T γ < ε} :=
  rfl
@[simp, grind =] lemma mem_skorokhodEntourage_iff {T : ℝ≥0} {ε : ℝ}
    {p : SkorokhodSpace E × SkorokhodSpace E} :
    p ∈ skorokhodEntourage T ε ↔ ∃ γ : TimeChange, skorokhodCostAt p.1 p.2 T γ < ε := Iff.rfl

private instance instNonemptyIic (T : ℝ≥0) : Nonempty (Iic T) := ⟨⟨0, (zero_le : (0 : ℝ≥0) ≤ T)⟩⟩
private instance instCompactSpaceIic (T : ℝ≥0) : CompactSpace (Iic T) := by
  refine isCompact_iff_compactSpace.mp ?_
  have hIic : Iic T = Icc 0 T := by ext x; simp
  rw [hIic]; exact isCompact_Icc

lemma abs_coe_sub_le_timeDistortion (γ : TimeChange) {T t : ℝ≥0} (ht : t ∈ Iic T) :
    |(γ t : ℝ) - (t : ℝ)| ≤ timeDistortion γ T := by
  refine le_ciSup (f := fun s : Iic T ↦ |(γ s.1 : ℝ) - (s.1 : ℝ)|) ⟨(γ T : ℝ) + (T : ℝ), ?_⟩
    ⟨t, ht⟩
  rintro _ ⟨s, rfl⟩
  have h1 : (γ s.1 : ℝ) ≤ (γ T : ℝ) := NNReal.coe_le_coe.mpr (γ.monotone s.2)
  have h2 : (s.1 : ℝ) ≤ (T : ℝ) := NNReal.coe_le_coe.mpr s.2
  exact (abs_sub _ _).trans (by
    linarith [abs_of_nonneg (NNReal.coe_nonneg (γ s.1)), abs_of_nonneg (NNReal.coe_nonneg s.1)])

/-- The time distortion `timeDistortion γ T` is non-negative. -/
lemma timeDistortion_nonneg (γ : TimeChange) (T : ℝ≥0) : 0 ≤ timeDistortion γ T :=
  (abs_nonneg _).trans (abs_coe_sub_le_timeDistortion γ (zero_le : (0 : ℝ≥0) ≤ T))
lemma timeDistortion_le {γ : TimeChange} {T : ℝ≥0} {c : ℝ}
    (h : ∀ t ≤ T, |(γ t : ℝ) - (t : ℝ)| ≤ c) : timeDistortion γ T ≤ c := ciSup_le fun t ↦ h t.1 t.2
@[simp] lemma timeDistortion_refl (T : ℝ≥0) : timeDistortion (OrderIso.refl ℝ≥0) T = 0 := by
  simp [timeDistortion]

lemma dist_le_distSupAt (x y : SkorokhodSpace E) (γ : TimeChange) {T t : ℝ≥0}
    (ht : t ∈ Iic T) : dist (x (γ t)) (y t) ≤ distSupAt x y γ T := by
  obtain ⟨Rx, hRx⟩ := (Metric.isBounded_iff_subset_closedBall (x 0)).mp
    (isBounded_image_Iic_of_isCadlag x.isCadlag (γ T))
  obtain ⟨Ry, hRy⟩ := (Metric.isBounded_iff_subset_closedBall (y 0)).mp
    (isBounded_image_Iic_of_isCadlag y.isCadlag T)
  refine le_ciSup (f := fun s : Iic T ↦ dist (x (γ s.1)) (y s.1))
    ⟨Rx + dist (x 0) (y 0) + Ry, ?_⟩ ⟨t, ht⟩
  rintro _ ⟨s, rfl⟩
  calc dist (x (γ s.1)) (y s.1)
    _ ≤ dist (x (γ s.1)) (x 0) + dist (x 0) (y 0) + dist (y 0) (y s.1) := dist_triangle4 _ _ _ _
    _ ≤ Rx + dist (x 0) (y 0) + Ry := by
      gcongr
      · exact Metric.mem_closedBall.mp (hRx ⟨γ s.1, γ.monotone s.2, rfl⟩)
      · rw [dist_comm]; exact Metric.mem_closedBall.mp (hRy ⟨s.1, s.2, rfl⟩)

/-- The horizon-$T$ spatial supremum discrepancy `distSupAt x y γ T` is non-negative. -/
lemma distSupAt_nonneg (x y : SkorokhodSpace E) (γ : TimeChange) (T : ℝ≥0) :
    0 ≤ distSupAt x y γ T :=
  dist_nonneg.trans (dist_le_distSupAt x y γ (zero_le : (0 : ℝ≥0) ≤ T))
lemma distSupAt_le {x y : SkorokhodSpace E} {γ : TimeChange} {T : ℝ≥0} {c : ℝ}
    (h : ∀ t ≤ T, dist (x (γ t)) (y t) ≤ c) : distSupAt x y γ T ≤ c := ciSup_le fun t ↦ h t.1 t.2
@[simp] lemma distSupAt_self_refl (x : SkorokhodSpace E) (T : ℝ≥0) :
    distSupAt x x (OrderIso.refl ℝ≥0) T = 0 := by simp [distSupAt]

lemma timeDistortion_le_skorokhodCostAt (x y : SkorokhodSpace E) (T : ℝ≥0) (γ : TimeChange) :
    timeDistortion γ T ≤ skorokhodCostAt x y T γ := le_max_left _ _
lemma distSupAt_le_skorokhodCostAt (x y : SkorokhodSpace E) (T : ℝ≥0) (γ : TimeChange) :
    distSupAt x y γ T ≤ skorokhodCostAt x y T γ := le_max_right _ _
/-- The Skorokhod $J_1$ cost `skorokhodCostAt x y T γ` is non-negative. -/
lemma skorokhodCostAt_nonneg (x y : SkorokhodSpace E) (T : ℝ≥0) (γ : TimeChange) :
    0 ≤ skorokhodCostAt x y T γ :=
  (timeDistortion_nonneg γ T).trans (timeDistortion_le_skorokhodCostAt x y T γ)
@[simp] lemma skorokhodCostAt_self_refl (x : SkorokhodSpace E) (T : ℝ≥0) :
    skorokhodCostAt x x T (OrderIso.refl ℝ≥0) = 0 := by simp [skorokhodCostAt]
lemma skorokhodCostAt_lt_iff {x y : SkorokhodSpace E} {T : ℝ≥0} {γ : TimeChange} {ε : ℝ} :
    skorokhodCostAt x y T γ < ε ↔ timeDistortion γ T < ε ∧ distSupAt x y γ T < ε := max_lt_iff
lemma skorokhodCostAt_le_iff {x y : SkorokhodSpace E} {T : ℝ≥0} {γ : TimeChange} {c : ℝ} :
    skorokhodCostAt x y T γ ≤ c ↔ timeDistortion γ T ≤ c ∧ distSupAt x y γ T ≤ c := max_le_iff
/-- Monotonicity of `skorokhodCostAt` in the time horizon $T$. -/
lemma skorokhodCostAt_mono {T₁ T₂ : ℝ≥0} (hT : T₁ ≤ T₂) (x y : SkorokhodSpace E)
    (γ : TimeChange) : skorokhodCostAt x y T₁ γ ≤ skorokhodCostAt x y T₂ γ :=
  max_le_max (ciSup_le fun t ↦ abs_coe_sub_le_timeDistortion γ (t.2.trans hT))
    (ciSup_le fun t ↦ dist_le_distSupAt x y γ (t.2.trans hT))

/-- Filter basis for the Skorokhod $J_1$ uniformity generated by `skorokhodEntourage T ε`. -/
lemma hasBasis_skorokhodUniformity :
    (⨅ (q : ℝ≥0 × ℝ) (_ : 0 < q.2), 𝓟 (skorokhodEntourage (E := E) q.1 q.2)).HasBasis
      (fun q : ℝ≥0 × ℝ ↦ 0 < q.2) (fun q ↦ skorokhodEntourage q.1 q.2) :=
  Filter.hasBasis_biInf_principal'
    (fun q₁ hq₁ q₂ hq₂ ↦ ⟨(max q₁.1 q₂.1, min q₁.2 q₂.2), lt_min hq₁ hq₂,
      fun ⟨x, y⟩ ⟨γ, hγ⟩ ↦ ⟨γ, (skorokhodCostAt_mono (le_max_left _ _) x y γ).trans_lt
        (hγ.trans_le (min_le_left _ _))⟩,
      fun ⟨x, y⟩ ⟨γ, hγ⟩ ↦ ⟨γ, (skorokhodCostAt_mono (le_max_right _ _) x y γ).trans_lt
        (hγ.trans_le (min_le_right _ _))⟩⟩)
    ⟨(0, 1), zero_lt_one⟩

/-- The Skorokhod $J_1$ uniform structure (and induced topology) on `SkorokhodSpace E`. -/
noncomputable instance instUniformSpace : UniformSpace (SkorokhodSpace E) :=
  UniformSpace.ofCore
    { uniformity := ⨅ (q : ℝ≥0 × ℝ) (_ : 0 < q.2), 𝓟 (skorokhodEntourage q.1 q.2)
      refl := hasBasis_skorokhodUniformity.ge_iff.mpr fun q hq ↦
        SetRel.id_subset_iff.mpr ⟨fun x ↦
          ⟨OrderIso.refl ℝ≥0, by simpa [skorokhodCostAt, distSupAt] using hq⟩⟩
      symm := (hasBasis_skorokhodUniformity.tendsto_iff hasBasis_skorokhodUniformity).mpr
        fun q hq ↦ ⟨(q.1 + Real.toNNReal q.2, q.2), hq, fun ⟨x, y⟩ ⟨γ, hγ⟩ ↦ by
          have htd : timeDistortion γ (q.1 + Real.toNNReal q.2) < q.2 :=
            (le_max_left _ _).trans_lt hγ
          have hmem : ∀ {t : ℝ≥0}, t ∈ Iic q.1 → γ.symm t ∈ Iic (q.1 + Real.toNNReal q.2) :=
            fun {t} ht ↦ by
              rw [mem_Iic]; by_contra! hlt
              have h1 : (γ (q.1 + Real.toNNReal q.2) : ℝ) < (q.1 : ℝ) :=
                NNReal.coe_lt_coe.mpr ((by simpa using γ.strictMono hlt :
                  γ (q.1 + Real.toNNReal q.2) < t).trans_le ht)
              have h2 := (abs_coe_sub_le_timeDistortion γ (T := q.1 + Real.toNNReal q.2)
                le_rfl).trans_lt htd
              rw [NNReal.coe_add, Real.coe_toNNReal q.2 hq.le] at h2
              linarith [(abs_lt.mp h2).1]
          refine ⟨γ.symm, (max_le (le_trans (ciSup_le fun t ↦ ?_) (le_max_left _ _))
            (le_trans (ciSup_le fun t ↦ ?_) (le_max_right _ _))).trans_lt hγ⟩
          · simpa [abs_sub_comm] using abs_coe_sub_le_timeDistortion γ (hmem t.2)
          · simpa [dist_comm] using dist_le_distSupAt x y γ (hmem t.2)⟩
      comp := ((hasBasis_skorokhodUniformity.lift'
          (monotone_id.relComp monotone_id)).le_basis_iff hasBasis_skorokhodUniformity).mpr
        fun q hq ↦ ⟨(q.1 + Real.toNNReal (q.2 / 2), q.2 / 2), half_pos hq, by
          rintro ⟨x, z⟩ ⟨y, ⟨γ₁, hγ₁⟩, ⟨γ₂, hγ₂⟩⟩
          let T' : ℝ≥0 := q.1 + Real.toNNReal (q.2 / 2)
          have hγ₂_T := (skorokhodCostAt_mono (le_add_right le_rfl) y z γ₂).trans_lt hγ₂
          have htd₂ : timeDistortion γ₂ q.1 ≤ q.2 / 2 := (le_max_left _ _).trans hγ₂_T.le
          have hmem : ∀ {t : ℝ≥0}, t ∈ Iic q.1 → γ₂ t ∈ Iic T' := fun {t} ht ↦ by
            have h1 := (le_abs_self _).trans ((abs_coe_sub_le_timeDistortion γ₂ ht).trans htd₂)
            have h2 : (t : ℝ) ≤ (q.1 : ℝ) := NNReal.coe_le_coe.mpr ht
            rw [mem_Iic, ← NNReal.coe_le_coe, NNReal.coe_add,
              Real.coe_toNNReal _ (half_pos hq).le]; linarith
          refine ⟨γ₂.trans γ₁, (max_le (ciSup_le fun t ↦ ?_) (ciSup_le fun t ↦ ?_)).trans_lt
            (by linarith [add_halves q.2] :
              skorokhodCostAt x y T' γ₁ + skorokhodCostAt y z q.1 γ₂ < q.2)⟩
          · exact (abs_sub_le _ (γ₂ t.1 : ℝ) _).trans ((add_le_add
              (abs_coe_sub_le_timeDistortion γ₁ (hmem t.2))
              (abs_coe_sub_le_timeDistortion γ₂ t.2)).trans
                (add_le_add (le_max_left _ _) (le_max_left _ _)))
          · exact (dist_triangle _ (y (γ₂ t.1)) _).trans ((add_le_add
              (dist_le_distSupAt x y γ₁ (hmem t.2)) (dist_le_distSupAt y z γ₂ t.2)).trans
                (add_le_add (le_max_right _ _) (le_max_right _ _)))⟩ }

/-- Basis of basic entourages `skorokhodEntourage T ε` ($T \ge 0$, $\varepsilon > 0$) for the
Skorokhod $J_1$ uniformity on `SkorokhodSpace E`. -/
lemma uniformity_hasBasis :
    (𝓤 (SkorokhodSpace E)).HasBasis (fun q : ℝ≥0 × ℝ ↦ 0 < q.2)
      (fun q ↦ skorokhodEntourage q.1 q.2) := hasBasis_skorokhodUniformity

/-- The countable subfamily `{U_{k, 1/(k+1)} : k ∈ ℕ}` forms a basis of the Skorokhod $J_1$
uniformity on `SkorokhodSpace E`. -/
theorem uniformity_hasBasis_nat :
    (𝓤 (SkorokhodSpace E)).HasBasis (fun _ : ℕ ↦ True)
      (fun k : ℕ ↦ skorokhodEntourage (E := E) (k : ℝ≥0) (1 / ((k : ℝ) + 1))) :=
  hasBasis_skorokhodUniformity.to_hasBasis (fun q hq ↦ by
    obtain ⟨k₁, hk₁⟩ := exists_nat_ge q.1; obtain ⟨k₂, hk₂⟩ := exists_nat_one_div_lt hq
    exact ⟨max k₁ k₂, trivial, fun ⟨x, y⟩ ⟨γ, hγ⟩ ↦ ⟨γ,
      (skorokhodCostAt_mono (hk₁.trans (Nat.cast_le.mpr (le_max_left k₁ k₂))) x y γ).trans_lt
        (hγ.trans_le ((one_div_le_one_div_of_le (by positivity)
          (by gcongr; exact le_max_right k₁ k₂)).trans hk₂.le))⟩⟩)
    fun k _ ↦ ⟨((k : ℝ≥0), 1 / ((k : ℝ) + 1)), by positivity, Subset.rfl⟩

/-- The Skorokhod $J_1$ uniformity has a countable basis, making `SkorokhodSpace E`
pseudometrizable. -/
instance instIsCountablyGeneratedUniformity : (𝓤 (SkorokhodSpace E)).IsCountablyGenerated :=
  uniformity_hasBasis_nat.isCountablyGenerated

/-- The Borel $\sigma$-algebra on `SkorokhodSpace E` generated by the Skorokhod $J_1$ topology. -/
noncomputable instance instMeasurableSpace : MeasurableSpace (SkorokhodSpace E) :=
  borel (SkorokhodSpace E)

/-- `SkorokhodSpace E` is a Borel space with respect to its Skorokhod $J_1$ topology. -/
instance instBorelSpace : BorelSpace (SkorokhodSpace E) := ⟨rfl⟩

/-- Neighborhood filter basis at `x : SkorokhodSpace E` in the Skorokhod $J_1$ topology. -/
lemma nhds_hasBasis (x : SkorokhodSpace E) :
    (𝓝 x).HasBasis (fun q : ℝ≥0 × ℝ ↦ 0 < q.2)
      (fun q ↦ {y | ∃ γ : TimeChange, skorokhodCostAt x y q.1 γ < q.2}) := by
  rw [nhds_eq_comap_uniformity]; exact hasBasis_skorokhodUniformity.comap (Prod.mk x)

lemma mem_nhds_iff {x : SkorokhodSpace E} {s : Set (SkorokhodSpace E)} :
    s ∈ 𝓝 x ↔ ∃ (T : ℝ≥0) (ε : ℝ), 0 < ε ∧
      {y : SkorokhodSpace E | ∃ γ : TimeChange, skorokhodCostAt x y T γ < ε} ⊆ s := by
  rw [(nhds_hasBasis x).mem_iff, Prod.exists]

lemma isOpen_iff {U : Set (SkorokhodSpace E)} :
    IsOpen U ↔ ∀ x ∈ U, ∃ (T : ℝ≥0) (ε : ℝ), 0 < ε ∧
      ∀ y : SkorokhodSpace E, (∃ γ : TimeChange, skorokhodCostAt x y T γ < ε) → y ∈ U := by
  simp only [isOpen_iff_mem_nhds, mem_nhds_iff, subset_def, mem_ofPred_eq]

/-- Characterization of convergence in the Skorokhod $J_1$ topology on $D([0, \infty), E)$. -/
theorem tendsto_iff_forall_skorokhodCostAt {α : Type*} {l : Filter α} {u : α → SkorokhodSpace E}
    {x : SkorokhodSpace E} :
    Tendsto u l (𝓝 x) ↔
      ∀ (T : ℝ≥0) (ε : ℝ), 0 < ε →
        ∀ᶠ a in l, ∃ γ : TimeChange, skorokhodCostAt x (u a) T γ < ε := by
  simp only [(nhds_hasBasis x).tendsto_right_iff, Prod.forall]; rfl

/-- Uniform convergence on every compact interval $[0, T]$ implies $J_1$-convergence. -/
theorem tendsto_of_uniformOn_Iic {α : Type*} {l : Filter α} {u : α → SkorokhodSpace E}
    {x : SkorokhodSpace E}
    (h : ∀ (T : ℝ≥0) (ε : ℝ), 0 < ε → ∀ᶠ a in l, ∀ t ≤ T, dist (u a t) (x t) < ε) :
    Tendsto u l (𝓝 x) := by
  rw [tendsto_iff_forall_skorokhodCostAt]; intro T ε hε
  filter_upwards [h T (ε / 2) (half_pos hε)] with a ha
  refine ⟨OrderIso.refl ℝ≥0, max_lt (by simpa using hε)
    ((ciSup_le fun t ↦ by rw [OrderIso.refl_apply, dist_comm]; exact (ha t.1 t.2).le).trans_lt
      (half_lt_self hε))⟩

/-- The canonical inclusion `ofContinuous : C(ℝ≥0, E) → SkorokhodSpace E` is continuous. -/
theorem continuous_ofContinuous : Continuous (ofContinuous : C(ℝ≥0, E) → SkorokhodSpace E) := by
  rw [continuous_iff_continuousAt]; intro f
  refine tendsto_of_uniformOn_Iic fun T ε hε ↦ ?_
  have h_rest := (ContinuousMap.continuous_restrict (Iic T)).continuousAt (x := f)
  filter_upwards [Metric.tendsto_nhds.mp h_rest ε hε] with g hg t ht
  exact (ContinuousMap.dist_apply_le_dist (f := g.restrict (Iic T)) (g := f.restrict (Iic T))
    ⟨t, ht⟩).trans_lt hg

/-- Post-composition by a $K$-Lipschitz map $g : E \to F$ between pseudometric spaces is
continuous from `SkorokhodSpace E` to `SkorokhodSpace F` in the Skorokhod $J_1$ topology. -/
theorem continuous_map_of_lipschitzWith {K : ℝ≥0} {g : E → F} (hg : LipschitzWith K g) :
    Continuous (map g hg.continuous) := by
  rw [continuous_iff_continuousAt]; intro x
  rw [ContinuousAt, tendsto_iff_forall_skorokhodCostAt]; intro T ε hε
  have hpos : 0 < max 1 (K : ℝ) := lt_of_lt_of_le zero_lt_one (le_max_left _ _)
  filter_upwards [(nhds_hasBasis x).mem_of_mem (i := (T, ε / max 1 (K : ℝ))) (div_pos hε hpos)]
    with y ⟨γ, hγ⟩
  refine ⟨γ, (max_le ?_ (ciSup_le fun t ↦ ?_)).trans_lt
    ((mul_lt_mul_of_pos_left hγ hpos).trans_eq (mul_div_cancel₀ ε hpos.ne'))⟩
  · calc timeDistortion γ T = 1 * timeDistortion γ T := (one_mul _).symm
      _ ≤ max 1 (K : ℝ) * skorokhodCostAt x y T γ := mul_le_mul (le_max_left _ _)
          (le_max_left _ _) (Real.iSup_nonneg fun _ ↦ abs_nonneg _) hpos.le
  · calc dist (g (x (γ t.1))) (g (y t.1)) ≤ (K : ℝ) * dist (x (γ t.1)) (y t.1) :=
        hg.dist_le_mul _ _
      _ ≤ max 1 (K : ℝ) * skorokhodCostAt x y T γ := mul_le_mul (le_max_right _ _)
          ((dist_le_distSupAt x y γ t.2).trans (le_max_right _ _)) dist_nonneg hpos.le

end Uniformity

/-! ### Continuous Linear Pushforwards -/

section LinearPushforward

variable {E F : Type*} [SeminormedAddCommGroup E] [NormedSpace ℝ E]
  [SeminormedAddCommGroup F] [NormedSpace ℝ F]

/-- Bundled $\mathbb{R}$-linear pushforward on `SkorokhodSpace` induced by a continuous linear
map $L : E \to_L F$. -/
def mapCLM (L : E →L[ℝ] F) : SkorokhodSpace E →ₗ[ℝ] SkorokhodSpace F where
  toFun x := x.map L L.continuous
  map_add' x y := by ext t; exact L.map_add (x t) (y t)
  map_smul' c x := by ext t; exact L.map_smul c (x t)

@[simp, grind =] lemma mapCLM_apply (L : E →L[ℝ] F) (x : SkorokhodSpace E) (t : ℝ≥0) :
    mapCLM L x t = L (x t) := rfl

/-- For any continuous linear map $L : E \to_L F$, the induced map `mapCLM L` is continuous with
respect to the Skorokhod $J_1$ topology. -/
theorem continuous_mapCLM (L : E →L[ℝ] F) : Continuous (mapCLM L) :=
  continuous_map_of_lipschitzWith L.lipschitzWith

end LinearPushforward

/-! ### Unit-Interval Bochner Integral Functional -/

noncomputable section IntegralFunctional

/-- Oscillation control away from a finite set: for any càdlàg path $f : \mathbb{R}_{\ge 0} \to E$
into a pseudometric space and any $\varepsilon > 0$, there exist a finite set
$F \subseteq \mathbb{R}_{\ge 0}$ and $\delta > 0$ such that $d(f(u), f(s)) \le \varepsilon$
whenever $s \in [0, 1]$, $\eta \le \delta$, $d(u, s) \le \eta$, and $d(s, z) > \eta$ for all
$z \in F$. -/
theorem exists_finset_delta_dist_le {E : Type*} [PseudoMetricSpace E] {f : ℝ≥0 → E}
    (hf : IsCadlag f) {ε : ℝ} (hε : 0 < ε) :
    ∃ (F : Finset ℝ≥0) (δ : ℝ), 0 < δ ∧
      ∀ ⦃s : ℝ≥0⦄, s ≤ 1 → ∀ ⦃u : ℝ≥0⦄ ⦃η : ℝ⦄, η ≤ δ → dist u s ≤ η →
        (∀ x ∈ F, η < dist s x) → dist (f u) (f s) ≤ ε := by
  have hloc : ∀ x : ℝ≥0, ∃ r > 0, ∀ ⦃s u : ℝ≥0⦄, dist s x < r → dist u x < r →
      ((x ≤ s ∧ x ≤ u) ∨ (s < x ∧ u < x)) → dist (f u) (f s) ≤ ε := fun x ↦ by
    obtain ⟨r₁, hr₁_pos, hr₁⟩ :=
      Metric.tendsto_nhdsWithin_nhds.mp (hf.isRightContinuous x) (ε / 2) (half_pos hε)
    have hright : ∀ ⦃s : ℝ≥0⦄, x ≤ s → dist s x < r₁ → dist (f s) (f x) ≤ ε / 2 :=
      fun s hxs hs ↦ by
        rcases eq_or_lt_of_le hxs with rfl | hlt
        · simp [(half_pos hε).le]
        · exact (hr₁ hlt hs).le
    obtain ⟨L, hL⟩ := hf.tendsto_nhdsLT x
    obtain ⟨r₂, hr₂_pos, hr₂⟩ := Metric.tendsto_nhdsWithin_nhds.mp hL (ε / 2) (half_pos hε)
    refine ⟨min r₁ r₂, lt_min hr₁_pos hr₂_pos, fun s u hs hu hside ↦ ?_⟩
    rcases hside with ⟨hxs, hxu⟩ | ⟨hsx, hux⟩
    · exact (dist_triangle_right (f u) (f s) (f x)).trans
        ((add_le_add (hright hxu (hu.trans_le (min_le_left _ _)))
          (hright hxs (hs.trans_le (min_le_left _ _)))).trans_eq (add_halves ε))
    · exact (dist_triangle_right (f u) (f s) L).trans
        ((add_le_add (hr₂ hux (hu.trans_le (min_le_right _ _))).le
          (hr₂ hsx (hs.trans_le (min_le_right _ _))).le).trans_eq (add_halves ε))
  choose r hr_pos hr using hloc
  have hcomp : IsCompact (Iic (1 : ℝ≥0)) :=
    (show Iic (1 : ℝ≥0) = Icc 0 1 by ext y; simp) ▸ isCompact_Icc
  obtain ⟨F₀, hF₀⟩ := hcomp.elim_finite_subcover (fun x : ℝ≥0 ↦ Metric.ball x (r x / 2))
    (fun _ ↦ Metric.isOpen_ball)
    (fun x _ ↦ mem_iUnion.mpr ⟨x, Metric.mem_ball_self (half_pos (hr_pos x))⟩)
  let F : Finset ℝ≥0 := insert 0 F₀
  have hF_ne : F.Nonempty := Finset.insert_nonempty 0 F₀
  refine ⟨F, F.inf' hF_ne (fun x ↦ r x / 2),
    (Finset.lt_inf'_iff hF_ne).mpr fun x _ ↦ half_pos (hr_pos x), fun s hs u η hηδ hus hsep ↦ ?_⟩
  obtain ⟨x, hxF₀, hsx⟩ := mem_iUnion₂.mp (hF₀ hs)
  have hxF : x ∈ F := Finset.mem_insert_of_mem hxF₀
  have hsx_lt : dist s x < r x / 2 := Metric.mem_ball.mp hsx
  have hux_lt : dist u x < r x := by
    have hle : η ≤ r x / 2 := hηδ.trans (Finset.inf'_le (fun y ↦ r y / 2) hxF)
    linarith [dist_triangle u s x]
  have hside : (x ≤ s ∧ x ≤ u) ∨ (s < x ∧ u < x) := by
    have h1 : η < |(s : ℝ) - (x : ℝ)| := hsep x hxF
    have h2 : |(u : ℝ) - (s : ℝ)| ≤ η := hus
    rcases le_or_gt x s with hxs | hsx'
    · exact Or.inl ⟨hxs, by exact_mod_cast (by
        linarith [abs_of_nonneg (sub_nonneg.mpr (NNReal.coe_le_coe.mpr hxs)),
          (abs_le.mp h2).1] : (x : ℝ) ≤ (u : ℝ))⟩
    · exact Or.inr ⟨hsx', by exact_mod_cast (by
        linarith [abs_of_neg (sub_neg.mpr (NNReal.coe_lt_coe.mpr hsx')),
          (abs_le.mp h2).2] : (u : ℝ) < (x : ℝ))⟩
  exact hr x (hsx_lt.trans (half_lt_self (hr_pos x))) hux_lt hside

variable {E : Type*} [NormedAddCommGroup E]

/-- Every càdlàg path `x : SkorokhodSpace E` is Bochner integrable on $(a, b]$. -/
theorem integrableOn_Ioc_of_skorokhod (x : SkorokhodSpace E) (a b : ℝ) :
    IntegrableOn (fun t : ℝ ↦ x t.toNNReal) (Ioc a b) := by
  obtain ⟨C, _, hC⟩ := (isBounded_image_Iic_of_isCadlag x.isCadlag b.toNNReal).exists_pos_norm_le
  exact ⟨((stronglyMeasurable_of_isRightContinuous x.isRightContinuous).comp_measurable
      continuous_real_toNNReal.measurable).aestronglyMeasurable.restrict,
    .restrict_of_bounded (C := C) measure_Ioc_lt_top (ae_restrict_of_forall_mem measurableSet_Ioc
      fun t ht ↦ hC (x t.toNNReal) ⟨t.toNNReal, Real.toNNReal_mono ht.2, rfl⟩)⟩

/-- Every càdlàg path `x : SkorokhodSpace E` is interval-integrable on $[a, b]$. -/
theorem intervalIntegrable (x : SkorokhodSpace E) (a b : ℝ) :
    IntervalIntegrable (fun t : ℝ ↦ x t.toNNReal) volume a b :=
  ⟨integrableOn_Ioc_of_skorokhod x a b, integrableOn_Ioc_of_skorokhod x b a⟩

private lemma norm_sub_le_indicator_of_skorokhodCostAt_lt {x y : SkorokhodSpace E} {ε M δ η : ℝ}
    (hε : 0 < ε) (hM : ∀ s ≤ (2 : ℝ≥0), ‖x s‖ ≤ M) {F : Finset ℝ≥0}
    (hF : ∀ ⦃s : ℝ≥0⦄, s ≤ 1 → ∀ ⦃u : ℝ≥0⦄ ⦃η' : ℝ⦄, η' ≤ δ → dist u s ≤ η' →
      (∀ z ∈ F, η' < dist s z) → dist (x u) (x s) ≤ ε)
    {γ : TimeChange} (hηδ : η ≤ δ) (hη1 : η ≤ 1) (hcost : skorokhodCostAt x y 1 γ < η)
    {t : ℝ} (ht : t ∈ Ioc (0 : ℝ) 1) :
    ‖x t.toNNReal - y t.toNNReal‖ ≤
      (ε + η) + (⋃ z ∈ F, Icc ((z : ℝ) - η) ((z : ℝ) + η)).indicator (fun _ ↦ 2 * M) t := by
  let s : ℝ≥0 := t.toNNReal
  have hs : s ≤ 1 := by simpa [s] using Real.toNNReal_le_one.mpr ht.2
  have hst : (s : ℝ) = t := Real.coe_toNNReal t ht.1.le
  have hdist_γs : dist (γ s) s ≤ η := NNReal.dist_eq (γ s) s ▸
    ((abs_coe_sub_le_timeDistortion γ hs).trans (le_max_left _ _)).trans hcost.le
  have hγs : γ s ≤ 2 := by
    have h1 : (γ s : ℝ) - (s : ℝ) ≤ η := (le_abs_self _).trans (NNReal.dist_eq (γ s) s ▸ hdist_γs)
    have h2 : (s : ℝ) ≤ 1 := NNReal.coe_le_coe.mpr hs
    exact_mod_cast (by linarith : (γ s : ℝ) ≤ (2 : ℝ))
  have hxy : ‖x (γ s) - y s‖ ≤ η := dist_eq_norm (x (γ s)) (y s) ▸
    ((dist_le_distSupAt x y γ hs).trans (le_max_right _ _)).trans hcost.le
  have htri : ‖x s - y s‖ ≤ dist (x (γ s)) (x s) + η :=
    (norm_sub_le_norm_sub_add_norm_sub (x s) (x (γ s)) (y s)).trans
      (by rw [← dist_eq_norm, dist_comm]; exact add_le_add_right hxy _)
  by_cases htB : t ∈ ⋃ z ∈ F, Icc ((z : ℝ) - η) ((z : ℝ) + η)
  · rw [indicator_of_mem htB]
    linarith [(dist_le_norm_add_norm (x (γ s)) (x s)).trans
      ((add_le_add (hM _ hγs) (hM _ (hs.trans one_le_two))).trans_eq (two_mul M).symm)]
  · rw [indicator_of_notMem htB]
    have hsep : ∀ z ∈ F, η < dist s z := fun z hz ↦ by
      rw [NNReal.dist_eq, hst]
      rcases not_and_or.mp (fun h ↦ htB (mem_biUnion hz h) :
        t ∉ Icc ((z : ℝ) - η) ((z : ℝ) + η)) with h1 | h2
      · rw [abs_sub_comm]; linarith [not_le.mp h1, le_abs_self ((z : ℝ) - t)]
      · linarith [not_le.mp h2, le_abs_self (t - (z : ℝ))]
    linarith [hF hs hηδ hdist_γs hsep]

variable [NormedSpace ℝ E] [CompleteSpace E]

/-- The unit-interval Bochner integral functional $x \mapsto \int_0^1 x(t_+)\,dt$ on
`SkorokhodSpace E` for a real Banach space `E`. -/
def integralUnitInterval (x : SkorokhodSpace E) : E :=
  L1.integral ((x.integrableOn_Ioc_of_skorokhod 0 1).toL1 _)

/-- Characterization of `integralUnitInterval` as the interval Bochner integral over $[0, 1]$. -/
lemma integralUnitInterval_def (x : SkorokhodSpace E) :
    integralUnitInterval x = ∫ t in (0 : ℝ)..1, x t.toNNReal := by
  rw [intervalIntegral.integral_of_le zero_le_one,
    MeasureTheory.integral_eq _ (x.integrableOn_Ioc_of_skorokhod 0 1)]
  rfl

/-- Equality of `integralUnitInterval x` with the set Bochner integral over $(0, 1]$. -/
lemma integralUnitInterval_eq_setIntegral (x : SkorokhodSpace E) :
    integralUnitInterval x = ∫ t in Set.Ioc (0 : ℝ) 1, x t.toNNReal :=
  (MeasureTheory.integral_eq _ (x.integrableOn_Ioc_of_skorokhod 0 1)).symm

@[simp] lemma integralUnitInterval_zero : integralUnitInterval (0 : SkorokhodSpace E) = 0 := by
  rw [integralUnitInterval_def]
  simp

/-- The unit-interval Bochner integral of a constant path equals its constant value. -/
@[simp] lemma integralUnitInterval_const (v : E) : integralUnitInterval (const v) = v := by
  rw [integralUnitInterval_def]
  simp

lemma integralUnitInterval_add (x y : SkorokhodSpace E) :
    integralUnitInterval (x + y) = integralUnitInterval x + integralUnitInterval y := by
  rw [integralUnitInterval_def, integralUnitInterval_def, integralUnitInterval_def]
  exact intervalIntegral.integral_add (x.intervalIntegrable 0 1) (y.intervalIntegrable 0 1)

lemma integralUnitInterval_sub (x y : SkorokhodSpace E) :
    integralUnitInterval (x - y) = integralUnitInterval x - integralUnitInterval y := by
  rw [integralUnitInterval_def, integralUnitInterval_def, integralUnitInterval_def]
  exact intervalIntegral.integral_sub (x.intervalIntegrable 0 1) (y.intervalIntegrable 0 1)

lemma integralUnitInterval_smul (c : ℝ) (x : SkorokhodSpace E) :
    integralUnitInterval (c • x) = c • integralUnitInterval x := by
  rw [integralUnitInterval_def, integralUnitInterval_def]
  exact intervalIntegral.integral_smul c (fun t : ℝ ↦ x t.toNNReal)

/-- The unit-interval Bochner integral functional `integralUnitInterval` is continuous with respect
to the Skorokhod $J_1$ topology on `SkorokhodSpace E` for any real Banach space `E`. -/
theorem continuous_integralUnitInterval :
    Continuous (integralUnitInterval (E := E)) := by
  rw [continuous_iff_continuousAt]; intro x
  rw [ContinuousAt, Metric.tendsto_nhds]; intro ε hε
  obtain ⟨M₀, _, hM₀⟩ := (isBounded_image_Iic_of_isCadlag x.isCadlag 2).exists_pos_norm_le
  let M : ℝ := max M₀ 1
  have hM_pos : 0 < M := lt_of_lt_of_le zero_lt_one (le_max_right M₀ 1)
  have hM : ∀ s ≤ (2 : ℝ≥0), ‖x s‖ ≤ M :=
    fun s hs ↦ (hM₀ (x s) ⟨s, hs, rfl⟩).trans (le_max_left _ _)
  obtain ⟨F, δ, hδ_pos, hF⟩ := exists_finset_delta_dist_le x.isCadlag (half_pos hε)
  let C : ℝ := 1 + (F.card : ℝ) * 2 * (2 * M)
  have hC_pos : 0 < C := by positivity
  let η : ℝ := min (min δ 1) ((ε / 3) / C)
  have hη_pos : 0 < η :=
    lt_min (lt_min hδ_pos zero_lt_one) (div_pos (div_pos hε (by norm_num)) hC_pos)
  filter_upwards [(nhds_hasBasis x).mem_of_mem (i := (1, η)) hη_pos] with y ⟨γ, hcost⟩
  let B : Set ℝ := ⋃ z ∈ F, Icc ((z : ℝ) - η) ((z : ℝ) + η)
  have hB : MeasurableSet B := F.measurableSet_biUnion fun _ _ ↦ measurableSet_Icc
  have hint_c : IntegrableOn (fun _ : ℝ ↦ ε / 2 + η) (Ioc 0 1) :=
    integrableOn_const measure_Ioc_lt_top.ne
  have hint_i : IntegrableOn (B.indicator (fun _ : ℝ ↦ 2 * M)) (Ioc 0 1) :=
    (integrableOn_const measure_Ioc_lt_top.ne).indicator hB
  have h_le : ‖integralUnitInterval x - integralUnitInterval y‖ ≤
      (ε / 2 + η) + volume.real (Ioc (0 : ℝ) 1 ∩ B) * (2 * M) := by
    rw [← integralUnitInterval_sub, integralUnitInterval_eq_setIntegral]
    refine (norm_integral_le_of_norm_le (hint_c.add hint_i)
      (ae_restrict_of_forall_mem measurableSet_Ioc fun t ht ↦
        norm_sub_le_indicator_of_skorokhodCostAt_lt (half_pos hε) hM hF
          ((min_le_left _ _).trans (min_le_left _ _))
          ((min_le_left _ _).trans (min_le_right _ _)) hcost ht)).trans_eq ?_
    simp only [Pi.add_apply]
    rw [integral_add hint_c hint_i, setIntegral_const, setIntegral_indicator hB, setIntegral_const,
      Real.volume_real_Ioc_of_le zero_le_one, sub_zero, smul_eq_mul, one_mul, smul_eq_mul]
  have h_vol : volume.real (Ioc (0 : ℝ) 1 ∩ B) ≤ (F.card : ℝ) * (2 * η) := by
    have hB_fin : volume B ≠ ⊤ := ((measure_biUnion_finset_le F _).trans_lt
      (ENNReal.sum_lt_top.mpr fun _ _ ↦ measure_Icc_lt_top)).ne
    calc volume.real (Ioc (0 : ℝ) 1 ∩ B) ≤ volume.real B :=
          measureReal_mono inter_subset_right hB_fin
      _ ≤ ∑ z ∈ F, volume.real (Icc ((z : ℝ) - η) ((z : ℝ) + η)) :=
          measureReal_biUnion_finset_le F _
      _ = ∑ _ ∈ F, (2 * η) :=
          Finset.sum_congr rfl fun z _ ↦ by rw [Real.volume_real_Icc_of_le (by linarith)]; ring
      _ = (F.card : ℝ) * (2 * η) := by simp
  have hηC : η * C ≤ ε / 3 :=
    (mul_le_mul_of_nonneg_right (min_le_right _ _) hC_pos.le).trans_eq
      (div_mul_cancel₀ _ hC_pos.ne')
  rw [dist_comm, dist_eq_norm]
  calc ‖integralUnitInterval x - integralUnitInterval y‖
    _ ≤ (ε / 2 + η) + (F.card : ℝ) * (2 * η) * (2 * M) :=
      h_le.trans (add_le_add_right (mul_le_mul_of_nonneg_right h_vol (by positivity)) _)
    _ = ε / 2 + η * C := by ring
    _ ≤ ε / 2 + ε / 3 := add_le_add_right hηC (ε / 2)
    _ < ε := by linarith

end IntegralFunctional

end SkorokhodSpace

/-! ### Weak-Convergence Transfer from $C(\mathbb{R}_{\ge 0}, E)$ to $D([0, \infty), E)$ -/

section WeakConvergenceTransfer

open SkorokhodSpace

private noncomputable def uniformThickening {E : Type*} [PseudoMetricSpace E]
    (F : Set (SkorokhodSpace E)) (k : ℕ) : Set (SkorokhodSpace E) :=
  closure {z : SkorokhodSpace E | ∃ y ∈ F, ∀ t ≤ (k : ℝ≥0), dist (y t) (z t) < 1 / ((k : ℝ) + 1)}

private lemma antitone_uniformThickening {E : Type*} [PseudoMetricSpace E]
    (F : Set (SkorokhodSpace E)) : Antitone (uniformThickening F) := fun _ _ hk ↦
  closure_mono fun _ ⟨y, hyF, hyz⟩ ↦ ⟨y, hyF, fun t ht ↦
    (hyz t (ht.trans (by exact_mod_cast hk))).trans_le
      (one_div_le_one_div_of_le (by positivity) (by gcongr))⟩

private lemma iInter_uniformThickening_eq {E : Type*} [PseudoMetricSpace E]
    {F : Set (SkorokhodSpace E)} (hF : IsClosed F) :
    (⋂ k : ℕ, uniformThickening F k) = F := by
  refine Subset.antisymm (fun z hz ↦ ?_) (subset_iInter fun k y hyF ↦ subset_closure
    ⟨y, hyF, fun _ _ ↦ by rw [dist_self]; exact one_div_pos.mpr (by positivity)⟩)
  rw [← hF.closure_eq, mem_closure_iff_nhds_basis (nhds_hasBasis z)]
  rintro ⟨T, ε⟩ hε
  obtain ⟨k₁, hk₁⟩ := exists_nat_ge T
  obtain ⟨k₂, hk₂⟩ := exists_nat_one_div_lt (half_pos hε)
  let k : ℕ := max k₁ k₂
  have hTk : T ≤ (k : ℝ≥0) := hk₁.trans (Nat.cast_le.mpr (le_max_left k₁ k₂))
  have hkε : 1 / ((k : ℝ) + 1) < ε / 2 :=
    (one_div_le_one_div_of_le (by positivity) (by gcongr; exact le_max_right k₁ k₂)).trans_lt hk₂
  have hzk : z ∈ uniformThickening F k := mem_iInter.mp hz k
  rw [uniformThickening, mem_closure_iff_nhds_basis (nhds_hasBasis z)] at hzk
  obtain ⟨w, ⟨y, hyF, hyw⟩, ⟨γ, hγ⟩⟩ := hzk ((k : ℝ≥0), 1 / ((k : ℝ) + 1)) (by positivity)
  refine ⟨y, hyF, ⟨γ, max_lt ?_ ?_⟩⟩
  · exact ((ciSup_le fun t ↦ abs_coe_sub_le_timeDistortion γ (t.2.trans hTk)).trans
      (le_max_left _ _)).trans_lt (hγ.trans (hkε.trans (half_lt_self hε)))
  · have hds : distSupAt z y γ T ≤ distSupAt z w γ (k : ℝ≥0) + 1 / ((k : ℝ) + 1) :=
      ciSup_le fun t ↦ (dist_triangle _ (w t.1) _).trans
        (add_le_add (dist_le_distSupAt z w γ (t.2.trans hTk))
          (by rw [dist_comm]; exact (hyw t.1 (t.2.trans hTk)).le))
    have hzw : distSupAt z w γ (k : ℝ≥0) < 1 / ((k : ℝ) + 1) := (le_max_right _ _).trans_lt hγ
    linarith

private lemma limsup_add_coe (f : ℕ → ℝ≥0∞) (c : ℝ≥0) :
    limsup (fun n ↦ f n + (c : ℝ≥0∞)) atTop = limsup f atTop + (c : ℝ≥0∞) :=
  (Monotone.map_limsup_of_continuousAt (F := atTop) (fun _ _ h ↦ add_le_add h le_rfl) f
    (continuous_id.add continuous_const).continuousAt).symm

/-- Portmanteau weak-convergence transfer from a cutoff family of continuous approximations in
$C(\mathbb{R}_{\ge 0}, E)$ to the Skorokhod space $D([0, \infty), E)$. -/
theorem tendstoInDistribution_skorokhod_of_cutoff_approx
    {Ω Ω' : Type*} {mΩ : MeasurableSpace Ω} {P : Measure Ω} [IsProbabilityMeasure P]
    {mΩ' : MeasurableSpace Ω'} {P' : Measure Ω'} [IsProbabilityMeasure P']
    {E : Type*} [PseudoMetricSpace E]
    [MeasurableSpace C(ℝ≥0, E)] [OpensMeasurableSpace C(ℝ≥0, E)]
    {X : ℕ → Ω → SkorokhodSpace E} {Y : ℕ → ℕ → Ω → C(ℝ≥0, E)}
    {Zseq : ℕ → Ω' → C(ℝ≥0, E)} {Z : Ω' → C(ℝ≥0, E)}
    (hX : ∀ n, AEMeasurable (X n) P)
    (hY : ∀ m, TendstoInDistribution (Y m) atTop (Zseq m) (fun _ ↦ P) P')
    (hZ : TendstoInDistribution Zseq atTop Z (fun _ ↦ P') P')
    (happrox : ∀ (T : ℝ≥0) (ε : ℝ), 0 < ε → ∀ (η : ℝ≥0∞), 0 < η →
      ∃ m₀, ∀ m ≥ m₀, ∀ᶠ n in atTop,
        P {ω | ∃ t ≤ T, ε ≤ dist (X n ω t) (Y m n ω t)} < η) :
    TendstoInDistribution X atTop (ofContinuous ∘ Z) (fun _ ↦ P) P' := by
  have hY' : ∀ m, TendstoInDistribution (fun n ↦ ofContinuous ∘ Y m n) atTop
      (ofContinuous ∘ Zseq m) (fun _ ↦ P) P' :=
    fun m ↦ (hY m).continuous_comp continuous_ofContinuous
  have hZ' : TendstoInDistribution (fun m ↦ ofContinuous ∘ Zseq m) atTop
      (ofContinuous ∘ Z) (fun _ ↦ P') P' :=
    hZ.continuous_comp continuous_ofContinuous
  refine ⟨hX, hZ'.aemeasurable_limit, tendsto_of_forall_isClosed_limsup_le' fun F hF ↦ ?_⟩
  have hAk_closed : ∀ k, IsClosed (uniformThickening F k) := fun _ ↦ isClosed_closure
  have hAk_tendsto : Tendsto (fun k ↦ (P'.map (ofContinuous ∘ Z)) (uniformThickening F k))
      atTop (𝓝 ((P'.map (ofContinuous ∘ Z)) F)) := by
    simpa only [iInter_uniformThickening_eq hF, Function.comp_def] using
      tendsto_measure_iInter_atTop (fun k ↦ (hAk_closed k).measurableSet.nullMeasurableSet)
        (antitone_uniformThickening F) ⟨0, measure_ne_top (P'.map (ofContinuous ∘ Z)) _⟩
  refine ge_of_tendsto hAk_tendsto (Eventually.of_forall fun k ↦
    ENNReal.le_of_forall_pos_le_add fun δ hδ _ ↦ ?_)
  obtain ⟨m₀, hm₀⟩ := happrox (k : ℝ≥0) (1 / ((k : ℝ) + 1)) (by positivity) (δ : ℝ≥0∞)
    (ENNReal.coe_pos.mpr hδ)
  have h_ev_m : ∀ m ≥ m₀, limsup (fun n ↦ (P.map (X n)) F) atTop ≤
      (P'.map (ofContinuous ∘ Zseq m)) (uniformThickening F k) + (δ : ℝ≥0∞) := fun m hm ↦ by
    have h_ev_n : ∀ᶠ n in atTop, (P.map (X n)) F ≤
        (P.map (ofContinuous ∘ Y m n)) (uniformThickening F k) + (δ : ℝ≥0∞) := by
      filter_upwards [hm₀ m hm] with n hn
      rw [Measure.map_apply_of_aemeasurable (hX n) hF.measurableSet,
        Measure.map_apply_of_aemeasurable ((hY' m).forall_aemeasurable n)
          (hAk_closed k).measurableSet]
      have hsub : X n ⁻¹' F ⊆ (ofContinuous ∘ Y m n) ⁻¹' uniformThickening F k ∪
          {ω | ∃ t ≤ (k : ℝ≥0), 1 / ((k : ℝ) + 1) ≤ dist (X n ω t) (Y m n ω t)} := fun ω hω ↦ by
        by_cases hbad : ∃ t ≤ (k : ℝ≥0), 1 / ((k : ℝ) + 1) ≤ dist (X n ω t) (Y m n ω t)
        · exact Or.inr hbad
        · push Not at hbad; exact Or.inl (subset_closure ⟨X n ω, hω, fun t ht ↦ hbad t ht⟩)
      exact (measure_mono hsub).trans ((measure_union_le _ _).trans (by gcongr))
    exact (limsup_le_limsup h_ev_n).trans ((limsup_add_coe _ δ).trans_le (by
      gcongr; exact ProbabilityMeasure.limsup_measure_closed_le_of_tendsto (hY' m).tendsto
        (hAk_closed k)))
  calc limsup (fun n ↦ (P.map (X n)) F) atTop
    _ = limsup (fun _ : ℕ ↦ limsup (fun n ↦ (P.map (X n)) F) atTop) atTop :=
      (limsup_const (f := atTop) _).symm
    _ ≤ limsup (fun m ↦ (P'.map (ofContinuous ∘ Zseq m)) (uniformThickening F k)) atTop +
          (δ : ℝ≥0∞) :=
      (limsup_le_limsup (eventually_atTop.mpr ⟨m₀, h_ev_m⟩)).trans_eq (limsup_add_coe _ δ)
    _ ≤ (P'.map (ofContinuous ∘ Z)) (uniformThickening F k) + (δ : ℝ≥0∞) := by
      gcongr; exact ProbabilityMeasure.limsup_measure_closed_le_of_tendsto hZ'.tendsto
        (hAk_closed k)

/-- Portmanteau weak-convergence transfer from continuous approximations in
$C(\mathbb{R}_{\ge 0}, E)$ to the Skorokhod space $D([0, \infty), E)$. -/
theorem tendstoInDistribution_skorokhod_of_continuous_approx
    {Ω Ω' : Type*} {mΩ : MeasurableSpace Ω} {P : Measure Ω} [IsProbabilityMeasure P]
    {mΩ' : MeasurableSpace Ω'} {P' : Measure Ω'} [IsProbabilityMeasure P']
    {E : Type*} [PseudoMetricSpace E]
    [MeasurableSpace C(ℝ≥0, E)] [OpensMeasurableSpace C(ℝ≥0, E)]
    {X : ℕ → Ω → SkorokhodSpace E} {Y : ℕ → Ω → C(ℝ≥0, E)} {Z : Ω' → C(ℝ≥0, E)}
    (hX : ∀ n, AEMeasurable (X n) P)
    (hY : TendstoInDistribution Y atTop Z (fun _ ↦ P) P')
    (happrox : ∀ (T : ℝ≥0) (ε : ℝ), 0 < ε →
      Tendsto (fun n ↦ P {ω | ∃ t ≤ T, ε ≤ dist (X n ω t) (Y n ω t)}) atTop (𝓝 0)) :
    TendstoInDistribution X atTop (ofContinuous ∘ Z) (fun _ ↦ P) P' :=
  tendstoInDistribution_skorokhod_of_cutoff_approx (Y := fun _ ↦ Y) (Zseq := fun _ ↦ Z)
    hX (fun _ ↦ hY) (tendstoInDistribution_const hY.aemeasurable_limit)
    fun T ε hε _ hη ↦ ⟨0, fun _ _ ↦ (happrox T ε hε).eventually (Iio_mem_nhds hη)⟩

end WeakConvergenceTransfer

end ProbabilityTheory

/-! ### Continuous Mapping Theorems in `MeasureTheory` -/

namespace MeasureTheory

open ProbabilityTheory ProbabilityTheory.SkorokhodSpace

/-- Continuous mapping theorem on `SkorokhodSpace` for continuous linear maps. -/
theorem TendstoInDistribution.skorokhodMapCLM
    {ι Ω' : Type*} {Ω : ι → Type*} {m : ∀ i, MeasurableSpace (Ω i)}
    {μ : (i : ι) → Measure (Ω i)} [∀ i, IsProbabilityMeasure (μ i)]
    {m' : MeasurableSpace Ω'} {μ' : Measure Ω'} [IsProbabilityMeasure μ']
    {E F : Type*} [SeminormedAddCommGroup E] [NormedSpace ℝ E]
    [SeminormedAddCommGroup F] [NormedSpace ℝ F]
    (L : E →L[ℝ] F) {X : (i : ι) → Ω i → SkorokhodSpace E} {l : Filter ι}
    {Z : Ω' → SkorokhodSpace E} (h : TendstoInDistribution X l Z μ μ') :
    TendstoInDistribution (fun i ↦ mapCLM L ∘ X i) l (mapCLM L ∘ Z) μ μ' :=
  h.continuous_comp (continuous_mapCLM L)

/-- Continuous mapping theorem for the unit-interval Bochner integral functional on
`SkorokhodSpace` into a real Banach space. -/
theorem TendstoInDistribution.integralUnitInterval
    {ι Ω' : Type*} {Ω : ι → Type*} {m : ∀ i, MeasurableSpace (Ω i)}
    {μ : (i : ι) → Measure (Ω i)} [∀ i, IsProbabilityMeasure (μ i)]
    {m' : MeasurableSpace Ω'} {μ' : Measure Ω'} [IsProbabilityMeasure μ']
    {E : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E] [CompleteSpace E]
    [MeasurableSpace E] [BorelSpace E]
    {X : (i : ι) → Ω i → SkorokhodSpace E} {l : Filter ι}
    {Z : Ω' → SkorokhodSpace E} (h : TendstoInDistribution X l Z μ μ') :
    TendstoInDistribution (fun i ↦ integralUnitInterval ∘ X i) l
      (integralUnitInterval ∘ Z) μ μ' :=
  h.continuous_comp continuous_integralUnitInterval

end MeasureTheory
