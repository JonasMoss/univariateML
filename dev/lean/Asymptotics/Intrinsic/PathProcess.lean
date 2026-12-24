module

public import Asymptotics.Intrinsic.Separable
public import Asymptotics.Intrinsic.Selector
import all Asymptotics.Intrinsic.Envelope
import all Asymptotics.Intrinsic.Drift

set_option linter.style.header false

/-!
# Short paths for the centered iid process

## Deviations

A single countable path must approximate every trial simultaneously off
one null set. A selector for the pointwise maximum alone need not do so.
-/

@[expose] public section
open MeasureTheory ProbabilityTheory Finset Filter Topology RealInnerProductSpace
namespace Asymptotics.Intrinsic

variable {X Ω ι : Type*} [MeasurableSpace X] [MeasurableSpace Ω]
    {P : Measure Ω} {ν : Measure X} {n : ℕ}

noncomputable def iidProcess (S : IIDSample P ν) (n : ℕ) (f : X → ℝ) (ω : Ω) : ℝ :=
  (Real.sqrt n)⁻¹ * ((∑ i ∈ range n, f (S.obs i ω)) - n * ∫ x, f x ∂ν)

variable [IsProbabilityMeasure P] [IsProbabilityMeasure ν]

omit [IsProbabilityMeasure P] [IsProbabilityMeasure ν] in
theorem iidProcess_sub (S : IIDSample P ν) (n : ℕ) {f g : X → ℝ}
    (hf : Integrable f ν) (hg : Integrable g ν) :
    iidProcess S n (f - g) = iidProcess S n f - iidProcess S n g := by
  ext ω
  simp only [iidProcess, Pi.sub_apply, sum_sub_distrib, integral_sub hf hg]
  ring

theorem iidProcess_contraction (S : IIDSample P ν) (hn : 0 < n)
    {f : X → ℝ} (hm : Measurable f) (hf : MemLp f 2 ν) :
    MemLp (iidProcess S n f) 2 P ∧
    (∫ ω, iidProcess S n f ω ^ 2 ∂P) ≤ ∫ x, f x ^ 2 ∂ν := by
  let c := ∫ x, f x ∂ν
  let g := fun x ↦ f x - c
  have hg : MemLp g 2 ν := hf.sub (memLp_const c)
  have hz : (∫ x, g x ∂ν) = 0 := by
    simp [g, integral_sub (hf.integrable one_le_two) (integrable_const c), c]
  have he : iidProcess S n f = fun ω ↦ (Real.sqrt n)⁻¹ * ∑ i ∈ range n, g (S.obs i ω) := by
    ext ω
    simp [iidProcess, g, sum_sub_distrib, c]
  rw [he]
  constructor
  · exact (memLp_finsetSum (range n) fun i _ ↦ (S.law i).memLp_comp hg).const_mul _
  refine (scalar_energy (f := g) S (hm.sub measurable_const) hg hz hn).trans_le ?_
  have hv := variance_eq_sub hf
  rw [variance_eq_integral hf.aemeasurable] at hv
  exact hv.le.trans (sub_le_self _ (sq_nonneg _))


omit [IsProbabilityMeasure P] [IsProbabilityMeasure ν] in
theorem ShortPaths.contract {u : ℕ → Lp ℝ 2 ν} {v : ℕ → Lp ℝ 2 P} {b : ℝ}
    (h : ShortPaths u b) (hc : ∀ i j, ‖v i - v j‖ ≤ ‖u i - u j‖) :
    ShortPaths v b := by
  intro s
  obtain ⟨f,m,hf,hm⟩ := h s
  exact ⟨f,m,hf,(sum_le_sum fun i _ ↦ hc _ _).trans hm⟩

theorem iidProcess_norm (S : IIDSample P ν) (hn : 0 < n)
    {f : X → ℝ} (hm : Measurable f) (hf : MemLp f 2 ν)
    {u : Lp ℝ 2 ν} {v : Lp ℝ 2 P} (hu : ⇑u =ᵐ[ν] f) (hv : ⇑v =ᵐ[P] iidProcess S n f) :
    ‖v‖ ≤ ‖u‖ := by
  apply le_of_sq_le_sq _ (norm_nonneg _)
  rw [norm_sq_integral, norm_sq_integral]
  refine le_trans (le_of_eq (integral_congr_ae ?_)) ((iidProcess_contraction S hn hm hf).2.trans_eq
    (integral_congr_ae ?_))
  · filter_upwards [hv] with ω hω using congrArg (· ^ 2) hω
  · filter_upwards [hu] with x hx using congrArg (· ^ 2) hx.symm

/-- The same constant bounds both an observation envelope and an empirical envelope. -/
theorem ShortPaths.iid (S : IIDSample P ν) (hn : 0 < n)
    {f : ℕ → X → ℝ} {u : ℕ → Lp ℝ 2 ν} {a b : ℝ}
    (h : ShortPaths u b) (ha : 0 ≤ a) (hb : 0 ≤ b) (hu : ∀ i, ‖u i‖ ≤ a)
    (hm : ∀ i, Measurable (f i)) (hv : ∀ i, ⇑(u i) =ᵐ[ν] f i) :
    ∃ B : Ω → ℝ, Integrable (fun ω ↦ B ω ^ 2) P ∧
      (∫ ω, B ω ^ 2 ∂P) ≤ a ^ 2 + 2 * a * b ∧
      ∀ᵐ ω ∂P, ∀ i, |iidProcess S n (f i) ω| ≤ B ω := by
  have hi (i) : MemLp (f i) 2 ν := (Lp.memLp (u i)).ae_eq (hv i)
  have hj (i) := (iidProcess_contraction S hn (hm i) (hi i)).1
  let v := fun i ↦ (hj i).toLp _
  have he (i) : ⇑(v i) =ᵐ[P] iidProcess S n (f i) := (hj i).coeFn_toLp
  have hd : ShortPaths v b := by
    apply h.contract
    intro i j
    refine iidProcess_norm S hn ((hm i).sub (hm j)) ((hi i).sub (hi j)) ?_ ?_
    · filter_upwards [Lp.coeFn_sub (u i) (u j), hv i, hv j] with x hx hy hz
      simp only [hx, Pi.sub_apply, hy, hz]
    rw [iidProcess_sub S n ((hi i).integrable one_le_two) ((hi j).integrable one_le_two)]
    filter_upwards [Lp.coeFn_sub (v i) (v j), he i, he j] with x hx hy hz
    simp only [hx, Pi.sub_apply, hy, hz]
  obtain ⟨B,hB,hmean,hall⟩ := hd.maximal ha hb fun i ↦
    (iidProcess_norm S hn (hm i) (hi i) (hv i) (he i)).trans (hu i)
  refine ⟨B,hB,hmean,?_⟩
  filter_upwards [hall, ae_all_iff.mpr he] with ω hω hw
  intro i
  rw [← hw i]
  exact hω i

/-- A countable list visits the full class in the pointwise limit, and
each finite sublist admits a traversal of length at most b. -/
def PathBound (ν : Measure X) (g : ι → X → ℝ) (a b : ℝ) : Prop :=
  ∃ (f : ℕ → X → ℝ) (u : ℕ → Lp ℝ 2 ν) (k : ι → ℕ → ℕ),
    (∀ i, Measurable (f i)) ∧ (∀ i, ⇑(u i) =ᵐ[ν] f i) ∧
    (∀ i, ‖u i‖ ≤ a) ∧ ShortPaths u b ∧
    ∀ᵐ x ∂ν, ∀ t, Tendsto (fun j ↦ f (k t j) x) atTop (𝓝 (g t x))

omit [IsProbabilityMeasure ν] in
theorem ShortPaths.observation {f : ℕ → X → ℝ} {u : ℕ → Lp ℝ 2 ν} {a b : ℝ}
    (hs : ShortPaths u b) (ha : 0 ≤ a) (hb : 0 ≤ b) (hu : ∀ i, ‖u i‖ ≤ a)
    (hv : ∀ i, ⇑(u i) =ᵐ[ν] f i) :
    ∃ B : X → ℝ, MemLp B 2 ν ∧ (∫ x, B x ^ 2 ∂ν) ≤ a ^ 2 + 2 * a * b ∧
      ∀ᵐ x ∂ν, ∀ i, ‖f i x‖ ≤ B x := by
  obtain ⟨B,hi,he,hd⟩ := hs.maximal ha hb hu
  have hB : MemLp (fun x ↦ |B x|) 2 ν := by
    have hmeas := Real.continuous_sqrt.comp_aestronglyMeasurable hi.aestronglyMeasurable
    simp only [Real.sqrt_sq_eq_abs] at hmeas
    exact (memLp_two_iff_integrable_sq hmeas).mpr (by simpa only [sq_abs] using hi)
  have hf : ∀ᵐ x ∂ν, ∀ i, ‖f i x‖ ≤ |B x| := by
    filter_upwards [hd, ae_all_iff.mpr hv] with x hx hx'
    intro i
    rw [← hx' i, Real.norm_eq_abs]
    exact (hx i).trans (le_abs_self _)
  exact ⟨_,hB,by simpa only [sq_abs] using he,hf⟩

/-- Both maximal inequalities with the same bound, including the
uncountable extension and convergence of the centering integrals. -/
theorem PathBound.maximal {g : ι → X → ℝ} {a b : ℝ}
    (h : PathBound ν g a b) (ha : 0 ≤ a) (hb : 0 ≤ b)
    (S : IIDSample P ν) (hn : 0 < n) :
    (∃ B : X → ℝ, MemLp B 2 ν ∧ (∫ x, B x ^ 2 ∂ν) ≤ a ^ 2 + 2 * a * b ∧
      ∀ᵐ x ∂ν, ∀ t, |g t x| ≤ B x) ∧
    ∃ B : Ω → ℝ, MemLp B 2 P ∧ (∫ ω, B ω ^ 2 ∂P) ≤ a ^ 2 + 2 * a * b ∧
      ∀ᵐ ω ∂P, ∀ t, |iidProcess S n (g t) ω| ≤ B ω := by
  obtain ⟨f,u,k,hm,hv,hu,hs,hk⟩ := h
  obtain ⟨B,hB,he,hf⟩ := hs.observation ha hb hu hv
  constructor
  · refine ⟨_,hB,he,?_⟩
    filter_upwards [hf,hk] with x hx ht
    intro t
    exact le_of_tendsto (ht t).abs (Eventually.of_forall fun j ↦ hx (k t j))
  obtain ⟨C,hj,hh,hall⟩ := hs.iid S hn ha hb hu hm hv
  have hC : MemLp (fun ω ↦ |C ω|) 2 P := by
    have hmeas := Real.continuous_sqrt.comp_aestronglyMeasurable hj.aestronglyMeasurable
    simp only [Real.sqrt_sq_eq_abs] at hmeas
    exact (memLp_two_iff_integrable_sq hmeas).mpr (by simpa only [sq_abs] using hj)
  refine ⟨_,hC,by simpa only [sq_abs] using hh,?_⟩
  have ht (i : ℕ) : ∀ᵐ ω ∂P, ∀ t,
      Tendsto (fun j ↦ f (k t j) (S.obs i ω)) atTop (𝓝 (g t (S.obs i ω))) := by
    have hl := hk
    rw [← (S.law i).map_eq] at hl
    exact ae_of_ae_map (S.law i).aemeasurable hl
  filter_upwards [hall, ae_all_iff.mpr ht] with ω hω hw
  intro t
  have hmean := tendsto_integral_of_dominated_convergence B
    (fun j ↦ (hm (k t j)).aestronglyMeasurable) (hB.integrable one_le_two)
    (fun j ↦ hf.mono fun _ hx ↦ hx (k t j)) (hk.mono fun _ hx ↦ hx t)
  have hsum := tendsto_finsetSum (range n) fun i _ ↦ hw i t
  exact le_of_tendsto (((hsum.sub (hmean.const_mul (n : ℝ))).const_mul (Real.sqrt n)⁻¹).abs)
    (Eventually.of_forall fun j ↦ (hω (k t j)).trans (le_abs_self _))

section Ordered
open TopologicalSpace
variable {I : Type*} [LinearOrder I] [TopologicalSpace I] [SecondCountableTopology I]
    [Nonempty I] {a b : ℝ} {g : ι → X → ℝ} {f : I → X → ℝ} {u : I → Lp ℝ 2 ν}

omit [IsProbabilityMeasure ν] in
/-- A continuous family covering the trials, with L² total variation at most b.
The cover can be larger than the trial set, for example a closed interval. -/
theorem pathBound_of_variation
    (hm : ∀ i, Measurable (f i)) (hv : ∀ i, ⇑(u i) =ᵐ[ν] f i)
    (hu : ∀ i, ‖u i‖ ≤ a)
    (hvar : ∀ y : ℕ → I, Monotone y → ∀ m : ℕ,
      ∑ i ∈ range m, ‖u (y (i+1)) - u (y i)‖ ≤ b)
    (hc : ∀ᵐ x ∂ν, Continuous (fun t ↦ f t x))
    (cover : ∀ t, ∃ i, g t = f i) : PathBound ν g a b := by
  obtain ⟨y,hy⟩ := exists_dense_seq I
  choose z hz using cover
  have hd (t : ι) : ∃ k : ℕ → ℕ, Tendsto (y ∘ k) atTop (𝓝 (z t)) := by
    obtain ⟨v,hv',ht⟩ := mem_closure_iff_seq_limit.mp (hy (z t))
    choose k hk using hv'
    exact ⟨k,by rwa [show y ∘ k = v from funext hk]⟩
  choose k hk using hd
  refine ⟨f ∘ y,u ∘ y,k,fun i ↦ hm _,fun i ↦ hv _,fun i ↦ hu _,?_,?_⟩
  · intro s
    let m := s.sup id
    let w := fun i : Fin (m+1) ↦ y i.val
    let e := Tuple.sort w
    let j (i : ℕ) : Fin (m+1) := ⟨min i m, by omega⟩
    let l (i : ℕ) := (e (j i)).val
    have hx : Monotone (y ∘ l) := (Tuple.monotone_sort w).comp
      (show Monotone j from fun _ _ hij ↦ min_le_min_right _ hij)
    refine ⟨l,m,?_,hvar _ hx m⟩
    intro i hi
    have him : i ≤ m := le_sup (f := id) hi
    let p := e.symm ⟨i, by omega⟩
    have hpm : p.val ≤ m := Nat.le_of_lt_succ p.isLt
    have he : j p.val = p := Fin.ext (min_eq_left hpm)
    exact ⟨p.val,hpm,by unfold l; rw [he]; simp [p]⟩
  filter_upwards [hc] with x hx
  intro t
  rw [hz t]
  exact (hx.tendsto _).comp (hk t)

omit [IsProbabilityMeasure ν] in
/-- Sorting costs at most the diameter of the scalar parameter interval. -/
theorem pathBound_of_scalar {R A : ℝ} (hA : 0 ≤ A)
    (hm : ∀ i, Measurable (f i)) (hv : ∀ i, ⇑(u i) =ᵐ[ν] f i)
    (hu : ∀ i, ‖u i‖ ≤ a)
    {z : I → ℝ} (hz : Monotone z) (hr : ∀ i, |z i| ≤ R)
    (hl : ∀ i j, ‖u i - u j‖ ≤ A * |z i - z j|)
    (hc : ∀ᵐ x ∂ν, Continuous (fun t ↦ f t x))
    (cover : ∀ t, ∃ i, g t = f i) : PathBound ν g a (A * (2 * R)) := by
  refine pathBound_of_variation hm hv hu ?_ hc cover
  intro y hy m
  have hs (i : ℕ) : ‖u (y (i+1)) - u (y i)‖ ≤ A * (z (y (i+1)) - z (y i)) := by
    simpa only [abs_of_nonneg (sub_nonneg.mpr (hz (hy (Nat.le_succ i))))] using hl (y (i+1)) (y i)
  refine (sum_le_sum fun i _ ↦ hs i).trans ?_
  rw [← mul_sum, sum_range_sub (fun i ↦ z (y i))]
  apply mul_le_mul_of_nonneg_left _ hA
  linarith [(abs_le.mp (hr (y m))).2, (abs_le.mp (hr (y 0))).1]

end Ordered

variable {μ : Measure X} {p : X → ℝ} {Q : Set (X → ℝ)}
    {T : Submodule ℝ (Lp ℝ 2 μ)} [T.HasOrthogonalProjection] {d : ℕ}
    {s : X → EuclideanSpace ℝ (Fin d)} {a : (X → ℝ) → EuclideanSpace ℝ (Fin d)}
local notation "V" => EuclideanSpace ℝ (Fin d)

/-- Observed residuals on each small Hellinger ball admit a full traversal
of length O(r) and individual norm o(r). No VC or paired supremum input. -/
def LocalPath (μ ν : Measure X) (p : X → ℝ) (Q : Set (X → ℝ))
    (s : X → V) (a : (X → ℝ) → V) : Prop :=
  ∃ C : ℝ, 0 ≤ C ∧ ∀ t : ℝ, 0 < t → ∃ ρ : ℝ, 0 < ρ ∧ ∀ r : ℝ, 0 < r → r ≤ ρ →
    PathBound ν (localClass μ p Q s a r) (t * r) (C * r)

omit [IsProbabilityMeasure ν] in
theorem FlatModel.empirical_of_path (H : FlatModel μ ν p Q s a T)
    (S : IIDSample P ν) (J : V →ₗᵢ[ℝ] Lp ℝ 2 μ)
    (hj : ∀ u, J u ∈ T) (hc : ∀ u : V, (∫ x, ⟪s x, u⟫ ∂ν) = 0)
    (ha : ∀ q ∈ Q, J (a q) = T.starProjection (chord μ p q))
    (h : LocalPath μ ν p Q s a) :
    EmpiricalSmall S μ p Q (fun n ω ↦ J (normalizedScore S s n ω)) := by
  have : IsProbabilityMeasure ν := (S.law 0).isProbabilityMeasure_iff.mp inferInstance
  apply H.empirical_of_residual S J hj hc ha
  intro ε hε
  obtain ⟨C,hC,hpath⟩ := h
  let t := min 1 (ε ^ 2 / (1 + 2*C))
  have ht : 0 < t := by unfold t; positivity
  have ht' : t ^ 2 + 2 * t * C ≤ ε ^ 2 := by
    have h1 : t ≤ 1 := min_le_left _ _
    have h2 : t * (1 + 2*C) ≤ ε ^ 2 := (le_div_iff₀ (by positivity)).mp (min_le_right _ _)
    nlinarith
  obtain ⟨ρ,hρ,hs⟩ := hpath t ht
  refine ⟨ρ,hρ,fun r hr hrρ n hn ↦ ?_⟩
  obtain ⟨B,hi,he,hd⟩ := ((hs r hr hrρ).maximal (by positivity) (by positivity) S hn).2
  have hi' : MemLp (fun ω ↦ |B ω|) 2 P := hi.abs
  have hmean : (∫ ω, |B ω| ∂P) ≤ ε * r := by
    have hv := variance_nonneg (fun ω ↦ |B ω|) P
    rw [variance_eq_sub hi'] at hv
    simp only [Pi.pow_apply, sq_abs] at hv
    apply le_of_sq_le_sq _ (by positivity)
    refine (sub_nonneg.mp hv).trans (he.trans ?_)
    convert mul_le_mul_of_nonneg_right ht' (sq_nonneg r) using 1 <;> ring
  refine ⟨fun ω ↦ Real.sqrt n * |B ω|, (hi'.integrable one_le_two).const_mul _,
    Eventually.of_forall fun ω ↦ by positivity, ?_, ?_⟩
  · rw [integral_const_mul]
    exact (mul_le_mul_of_nonneg_left hmean (Real.sqrt_nonneg _)).trans_eq (by ring)
  filter_upwards [hd] with ω hω
  intro q hq hdist
  have hle := (hω ⟨q,hq,hdist⟩).trans (le_abs_self _)
  rw [iidProcess, abs_mul, abs_of_pos (by positivity : 0 < (Real.sqrt n)⁻¹)] at hle
  exact (inv_mul_le_iff₀ (by positivity : 0 < Real.sqrt n)).mp hle

omit [IsProbabilityMeasure ν] in
/-- Gaussian limit from a single local residual path. -/
theorem FlatModel.gaussian_of_path [MeasurableSpace (Lp ℝ 2 μ)] [BorelSpace (Lp ℝ 2 μ)]
    [SecondCountableTopology (Lp ℝ 2 μ)] (H : FlatModel μ ν p Q s a T)
    (S : IIDSample P ν) (hp : p ∈ Q) (J : V →ₗᵢ[ℝ] Lp ℝ 2 μ)
    (hc : ∀ u : V, (∫ x, ⟪s x, u⟫ ∂ν) = 0)
    (hreach : ∀ u : V, ∀ δ : ℝ, 0 < δ → ∀ᶠ n : ℕ in atTop,
      ∃ q ∈ Q, ‖scaled μ p n q - J u‖ < δ)
    (hj : ∀ u, J u ∈ T) (ha : ∀ q ∈ Q, J (a q) = T.starProjection (chord μ p q))
    (h : LocalPath μ ν p Q s a)
    {fit : ℕ → Ω → X → ℝ}
    (hcons : ∀ ρ η : ℝ, 0 < ρ → 0 < η → ∀ᶠ n : ℕ in atTop,
      P.real {ω | ρ ^ 2 < hellingerSq μ p (fit n ω)} < η)
    (hf : ∀ δ η : ℝ, 0 < δ → 0 < η → ∀ᶠ n : ℕ in atTop,
      P.real {ω | ¬ Compares S p Q n ω (fit n ω) δ} < η)
    (hm : ∀ n, AEMeasurable (fun ω ↦ scaled μ p n (fit n ω)) P) :
    TendstoInDistribution (fun n ω ↦ scaled μ p n (fit n ω)) atTop J (fun _ ↦ P)
      (multivariateGaussian (0 : V) 1) := by
  exact H.gaussian_of_empirical S hp J hc hreach
    (H.empirical_of_path S J hj hc ha h) hcons hf hm

section Root
omit [IsProbabilityMeasure ν]

/-- The same contraction works on increments, including moving supports. -/
theorem observed_norm (hp : Measurable p) (hn : ∀ x, 0 ≤ p x)
    (hl : ν = μ.withDensity fun x ↦ ENNReal.ofReal (p x))
    {u : Lp ℝ 2 μ} {v : Lp ℝ 2 ν} (hv : ∀ᵐ x ∂ν, v x = u x / Real.sqrt (p x)) :
    ‖v‖ ≤ ‖u‖ := by
  apply le_of_sq_le_sq _ (norm_nonneg _)
  rw [norm_sq_integral, norm_sq_integral]
  have he := (observed_envelope hp hn (Lp.memLp u).integrable_sq).2
  rw [← hl] at he
  refine le_trans (le_of_eq (integral_congr_ae ?_)) he
  filter_upwards [hv] with x hx using congrArg (· ^ 2) hx

theorem PathBound.observe {g G : ι → X → ℝ} {b c : ℝ}
    (h : PathBound μ g b c) (hp : Measurable p) (hn : ∀ x, 0 ≤ p x)
    (hl : ν = μ.withDensity fun x ↦ ENNReal.ofReal (p x))
    (he : ∀ᵐ x ∂ν, ∀ t, G t x = g t x / Real.sqrt (p x)) :
    PathBound ν G b c := by
  obtain ⟨f,u,k,hm,hv,hu,hs,hk⟩ := h
  let F := fun i x ↦ f i x / Real.sqrt (p x)
  have hF (i) : Measurable (F i) := (hm i).div hp.sqrt
  have hi (i) : MemLp (F i) 2 ν := by
    have hf : MemLp (f i) 2 μ := (Lp.memLp (u i)).ae_eq (hv i)
    apply (memLp_two_iff_integrable_sq (hF i).aestronglyMeasurable).mpr
    rw [hl]
    exact (observed_envelope hp hn hf.integrable_sq).1
  let v := fun i ↦ (hi i).toLp _
  have hw (i) : ∀ᵐ x ∂ν, v i x = u i x / Real.sqrt (p x) := by
    have hvi : ⇑(u i) =ᵐ[ν] f i := by
      rw [hl]
      exact (ae_withDensity_iff hp.ennreal_ofReal).mpr ((hv i).mono fun _ hx _ ↦ hx)
    filter_upwards [(hi i).coeFn_toLp,hvi] with x hx hy
    exact hx.trans (by rw [hy])
  refine ⟨F,v,k,hF,fun i ↦ (hi i).coeFn_toLp,
    fun i ↦ (observed_norm hp hn hl (hw i)).trans (hu i),?_,?_⟩
  · apply hs.contract
    intro i j
    apply observed_norm hp hn hl
    have hsub : ⇑(u i - u j) =ᵐ[ν] ⇑(u i) - ⇑(u j) := by
      rw [hl]
      exact (ae_withDensity_iff hp.ennreal_ofReal).mpr
        ((Lp.coeFn_sub (u i) (u j)).mono fun _ hx _ ↦ hx)
    filter_upwards [hsub,Lp.coeFn_sub (v i) (v j),hw i,hw j] with x hx hy h1 h2
    simp only [hx,hy,Pi.sub_apply,h1,h2,sub_div]
  have hk' : ∀ᵐ x ∂ν, ∀ t, Tendsto (fun j ↦ f (k t j) x) atTop (𝓝 (g t x)) := by
    rw [hl]
    exact (ae_withDensity_iff hp.ennreal_ofReal).mpr (hk.mono fun _ hx _ ↦ hx)
  filter_upwards [hk',he] with x hx hy
  intro t
  rw [hy t]
  exact (hx t).div_const _

/-- The full residual path is measured before division on observed support. -/
def RootPath (μ : Measure X) (p : X → ℝ) (Q : Set (X → ℝ))
    (s : X → V) (a : (X → ℝ) → V) : Prop :=
  ∃ C : ℝ, 0 ≤ C ∧ ∀ t : ℝ, 0 < t → ∃ ρ : ℝ, 0 < ρ ∧ ∀ r : ℝ, 0 < r → r ≤ ρ →
    PathBound μ (fun q : {q ∈ Q | hellingerSq μ p q ≤ r ^ 2} ↦
      residual p q.val (tangentValue p s a q.val)) (t * r) (C * r)

/-- One deterministic check supplies the flatness field of FlatModel
and the path hypothesis of FlatModel.gaussian_of_path. -/
theorem RootPath.controls (h : RootPath μ p Q s a)
    (hp : Measurable p) (hn : ∀ x, 0 ≤ p x) (hq : ∀ q ∈ Q, ∀ x, 0 ≤ q x)
    (hl : ν = μ.withDensity fun x ↦ ENNReal.ofReal (p x)) :
    UniformFlat μ p Q (tangentValue p s a) ∧ LocalPath μ ν p Q s a := by
  obtain ⟨C,hC,hpath⟩ := h
  constructor
  · intro ε hε
    let t := min 1 (ε / (1 + 2*C))
    have ht : 0 < t := by unfold t; positivity
    have ht' : t ^ 2 + 2 * t * C ≤ ε := by
      have h1 : t ≤ 1 := min_le_left _ _
      have h2 : t * (1 + 2*C) ≤ ε := (le_div_iff₀ (by positivity)).mp (min_le_right _ _)
      nlinarith
    obtain ⟨ρ,hρ,hs⟩ := hpath t ht
    refine ⟨ρ,hρ,fun r hr hrρ ↦ ?_⟩
    obtain ⟨f,u,k,_,hv,hu,hshort,hk⟩ := hs r hr hrρ
    obtain ⟨B,hB,hmean,hdom⟩ := hshort.observation (by positivity) (by positivity) hu hv
    refine ⟨B,hB.integrable_sq,hmean.trans ?_,?_⟩
    · convert mul_le_mul_of_nonneg_right ht' (sq_nonneg r) using 1
      ring
    filter_upwards [hdom,hk] with x hx hy
    intro q hmem hd
    let i : {q ∈ Q | hellingerSq μ p q ≤ r ^ 2} := ⟨q,hmem,hd⟩
    exact le_of_tendsto (hy i).abs (Eventually.of_forall fun j ↦ hx (k i j))
  refine ⟨C,hC,fun t ht ↦ ?_⟩
  obtain ⟨ρ,hρ,hs⟩ := hpath t ht
  refine ⟨ρ,hρ,fun r hr hrρ ↦ (hs r hr hrρ).observe hp hn hl ?_⟩
  rw [hl]
  apply (ae_withDensity_iff hp.ennreal_ofReal).mpr
  exact ae_of_all _ fun x hx q ↦ observed_residual p q.val s a
    (ENNReal.ofReal_ne_zero_iff.mp hx) (hq q.val q.property.1 x)

end Root
end Asymptotics.Intrinsic
end
