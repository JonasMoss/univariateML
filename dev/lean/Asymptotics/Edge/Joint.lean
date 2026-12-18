module

public import Asymptotics.Basic.Limit
import Mathlib.Analysis.Complex.Trigonometric
import Mathlib.Probability.Independence.CharacteristicFunction
import Mathlib.MeasureTheory.Integral.Prod
public import Mathlib.MeasureTheory.Measure.Prokhorov
public import Mathlib.MeasureTheory.Constructions.BorelSpace.ContinuousMap
public import Mathlib.Topology.ContinuousMap.SecondCountableSpace
import Mathlib.MeasureTheory.Measure.FiniteMeasureProd
import Mathlib.MeasureTheory.Measure.LevyConvergence

/-!
# Joint endpoint processes and regular scores

Two triangular arrays of endpoint processes and a regular score can be
computed on the same observations. Their marginal weak limits combine into
a product law when the one-observation mixed first moments decay fast enough.
The spaces may be separable Banach spaces, e.g. continuous paths on compact
parameter windows. Tightness comes from the marginal limits.

## Deviations

The convergence of each marginal process is an input. The moment condition
is sufficient, and is imposed on linear projections of individual summands.
For a moving support a process must first be represented in a fixed space,
e.g. by clipping singularities on a chosen window.
-/

set_option linter.style.header false

public section
open Set Filter Topology MeasureTheory ProbabilityTheory BoundedContinuousFunction
namespace Asymptotics.Edge.Joint

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {ν : Measure ℝ} [IsProbabilityMeasure ν]

/-- The characteristic factor `exp(i x)`. -/
@[expose] noncomputable def phase (x : ℝ) : ℂ := Complex.exp (Complex.I * (x : ℂ))

theorem phase_add (x y : ℝ) : phase (x+y) = phase x * phase y := by
  simp [phase, mul_add, Complex.exp_add]

@[simp] theorem norm_phase (x : ℝ) : ‖phase x‖ = 1 := by
  simp [phase,Complex.norm_exp,Complex.mul_re]

theorem phase_bound (x : ℝ) : ‖phase x-1‖ ≤ |x| := by
  exact Real.norm_exp_I_mul_ofReal_sub_one_le

theorem phase_measurable : Measurable phase := by unfold phase; fun_prop

theorem phase_integrable {f : ℝ → ℝ} (hf : Measurable f) :
    Integrable (fun x ↦ phase (f x)) ν :=
  ⟨(phase_measurable.comp hf).aestronglyMeasurable,
    HasFiniteIntegral.of_bounded (ae_of_all _ (fun x ↦ (norm_phase (f x)).le))⟩

/-- A uniform covariance bound for characteristic factors. No second
moment of either individual score is required. -/
theorem phase_cov_bound {f g : ℝ → ℝ} (hf : Measurable f) (hg : Measurable g)
    (hfi : Integrable f ν) (hgi : Integrable g ν)
    (hfg : Integrable (fun x ↦ |f x| * |g x|) ν) (u v : ℝ) :
    ‖(∫ x, phase (u*f x+v*g x) ∂ν) -
      (∫ x, phase (u*f x) ∂ν)*(∫ x, phase (v*g x) ∂ν)‖ ≤
      |u| * |v| *((∫ x, |f x| * |g x| ∂ν) +
        (∫ x, |f x| ∂ν)*(∫ x, |g x| ∂ν)) := by
  let A := fun x ↦ phase (u*f x)
  let B := fun x ↦ phase (v*g x)
  have ha : Integrable A ν := phase_integrable (hf.const_mul _)
  have hb : Integrable B ν := phase_integrable (hg.const_mul _)
  have hab : Integrable (fun x ↦ A x*B x) ν := by
    dsimp [A,B]
    simp_rw [← phase_add]
    exact phase_integrable ((hf.const_mul _).add (hg.const_mul _))
  let A' := fun x ↦ A x-1
  let B' := fun x ↦ B x-1
  have ha' : Integrable A' ν := ha.sub (integrable_const 1)
  have hb' : Integrable B' ν := hb.sub (integrable_const 1)
  have hab' : Integrable (fun x ↦ A' x*B' x) ν := by
    have h := ((hab.sub ha).sub hb).add (integrable_const (1:ℂ))
    apply h.congr
    exact ae_of_all _ fun x ↦ by dsimp [A',B']; ring
  have he : (∫ x, phase (u*f x+v*g x) ∂ν) -
      (∫ x, A x ∂ν)*(∫ x, B x ∂ν) =
      (∫ x, A' x*B' x ∂ν) -
      (∫ x, A' x ∂ν)*(∫ x, B' x ∂ν) := by
    simp_rw [phase_add]
    change (∫ x, A x*B x ∂ν) - _ = _
    have he' : (fun x ↦ A' x*B' x) = fun x ↦ A x*B x-A x-B x+1 := by
      funext x; dsimp [A',B']; ring
    rw [he',integral_add (f := fun x ↦ A x*B x-A x-B x) (g := fun _ ↦ (1:ℂ)) ((hab.sub ha).sub hb) (integrable_const (1:ℂ)),
      integral_sub (f := fun x ↦ A x*B x-A x) (g := B) (hab.sub ha) hb,integral_sub (f := fun x ↦ A x*B x) (g := A) hab ha]
    unfold A' B'
    rw [integral_sub ha (integrable_const 1),integral_sub hb (integrable_const 1),
      integral_const]
    simp only [probReal_univ,one_smul]
    ring
  change ‖(∫ x, phase (u*f x+v*g x) ∂ν) - (∫ x,A x ∂ν)*(∫ x,B x ∂ν)‖ ≤ _
  rw [he]
  have hA x : ‖A' x‖ ≤ |u| * |f x| := by
    dsimp [A',A]
    simpa only [abs_mul] using phase_bound (u*f x)
  have hB x : ‖B' x‖ ≤ |v| * |g x| := by
    dsimp [B',B]
    simpa only [abs_mul] using phase_bound (v*g x)
  have haB : ‖∫ x,A' x ∂ν‖ ≤ |u| *(∫ x,|f x| ∂ν) := by
    apply (norm_integral_le_integral_norm _).trans
    rw [← integral_const_mul]
    exact integral_mono ha'.norm (hfi.abs.const_mul _) hA
  have hbB : ‖∫ x,B' x ∂ν‖ ≤ |v| *(∫ x,|g x| ∂ν) := by
    apply (norm_integral_le_integral_norm _).trans
    rw [← integral_const_mul]
    exact integral_mono hb'.norm (hgi.abs.const_mul _) hB
  have habB : ‖∫ x,A' x*B' x ∂ν‖ ≤ |u| * |v| *(∫ x,|f x| * |g x| ∂ν) := by
    apply (norm_integral_le_integral_norm _).trans
    rw [← integral_const_mul]
    apply integral_mono hab'.norm (hfg.const_mul _)
    intro x
    change ‖A' x*B' x‖ ≤ _
    rw [norm_mul]
    calc
      _ ≤ (|u| * |f x|)*(|v| * |g x|) := mul_le_mul (hA x) (hB x) (norm_nonneg _) (by positivity)
      _ = _ := by ring
  calc
    _ ≤ ‖∫ x,A' x*B' x ∂ν‖ + ‖(∫ x,A' x ∂ν)*(∫ x,B' x ∂ν)‖ := norm_sub_le _ _
    _ ≤ _ := by
      rw [norm_mul]
      have h := mul_le_mul haB hbB (norm_nonneg _) (mul_nonneg (abs_nonneg _)
        (integral_nonneg fun _ ↦ abs_nonneg _))
      nlinarith

@[expose] noncomputable def crossMoment (ν : Measure ℝ) (f g : ℝ → ℝ) :=
  (∫ x, |f x| * |g x| ∂ν) + (∫ x, |f x| ∂ν)*(∫ x, |g x| ∂ν)

theorem phase_mean_norm_le {f : ℝ → ℝ} (hf : Measurable f) :
    ‖∫ x, phase (f x) ∂ν‖ ≤ 1 := by
  apply (norm_integral_le_integral_norm _).trans
  simp only [norm_phase,integral_const,probReal_univ,smul_eq_mul,one_mul,le_refl]


theorem pow_close (a b : ℂ) (ha : ‖a‖ ≤ 1) (hb : ‖b‖ ≤ 1) (n : ℕ) :
    ‖a^n-b^n‖ ≤ (n:ℝ)*‖a-b‖ := by
  induction n with
  | zero => simp
  | succ n ih =>
    rw [pow_succ,pow_succ,show a^n*a-b^n*b = (a^n-b^n)*a+b^n*(a-b) by ring]
    calc
      _ ≤ ‖(a^n-b^n)*a‖+‖b^n*(a-b)‖ := norm_add_le _ _
      _ ≤ (n:ℝ)*‖a-b‖+‖a-b‖ := by
        rw [norm_mul,norm_mul,norm_pow]
        exact add_le_add ((mul_le_of_le_one_right (norm_nonneg _) ha).trans ih)
          (mul_le_of_le_one_left (norm_nonneg _) (pow_le_one₀ (norm_nonneg _) hb))
      _ = _ := by push_cast; ring

theorem iid_phase_power (s : IIDSample P ν) {k : ℝ → ℝ}
    (hk : Measurable k) (n : ℕ) :
    (∫ ω, phase (∑ i ∈ Finset.range n,k (s.obs i ω)) ∂P) =
      (∫ x, phase (k x) ∂ν)^n := by
  let X (i : Fin n) := k ∘ s.obs i
  have hXi (i : Fin n) : AEMeasurable (X i) P := hk.comp_aemeasurable (s.law i).aemeasurable
  have hXind := (s.independent.comp (fun _ ↦ k) (fun _ ↦ hk)).precomp
    (g := fun i : Fin n ↦ (i:ℕ)) Fin.val_injective
  have hsum : AEMeasurable (fun ω ↦ ∑ i : Fin n,X i ω) P :=
    Finset.aemeasurable_fun_sum _ fun i _ ↦ hXi i
  have h := congrFun (hXind.charFun_map_fun_sum_eq_prod hXi) (1:ℝ)
  have hchar (i : Fin n) : charFun (P.map (X i)) 1 = ∫ x,phase (k x) ∂ν := by
    rw [charFun_apply_real,integral_map (hXi i) (by fun_prop)]
    simp only [Complex.ofReal_one,one_mul]
    have he : (fun ω ↦ Complex.exp ((X i ω:ℂ)*Complex.I)) =
        fun ω ↦ phase (k (s.obs i ω)) := by
      funext ω; unfold phase X; rw [mul_comm]; rfl
    rw [he]
    exact (s.law i).integral_comp (phase_measurable.comp hk).aestronglyMeasurable
  rw [charFun_apply_real,integral_map hsum (by fun_prop)] at h
  simp only [Complex.ofReal_one,one_mul] at h
  rw [Finset.prod_apply] at h
  simp_rw [hchar] at h
  rw [Finset.prod_const,Finset.card_univ,Fintype.card_fin] at h
  convert h using 2
  funext ω
  unfold phase
  rw [mul_comm]
  congr 2
  rw [← Fin.sum_univ_eq_sum_range (fun i ↦ k (s.obs i ω))]
  rfl

/-- A scalar row sum with rate `u`. -/
@[expose] noncomputable def rowSum (s : IIDSample P ν) (f : ℝ → ℝ) (u : ℕ → ℝ) (n : ℕ) (ω : Ω) :=
  u n * ∑ i ∈ Finset.range n,f (s.obs i ω)

variable {E F G : Type*}
  [NormedAddCommGroup E] [NormedSpace ℝ E] [MeasurableSpace E] [BorelSpace E]
  [CompleteSpace E] [SecondCountableTopology E]
  [NormedAddCommGroup F] [NormedSpace ℝ F] [MeasurableSpace F] [BorelSpace F]
  [CompleteSpace F] [SecondCountableTopology F]
  [NormedAddCommGroup G] [NormedSpace ℝ G] [MeasurableSpace G] [BorelSpace G]
  [CompleteSpace G] [SecondCountableTopology G]

/-- Tightness allows the characteristic-function argument in Banach spaces. -/
theorem tendsto_of_tight_dual {μ : ℕ → ProbabilityMeasure E} {Q : ProbabilityMeasure E}
    (ht : IsTightMeasureSet (range fun n ↦ (μ n : Measure E)))
    (hc : ∀ L : StrongDual ℝ E, Tendsto (fun n ↦ charFunDual (μ n) L)
      atTop (𝓝 (charFunDual Q L))) :
    Tendsto μ atTop (𝓝 Q) := by
  refine (Filter.tendsto_iff_ultrafilter _ _ _).2 fun U hU ↦ ?_
  have hK : IsCompact (closure (range μ)) := by
    apply isCompact_closure_of_isTightMeasureSet
    simpa [Set.range] using ht
  obtain ⟨R, -, hR : Tendsto _ _ _⟩ := hK.ultrafilter_le_nhds (U.map μ)
    (.trans (by simp) (monotone_principal subset_closure))
  suffices R = Q by rwa [← this]
  apply Subtype.ext
  change (R : Measure E) = (Q : Measure E)
  let : IsProbabilityMeasure (Q : Measure E) := Q.property
  let : IsProbabilityMeasure (R : Measure E) := R.property
  apply Measure.ext_of_charFunDual
  funext L
  rw [ProbabilityMeasure.tendsto_iff_forall_integral_rclike_tendsto ℂ] at hR
  exact tendsto_nhds_unique (hR (probCharDual L)) ((hc L).comp hU)

variable {Q : Measure E} [IsProbabilityMeasure Q]
  {R : Measure F} [IsProbabilityMeasure R]
  {T : Measure G} [IsProbabilityMeasure T]

/-- Marginal limits give joint tightness, so it suffices to identify the
joint transforms. -/
theorem joint_of_dual {X : ℕ → Ω → E} {Y : ℕ → Ω → F}
    (hX : TendstoInDistribution X atTop id (fun _ ↦ P) Q)
    (hY : TendstoInDistribution Y atTop id (fun _ ↦ P) R)
    (hc : ∀ L : StrongDual ℝ (E × F), Tendsto
      (fun n ↦ charFunDual (P.map (fun w ↦ (X n w, Y n w))) L)
      atTop (𝓝 (charFunDual (Q.prod R) L))) :
    TendstoInDistribution (fun n w ↦ (X n w, Y n w)) atTop id (fun _ ↦ P) (Q.prod R) := by
  have hm n := (hX.forall_aemeasurable n).prodMk (hY.forall_aemeasurable n)
  refine ⟨hm, aemeasurable_id, ?_⟩
  apply tendsto_of_tight_dual
  · apply IsTightMeasureSet.prodMk
    · apply IsTightMeasureSet.subset
        (isTightMeasureSet_of_isCompact_closure hX.tendsto.isCompact_insert_range.closure)
      rintro m ⟨_, ⟨n, rfl⟩, rfl⟩
      refine ⟨_, Or.inr ⟨n, rfl⟩, ?_⟩
      symm
      change (P.map (fun w ↦ (X n w, Y n w))).map Prod.fst = _
      rw [AEMeasurable.map_map_of_aemeasurable measurable_fst.aemeasurable (hm n)]
      rfl
    · apply IsTightMeasureSet.subset
        (isTightMeasureSet_of_isCompact_closure hY.tendsto.isCompact_insert_range.closure)
      rintro m ⟨_, ⟨n, rfl⟩, rfl⟩
      refine ⟨_, Or.inr ⟨n, rfl⟩, ?_⟩
      symm
      change (P.map (fun w ↦ (X n w, Y n w))).map Prod.snd = _
      rw [AEMeasurable.map_map_of_aemeasurable measurable_snd.aemeasurable (hm n)]
      rfl
  · intro L
    change Tendsto _ _ (𝓝 (charFunDual ((Q.prod R).map id) L))
    rw [Measure.map_id]
    exact hc L

/-- Normalizations and centering are included in each summand. -/
@[expose] noncomputable def rows (s : IIDSample P ν) (f : ℕ → ℝ → E) (n : ℕ) (w : Ω) : E :=
  ∑ i ∈ Finset.range n, f n (s.obs i w)

omit [CompleteSpace E] in
theorem rows_dual (s : IIDSample P ν) {f : ℕ → ℝ → E} {n : ℕ}
    (hf : Measurable (f n)) (L : StrongDual ℝ E) :
    charFunDual (P.map (rows s f n)) L = (∫ x, phase (L (f n x)) ∂ν) ^ n := by
  have hm : AEMeasurable (rows s f n) P :=
    Finset.aemeasurable_fun_sum _ fun i _ ↦ hf.comp_aemeasurable (s.law i).aemeasurable
  rw [charFunDual_apply, integral_map hm (by fun_prop)]
  rw [← iid_phase_power s (k := fun x ↦ L (f n x)) (L.continuous.measurable.comp hf) n]
  apply integral_congr_ae
  exact ae_of_all _ fun w ↦ by simp [rows, map_sum, phase, mul_comm]

omit [CompleteSpace E] in
theorem rows_limit (s : IIDSample P ν) {f : ℕ → ℝ → E}
    (hf : ∀ n, Measurable (f n))
    (hX : TendstoInDistribution (rows s f) atTop id (fun _ ↦ P) Q)
    (L : StrongDual ℝ E) :
    Tendsto (fun n ↦ (∫ x, phase (L (f n x)) ∂ν) ^ n) atTop (𝓝 (charFunDual Q L)) := by
  have h := (ProbabilityMeasure.tendsto_iff_forall_integral_rclike_tendsto ℂ).mp hX.tendsto
  have hc := h (probCharDual L)
  change Tendsto (fun n ↦ charFunDual (P.map (rows s f n)) L)
    atTop (𝓝 (charFunDual (Q.map id) L)) at hc
  simp_rw [Measure.map_id, rows_dual s (hf _) L] at hc
  exact hc

/-- First absolute moments suffice within each row. Only mixed products
are required to have a small integral. -/
structure Small (ν : Measure ℝ) (f g : ℕ → ℝ → ℝ) : Prop where
  left : ∀ n, Integrable (f n) ν
  right : ∀ n, Integrable (g n) ν
  prod : ∀ n, Integrable (fun x ↦ |f n x| * |g n x|) ν
  decay : Tendsto (fun n : ℕ ↦ (n : ℝ) * crossMoment ν (f n) (g n)) atTop (𝓝 0)

omit [IsProbabilityMeasure ν] in
theorem Small.add_right {f g h : ℕ → ℝ → ℝ}
    (hg : Small ν f g) (hh : Small ν f h) :
    Small ν f (fun n x ↦ g n x + h n x) := by
  have hi n := (hg.right n).add (hh.right n)
  have hle n x : |f n x| * |g n x + h n x| ≤ |f n x| * |g n x| + |f n x| * |h n x| := by
    rw [← mul_add]
    exact mul_le_mul_of_nonneg_left (abs_add_le _ _) (abs_nonneg _)
  have hp n : Integrable (fun x ↦ |f n x| * |g n x + h n x|) ν := by
    refine ((hg.prod n).add (hh.prod n)).mono'
      ((hg.left n).abs.aestronglyMeasurable.mul (hi n).abs.aestronglyMeasurable) ?_
    exact ae_of_all _ fun x ↦ by simpa [Real.norm_eq_abs] using hle n x
  refine ⟨hg.left, hi, hp, ?_⟩
  have ht := hg.decay.add hh.decay
  rw [add_zero] at ht
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds ht
  · intro n
    unfold crossMoment
    exact mul_nonneg (Nat.cast_nonneg _) (add_nonneg (integral_nonneg fun _ ↦ by positivity)
      (mul_nonneg (integral_nonneg fun _ ↦ abs_nonneg _) (integral_nonneg fun _ ↦ abs_nonneg _)))
  intro n
  dsimp only
  rw [← mul_add]
  apply mul_le_mul_of_nonneg_left _ (Nat.cast_nonneg _)
  unfold crossMoment
  rw [add_add_add_comm, ← mul_add, ← integral_add (hg.prod n) (hh.prod n),
    ← integral_add (hg.right n).abs (hh.right n).abs]
  exact add_le_add (integral_mono (hp n) ((hg.prod n).add (hh.prod n)) (hle n))
    (mul_le_mul_of_nonneg_left
      (integral_mono (hi n).abs ((hg.right n).abs.add (hh.right n).abs) fun _ ↦ abs_add_le _ _)
      (integral_nonneg fun _ ↦ abs_nonneg _))

/-- Vanishing overlap for every pair of scalar tests. -/
@[expose] def Separated (ν : Measure ℝ) (f : ℕ → ℝ → E) (g : ℕ → ℝ → F) : Prop :=
  ∀ (L : StrongDual ℝ E) (M : StrongDual ℝ F),
    Small ν (fun n x ↦ L (f n x)) (fun n x ↦ M (g n x))

omit [IsProbabilityMeasure ν] [MeasurableSpace E] [BorelSpace E] [CompleteSpace E]
  [SecondCountableTopology E] [MeasurableSpace F] [BorelSpace F] [CompleteSpace F]
  [SecondCountableTopology F] [MeasurableSpace G] [BorelSpace G] [CompleteSpace G]
  [SecondCountableTopology G] in
theorem Separated.prodMk {f : ℕ → ℝ → E} {g : ℕ → ℝ → F} {h : ℕ → ℝ → G}
    (hfg : Separated ν f g) (hfh : Separated ν f h) :
    Separated ν f (fun n x ↦ (g n x, h n x)) := by
  intro L M
  have hs := (hfg L (M.comp (.inl ℝ F G))).add_right (hfh L (M.comp (.inr ℝ F G)))
  simpa only [← M.comp_inl_add_comp_inr] using hs

/-- Product limit of two triangular sums of the same iid observations. -/
theorem two (s : IIDSample P ν) {f : ℕ → ℝ → E} {g : ℕ → ℝ → F}
    (hf : ∀ n, Measurable (f n)) (hg : ∀ n, Measurable (g n))
    (hfg : Separated ν f g)
    (hX : TendstoInDistribution (rows s f) atTop id (fun _ ↦ P) Q)
    (hY : TendstoInDistribution (rows s g) atTop id (fun _ ↦ P) R) :
    TendstoInDistribution (fun n w ↦ (rows s f n w, rows s g n w)) atTop id
      (fun _ ↦ P) (Q.prod R) := by
  apply joint_of_dual hX hY
  intro L
  let A := L.comp (.inl ℝ E F)
  let B := L.comp (.inr ℝ E F)
  let a n x := A (f n x)
  let b n x := B (g n x)
  let α n := ∫ x, phase (a n x) ∂ν
  let β n := ∫ x, phase (b n x) ∂ν
  let γ n := ∫ x, phase (a n x + b n x) ∂ν
  have ha n : Measurable (a n) := A.continuous.measurable.comp (hf n)
  have hb n : Measurable (b n) := B.continuous.measurable.comp (hg n)
  have hs := hfg A B
  have hc (n : ℕ) :
      charFunDual (P.map (fun w ↦ (rows s f n w, rows s g n w))) L = γ n ^ n := by
    have he : (fun w ↦ (rows s f n w, rows s g n w)) =
        rows s (fun k x ↦ (f k x, g k x)) n := by
      funext w
      ext <;> simp [rows, Prod.fst_sum, Prod.snd_sum]
    rw [he, rows_dual s ((hf n).prodMk (hg n)) L]
    simp only [γ, a, b, A, B, ← L.comp_inl_add_comp_inr]
  simp_rw [hc, charFunDual_prod]
  have hprod := (rows_limit s hf hX A).mul (rows_limit s hg hY B)
  have hlim : Tendsto (fun n ↦ γ n ^ n - α n ^ n * β n ^ n) atTop (𝓝 0) := by
    rw [tendsto_iff_norm_sub_tendsto_zero]
    simp only [sub_zero]
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hs.decay
      (fun _ ↦ norm_nonneg _) ?_
    intro n
    have hαβ : ‖α n * β n‖ ≤ 1 := by
      rw [norm_mul]
      exact (mul_le_of_le_one_right (norm_nonneg _) (phase_mean_norm_le (hb n))).trans
        (phase_mean_norm_le (ha n))
    dsimp only
    rw [← mul_pow]
    apply (pow_close _ _ (phase_mean_norm_le ((ha n).add (hb n))) hαβ n).trans
    apply mul_le_mul_of_nonneg_left _ (Nat.cast_nonneg _)
    have H := phase_cov_bound (ha n) (hb n) (hs.left n) (hs.right n) (hs.prod n) 1 1
    simpa only [Pi.add_apply, abs_one, one_mul, α, β, γ, a, b, crossMoment] using H
  simpa only [sub_add_cancel, zero_add, α, β, a, b] using hlim.add hprod

/-- Joint convergence of two endpoint processes and a regular block.
All three laws arise from a common sample. -/
theorem two_endpoints_score (s : IIDSample P ν)
    {f : ℕ → ℝ → E} {g : ℕ → ℝ → F} {h : ℕ → ℝ → G}
    (hf : ∀ n, Measurable (f n)) (hg : ∀ n, Measurable (g n)) (hh : ∀ n, Measurable (h n))
    (hfg : Separated ν f g) (hfh : Separated ν f h) (hgh : Separated ν g h)
    (hX : TendstoInDistribution (rows s f) atTop id (fun _ ↦ P) Q)
    (hY : TendstoInDistribution (rows s g) atTop id (fun _ ↦ P) R)
    (hZ : TendstoInDistribution (rows s h) atTop id (fun _ ↦ P) T) :
    TendstoInDistribution (fun n w ↦ (rows s f n w, rows s g n w, rows s h n w)) atTop id
      (fun _ ↦ P) (Q.prod (R.prod T)) := by
  have he : rows s (fun k x ↦ (g k x, h k x)) =
      fun n w ↦ (rows s g n w, rows s h n w) := by
    funext n w
    ext <;> simp [rows, Prod.fst_sum, Prod.snd_sum]
  have hYZ := two s hg hh hgh hY hZ
  rw [← he] at hYZ
  have H := two s hf (fun n ↦ (hg n).prodMk (hh n)) (hfg.prodMk hfh) hX hYZ
  rwa [he] at H

omit [IsProbabilityMeasure ν] in
/-- Fixed integrable envelopes may have infinite second moments. -/
theorem Small.of_bound {f g : ℕ → ℝ → ℝ} {u v : ℕ → ℝ} {a b : ℝ → ℝ}
    (hf : ∀ n, Measurable (f n)) (hg : ∀ n, Measurable (g n))
    (ha : Integrable a ν) (hb : Integrable b ν)
    (hab : Integrable (fun x ↦ |a x| * |b x|) ν)
    (hfa : ∀ n, ∀ᵐ x ∂ν, |f n x| ≤ |u n| * |a x|)
    (hgb : ∀ n, ∀ᵐ x ∂ν, |g n x| ≤ |v n| * |b x|)
    (huv : Tendsto (fun n : ℕ ↦ (n : ℝ) * (|u n| * |v n|)) atTop (𝓝 0)) :
    Small ν f g := by
  have hi n : Integrable (f n) ν :=
    (ha.abs.const_mul _).mono' (hf n).aestronglyMeasurable (by simpa using hfa n)
  have hj n : Integrable (g n) ν :=
    (hb.abs.const_mul _).mono' (hg n).aestronglyMeasurable (by simpa using hgb n)
  have hle n : ∀ᵐ x ∂ν, |f n x| * |g n x| ≤ |u n| * |v n| * (|a x| * |b x|) := by
    filter_upwards [hfa n, hgb n] with x hx hy
    exact (mul_le_mul hx hy (abs_nonneg _) (by positivity)).trans_eq (by ring)
  have hp n : Integrable (fun x ↦ |f n x| * |g n x|) ν := by
    apply (hab.const_mul (|u n| * |v n|)).mono'
      ((hi n).abs.aestronglyMeasurable.mul (hj n).abs.aestronglyMeasurable)
    simpa [Real.norm_eq_abs] using hle n
  refine ⟨hi, hj, hp, ?_⟩
  have ht := huv.mul_const (crossMoment ν a b)
  rw [zero_mul] at ht
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds ht
  · intro n
    unfold crossMoment
    exact mul_nonneg (Nat.cast_nonneg _) (add_nonneg (integral_nonneg fun _ ↦ by positivity)
      (mul_nonneg (integral_nonneg fun _ ↦ abs_nonneg _) (integral_nonneg fun _ ↦ abs_nonneg _)))
  intro n
  dsimp only
  rw [mul_assoc]
  apply mul_le_mul_of_nonneg_left _ (Nat.cast_nonneg _)
  unfold crossMoment
  rw [mul_add, ← integral_const_mul (|u n| * |v n|), mul_mul_mul_comm (|u n|) (|v n|),
    ← integral_const_mul |u n|, ← integral_const_mul |v n|]
  exact add_le_add (integral_mono_ae (hp n) (hab.const_mul _) (hle n))
    (mul_le_mul (integral_mono_ae (hi n).abs (ha.abs.const_mul _) (hfa n))
      (integral_mono_ae (hj n).abs (hb.abs.const_mul _) (hgb n))
      (integral_nonneg fun _ ↦ abs_nonneg _) (integral_nonneg fun _ ↦ by positivity))

omit [IsProbabilityMeasure ν] [CompleteSpace E] [CompleteSpace F]
  [SecondCountableTopology E] [SecondCountableTopology F] in
/-- A norm envelope verifies all linear tests simultaneously. -/
theorem Separated.of_bound {f : ℕ → ℝ → E} {g : ℕ → ℝ → F}
    {u v : ℕ → ℝ} {a b : ℝ → ℝ}
    (hf : ∀ n, Measurable (f n)) (hg : ∀ n, Measurable (g n))
    (ha : Integrable a ν) (hb : Integrable b ν)
    (hab : Integrable (fun x ↦ |a x| * |b x|) ν)
    (hfa : ∀ n, ∀ᵐ x ∂ν, ‖f n x‖ ≤ |u n| * |a x|)
    (hgb : ∀ n, ∀ᵐ x ∂ν, ‖g n x‖ ≤ |v n| * |b x|)
    (huv : Tendsto (fun n : ℕ ↦ (n : ℝ) * (|u n| * |v n|)) atTop (𝓝 0)) :
    Separated ν f g := by
  intro L M
  apply Small.of_bound (u := fun n ↦ ‖L‖ * u n) (v := fun n ↦ ‖M‖ * v n)
    (fun n ↦ L.continuous.measurable.comp (hf n))
    (fun n ↦ M.continuous.measurable.comp (hg n)) ha hb hab
  · intro n
    filter_upwards [hfa n] with x hx
    rw [← Real.norm_eq_abs, abs_mul, abs_norm, mul_assoc]
    exact (L.le_opNorm _).trans (mul_le_mul_of_nonneg_left hx (norm_nonneg _))
  · intro n
    filter_upwards [hgb n] with x hx
    rw [← Real.norm_eq_abs, abs_mul, abs_norm, mul_assoc]
    exact (M.le_opNorm _).trans (mul_le_mul_of_nonneg_left hx (norm_nonneg _))
  · have ht := huv.const_mul (‖L‖ * ‖M‖)
    rw [mul_zero] at ht
    apply ht.congr
    intro n
    simp only [abs_mul, abs_norm]
    ring

section Score

open RealInnerProductSpace

variable {H : Type*} [NormedAddCommGroup H] [InnerProductSpace ℝ H] [FiniteDimensional ℝ H]
  [MeasurableSpace H] [BorelSpace H]

/-- A scalar row sum at rate `u` and an ordinary normalized score in a
finite-dimensional space have the product limit once `n u_n/√n → 0`.
Only first moments and mixed first moments are required. -/
theorem rowSum_score (s : IIDSample P ν) {f : ℝ → ℝ} {G : ℝ → H}
    (hf : Measurable f) (hG : Measurable G) (hfi : Integrable f ν) (hGi : Integrable G ν)
    (hcross : ∀ v : H, Integrable (fun d ↦ |f d| * |⟪G d,v⟫|) ν) (u : ℕ → ℝ)
    (hu : Tendsto (fun n : ℕ ↦ (n:ℝ)*(|u n| * |(Real.sqrt (n:ℝ))⁻¹|)) atTop (𝓝 0))
    {Q : Measure ℝ} [IsProbabilityMeasure Q] {R : Measure H} [IsProbabilityMeasure R]
    (hF : TendstoInDistribution (rowSum s f u) atTop id (fun _ ↦ P) Q)
    (hN : TendstoInDistribution (normalizedScore s G) atTop id (fun _ ↦ P) R) :
    TendstoInDistribution (fun n ω ↦ (rowSum s f u n ω, normalizedScore s G n ω))
      atTop id (fun _ ↦ P) (Q.prod R) := by
  have hr : rowSum s f u = rows s (fun n x ↦ u n * f x) := by
    funext n ω
    simp only [rowSum, rows, Finset.mul_sum]
  have hn : normalizedScore s G = rows s (fun n x ↦ (Real.sqrt n)⁻¹ • G x) := by
    funext n ω
    simp only [normalizedScore, rows, Finset.smul_sum]
  rw [hr] at hF ⊢
  rw [hn] at hN ⊢
  refine two s (fun n ↦ hf.const_mul _) (fun n ↦ hG.const_smul _) (fun L M ↦ ?_) hF hN
  obtain ⟨v, rfl⟩ := (InnerProductSpace.toDual ℝ H).surjective M
  refine Small.of_bound (u := fun n ↦ ‖L‖ * u n) (v := fun n ↦ (Real.sqrt n)⁻¹)
    (fun n ↦ L.continuous.measurable.comp (hf.const_mul _))
    (fun n ↦ (InnerProductSpace.toDual ℝ H v).continuous.measurable.comp (hG.const_smul _))
    hfi (hGi.inner_const v) (hcross v) (fun n ↦ ae_of_all _ fun x ↦ ?_)
    (fun n ↦ ae_of_all _ fun x ↦ le_of_eq ?_) ?_
  · simpa [Real.norm_eq_abs, abs_mul, mul_assoc] using L.le_opNorm (u n * f x)
  · rw [InnerProductSpace.toDual_apply_apply, inner_smul_right, abs_mul, real_inner_comm]
  · have h := hu.const_mul ‖L‖
    rw [mul_zero] at h
    refine h.congr fun n ↦ ?_
    simp only [abs_mul, abs_norm]
    ring

end Score

omit [IsProbabilityMeasure ν] in
/-- Opposite singularities on a bounded interval need only first moments. -/
theorem inverse_cross {a b : ℝ} (hab : a < b)
    (hs : ∀ᵐ x ∂ν, x ∈ Ioo a b)
    (ha : Integrable (fun x ↦ (x - a)⁻¹) ν) (hb : Integrable (fun x ↦ (b - x)⁻¹) ν) :
    Integrable (fun x ↦ |(x - a)⁻¹| * |(b - x)⁻¹|) ν := by
  apply ((ha.add hb).div_const (b - a)).congr
  filter_upwards [hs] with x hx
  have hl := sub_pos.mpr hx.1
  have hr := sub_pos.mpr hx.2
  have hd := sub_pos.mpr hab
  change ((x - a)⁻¹ + (b - x)⁻¹) / (b - a) = _
  rw [abs_of_pos (inv_pos.mpr hl), abs_of_pos (inv_pos.mpr hr)]
  field_simp
  ring

/-- Two singular processes, possibly with different rates, and the usual
normalized regular score. The endpoint envelopes may have infinite variance. -/
theorem inverse_endpoints_score (s : IIDSample P ν) {a b : ℝ} (hab : a < b)
    (hs : ∀ᵐ x ∂ν, x ∈ Ioo a b)
    {f : ℕ → ℝ → E} {g : ℕ → ℝ → F} {H : ℝ → G} {u v : ℕ → ℝ}
    (hf : ∀ n, Measurable (f n)) (hg : ∀ n, Measurable (g n)) (hH : Measurable H)
    (ha : Integrable (fun x ↦ (x - a)⁻¹) ν) (hb : Integrable (fun x ↦ (b - x)⁻¹) ν)
    (hHi : Integrable H ν)
    (haH : Integrable (fun x ↦ |(x - a)⁻¹| * ‖H x‖) ν)
    (hbH : Integrable (fun x ↦ |(b - x)⁻¹| * ‖H x‖) ν)
    (hfa : ∀ n, ∀ᵐ x ∂ν, ‖f n x‖ ≤ |u n| * |(x - a)⁻¹|)
    (hgb : ∀ n, ∀ᵐ x ∂ν, ‖g n x‖ ≤ |v n| * |(b - x)⁻¹|)
    (hu : Tendsto (fun n : ℕ ↦ Real.sqrt n * |u n|) atTop (𝓝 0))
    (hv : Tendsto (fun n : ℕ ↦ Real.sqrt n * |v n|) atTop (𝓝 0))
    (hX : TendstoInDistribution (rows s f) atTop id (fun _ ↦ P) Q)
    (hY : TendstoInDistribution (rows s g) atTop id (fun _ ↦ P) R)
    (hZ : TendstoInDistribution (normalizedScore s H) atTop id (fun _ ↦ P) T) :
    TendstoInDistribution (fun n w ↦ (rows s f n w, rows s g n w, normalizedScore s H n w))
      atTop id (fun _ ↦ P) (Q.prod (R.prod T)) := by
  let w (n : ℕ) := (Real.sqrt n)⁻¹
  let h n x := w n • H x
  have he : normalizedScore s H = rows s h := by
    funext n ω
    simp only [normalizedScore, rows, h, w, Finset.smul_sum]
  rw [he] at hZ ⊢
  have hh n : Measurable (h n) := measurable_const.smul hH
  have henv n : ∀ᵐ x ∂ν, ‖h n x‖ ≤ |w n| * |‖H x‖| :=
    ae_of_all _ fun x ↦ by simp [h, norm_smul]
  have huv : Tendsto (fun n : ℕ ↦ (n : ℝ) * (|u n| * |v n|)) atTop (𝓝 0) := by
    have ht := hu.mul hv
    rw [zero_mul] at ht
    apply ht.congr
    intro n
    rw [mul_mul_mul_comm, ← pow_two, Real.sq_sqrt (Nat.cast_nonneg _)]
  have hw (r : ℕ → ℝ) (hr : Tendsto (fun n : ℕ ↦ Real.sqrt n * |r n|) atTop (𝓝 0)) :
      Tendsto (fun n : ℕ ↦ (n : ℝ) * (|r n| * |w n|)) atTop (𝓝 0) := by
    apply hr.congr'
    filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
    have hp : (0 : ℝ) < n := by exact_mod_cast hn
    dsimp [w]
    rw [abs_of_pos (by positivity : 0 < (Real.sqrt n)⁻¹)]
    field_simp
    rw [Real.sq_sqrt hp.le, mul_comm]
  apply two_endpoints_score s hf hg hh _ _ _ hX hY hZ
  · exact Separated.of_bound hf hg ha hb (inverse_cross hab hs ha hb) hfa hgb huv
  · exact Separated.of_bound hf hh ha hHi.norm (by simpa using haH) hfa henv (hw u hu)
  · exact Separated.of_bound hg hh hb hHi.norm (by simpa using hbH) hgb henv (hw v hv)

/-- The clipped log increment is bounded linearly even across an endpoint.
Clipping does nothing on the region where the ratio exceeds the floor. -/
theorem clipped_log_bound {δ : ℝ} (hδ : 0 < δ) (hδ1 : δ ≤ 1) (t : ℝ) :
    |Real.log (max δ (1 + t))| ≤ δ⁻¹ * |t| := by
  rw [le_inv_mul_iff₀ hδ]
  by_cases ht : 0 ≤ t
  · rw [max_eq_right (hδ1.trans (le_add_of_nonneg_right ht)), abs_of_nonneg ht,
      abs_of_nonneg (Real.log_nonneg (le_add_of_nonneg_right ht))]
    apply (mul_le_of_le_one_left (Real.log_nonneg (le_add_of_nonneg_right ht)) hδ1).trans
    linarith [Real.log_le_sub_one_of_pos (by linarith : 0 < 1 + t)]
  let m := max δ (1 + t)
  have hm : δ ≤ m := le_max_left _ _
  have hm0 := hδ.trans_le hm
  have hm1 : m ≤ 1 := max_le hδ1 (by linarith)
  rw [abs_of_nonpos (Real.log_nonpos hm0.le hm1), abs_of_nonpos (le_of_not_ge ht)]
  apply (mul_le_mul_of_nonneg_right hm (neg_nonneg.mpr (Real.log_nonpos hm0.le hm1))).trans
  have h := Real.log_le_sub_one_of_pos (inv_pos.mpr hm0)
  rw [Real.log_inv] at h
  apply (mul_le_mul_of_nonneg_left h hm0.le).trans
  rw [mul_sub, mul_inv_cancel₀ hm0.ne', mul_one]
  linarith [show 1 + t ≤ m from le_max_right _ _]

section Clipped

variable {K : Type*} [MetricSpace K] [CompactSpace K]

/-- A compact path of log increments with linear compensator. Typically
`u` is the inverse endpoint rate and `M` is the mean inverse distance. -/
@[expose] noncomputable def clippedLog (z : C(K, ℝ)) {δ : ℝ} (hδ : 0 < δ)
    (M u d : ℝ) : C(K, ℝ) :=
  ⟨fun k ↦ Real.log (max δ (1 + z k * u * d⁻¹)) - z k * u * M,
   (Continuous.log (by fun_prop) (fun _ ↦ (hδ.trans_le (le_max_left _ _)).ne')).sub
    (by fun_prop)⟩

theorem clippedLog_measurable (z : C(K, ℝ)) {δ : ℝ} (hδ : 0 < δ) (M u : ℝ) :
    Measurable (clippedLog z hδ M u) := by
  apply ContinuousMap.measurable_iff_eval.mpr
  intro k
  simp only [clippedLog, ContinuousMap.coe_mk]
  fun_prop

/-- A fixed clipping floor makes the path envelope an inverse distance,
including the compensation on any bounded support of width `D`. -/
theorem clippedLog_bound (z : C(K, ℝ)) {δ : ℝ} (hδ : 0 < δ) (hδ1 : δ ≤ 1)
    (M u : ℝ) {d D : ℝ} (hd : 0 < d) (hD : d ≤ D) :
    ‖clippedLog z hδ M u d‖ ≤ |(δ⁻¹ + D * |M|) * ‖z‖ * u| * |d⁻¹| := by
  have hD0 := hd.trans_le hD
  apply (ContinuousMap.norm_le _ (by positivity)).mpr
  intro k
  simp only [clippedLog, ContinuousMap.coe_mk, Real.norm_eq_abs]
  apply (abs_sub _ _).trans
  apply (add_le_add_left (clipped_log_bound hδ hδ1 _) _).trans
  have hdz : |z k| ≤ ‖z‖ := z.norm_coe_le_norm k
  have hi : 1 ≤ D * |d⁻¹| := by
    rw [abs_of_pos (inv_pos.mpr hd), ← div_eq_mul_inv]
    exact (one_le_div hd).mpr hD
  simp only [abs_mul, abs_norm,
    abs_of_pos (by positivity : 0 < δ⁻¹ + D * |M|)]
  calc
    _ ≤ δ⁻¹ * (‖z‖ * |u| * |d⁻¹|) + ‖z‖ * |u| * |M| * (D * |d⁻¹|) := by
      apply add_le_add
      · gcongr
      · apply (le_mul_of_one_le_right (by positivity) hi).trans
        gcongr
    _ = _ := by ring

end Clipped
end Asymptotics.Edge.Joint
end
