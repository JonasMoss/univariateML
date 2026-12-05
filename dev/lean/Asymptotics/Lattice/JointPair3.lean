module

public import Asymptotics.Lattice.FixedPair2
import Mathlib.Probability.Independence.InfinitePi
import Asymptotics.Wald.Blocks
import Asymptotics.Lattice.CountLaw
import all Asymptotics.Lattice.RareCount
import all Asymptotics.Lattice.Leakage
import Mathlib.Probability.CentralLimitTheorem
import Mathlib.MeasureTheory.Measure.FiniteMeasureProd
import Mathlib.MeasureTheory.Measure.Portmanteau

set_option linter.style.header false

public section
open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped NNReal unitInterval

namespace Asymptotics.Lattice

/-- Triangular-array transfer in expected distance, allowing each row its
own probability space. -/
theorem triangular_expected_dist {Ω : ℕ → Type*} [∀ n, MeasurableSpace (Ω n)]
    {P : ∀ n, Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]
    {E : Type*} [MetricSpace E] [MeasurableSpace E] [BorelSpace E]
    {Q : Measure E} [IsProbabilityMeasure Q] {X Y : ∀ n, Ω n → E}
    (hX : TendstoInDistribution X atTop id P Q)
    (hY : ∀ n, AEMeasurable (Y n) (P n))
    (hi : ∀ n, Integrable (fun ω ↦ dist (X n ω) (Y n ω)) (P n))
    (hd : Tendsto (fun n ↦ ∫ ω, dist (X n ω) (Y n ω) ∂P n) atTop (𝓝 0)) :
    TendstoInDistribution Y atTop id P Q := by
  refine ⟨hY,aemeasurable_id,?_⟩
  apply tendsto_iff_forall_lipschitz_integral_tendsto.mpr
  intro f hfb hfl
  obtain ⟨L,hL⟩ := hfl
  obtain ⟨C,hC⟩ := hfb
  have h := tendsto_iff_forall_lipschitz_integral_tendsto.mp hX.tendsto f ⟨C,hC⟩ ⟨L,hL⟩
  change Tendsto (fun n ↦ ∫ x, f x ∂(P n).map (X n)) atTop (𝓝 (∫ x, f x ∂Q.map id)) at h
  change Tendsto (fun n ↦ ∫ x, f x ∂(P n).map (Y n)) atTop (𝓝 (∫ x, f x ∂Q.map id))
  have hb (n : ℕ) : |(∫ x, f x ∂(P n).map (Y n)) -
      (∫ x, f x ∂(P n).map (X n))| ≤ (L:ℝ) * ∫ ω, dist (X n ω) (Y n ω) ∂P n := by
    have hne : Nonempty (Ω n) := nonempty_of_isProbabilityMeasure (P n)
    let x₀ := X n hne.some
    have hbound (x : E) : ‖f x‖ ≤ ‖f x₀‖+C := by
      have hh := hC x x₀
      rw [Real.dist_eq] at hh
      rw [Real.norm_eq_abs,Real.norm_eq_abs]
      linarith [abs_sub_abs_le_abs_sub (f x) (f x₀)]
    have hI (Z : Ω n → E) (hm : AEMeasurable Z (P n)) :
        Integrable (fun w ↦ f (Z w)) (P n) :=
      Integrable.of_bound (hL.continuous.measurable.comp_aemeasurable hm).aestronglyMeasurable
        _ (ae_of_all _ fun w ↦ hbound (Z w))
    rw [integral_map (hY n) hL.continuous.measurable.aestronglyMeasurable,
      integral_map (hX.forall_aemeasurable n) hL.continuous.measurable.aestronglyMeasurable,
      ← integral_sub (hI _ (hY n)) (hI _ (hX.forall_aemeasurable n)),← Real.norm_eq_abs,
      ← integral_const_mul]
    apply (norm_integral_le_integral_norm _).trans
    apply integral_mono_ae (hI _ (hY n) |>.sub (hI _ (hX.forall_aemeasurable n)) |>.norm)
      ((hi n).const_mul _) 
    exact ae_of_all _ fun w ↦ by
      change ‖f (Y n w)-f (X n w)‖ ≤ (L:ℝ)*dist (X n w) (Y n w)
      rw [Real.norm_eq_abs,← Real.dist_eq,dist_comm (X n w)]
      exact hL.dist_le_mul _ _
  have h0 : Tendsto (fun n ↦ (∫ x, f x ∂(P n).map (Y n)) -
      (∫ x, f x ∂(P n).map (X n))) atTop (𝓝 0) := by
    apply squeeze_zero_norm (fun n ↦ ?_) (by simpa using hd.const_mul (L:ℝ))
    rw [Real.norm_eq_abs]
    exact hb n
  convert h0.add h using 1
  · ext n
    ring
  · simp

noncomputable def bits (p : I) : Measure (ℕ → ℕ) :=
  Measure.infinitePi (fun _ : ℕ ↦ binomial 1 p)

instance bits_prob (p : I) : IsProbabilityMeasure (bits p) := by
  unfold bits
  infer_instance

private noncomputable def bitSample (p : I) : IIDSample (bits p) (binomial 1 p) where
  obs i ω := ω i
  independent := iIndepFun_infinitePi (X := fun _ x ↦ x) (fun _ ↦ measurable_id)
  law i := (measurePreserving_eval_infinitePi (fun _ : ℕ ↦ binomial 1 p) i).hasLaw

private theorem bit_ae (p : I) (i : ℕ) : ∀ᵐ x ∂bits p, x i ≤ 1 := by
  have hh : ∀ᵐ x ∂binomial 1 p, x ≤ 1 := by
    rw [ae_iff]
    change binomial 1 p {x | ¬x≤1} = 0
    rw [binomial_eq_sum_dirac]
    simp only [Measure.finsetSum_apply, Measure.smul_apply,
      Measure.dirac_apply' _ MeasurableSet.of_discrete]
    apply Finset.sum_eq_zero
    intro j hj
    have h : j≤1 := Finset.mem_Iic.mp hj
    simp [h]
  exact ((bitSample p).law i |>.ae_iff (Measurable.of_discrete)).2 hh

private theorem bit_moments (p : I) :
    MemLp (fun k : ℕ ↦ (k:ℝ)) 2 (binomial 1 p) ∧
      (∫ k : ℕ, (k:ℝ) ∂binomial 1 p) = p ∧
      (∫ k : ℕ, (k:ℝ)^2 ∂binomial 1 p) = p := by
  refine ⟨(memLp_two_iff_integrable_sq (by fun_prop)).2 (integrable_binomial _),?_,?_⟩
  · rw [integral_binomial]
    rw [show Finset.Iic (1:ℕ) = {0,1} by decide]
    norm_num
  · rw [integral_binomial]
    rw [show Finset.Iic (1:ℕ) = {0,1} by decide]
    norm_num

noncomputable def normalBitCount (p : I) (n : ℕ) (x : ℕ → ℕ) : ℝ :=
  (Real.sqrt (n:ℝ))⁻¹*((∑ i ∈ Finset.range n, (x i:ℝ))-(n:ℝ)*(p:ℝ))

/-- The mixture count at interior weights has an ordinary root-n limit
with variance p(1-p), not a Poisson minority-count limit. -/
theorem bitCount_clt (p : I) :
    TendstoInDistribution (normalBitCount p) atTop id (fun _ ↦ bits p)
      (gaussianReal 0 ((p:ℝ)*(1-p)).toNNReal) := by
  let s := bitSample p
  let X (i : ℕ) (ω : ℕ → ℕ) := (s.obs i ω:ℝ)
  obtain ⟨hL,h1,h2⟩ := bit_moments p
  have hx : MemLp (X 0) 2 (bits p) := (s.law 0).memLp_comp hL
  have hm : (∫ ω, X 0 ω ∂bits p) = p :=
    ((s.law 0).integral_comp Measurable.of_discrete.aestronglyMeasurable).trans h1
  have hv : Var[X 0;bits p]=(p:ℝ)*(1-p) := by
    rw [variance_eq_sub hx,hm]
    change (∫ ω, (s.obs 0 ω:ℝ)^2 ∂bits p) - (p:ℝ)^2 = _
    change (∫ ω, ((fun k : ℕ ↦ (k:ℝ)^2) ∘ s.obs 0) ω ∂bits p) - (p:ℝ)^2 = _
    rw [(s.law 0).integral_comp (f:=fun k : ℕ ↦ (k:ℝ)^2) Measurable.of_discrete.aestronglyMeasurable,h2]
    ring
  have hy : HasLaw id (gaussianReal 0 Var[X 0;bits p].toNNReal)
      (gaussianReal 0 ((p:ℝ)*(1-p)).toNNReal) := by
    rw [hv]
    exact ⟨aemeasurable_id,Measure.map_id⟩
  have hc := tendstoInDistribution_inv_sqrt_mul_sum_sub (X:=X) hy hx
    (s.independent.comp (fun _ k ↦ (k:ℝ)) (fun _ ↦ Measurable.of_discrete))
    (fun i ↦ (s.identDistrib i 0).comp (show Measurable (fun k : ℕ ↦ (k:ℝ)) from Measurable.of_discrete))
  rw [hm] at hc
  exact hc

private noncomputable def pairBits (p l : I) (n : ℕ) : Measure (Fin n → ℕ × ℕ) :=
  Measure.pi (fun _ : Fin n ↦ (binomial 1 p).prod (binomial 1 l))

private instance pairBits_prob (p l : I) (n : ℕ) : IsProbabilityMeasure (pairBits p l n) := by
  unfold pairBits
  infer_instance

private noncomputable def centered (p : I) (n : ℕ) (k : ℝ) : ℝ :=
  (Real.sqrt (n:ℝ))⁻¹*(k-(n:ℝ)*(p:ℝ))

private noncomputable def fullCount (p : I) (n : ℕ) (z : Fin n → ℕ×ℕ) : ℝ×ℕ :=
  (centered p n (∑ i, ((z i).1:ℝ)),∑ i,(z i).2)

private noncomputable def maskedCount (p : I) (n : ℕ) (z : Fin n → ℕ×ℕ) : ℝ×ℕ :=
  (centered p n (∑ i, if (z i).2=0 then ((z i).1:ℝ) else 0),∑ i,(z i).2)

private theorem fullCount_map (p l : I) (n : ℕ) :
    (pairBits p l n).map (fullCount p n) =
      ((bits p).map (normalBitCount p n)).prod (binomial n l) := by
  let e := MeasurableEquiv.arrowProdEquivProdArrow ℕ ℕ (Fin n)
  have he := measurePreserving_arrowProdEquivProdArrow ℕ ℕ (Fin n)
    (fun _ ↦ binomial 1 p) (fun _ ↦ binomial 1 l)
  let f : (Fin n → ℕ) → ℝ := fun z ↦ centered p n (∑ i, (z i:ℝ))
  let g : (Fin n → ℕ) → ℕ := fun z ↦ ∑ i,z i
  have hf : Measurable f := by unfold f centered; fun_prop
  have hg : Measurable g := by unfold g; fun_prop
  have hmp : Measurable (fullCount p n) := by unfold fullCount centered; fun_prop
  have hh (r : I) := (bitSample r).tupleLaw (index:=fun i : Fin n ↦ i.val) Fin.val_injective
  have h1 : (Measure.pi (fun _ : Fin n ↦ binomial 1 p)).map f = (bits p).map (normalBitCount p n) := by
    rw [← (hh p).map_eq]
    rw [Measure.map_map hf (by change Measurable (fun (x : ℕ→ℕ) (i : Fin n) ↦ x i.val); fun_prop)]
    congr 1
    funext x
    unfold f normalBitCount centered
    change (Real.sqrt (n:ℝ))⁻¹*((∑ i : Fin n, (x i.val:ℝ))-(n:ℝ)*(p:ℝ)) = _
    rw [Fin.sum_univ_eq_sum_range (fun i ↦ (x i:ℝ))]
  have h2 : (Measure.pi (fun _ : Fin n ↦ binomial 1 l)).map g = binomial n l := by
    rw [← (hh l).map_eq]
    rw [Measure.map_map hg (by change Measurable (fun (x : ℕ→ℕ) (i : Fin n) ↦ x i.val); fun_prop)]
    have h := (binomial_total_law (bitSample l) n).map_eq
    rw [Nat.mul_one] at h
    convert h using 2
    funext x
    exact Fin.sum_univ_eq_sum_range x n
  rw [← h1,← h2,Measure.map_prod_map _ _ hf hg,← he.map_eq,
    Measure.map_map (by fun_prop) e.measurable]
  rfl

private theorem fullCount_limit (p : I) (l : ℕ → I) (h : ℝ≥0)
    (hl : Tendsto (fun n : ℕ ↦ (n:ℝ)*(l n:ℝ)) atTop (𝓝 (h:ℝ))) :
    TendstoInDistribution (fullCount p) atTop id (fun n ↦ pairBits p (l n) n)
      ((gaussianReal 0 ((p:ℝ)*(1-p)).toNNReal).prod (poissonMeasure h)) := by
  let A (n : ℕ) : ProbabilityMeasure ℝ :=
    ⟨(bits p).map (normalBitCount p n), (Measure.isProbabilityMeasure_map_iff ((bitCount_clt p).forall_aemeasurable n)).2 inferInstance⟩
  let B (n : ℕ) : ProbabilityMeasure ℕ := ⟨binomial n (l n),inferInstance⟩
  let a : ProbabilityMeasure ℝ := ⟨gaussianReal 0 ((p:ℝ)*(1-p)).toNNReal,inferInstance⟩
  let b : ProbabilityMeasure ℕ := ⟨poissonMeasure h,inferInstance⟩
  have hA : Tendsto A atTop (𝓝 a) := by
    have H := (bitCount_clt p).tendsto
    have he : (⟨(gaussianReal 0 ((p:ℝ)*(1-p)).toNNReal).map id, inferInstance⟩ : ProbabilityMeasure ℝ)=a := by
      apply Subtype.ext
      exact Measure.map_id
    rw [he] at H
    exact H
  have hB : Tendsto B atTop (𝓝 b) := by
    apply tendsto_of_forall_isClosed_limsup_real_le'
    intro T hT
    have hp : Tendsto (fun n ↦ (l n:ℝ)) atTop (𝓝 0) := by
      apply (hl.div_atTop (tendsto_natCast_atTop_atTop (R:=ℝ))).congr'
      filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
      field_simp
    have hs : Tendsto (fun n : ℕ ↦ (n:ℝ)*(l n:ℝ)^2) atTop (𝓝 0) := by
      simpa [pow_two,mul_assoc] using hl.mul hp
    have ht : Tendsto (fun n : ℕ ↦ (n:ℝ)*(l n:ℝ)^2+|(n:ℝ)*(l n:ℝ)-h|) atTop (𝓝 0) := by
      simpa using hs.add ((hl.sub (tendsto_const_nhds (x := (h:ℝ)))).abs)
    have H : Tendsto (fun n ↦ (binomial n (l n)).real T) atTop (𝓝 ((poissonMeasure h).real T)) := by
      apply tendsto_iff_dist_tendsto_zero.mpr
      apply squeeze_zero' (Eventually.of_forall fun _ ↦ dist_nonneg) ?_ ht
      exact Eventually.of_forall fun n ↦ by
        rw [Real.dist_eq]
        have ht := binomial_poisson_tv n (l n) h
        unfold TVBound at ht
        exact ht T
    exact H.limsup_eq.le
  refine ⟨fun n ↦ (show Measurable (fullCount p n) by unfold fullCount centered; fun_prop).aemeasurable,
    aemeasurable_id,?_⟩
  have H := ProbabilityMeasure.continuous_prod.continuousAt.tendsto.comp (hA.prodMk_nhds hB)
  have he : (⟨((gaussianReal 0 ((p:ℝ)*(1-p)).toNNReal).prod (poissonMeasure h)).map id,
      inferInstance⟩ : ProbabilityMeasure (ℝ×ℕ))=a.prod b := by
    apply Subtype.ext
    exact Measure.map_id
  rw [he]
  apply H.congr
  intro n
  apply Subtype.ext
  exact (fullCount_map p (l n) n).symm

private theorem oneBit_ae (p : I) : ∀ᵐ k ∂binomial 1 p, k≤1 := by
  have hh := bit_ae p 0
  exact ((bitSample p).law 0 |>.ae_iff Measurable.of_discrete).1 hh

private theorem pairBit_law (p l : I) {n : ℕ} (i : Fin n) :
    HasLaw (fun z : Fin n → ℕ×ℕ ↦ z i) ((binomial 1 p).prod (binomial 1 l)) (pairBits p l n) :=
  (measurePreserving_eval (μ:=fun _ : Fin n ↦ (binomial 1 p).prod (binomial 1 l)) i).hasLaw

private theorem pairBit_fst_law (p l : I) {n : ℕ} (i : Fin n) :
    HasLaw (fun z : Fin n → ℕ×ℕ ↦ (z i).1) (binomial 1 p) (pairBits p l n) :=
  (measurePreserving_fst (μ:=binomial 1 p) (ν:=binomial 1 l)).hasLaw.comp (pairBit_law p l i)

private theorem pairBit_snd_law (p l : I) {n : ℕ} (i : Fin n) :
    HasLaw (fun z : Fin n → ℕ×ℕ ↦ (z i).2) (binomial 1 l) (pairBits p l n) :=
  (measurePreserving_snd (μ:=binomial 1 p) (ν:=binomial 1 l)).hasLaw.comp (pairBit_law p l i)

private theorem mask_bound (p l : I) (n : ℕ) :
    ∀ᵐ z ∂pairBits p l n, dist (fullCount p n z) (maskedCount p n z) ≤
      (Real.sqrt (n:ℝ))⁻¹ * ∑ i, ((z i).2:ℝ) := by
  have h1 : ∀ᵐ z ∂pairBits p l n, ∀ i, (z i).1≤1 := by
    apply ae_all_iff.mpr
    intro i
    exact ((pairBit_fst_law p l i).ae_iff Measurable.of_discrete).2 (oneBit_ae p)
  filter_upwards [h1] with z hz
  unfold fullCount maskedCount centered
  rw [dist_prod_same_right,Real.dist_eq,← mul_sub,abs_mul,abs_of_nonneg (by positivity : 0≤(Real.sqrt (n:ℝ))⁻¹),
    sub_sub_sub_cancel_right,← Finset.sum_sub_distrib]
  apply mul_le_mul_of_nonneg_left _ (by positivity)
  rw [abs_of_nonneg (Finset.sum_nonneg (fun i _ ↦ by split <;> simp))]
  apply Finset.sum_le_sum
  intro i _
  split
  · simp
  · have hpos : 1≤(z i).2 := by omega
    have hh : (z i).1≤(z i).2 := (hz i).trans hpos
    simpa using (show ((z i).1:ℝ)≤((z i).2:ℝ) by exact_mod_cast hh)

private theorem mask_integrable (p l : I) (n : ℕ) :
    Integrable (fun z ↦ dist (fullCount p n z) (maskedCount p n z)) (pairBits p l n) := by
  have h2 : ∀ᵐ z ∂pairBits p l n, ∀ i, (z i).2≤1 := by
    apply ae_all_iff.mpr
    intro i
    exact ((pairBit_snd_law p l i).ae_iff Measurable.of_discrete).2 (oneBit_ae l)
  apply Integrable.of_bound (show Measurable (fun z ↦ dist (fullCount p n z) (maskedCount p n z)) by
    unfold fullCount maskedCount centered
    fun_prop).aestronglyMeasurable ((Real.sqrt (n:ℝ))⁻¹*n)
  filter_upwards [h2,mask_bound p l n] with z hz hb
  rw [Real.norm_of_nonneg dist_nonneg]
  apply hb.trans
  gcongr
  calc
    _ ≤ ∑ _ : Fin n, (1:ℝ) := Finset.sum_le_sum fun i _ ↦ by exact_mod_cast hz i
    _ = _ := by simp

private theorem mask_expectation (p l : I) (n : ℕ) :
    (∫ z, dist (fullCount p n z) (maskedCount p n z) ∂pairBits p l n) ≤
      (Real.sqrt (n:ℝ))⁻¹*((n:ℝ)*(l:ℝ)) := by
  have hi (i : Fin n) : Integrable (fun z ↦ ((z i).2:ℝ)) (pairBits p l n) :=
    (pairBit_snd_law p l i).integrable_comp (integrable_binomial _)
  have he (i : Fin n) : (∫ z, ((z i).2:ℝ) ∂pairBits p l n) = (l:ℝ) := by
    exact ((pairBit_snd_law p l i).integral_comp Measurable.of_discrete.aestronglyMeasurable).trans (bit_moments l).2.1
  calc
    _ ≤ ∫ z, (Real.sqrt (n:ℝ))⁻¹ * ∑ i, ((z i).2:ℝ) ∂pairBits p l n :=
      integral_mono_ae (mask_integrable p l n) ((integrable_finsetSum _ fun i _ ↦ hi i).const_mul _) (mask_bound p l n)
    _ = _ := by rw [integral_const_mul,integral_finsetSum _ (fun i _ ↦ hi i)]; simp [he,nsmul_eq_mul]

private theorem maskedCount_limit (p : I) (l : ℕ → I) (h : ℝ≥0)
    (hl : Tendsto (fun n : ℕ ↦ (n:ℝ)*(l n:ℝ)) atTop (𝓝 (h:ℝ))) :
    TendstoInDistribution (maskedCount p) atTop id (fun n ↦ pairBits p (l n) n)
      ((gaussianReal 0 ((p:ℝ)*(1-p)).toNNReal).prod (poissonMeasure h)) := by
  apply triangular_expected_dist (fullCount_limit p l h hl)
    (fun n ↦ (show Measurable (maskedCount p n) by unfold maskedCount centered; fun_prop).aemeasurable)
    (fun n ↦ mask_integrable p (l n) n)
  apply squeeze_zero (fun n ↦ integral_nonneg fun _ ↦ dist_nonneg) (fun n ↦ mask_expectation p (l n) n)
  have H := (tendsto_inv_atTop_zero.comp (Real.tendsto_sqrt_atTop.comp
    (tendsto_natCast_atTop_atTop (R:=ℝ)))).mul hl
  simpa using H

private def mask (z : ℕ×ℕ) : ℕ×ℕ :=
  (if z.2=0 then z.1 else 0,z.2)

private noncomputable def mark {A : Type*} (a b : A) (x : A) : ℕ×ℕ := by
  classical
  exact if x=b then (1,0) else if x=a then (0,0) else (0,1)

private theorem mask_map_mark {A : Type*} [MeasurableSpace A] [MeasurableSingletonClass A]
    (μ : Measure A) [IsProbabilityMeasure μ] (a b : A) (hab : a≠b) (p l : I)
    (ha : μ.real {a}=(1-(l:ℝ))*(1-(p:ℝ)))
    (hb : μ.real {b}=(1-(l:ℝ))*(p:ℝ)) :
    μ.map (mark a b) = ((binomial 1 p).prod (binomial 1 l)).map mask := by
  classical
  have hmark : Measurable (mark a b) :=
    measurable_const.piecewise (measurableSet_singleton b)
      (measurable_const.piecewise (measurableSet_singleton a) measurable_const)
  have hm : Measurable mask := Measurable.of_discrete
  have hz : μ.real ({a,b}:Set A)ᶜ = (l:ℝ) := by
    rw [probReal_compl_eq_one_sub (by simp),show ({a,b}:Set A)={a}∪{b} by ext x; simp [or_comm],
      measureReal_union (by simpa using hab) (measurableSet_singleton _),ha,hb]
    ring
  have hprod (x y : ℕ) : ((binomial 1 p).prod (binomial 1 l)).real ({x} ×ˢ {y}) =
      (binomial 1 p).real {x}*(binomial 1 l).real {y} := by
    rw [measureReal_def,Measure.prod_prod,ENNReal.toReal_mul,← measureReal_def,← measureReal_def]
  have hsup : ∀ᵐ z ∂(binomial 1 p).prod (binomial 1 l), z.1≤1 ∧ z.2≤1 := by
    apply (Measure.ae_prod_iff_ae_ae MeasurableSet.of_discrete).2
    filter_upwards [oneBit_ae p] with x hx
    filter_upwards [oneBit_ae l] with y hy
    exact ⟨hx,hy⟩
  apply Measure.ext_of_measureReal_singleton
  intro z
  rw [map_measureReal_apply hmark (measurableSet_singleton _),map_measureReal_apply hm (measurableSet_singleton _)]
  rcases z with ⟨u,v⟩
  by_cases h00 : (u,v)=(0,0)
  · rw [h00,show mark a b ⁻¹' {(0,0)}={a} by
      ext x
      by_cases h : x=b <;> by_cases h' : x=a <;> simp_all [mark],
      show mask ⁻¹' {(0,0)}=({0}:Set ℕ) ×ˢ {0} by
        ext z
        simp [mask]
        aesop,
      ha,hprod,binomial_real_zero,binomial_real_zero]
    ring
  by_cases h10 : (u,v)=(1,0)
  · rw [h10,show mark a b ⁻¹' {(1,0)}={b} by
      ext x
      by_cases h : x=b <;> by_cases h' : x=a <;> simp_all [mark],
      show mask ⁻¹' {(1,0)}=({1}:Set ℕ) ×ˢ {0} by
        ext z
        simp [mask]
        aesop,
      hb,hprod,binomial_real_self,binomial_real_zero]
    ring
  by_cases h01 : (u,v)=(0,1)
  · rw [h01,show mark a b ⁻¹' {(0,1)}=({a,b}:Set A)ᶜ by
      ext x
      by_cases h : x=b <;> by_cases h' : x=a <;> simp_all [mark],
      show mask ⁻¹' {(0,1)}=(univ:Set ℕ) ×ˢ {1} by
        ext z
        simp [mask]
        aesop,
      hz,measureReal_def,Measure.prod_prod,measure_univ,one_mul,← measureReal_def,binomial_real_self,pow_one]
  have hmarkempty : mark a b ⁻¹' {(u,v)}=∅ := by
    ext x
    by_cases h : x=b <;> by_cases h' : x=a <;> simp_all [mark,Prod.mk.injEq,eq_comm]
  rw [hmarkempty,measureReal_empty]
  symm
  rw [measureReal_def]
  suffices h : ((binomial 1 p).prod (binomial 1 l)) (mask ⁻¹' {(u,v)}) = 0 by rw [h,ENNReal.toReal_zero]
  have he : ∀ᵐ z ∂(binomial 1 p).prod (binomial 1 l), z ∉ mask ⁻¹' {(u,v)} := by
    filter_upwards [hsup] with z hz
    intro h
    have h' : mask z=(u,v) := h
    rcases z with ⟨x,y⟩
    have hx : x=0 ∨ x=1 := by omega
    have hy : y=0 ∨ y=1 := by omega
    rcases hx with rfl|rfl <;> rcases hy with rfl|rfl <;> simp_all [mask]
  simpa only [ae_iff,not_not,Set.ofPred_mem_eq] using he

private theorem mark_measurable {A : Type*} [MeasurableSpace A] [MeasurableSingletonClass A]
    (a b : A) : Measurable (mark a b) :=
  measurable_const.piecewise (measurableSet_singleton b)
    (measurable_const.piecewise (measurableSet_singleton a) measurable_const)

noncomputable def jointPairCount {A Ω : Type*} (a b : A) (p : I)
    (n : ℕ) (x : ℕ → Ω → A) (ω : Ω) : ℝ×ℕ :=
  (centered p n (∑ i ∈ Finset.range n, ((mark a b (x i ω)).1:ℝ)),
    ∑ i ∈ Finset.range n, (mark a b (x i ω)).2)

open Classical in
theorem jointPairCount_coordinates {A Ω : Type*} (a b : A) (hab : a≠b) (p : I)
    (n : ℕ) (x : ℕ → Ω → A) (ω : Ω) :
    jointPairCount a b p n x ω =
      ((Real.sqrt (n:ℝ))⁻¹*((∑ i ∈ Finset.range n, if x i ω=b then (1:ℝ) else 0)-(n:ℝ)*(p:ℝ)),
        ∑ i ∈ Finset.range n, escapeMark ({a,b}:Set A) (x i ω)) := by
  classical
  unfold jointPairCount centered
  apply Prod.ext
  · change (Real.sqrt (n:ℝ))⁻¹ * ((∑ i ∈ Finset.range n, ((mark a b (x i ω)).1:ℝ)) - (n:ℝ)*(p:ℝ)) = _
    congr 2
    apply Finset.sum_congr rfl
    intro i _
    by_cases h : x i ω=b <;> by_cases h' : x i ω=a <;> simp [mark,h,h',hab]
  · change (∑ i ∈ Finset.range n, (mark a b (x i ω)).2) = _
    apply Finset.sum_congr rfl
    intro i _
    by_cases h : x i ω=b <;> by_cases h' : x i ω=a <;> simp [mark,escapeMark,h,h',hab]

private theorem jointPairCount_map {A Ω : Type*} [MeasurableSpace A] [MeasurableSingletonClass A]
    [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {μ : Measure A} [IsProbabilityMeasure μ] (s : IIDSample P μ)
    (a b : A) (hab : a≠b) (p l : I) (n : ℕ)
    (ha : μ.real {a}=(1-(l:ℝ))*(1-(p:ℝ)))
    (hb : μ.real {b}=(1-(l:ℝ))*(p:ℝ)) :
    HasLaw (jointPairCount a b p n s.obs) ((pairBits p l n).map (maskedCount p n)) P := by
  let Q := (binomial 1 p).prod (binomial 1 l)
  let q := Q.map mask
  let t : IIDSample P q :=
    ⟨fun i ω ↦ mark a b (s.obs i ω),s.independent.comp (fun _ ↦ mark a b) (fun _ ↦ mark_measurable a b),
      fun i ↦ by
        have h : HasLaw (mark a b) (μ.map (mark a b)) μ := ⟨(mark_measurable a b).aemeasurable,rfl⟩
        change HasLaw (fun ω ↦ mark a b (s.obs i ω)) (((binomial 1 p).prod (binomial 1 l)).map mask) P
        rw [← mask_map_mark μ a b hab p l ha hb]
        exact h.comp (s.law i)⟩
  have htuple := t.tupleLaw (index:=fun i : Fin n ↦ i.val) Fin.val_injective
  have hf : Measurable (fullCount p n) := by unfold fullCount centered; fun_prop
  have he : HasLaw (fullCount p n) ((Measure.pi fun _ : Fin n ↦ q).map (fullCount p n))
      (Measure.pi fun _ : Fin n ↦ q) := ⟨hf.aemeasurable,rfl⟩
  have h := he.comp htuple
  have hm : Measurable mask := Measurable.of_discrete
  have : IsProbabilityMeasure q := (Measure.isProbabilityMeasure_map_iff hm.aemeasurable).2 inferInstance
  have hpi : (Measure.pi fun _ : Fin n ↦ q) =
      (pairBits p l n).map (fun z i ↦ mask (z i)) := by
    symm
    exact Measure.pi_map_pi (fun _ ↦ hm.aemeasurable)
  rw [hpi,Measure.map_map hf (by fun_prop)] at h
  have hh : fullCount p n ∘ (fun z : Fin n → ℕ×ℕ ↦ fun i ↦ mask (z i)) = maskedCount p n := by
    funext z
    unfold fullCount maskedCount mask
    simp only [Function.comp_apply]
    simp only [Nat.cast_ite,Nat.cast_zero]
  rw [hh] at h
  convert h using 1
  funext ω
  unfold jointPairCount fullCount
  simp only [Function.comp_apply]
  congr 1
  · exact congrArg (centered p n) (Fin.sum_univ_eq_sum_range (fun i ↦ ((mark a b (s.obs i ω)).1:ℝ)) n).symm
  · exact (Fin.sum_univ_eq_sum_range (fun i ↦ (mark a b (s.obs i ω)).2) n).symm

/-- Joint free-pair experiment: the Gaussian mixture coordinate and the
rare Poisson escape count converge to independent limits. The fixed
conditional weight is exact in every row. -/
theorem jointPairCount_limit {A : Type*} [MeasurableSpace A] [MeasurableSingletonClass A]
    {Ω : ℕ → Type*} [∀ n, MeasurableSpace (Ω n)]
    {P : ∀ n, Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]
    {μ : ℕ → Measure A} [∀ n, IsProbabilityMeasure (μ n)]
    (s : ∀ n, IIDSample (P n) (μ n)) (a b : A) (hab : a≠b) (p : I) (l : ℕ → I)
    (ha : ∀ n, (μ n).real {a}=(1-(l n:ℝ))*(1-(p:ℝ)))
    (hb : ∀ n, (μ n).real {b}=(1-(l n:ℝ))*(p:ℝ))
    (h : ℝ≥0) (hl : Tendsto (fun n : ℕ ↦ (n:ℝ)*(l n:ℝ)) atTop (𝓝 (h:ℝ))) :
    TendstoInDistribution (fun n ↦ jointPairCount a b p n (s n).obs) atTop id P
      ((gaussianReal 0 ((p:ℝ)*(1-p)).toNNReal).prod (poissonMeasure h)) := by
  have hh n := jointPairCount_map (s n) a b hab p (l n) n (ha n) (hb n)
  refine ⟨fun n ↦ (hh n).aemeasurable,aemeasurable_id,?_⟩
  apply (maskedCount_limit p l h hl).tendsto.congr
  intro n
  apply Subtype.ext
  exact (hh n).map_eq.symm

/-- A family-specific exact leakage chart yields actual local alternatives
and the independent Gaussian/Poisson joint limit. -/
theorem joint_pair_chart_experiment {A : Type*} [MeasurableSpace A] [MeasurableSingletonClass A]
    (C : Set (ProbabilityMeasure A)) (a b : A) (hab : a≠b) (p : I) (h : ℝ≥0) (hh : 0<h)
    (hchart : ∃ ε>0, ∀ l∈Ioo 0 ε, ∃ q∈C,
      (q:Measure A).real {a}=(1-l)*(1-(p:ℝ)) ∧
      (q:Measure A).real {b}=(1-l)*(p:ℝ)) :
    ∃ μ : ℕ→ProbabilityMeasure A, (∀ n, μ n∈C) ∧
      (∀ {Ω : ℕ→Type*} [∀ n, MeasurableSpace (Ω n)]
        {P : ∀ n, Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]
        (s : ∀ n, IIDSample (P n) (μ n:Measure A)),
        TendstoInDistribution (fun n ↦ jointPairCount a b p n (s n).obs)
          atTop id P ((gaussianReal 0 ((p:ℝ)*(1-p)).toNNReal).prod (poissonMeasure h))) := by
  classical
  obtain ⟨ε,hε,hchart⟩ := hchart
  let c := min (ε/2) (1/2)
  have hc : 0<c := lt_min (by positivity) (by norm_num)
  let l (n : ℕ) : ℝ := min c ((h:ℝ)/((n:ℝ)+1))
  have hl (n : ℕ) : l n∈Ioo 0 ε := by
    refine ⟨lt_min hc (div_pos (by exact_mod_cast hh) (by positivity)),?_⟩
    exact ((min_le_left _ _).trans (min_le_left _ _)).trans_lt (by linarith)
  let v (n : ℕ) : I := ⟨l n,(hl n).1.le,((min_le_left _ _).trans (min_le_right _ _)).trans (by norm_num)⟩
  choose q hq ha hb using fun n ↦ hchart (l n) (hl n)
  have ht : Tendsto (fun n : ℕ ↦ (h:ℝ)/((n:ℝ)+1)) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (tendsto_atTop_add_const_right atTop 1 (tendsto_natCast_atTop_atTop (R := ℝ)))
  have ht' : Tendsto (fun n : ℕ ↦ (n:ℝ)*l n) atTop (𝓝 (h:ℝ)) := by
    have hr : Tendsto (fun n : ℕ ↦ (n:ℝ)/(1+(n:ℝ))) atTop (𝓝 1) := by
      simpa using tendsto_add_mul_div_add_mul_atTop_nhds (0:ℝ) 1 1 one_ne_zero
    have h' := hr.const_mul (h:ℝ)
    simp only [mul_one] at h'
    apply h'.congr'
    filter_upwards [ht.eventually (Iio_mem_nhds hc)] with n hn
    dsimp [l]
    rw [min_eq_right hn.le]
    ring
  refine ⟨q,hq,?_⟩
  intro Ω _ P _ s
  exact jointPairCount_limit s a b hab p v ha hb h ht'

private noncomputable def couplingWeights (l b b' : ℝ) : Fin 5 → ℝ :=
  ![1-l-max b b', min b b', max (b'-b) 0, max (b-b') 0,l]

private theorem couplingWeights_nonneg {l b b' : ℝ} (hl : 0≤l)
    (hb : 0≤b) (hb' : 0≤b') (h1 : b≤1-l) (h2 : b'≤1-l) :
    ∀ i, 0≤couplingWeights l b b' i := by
  intro i
  fin_cases i
  · exact sub_nonneg.mpr (max_le h1 h2)
  · exact le_min hb hb'
  · exact le_max_right _ _
  · exact le_max_right _ _
  · exact hl

private theorem couplingWeights_sum (l b b' : ℝ) : HasSum (couplingWeights l b b') 1 := by
  convert hasSum_fintype (couplingWeights l b b') using 1
  symm
  simp [Fin.sum_univ_succ,couplingWeights]
  rcases le_total b b' with h|h
  · rw [max_eq_right h,min_eq_left h,max_eq_left (sub_nonneg.mpr h),max_eq_right (sub_nonpos.mpr h)]
    ring
  · rw [max_eq_left h,min_eq_right h,max_eq_right (sub_nonpos.mpr h),max_eq_left (sub_nonneg.mpr h)]
    ring

private noncomputable def couplingLaw (l b b' : ℝ) (hl : 0≤l)
    (hb : 0≤b) (hb' : 0≤b') (h1 : b≤1-l) (h2 : b'≤1-l) : ProbabilityMeasure (Fin 5) :=
  countLaw (couplingWeights l b b') (couplingWeights_nonneg hl hb hb' h1 h2) (couplingWeights_sum _ _ _)

private def actualMark : Fin 5 → ℕ×ℕ := ![(0,0),(1,0),(0,0),(1,0),(0,1)]
private def referenceMark : Fin 5 → ℕ×ℕ := ![(0,0),(1,0),(1,0),(0,0),(0,1)]

private theorem couplingLaw_real {l b b' : ℝ} {hl : 0≤l}
    {hb : 0≤b} {hb' : 0≤b'} {h1 : b≤1-l} {h2 : b'≤1-l} (i : Fin 5) :
    (couplingLaw l b b' hl hb hb' h1 h2 : Measure (Fin 5)).real {i} =
      couplingWeights l b b' i :=
  countLaw_mass _ _ _ i

private theorem coupling_actual_mass {l b b' : ℝ} {hl : 0≤l}
    {hb : 0≤b} {hb' : 0≤b'} {h1 : b≤1-l} {h2 : b'≤1-l} :
    let μ := (couplingLaw l b b' hl hb hb' h1 h2 : Measure (Fin 5)).map actualMark
    μ.real {(0,0)}=1-l-b ∧ μ.real {(1,0)}=b ∧ μ.real {(0,1)}=l := by
  intro μ
  have hm : Measurable actualMark := Measurable.of_discrete
  have h00 : actualMark ⁻¹' {(0,0)}=({0,2}:Set (Fin 5)) := by
    ext i
    fin_cases i <;> norm_num [actualMark,referenceMark]
  have h10 : actualMark ⁻¹' {(1,0)}=({1,3}:Set (Fin 5)) := by
    ext i
    fin_cases i <;> norm_num [actualMark,referenceMark]
  have h01 : actualMark ⁻¹' {(0,1)}=({4}:Set (Fin 5)) := by
    ext i
    fin_cases i <;> norm_num [actualMark,referenceMark]
  dsimp [μ]
  rw [map_measureReal_apply hm (measurableSet_singleton _),h00,
    map_measureReal_apply hm (measurableSet_singleton _),h10,
    map_measureReal_apply hm (measurableSet_singleton _),h01,
    show ({0,2}:Set (Fin 5))={0}∪{2} by ext i; simp [or_comm],
    show ({1,3}:Set (Fin 5))={1}∪{3} by ext i; simp [or_comm],
    measureReal_union (by simp) (measurableSet_singleton _),
    measureReal_union (by simp) (measurableSet_singleton _)]
  simp only [couplingLaw_real,couplingWeights,Matrix.cons_val_zero,Matrix.cons_val_one,
    Matrix.cons_val_two]
  simp
  rcases le_total b b' with h|h
  · rw [max_eq_right h,min_eq_left h,max_eq_left (sub_nonneg.mpr h),max_eq_right (sub_nonpos.mpr h)]
    constructor <;> ring
  · rw [max_eq_left h,min_eq_right h,max_eq_right (sub_nonpos.mpr h),max_eq_left (sub_nonneg.mpr h)]
    constructor <;> ring

private theorem coupling_reference_mass {l b b' : ℝ} {hl : 0≤l}
    {hb : 0≤b} {hb' : 0≤b'} {h1 : b≤1-l} {h2 : b'≤1-l} :
    let μ := (couplingLaw l b b' hl hb hb' h1 h2 : Measure (Fin 5)).map referenceMark
    μ.real {(0,0)}=1-l-b' ∧ μ.real {(1,0)}=b' ∧ μ.real {(0,1)}=l := by
  intro μ
  have hm : Measurable referenceMark := Measurable.of_discrete
  have h00 : referenceMark ⁻¹' {(0,0)}=({0,3}:Set (Fin 5)) := by
    ext i
    fin_cases i <;> norm_num [actualMark,referenceMark]
  have h10 : referenceMark ⁻¹' {(1,0)}=({1,2}:Set (Fin 5)) := by
    ext i
    fin_cases i <;> norm_num [actualMark,referenceMark]
  have h01 : referenceMark ⁻¹' {(0,1)}=({4}:Set (Fin 5)) := by
    ext i
    fin_cases i <;> norm_num [actualMark,referenceMark]
  dsimp [μ]
  rw [map_measureReal_apply hm (measurableSet_singleton _),h00,
    map_measureReal_apply hm (measurableSet_singleton _),h10,
    map_measureReal_apply hm (measurableSet_singleton _),h01,
    show ({0,3}:Set (Fin 5))={0}∪{3} by ext i; simp [or_comm],
    show ({1,2}:Set (Fin 5))={1}∪{2} by ext i; simp [or_comm],
    measureReal_union (by simp) (measurableSet_singleton _),
    measureReal_union (by simp) (measurableSet_singleton _)]
  simp only [couplingLaw_real,couplingWeights,Matrix.cons_val_zero,Matrix.cons_val_one,
    Matrix.cons_val_two]
  simp
  rcases le_total b b' with h|h
  · rw [max_eq_right h,min_eq_left h,max_eq_left (sub_nonneg.mpr h),max_eq_right (sub_nonpos.mpr h)]
    constructor <;> ring
  · rw [max_eq_left h,min_eq_right h,max_eq_right (sub_nonpos.mpr h),max_eq_left (sub_nonneg.mpr h)]
    constructor <;> ring

private theorem mark_mass {A : Type*} [MeasurableSpace A] [MeasurableSingletonClass A]
    (μ : Measure A) [IsProbabilityMeasure μ] (a b : A) (hab : a≠b) (z : ℕ×ℕ) :
    (μ.map (mark a b)).real {z} =
      if z=(0,0) then μ.real {a} else if z=(1,0) then μ.real {b}
      else if z=(0,1) then μ.real ({a,b}:Set A)ᶜ else 0 := by
  classical
  rw [map_measureReal_apply (mark_measurable a b) (measurableSet_singleton _)]
  split
  · subst z
    rw [show mark a b ⁻¹' {(0,0)}={a} by
      ext x
      by_cases h : x=b <;> by_cases h' : x=a <;> simp_all [mark]]
  split
  · subst z
    rw [show mark a b ⁻¹' {(1,0)}={b} by
      ext x
      by_cases h : x=b <;> by_cases h' : x=a <;> simp_all [mark]]
  split
  · subst z
    rw [show mark a b ⁻¹' {(0,1)}=({a,b}:Set A)ᶜ by
      ext x
      by_cases h : x=b <;> by_cases h' : x=a <;> simp_all [mark]]
  rw [show mark a b ⁻¹' {z}=∅ by
    ext x
    by_cases h : x=b <;> by_cases h' : x=a <;> simp_all [mark,eq_comm], measureReal_empty]

private theorem pairCount_mark_tuple {A Ω : Type*} [MeasurableSpace A] [MeasurableSingletonClass A]
    [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {μ : Measure A} (s : IIDSample P μ) (a b : A) (p : I) (n : ℕ) :
    (P.map (jointPairCount a b p n s.obs)) =
      (Measure.pi (fun _ : Fin n ↦ μ.map (mark a b))).map (fullCount p n) := by
  let t : IIDSample P (μ.map (mark a b)) :=
    ⟨fun i ω ↦ mark a b (s.obs i ω),
      s.independent.comp (fun _ ↦ mark a b) (fun _ ↦ mark_measurable _ _),
      fun i ↦ (show HasLaw (mark a b) (μ.map (mark a b)) μ from
        ⟨(mark_measurable a b).aemeasurable,rfl⟩).comp (s.law i)⟩
  have htuple := t.tupleLaw (index:=fun i : Fin n ↦ i.val) Fin.val_injective
  rw [← htuple.map_eq,AEMeasurable.map_map_of_aemeasurable
    (show Measurable (fullCount p n) by unfold fullCount centered; fun_prop).aemeasurable htuple.aemeasurable]
  congr 1
  funext ω
  unfold jointPairCount fullCount
  simp only [Function.comp_apply]
  congr 1
  · exact congrArg (centered p n) (Fin.sum_univ_eq_sum_range (fun i ↦ ((mark a b (s.obs i ω)).1:ℝ)) n).symm
  · exact (Fin.sum_univ_eq_sum_range (fun i ↦ (mark a b (s.obs i ω)).2) n).symm

private theorem coupling_mark_ae (i : Fin 5) :
    mark (0,0) (1,0) (actualMark i)=actualMark i ∧
    mark (0,0) (1,0) (referenceMark i)=referenceMark i := by
  fin_cases i <;> norm_num [mark,actualMark,referenceMark]

private noncomputable def couplingSample (q : ProbabilityMeasure (Fin 5)) :
    IIDSample (Measure.infinitePi (fun _ : ℕ ↦ (q:Measure (Fin 5)))) (q:Measure (Fin 5)) :=
  ⟨fun i ω ↦ ω i,iIndepFun_infinitePi (X:=fun _ x ↦ x) (fun _ ↦ measurable_id),
    fun i ↦ (measurePreserving_eval_infinitePi (fun _ : ℕ ↦ (q:Measure (Fin 5))) i).hasLaw⟩

private noncomputable def coupledActual (p : I) (n : ℕ) (z : ℕ → Fin 5) : ℝ×ℕ :=
  jointPairCount (0,0) (1,0) p n (fun i ω ↦ actualMark (ω i)) z

private noncomputable def coupledReference (p : I) (n : ℕ) (z : ℕ → Fin 5) : ℝ×ℕ :=
  jointPairCount (0,0) (1,0) p n (fun i ω ↦ referenceMark (ω i)) z

private def mismatch (i : Fin 5) : ℝ := if i=2 ∨ i=3 then 1 else 0

private theorem coupled_dist (p : I) (n : ℕ) (z : ℕ → Fin 5) :
    dist (coupledReference p n z) (coupledActual p n z) ≤
      (Real.sqrt (n:ℝ))⁻¹*∑ i ∈ Finset.range n, mismatch (z i) := by
  unfold coupledReference coupledActual jointPairCount centered
  simp_rw [(coupling_mark_ae _).1,(coupling_mark_ae _).2]
  have hsec (i : Fin 5) : (referenceMark i).2=(actualMark i).2 := by
    fin_cases i <;> rfl
  simp_rw [hsec]
  rw [dist_prod_same_right,Real.dist_eq,← mul_sub,abs_mul,abs_of_nonneg (by positivity : 0≤(Real.sqrt (n:ℝ))⁻¹),
    sub_sub_sub_cancel_right,← Finset.sum_sub_distrib]
  apply mul_le_mul_of_nonneg_left _ (by positivity)
  apply (Finset.abs_sum_le_sum_abs _ _).trans
  apply Finset.sum_le_sum
  intro i _
  generalize z i = j
  fin_cases j <;> norm_num [actualMark,referenceMark,mismatch]

private theorem coupled_integrable (p : I) (q : ProbabilityMeasure (Fin 5)) (n : ℕ) :
    Integrable (fun z ↦ dist (coupledReference p n z) (coupledActual p n z))
      (Measure.infinitePi (fun _ : ℕ ↦ (q:Measure (Fin 5)))) := by
  apply Integrable.of_bound (show Measurable (fun z ↦ dist (coupledReference p n z) (coupledActual p n z)) by
    unfold coupledActual coupledReference jointPairCount centered
    simp_rw [(coupling_mark_ae _).1,(coupling_mark_ae _).2]
    fun_prop).aestronglyMeasurable ((Real.sqrt (n:ℝ))⁻¹*n)
  exact ae_of_all _ fun z ↦ by
    rw [Real.norm_of_nonneg dist_nonneg]
    apply (coupled_dist p n z).trans
    gcongr
    calc
      _ ≤ ∑ _ ∈ Finset.range n, (1:ℝ) := Finset.sum_le_sum fun i _ ↦ by unfold mismatch; split <;> norm_num
      _ = _ := by simp

private theorem mismatch_integral {l b b' : ℝ} {hl : 0≤l}
    {hb : 0≤b} {hb' : 0≤b'} {h1 : b≤1-l} {h2 : b'≤1-l} :
    (∫ i, mismatch i ∂(couplingLaw l b b' hl hb hb' h1 h2 : Measure (Fin 5)))=|b-b'| := by
  let q := couplingLaw l b b' hl hb hb' h1 h2
  have he : mismatch = ({2,3}:Set (Fin 5)).indicator (fun _ ↦ (1:ℝ)) := by
    funext i
    simp [mismatch,Set.indicator]
  rw [he,integral_indicator (by simp),integral_const,measureReal_restrict_apply_univ,show ({2,3}:Set (Fin 5))={2}∪{3} by ext i; simp [or_comm],
    measureReal_union (by simp) (measurableSet_singleton _),smul_eq_mul,mul_one,
    couplingLaw_real,couplingLaw_real]
  simp [couplingWeights]
  rcases le_total b b' with h|h
  · rw [max_eq_left (sub_nonneg.mpr h),max_eq_right (sub_nonpos.mpr h),abs_of_nonpos (sub_nonpos.mpr h)]
    ring
  · rw [max_eq_right (sub_nonpos.mpr h),max_eq_left (sub_nonneg.mpr h),abs_of_nonneg (sub_nonneg.mpr h)]
    ring

private theorem coupled_expectation (p : I) {l b b' : ℝ} {hl : 0≤l}
    {hb : 0≤b} {hb' : 0≤b'} {h1 : b≤1-l} {h2 : b'≤1-l} (n : ℕ) :
    let q := couplingLaw l b b' hl hb hb' h1 h2
    (∫ z, dist (coupledReference p n z) (coupledActual p n z)
      ∂Measure.infinitePi (fun _ : ℕ ↦ (q:Measure (Fin 5)))) ≤
      (Real.sqrt (n:ℝ))⁻¹*((n:ℝ)*|b-b'|) := by
  intro q
  let P := Measure.infinitePi (fun _ : ℕ ↦ (q:Measure (Fin 5)))
  have hi (i : ℕ) : Integrable (fun z ↦ mismatch (z i)) P := by
    apply Integrable.of_bound ((Measurable.of_discrete : Measurable mismatch).comp (measurable_pi_apply i)).aestronglyMeasurable 1
    exact ae_of_all _ fun z ↦ by change ‖mismatch (z i)‖ ≤ 1; unfold mismatch; split <;> norm_num
  have he (i : ℕ) : (∫ z, mismatch (z i) ∂P)=|b-b'| := by
    exact ((couplingSample q).law i |>.integral_comp Measurable.of_discrete.aestronglyMeasurable).trans mismatch_integral
  calc
    _ ≤ ∫ z, (Real.sqrt (n:ℝ))⁻¹ * ∑ i ∈ Finset.range n, mismatch (z i) ∂P :=
      integral_mono (coupled_integrable p q n) ((integrable_finsetSum _ fun i _ ↦ hi i).const_mul _) (coupled_dist p n)
    _ = _ := by rw [integral_const_mul,integral_finsetSum _ (fun i _ ↦ hi i)]; simp [he,nsmul_eq_mul]

private theorem marked_measurable {A Ω : Type*} [MeasurableSpace A] [MeasurableSingletonClass A]
    [MeasurableSpace Ω] {P : Measure Ω} {μ : Measure A} (s : IIDSample P μ)
    (a b : A) (p : I) (n : ℕ) : AEMeasurable (jointPairCount a b p n s.obs) P := by
  unfold jointPairCount centered
  have h (i : ℕ) : AEMeasurable (fun ω ↦ mark a b (s.obs i ω)) P :=
    (mark_measurable a b).comp_aemeasurable (s.law i).aemeasurable
  have h1 (i : ℕ) : AEMeasurable (fun ω ↦ ((mark a b (s.obs i ω)).1:ℝ)) P :=
    (Measurable.of_discrete : Measurable (fun z : ℕ×ℕ ↦ (z.1:ℝ))).comp_aemeasurable (h i)
  have h2 (i : ℕ) : AEMeasurable (fun ω ↦ (mark a b (s.obs i ω)).2) P :=
    measurable_snd.comp_aemeasurable (h i)
  exact (((Finset.aemeasurable_fun_sum _ fun i _ ↦ h1 i).sub aemeasurable_const).const_mul _).prodMk
    (Finset.aemeasurable_fun_sum _ fun i _ ↦ h2 i)

/-- The joint limit is unchanged by errors in the conditional mixture
which are negligible at root-n scale. In particular an O(leakage) drift
from the target weight is harmless at leakage h/n. -/
theorem jointPairCount_limit_approx {A : Type*} [MeasurableSpace A] [MeasurableSingletonClass A]
    {Ω : ℕ → Type*} [∀ n, MeasurableSpace (Ω n)]
    {P : ∀ n, Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]
    {μ : ℕ → Measure A} [∀ n, IsProbabilityMeasure (μ n)]
    (s : ∀ n, IIDSample (P n) (μ n)) (a b : A) (hab : a≠b) (p : I)
    (h : ℝ≥0)
    (hl : Tendsto (fun n : ℕ ↦ (n:ℝ)*(leakage (μ n) ({a,b}:Set A):ℝ)) atTop (𝓝 (h:ℝ)))
    (hd : Tendsto (fun n : ℕ ↦ (Real.sqrt (n:ℝ))⁻¹*((n:ℝ)*
        |(μ n).real {b}-(1-(leakage (μ n) ({a,b}:Set A):ℝ))*(p:ℝ)|)) atTop (𝓝 0)) :
    TendstoInDistribution (fun n ↦ jointPairCount a b p n (s n).obs) atTop id P
      ((gaussianReal 0 ((p:ℝ)*(1-p)).toNNReal).prod (poissonMeasure h)) := by
  classical
  let l (n : ℕ) : I := leakage (μ n) ({a,b}:Set A)
  let v (n : ℕ) : ℝ := (μ n).real {b}
  let w (n : ℕ) : ℝ := (1-(l n:ℝ))*(p:ℝ)
  have hs (n : ℕ) : (μ n).real {a}+(μ n).real {b}=1-(l n:ℝ) := by
    change _=1-(μ n).real ({a,b}:Set A)ᶜ
    rw [probReal_compl_eq_one_sub (by simp),show ({a,b}:Set A)={a}∪{b} by ext x; simp [or_comm],
      measureReal_union (by simpa using hab) (measurableSet_singleton _)]
    ring
  have hv (n : ℕ) : v n≤1-(l n:ℝ) := by dsimp [v]; linarith [hs n,measureReal_nonneg (μ:=μ n) (s:={a})]
  have hw (n : ℕ) : w n≤1-(l n:ℝ) := mul_le_of_le_one_right (sub_nonneg.mpr (l n).2.2) p.2.2
  let q (n : ℕ) := couplingLaw (l n:ℝ) (v n) (w n) (l n).2.1
    measureReal_nonneg (mul_nonneg (sub_nonneg.mpr (l n).2.2) p.2.1) (hv n) (hw n)
  let R (n : ℕ) := Measure.infinitePi (fun _ : ℕ ↦ (q n:Measure (Fin 5)))
  let Aμ (n : ℕ) := (q n:Measure (Fin 5)).map actualMark
  let Bμ (n : ℕ) := (q n:Measure (Fin 5)).map referenceMark
  have hA (n : ℕ) : (Aμ n).real {(0,0)}=1-(l n:ℝ)-v n ∧
      (Aμ n).real {(1,0)}=v n ∧ (Aμ n).real {(0,1)}=(l n:ℝ) := coupling_actual_mass
  have hB (n : ℕ) : (Bμ n).real {(0,0)}=1-(l n:ℝ)-w n ∧
      (Bμ n).real {(1,0)}=w n ∧ (Bμ n).real {(0,1)}=(l n:ℝ) := coupling_reference_mass
  have hmA : Measurable actualMark := Measurable.of_discrete
  have hmB : Measurable referenceMark := Measurable.of_discrete
  haveI : ∀ n, IsProbabilityMeasure (Aμ n) := fun n ↦ (Measure.isProbabilityMeasure_map_iff hmA.aemeasurable).2 inferInstance
  haveI : ∀ n, IsProbabilityMeasure (Bμ n) := fun n ↦ (Measure.isProbabilityMeasure_map_iff hmB.aemeasurable).2 inferInstance
  let as (n : ℕ) : IIDSample (R n) (Aμ n) :=
    ⟨fun i z ↦ actualMark (z i),(couplingSample (q n)).independent.comp (fun _ ↦ actualMark) (fun _ ↦ hmA),
      fun i ↦ (show HasLaw actualMark (Aμ n) (q n:Measure (Fin 5)) from ⟨hmA.aemeasurable,rfl⟩).comp
        ((couplingSample (q n)).law i)⟩
  let bs (n : ℕ) : IIDSample (R n) (Bμ n) :=
    ⟨fun i z ↦ referenceMark (z i),(couplingSample (q n)).independent.comp (fun _ ↦ referenceMark) (fun _ ↦ hmB),
      fun i ↦ (show HasLaw referenceMark (Bμ n) (q n:Measure (Fin 5)) from ⟨hmB.aemeasurable,rfl⟩).comp
        ((couplingSample (q n)).law i)⟩
  have href : TendstoInDistribution (coupledReference p) atTop id R
      ((gaussianReal 0 ((p:ℝ)*(1-p)).toNNReal).prod (poissonMeasure h)) := by
    apply jointPairCount_limit bs (0,0) (1,0) (by decide) p l ?_ (fun n ↦ (hB n).2.1) h hl
    intro n
    rw [(hB n).1]
    dsimp [w]
    ring
  have hact : TendstoInDistribution (coupledActual p) atTop id R
      ((gaussianReal 0 ((p:ℝ)*(1-p)).toNNReal).prod (poissonMeasure h)) := by
    apply triangular_expected_dist href (fun n ↦ marked_measurable (as n) (0,0) (1,0) p n)
      (fun n ↦ coupled_integrable p (q n) n)
    apply squeeze_zero (fun n ↦ integral_nonneg fun _ ↦ dist_nonneg)
      (fun n ↦ coupled_expectation p (l:=l n) (b:=v n) (b':=w n) n)
    exact hd
  have hmap (n : ℕ) : (μ n).map (mark a b) = (Aμ n).map (mark (0,0) (1,0)) := by
    apply Measure.ext_of_measureReal_singleton
    intro z
    rw [mark_mass (μ n) a b hab,mark_mass (Aμ n) (0,0) (1,0) (by decide)]
    have he : (Aμ n).real ({(0,0),(1,0)}:Set (ℕ×ℕ))ᶜ=(l n:ℝ) := by
      rw [probReal_compl_eq_one_sub (by simp),show ({(0,0),(1,0)}:Set (ℕ×ℕ))={(0,0)}∪{(1,0)} by ext x; simp [or_comm],
        measureReal_union (by simp) (measurableSet_singleton _),(hA n).1,(hA n).2.1]
      ring
    rw [(hA n).1,(hA n).2.1,he]
    have hh : (μ n).real {a}=1-(l n:ℝ)-v n := by dsimp [v]; linarith [hs n]
    rw [hh]
    rfl
  refine ⟨fun n ↦ marked_measurable (s n) a b p n,aemeasurable_id,?_⟩
  apply hact.tendsto.congr
  intro n
  apply Subtype.ext
  change (R n).map (jointPairCount (0,0) (1,0) p n (as n).obs) =
    (P n).map (jointPairCount a b p n (s n).obs)
  rw [pairCount_mark_tuple (as n),pairCount_mark_tuple (s n),hmap]

/-- Actual charts with exact escaped mass and O(leakage) mixture drift
are sufficient for the full joint experiment. -/
theorem approx_pair_chart_experiment {A : Type*} [MeasurableSpace A] [MeasurableSingletonClass A]
    (C : Set (ProbabilityMeasure A)) (a b : A) (hab : a≠b) (p : I) (h : ℝ≥0) (hh : 0<h)
    (hchart : ∃ ε>0, ∀ l∈Ioo 0 ε, ∃ q∈C,
      (q:Measure A).real {a}+(q:Measure A).real {b}=1-l ∧
      |(q:Measure A).real {b}-(1-l)*(p:ℝ)|≤l) :
    ∃ μ : ℕ→ProbabilityMeasure A, (∀ n, μ n∈C) ∧
      (∀ {Ω : ℕ→Type*} [∀ n, MeasurableSpace (Ω n)]
        {P : ∀ n, Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]
        (s : ∀ n, IIDSample (P n) (μ n:Measure A)),
        TendstoInDistribution (fun n ↦ jointPairCount a b p n (s n).obs)
          atTop id P ((gaussianReal 0 ((p:ℝ)*(1-p)).toNNReal).prod (poissonMeasure h))) := by
  classical
  obtain ⟨ε,hε,hchart⟩ := hchart
  let c := ε/2
  have hc : 0<c := by positivity
  let l (n : ℕ) : ℝ := min c ((h:ℝ)/((n:ℝ)+1))
  have hl (n : ℕ) : l n∈Ioo 0 ε := by
    refine ⟨lt_min hc (div_pos (by exact_mod_cast hh) (by positivity)),?_⟩
    exact (min_le_left _ _).trans_lt (by dsimp [c]; linarith)
  choose q hq hsum hb using fun n ↦ hchart (l n) (hl n)
  have ht : Tendsto (fun n : ℕ ↦ (h:ℝ)/((n:ℝ)+1)) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (tendsto_atTop_add_const_right atTop 1 (tendsto_natCast_atTop_atTop (R := ℝ)))
  have ht' : Tendsto (fun n : ℕ ↦ (n:ℝ)*l n) atTop (𝓝 (h:ℝ)) := by
    have hr : Tendsto (fun n : ℕ ↦ (n:ℝ)/(1+(n:ℝ))) atTop (𝓝 1) := by
      simpa using tendsto_add_mul_div_add_mul_atTop_nhds (0:ℝ) 1 1 one_ne_zero
    have h' := hr.const_mul (h:ℝ)
    simp only [mul_one] at h'
    apply h'.congr'
    filter_upwards [ht.eventually (Iio_mem_nhds hc)] with n hn
    dsimp [l]
    rw [min_eq_right hn.le]
    ring
  have he (n : ℕ) : (leakage (q n:Measure A) ({a,b}:Set A):ℝ)=l n := by
    change (q n:Measure A).real ({a,b}:Set A)ᶜ=l n
    rw [probReal_compl_eq_one_sub (by simp),show ({a,b}:Set A)={a}∪{b} by ext x; simp [or_comm],
      measureReal_union (by simpa using hab) (measurableSet_singleton _)]
    linarith [hsum n]
  refine ⟨q,hq,?_⟩
  intro Ω _ P _ s
  apply jointPairCount_limit_approx s a b hab p h
  · simpa only [he] using ht'
  · simp_rw [he]
    apply squeeze_zero (fun n ↦ by positivity)
      (fun n ↦ mul_le_mul_of_nonneg_left (mul_le_mul_of_nonneg_left (hb n) (by positivity)) (by positivity))
    simpa using (tendsto_inv_atTop_zero.comp (Real.tendsto_sqrt_atTop.comp
      (tendsto_natCast_atTop_atTop (R:=ℝ)))).mul ht'

end Asymptotics.Lattice
end
