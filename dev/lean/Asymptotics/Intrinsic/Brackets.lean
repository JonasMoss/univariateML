module

public import Asymptotics.Intrinsic.PathProcess
public import Mathlib.Probability.Independence.Integration

set_option linter.style.header false

/-!
# One-sided chaining with population brackets

## Deviations

The brackets must hold simultaneously off a common null set. No
measurability of the empirical supremum is needed.
-/

@[expose] public section
open MeasureTheory ProbabilityTheory Real Finset Filter Topology
namespace Asymptotics.Intrinsic

variable {X Ω ι : Type*} [MeasurableSpace X] [MeasurableSpace Ω]
    {P : Measure Ω} {ν : Measure X} {n : ℕ} {a c : ℝ}
    [IsProbabilityMeasure P] [IsProbabilityMeasure ν]

theorem exp_nonpos_quadratic {y : ℝ} (hy : y ≤ 0) : exp y ≤ 1 + y + y ^ 2 := by
  rw [← mul_le_mul_iff_right₀ (exp_pos (-y)), ← exp_add, neg_add_cancel, exp_zero]
  have hp : 0 ≤ 1 + y + y ^ 2 := by nlinarith [sq_nonneg (y + 1/2)]
  exact le_trans (by nlinarith [mul_nonpos_of_nonpos_of_nonneg hy (sq_nonneg y)] :
    1 ≤ (-y + 1) * (1 + y + y ^ 2)) (mul_le_mul_of_nonneg_right (add_one_le_exp _) hp)

/-- A nonpositive function needs only a second moment for the upper tail. -/
theorem nonpos_mgf {f : X → ℝ} (hf : MemLp f 2 ν) (hs : ∀ᵐ x ∂ν, f x ≤ 0)
    {t : ℝ} (ht : 0 ≤ t) :
    (∫ x, exp (t * f x) ∂ν) ≤ exp (t * (∫ x, f x ∂ν) + t ^ 2 * ∫ x, f x ^ 2 ∂ν) := by
  have hi := (hf.integrable one_le_two).const_mul t
  have hj := hf.integrable_sq.const_mul (t ^ 2)
  have hI : Integrable (fun x ↦ exp (t * f x)) ν := by
    apply (integrable_const (1 : ℝ)).mono'
      (continuous_exp.comp_aestronglyMeasurable hi.aestronglyMeasurable)
    filter_upwards [hs] with x hx
    rw [Real.norm_of_nonneg (exp_pos _).le]
    exact exp_le_one_iff.mpr (mul_nonpos_of_nonneg_of_nonpos ht hx)
  have h := integral_mono_ae hI (((integrable_const (1 : ℝ)).add hi).add hj)
    (hs.mono fun x hx ↦ by
      simpa only [Pi.add_apply,mul_pow] using
        exp_nonpos_quadratic (mul_nonpos_of_nonneg_of_nonpos ht hx))
  simp only [Pi.add_apply] at h
  have hk : Integrable (fun x ↦ 1 + t * f x) ν := (integrable_const _).add hi
  rw [integral_add hk hj, integral_add (integrable_const _) hi,
    integral_const,probReal_univ,one_smul,integral_const_mul,integral_const_mul] at h
  exact h.trans ((le_of_eq (by ring)).trans (add_one_le_exp _))

theorem iid_upper_mgf (S : IIDSample P ν) (hn : 0 < n)
    {f : X → ℝ} (hf : MemLp f 2 ν) (hs : ∀ᵐ x ∂ν, f x ≤ 0)
    (ha : 0 < a) (he : (∫ x, f x ^ 2 ∂ν) ≤ a ^ 2) :
    Integrable (fun ω ↦ exp (iidProcess S n f ω / a)) P ∧
    (∫ ω, exp (iidProcess S n f ω / a) ∂P) ≤ exp 1 := by
  let t := (Real.sqrt n * a)⁻¹
  let m := ∫ x, f x ∂ν
  let g := fun x ↦ exp (t * f x)
  let Y := fun ω ↦ ∏ i : Fin n, g (S.obs i ω)
  have ht : 0 < t := by unfold t; positivity
  have hm : AEStronglyMeasurable g ν :=
    continuous_exp.comp_aestronglyMeasurable (hf.const_mul t).aestronglyMeasurable
  have hY : Integrable Y P := by
    have hmeas (i : Fin n) : AEStronglyMeasurable (g ∘ S.obs i) P := by
      apply AEStronglyMeasurable.comp_aemeasurable _ (S.law i).aemeasurable
      rwa [(S.law i).map_eq]
    apply (integrable_const (1 : ℝ)).mono' (Finset.aestronglyMeasurable_fun_prod _
      (fun i _ ↦ hmeas i))
    have hle (i : Fin n) : ∀ᵐ ω ∂P, f (S.obs i ω) ≤ 0 := by
      have h := hs
      rw [← (S.law i).map_eq] at h
      exact ae_of_ae_map (S.law i).aemeasurable h
    filter_upwards [ae_all_iff.mpr hle] with ω hω
    change ‖Y ω‖ ≤ 1
    unfold Y g
    rw [Real.norm_of_nonneg (by positivity)]
    exact (prod_le_prod₀ (fun _ _ ↦ (exp_pos _).le) (fun i _ ↦
      exp_le_one_iff.mpr (mul_nonpos_of_nonneg_of_nonpos ht.le (hω i)))).trans_eq (by simp)
  have hi : (∫ ω, Y ω ∂P) = (∫ x, g x ∂ν) ^ n := by
    have hi := iIndepFun.integral_fun_prod_comp (S.independent.precomp (Fin.val_injective (n := n)))
      (f := fun _ ↦ g) (fun i ↦ (S.law i).aemeasurable)
      (fun i ↦ by simp only [(S.law i).map_eq]; exact hm)
    have heq (i : Fin n) : (∫ ω, g (S.obs i ω) ∂P) = ∫ x, g x ∂ν :=
      (S.law i).integral_comp hm
    simpa only [Function.comp_apply,heq,prod_const,card_univ,Fintype.card_fin] using hi
  have hall : (fun ω ↦ exp (iidProcess S n f ω / a)) =
      fun ω ↦ Y ω * exp (-(n : ℝ) * (t * m)) := by
    ext ω
    unfold Y g iidProcess
    rw [← Real.exp_sum,← exp_add,← mul_sum,Fin.sum_univ_eq_sum_range
      (fun i ↦ f (S.obs i ω))]
    congr 1
    unfold t m
    ring
  rw [hall]
  refine ⟨hY.mul_const _,?_⟩
  rw [integral_mul_const, hi]
  refine (mul_le_mul_of_nonneg_right (pow_le_pow_left₀
    (integral_nonneg fun _ ↦ (exp_pos _).le) (nonpos_mgf hf hs ht.le) n)
      (exp_pos _).le).trans ?_
  rw [← exp_nat_mul,← exp_add,exp_le_exp]
  have heq : (n : ℝ) * t ^ 2 * a ^ 2 = 1 := by
    unfold t
    rw [inv_pow,mul_pow,Real.sq_sqrt (by positivity)]
    field_simp
  unfold m
  linarith [mul_le_mul_of_nonneg_left he (show 0 ≤ (n : ℝ) * t ^ 2 by positivity)]

/-- A finite family of nonpositive increments has an upper majorant
with logarithmic cost. -/
theorem upper_max (S : IIDSample P ν) (hn : 0 < n)
    (D : Finset (X → ℝ)) (ha : 0 < a) (hc : 0 ≤ c) (hd : (D.card : ℝ) ≤ exp c)
    (hf : ∀ f ∈ D, MemLp f 2 ν ∧ (∀ᵐ x ∂ν, f x ≤ 0) ∧ (∫ x, f x ^ 2 ∂ν) ≤ a ^ 2) :
    ∃ B : Ω → ℝ, Integrable B P ∧ (∀ ω, 0 ≤ B ω) ∧ (∫ ω, B ω ∂P) ≤ a * (c + 2) ∧
      ∀ ω, ∀ f ∈ D, iidProcess S n f ω ≤ B ω := by
  let F := fun (f : X → ℝ) ω ↦ exp (iidProcess S n f ω / a) * exp (-(c + 1))
  have hi (f) (h : f ∈ D) := iid_upper_mgf S hn (hf f h).1 (hf f h).2.1 ha (hf f h).2.2
  have hj (f) (h : f ∈ D) : Integrable (F f) P := (hi f h).1.mul_const _
  have hp (f) (ω) : 0 ≤ F f ω := by unfold F; positivity
  have hs : Integrable (fun ω ↦ ∑ f ∈ D, F f ω) P := integrable_finsetSum D hj
  refine ⟨fun ω ↦ a * (c + ∑ f ∈ D, F f ω), ((integrable_const _).add hs).const_mul _,
    fun ω ↦ mul_nonneg ha.le (add_nonneg hc (sum_nonneg fun f _ ↦ hp f ω)),?_,?_⟩
  · rw [integral_const_mul,integral_add (integrable_const _) hs,integral_const,
      probReal_univ,one_smul,integral_finsetSum _ hj]
    apply mul_le_mul_of_nonneg_left _ ha.le
    apply add_le_add_right
    refine (sum_le_card_nsmul D _ (exp 1 * exp (-(c + 1))) ?_).trans ?_
    · intro f h
      unfold F
      rw [integral_mul_const]
      exact mul_le_mul_of_nonneg_right (hi f h).2 (exp_pos _).le
    rw [nsmul_eq_mul]
    refine (mul_le_mul_of_nonneg_right hd (by positivity)).trans ?_
    rw [← exp_add,← exp_add]
    norm_num [show c + (1 + -(c + 1)) = 0 by ring]
  intro ω f h
  have he := single_le_sum (f := fun g ↦ F g ω) (fun g _ ↦ hp g ω) h
  have h1 := add_one_le_exp (iidProcess S n f ω / a + -(c + 1))
  rw [exp_add] at h1
  change _ ≤ a * (c + ∑ g ∈ D, F g ω)
  rw [mul_comm, ← div_le_iff₀ ha]
  unfold F at *
  linarith

/-- Finite upper brackets. Sizes are L² gaps, and c is a log count. -/
structure UpperNet (ν : Measure X) (f u : ι → X → ℝ) (a c : ℝ) : Prop where
  finite : ∃ D : Finset (X → ℝ), (D.card : ℝ) ≤ exp c ∧ ∀ i, u i ∈ D
  square : ∀ i, MemLp (u i) 2 ν
  above : ∀ᵐ x ∂ν, ∀ i, f i x ≤ u i x
  gap : ∀ i, (∫ x, (u i x - f i x) ^ 2 ∂ν) ≤ a ^ 2

variable {f u v : ι → X → ℝ} {b d : ℝ}

omit [IsProbabilityMeasure ν] in
theorem UpperNet.refine (h : UpperNet ν f u a c) (k : UpperNet ν f v b d)
    (hf : ∀ i, MemLp (f i) 2 ν) :
    UpperNet ν f (u ⊓ v) b (c + d) := by
  classical
  refine ⟨?_,fun i ↦ (h.square i).inf (k.square i),?_,?_⟩
  · obtain ⟨D,hd,hu⟩ := h.finite
    obtain ⟨E,he,hv⟩ := k.finite
    refine ⟨(D ×ˢ E).image (fun z ↦ z.1 ⊓ z.2),?_,fun i ↦
      mem_image.mpr ⟨(u i,v i),mem_product.mpr ⟨hu i,hv i⟩,rfl⟩⟩
    refine (Nat.cast_le.mpr card_image_le).trans ?_
    rw [card_product,Nat.cast_mul,exp_add]
    exact mul_le_mul hd he (by positivity) (exp_pos _).le
  · filter_upwards [h.above,k.above] with x hx hy
    exact fun i ↦ le_min (hx i) (hy i)
  intro i
  refine (integral_mono_ae (((h.square i).inf (k.square i)).sub (hf i)).integrable_sq
    ((k.square i).sub (hf i)).integrable_sq ?_).trans (k.gap i)
  filter_upwards [h.above,k.above] with x hx hy
  exact pow_le_pow_left₀ (sub_nonneg.mpr (le_min (hx i) (hy i)))
    (sub_le_sub (min_le_right _ _) le_rfl) 2

theorem UpperNet.increment (h : UpperNet ν f u a c) (k : UpperNet ν f v b d)
    (hf : ∀ i, MemLp (f i) 2 ν) (hvu : ∀ x i, v i x ≤ u i x)
    (S : IIDSample P ν) (hn : 0 < n) (ha : 0 < a) (hc : 0 ≤ c + d) :
    ∃ B : Ω → ℝ, Integrable B P ∧ (∀ ω, 0 ≤ B ω) ∧ (∫ ω, B ω ∂P) ≤ a * (c + d + 2) ∧
      ∀ ω i, iidProcess S n (v i) ω - iidProcess S n (u i) ω ≤ B ω := by
  classical
  obtain ⟨D,hd,hu⟩ := h.finite
  obtain ⟨E,he,hv⟩ := k.finite
  let F := (D ×ˢ E).image (fun z ↦ z.2 - z.1)
  let M := F.filter fun w ↦ ∃ i, v i - u i = w
  have hm : (M.card : ℝ) ≤ exp (c + d) := by
    refine (Nat.cast_le.mpr ((card_filter_le _ _).trans card_image_le)).trans ?_
    rw [card_product,Nat.cast_mul,exp_add]
    exact mul_le_mul hd he (by positivity) (exp_pos _).le
  have hi (w) (hw : w ∈ M) : MemLp w 2 ν ∧ (∀ᵐ x ∂ν, w x ≤ 0) ∧
      (∫ x, w x ^ 2 ∂ν) ≤ a ^ 2 := by
    obtain ⟨i,rfl⟩ := (mem_filter.mp hw).2
    refine ⟨(k.square i).sub (h.square i),ae_of_all _ fun x ↦ sub_nonpos.mpr (hvu x i),?_⟩
    refine (integral_mono_ae ((k.square i).sub (h.square i)).integrable_sq
      ((h.square i).sub (hf i)).integrable_sq ?_).trans (h.gap i)
    filter_upwards [k.above] with x hx
    simp only [Pi.sub_apply]
    rw [sub_sq_comm]
    exact pow_le_pow_left₀ (sub_nonneg.mpr (hvu x i)) (by linarith [hx i]) 2
  obtain ⟨B,hI,hp,hb,hh⟩ := upper_max S hn M ha hc hm hi
  refine ⟨B,hI,hp,hb,fun ω i ↦ ?_⟩
  have hw : v i - u i ∈ M := mem_filter.mpr
    ⟨mem_image.mpr ⟨(u i,v i),mem_product.mpr ⟨hu i,hv i⟩,rfl⟩,i,rfl⟩
  have ht := hh ω _ hw
  rw [iidProcess_sub S n ((k.square i).integrable one_le_two)
    ((h.square i).integrable one_le_two)] at ht
  exact ht

/-- A common initial upper function, then finite upper approximations
on successively finer scales. They need not be nested. -/
def BracketChain (ν : Measure X) (f : ι → X → ℝ) (a c : ℝ) : Prop :=
  (∀ i, MemLp (f i) 2 ν) ∧ (∃ B : X → ℝ, Measurable B ∧ MemLp B 2 ν ∧
    (∫ x, B x ^ 2 ∂ν) ≤ a ^ 2 ∧ UpperNet ν f (fun _ ↦ B) a 0) ∧
    ∀ k : ℕ, ∃ u, UpperNet ν f u (a / 4 ^ k) (c * 2 ^ k)

theorem BracketChain.partialBound (h : BracketChain ν f a c)
    (S : IIDSample P ν) (hn : 0 < n) (ha : 0 < a) (hc : 0 ≤ c) (k : ℕ) :
    ∃ u B, UpperNet ν f u (a / 4 ^ k) (2 * c * 2 ^ k) ∧
      Integrable B P ∧ (∀ ω, 0 ≤ B ω) ∧
      (∫ ω, B ω ∂P) ≤ a + a * (12 * c + 4) - a * (12 * c + 4) / 2 ^ k ∧
      ∀ ω i, iidProcess S n (u i) ω ≤ B ω := by
  induction k with
  | zero =>
    obtain ⟨F,hm,hi,he,hu⟩ := h.2.1
    obtain ⟨hj,hv⟩ := iidProcess_contraction S hn hm hi
    refine ⟨fun _ ↦ F, fun ω ↦ |iidProcess S n F ω|,?_,hj.abs.integrable one_le_two,
      fun _ ↦ abs_nonneg _,?_,fun _ _ ↦ le_abs_self _⟩
    · rw [pow_zero,div_one]
      obtain ⟨D,hd,hD⟩ := hu.finite
      exact {hu with finite := ⟨D,hd.trans (exp_le_exp.mpr (by positivity)),hD⟩}
    rw [pow_zero,div_one,add_sub_cancel_right]
    have ht := variance_nonneg (fun ω ↦ |iidProcess S n F ω|) P
    rw [variance_eq_sub (show MemLp (fun ω ↦ |iidProcess S n F ω|) 2 P from hj.abs)] at ht
    simp only [Pi.pow_apply,sq_abs] at ht
    exact le_of_sq_le_sq ((sub_nonneg.mp ht).trans (hv.trans he)) ha.le
  | succ k ih =>
    obtain ⟨u,B,hu,hB,hp,he,hh⟩ := ih
    obtain ⟨v,hv⟩ := h.2.2 (k + 1)
    have hw := hu.refine hv h.1
    obtain ⟨M,hi,hm,hmean,hd⟩ := hu.increment hw h.1
      (fun x i ↦ min_le_left _ _) S hn (by positivity) (by positivity)
    have hc' : 2 * c * 2 ^ k + c * 2 ^ (k + 1) = 2 * c * 2 ^ (k + 1) := by rw [pow_succ]; ring
    rw [hc'] at hw
    refine ⟨u ⊓ v,fun ω ↦ B ω + M ω,hw,hB.add hi,fun ω ↦ add_nonneg (hp ω) (hm ω),?_,?_⟩
    · rw [integral_add hB hi]
      refine (add_le_add he hmean).trans ?_
      rw [pow_succ,show (4 : ℝ) ^ k = (2 ^ k) ^ 2 by rw [← pow_mul,mul_comm,pow_mul]; norm_num]
      have ht : (1 : ℝ) ≤ 2 ^ k := one_le_pow₀ (by norm_num)
      field_simp
      nlinarith [mul_le_mul_of_nonneg_left ht ha.le]
    intro ω i
    exact (sub_le_iff_le_add'.mp (hd ω i)).trans (add_le_add (hh ω i) le_rfl)

omit [IsProbabilityMeasure P] in
/-- The terminal bracket only costs its population gap times sqrt n. -/
theorem UpperNet.terminal (h : UpperNet ν f u a c) (S : IIDSample P ν)
    (hn : 0 < n) (ha : 0 ≤ a) (hf : ∀ i, MemLp (f i) 2 ν) :
    ∀ᵐ ω ∂P, ∀ i, iidProcess S n (f i) ω ≤ iidProcess S n (u i) ω + Real.sqrt n * a := by
  have hs (j : ℕ) : ∀ᵐ ω ∂P, ∀ i, f i (S.obs j ω) ≤ u i (S.obs j ω) := by
    have ht := h.above
    rw [← (S.law j).map_eq] at ht
    exact ae_of_ae_map (S.law j).aemeasurable ht
  filter_upwards [ae_all_iff.mpr hs] with ω hω
  intro i
  have ht := variance_nonneg (u i - f i) ν
  rw [variance_eq_sub ((h.square i).sub (hf i))] at ht
  simp only [Pi.pow_apply,Pi.sub_apply] at ht
  have hm := le_of_sq_le_sq ((sub_nonneg.mp ht).trans (h.gap i)) ha
  rw [integral_sub ((h.square i).integrable one_le_two) ((hf i).integrable one_le_two)] at hm
  have hl := sum_le_sum (s := range n) fun j _ ↦ hω j i
  unfold iidProcess
  have hp : 0 < Real.sqrt (n : ℝ) := by positivity
  rw [inv_mul_le_iff₀ hp, mul_add, mul_inv_cancel_left₀ hp.ne',← mul_assoc,← sq,
    Real.sq_sqrt (by positivity)]
  linarith [mul_le_mul_of_nonneg_left hm (Nat.cast_nonneg n)]

theorem BracketChain.maximal (h : BracketChain ν f a c) (S : IIDSample P ν)
    (hn : 0 < n) (ha : 0 < a) (hc : 0 ≤ c) :
    ∃ B : Ω → ℝ, Integrable B P ∧ (∀ ω, 0 ≤ B ω) ∧
      (∫ ω, B ω ∂P) ≤ a * (12 * c + 6) ∧
      ∀ᵐ ω ∂P, ∀ i, iidProcess S n (f i) ω ≤ B ω := by
  obtain ⟨k,hk⟩ := pow_unbounded_of_one_lt (Real.sqrt n) (by norm_num : (1 : ℝ) < 4)
  obtain ⟨u,B,hu,hi,hp,he,hd⟩ := h.partialBound S hn ha hc k
  refine ⟨fun ω ↦ B ω + a,hi.add (integrable_const _),fun ω ↦ add_nonneg (hp ω) ha.le,?_,?_⟩
  · rw [integral_add hi (integrable_const _),integral_const,probReal_univ,one_smul]
    linarith [show 0 ≤ a * (12 * c + 4) / 2 ^ k by positivity]
  filter_upwards [hu.terminal S hn (by positivity) h.1] with ω hω
  intro i
  refine (hω i).trans (add_le_add (hd ω i) ?_)
  rw [← mul_div_assoc,div_le_iff₀ (by positivity),mul_comm a]
  exact mul_le_mul_of_nonneg_right hk.le ha.le

end Asymptotics.Intrinsic
end
