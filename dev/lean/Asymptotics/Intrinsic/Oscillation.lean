module

public import Asymptotics.Intrinsic.Brackets

set_option linter.style.header false

/-!
# Local oscillation bounds for finite-dimensional index sets

## Deviations

The local and global bounds concern simultaneous versions, with measurable
majorants. The covering constant depends only on the fixed normed space.
-/

@[expose] public section
open MeasureTheory ProbabilityTheory Finset Filter Topology
namespace Asymptotics.Intrinsic

variable {V X Ω ι : Type*} [NormedAddCommGroup V] [NormedSpace ℝ V]
    [MeasurableSpace X] [MeasurableSpace Ω] {P : Measure Ω} {ν : Measure X}
    {R L b D c : ℝ} {f : ι → X → ℝ} {z : ι → V}

def BallNets (V : Type*) [NormedAddCommGroup V] (c : ℝ) : Prop :=
  ∀ R : ℝ, 0 < R → ∀ k : ℕ, ∃ F : Finset V, (F.card : ℝ) ≤ Real.exp (c * 2 ^ k) ∧
    ∀ x : V, ‖x‖ ≤ R → ∃ y ∈ F, ‖x - y‖ ≤ R / 16 ^ k

/-- A mesh of radius R / 16^k with log cardinality linear in the depth.
This rate also works for classes with a square-root modulus. -/
theorem finite_dimensional_mesh (V : Type*) [NormedAddCommGroup V] [NormedSpace ℝ V]
    [FiniteDimensional ℝ V] : ∃ c : ℝ, 0 ≤ c ∧ ∀ R : ℝ, 0 < R → ∀ k : ℕ,
    ∃ F : Finset V, (F.card : ℝ) ≤ Real.exp (c * (k + 1 : ℝ)) ∧
      ∀ x : V, ‖x‖ ≤ R → ∃ y ∈ F, ‖x - y‖ ≤ R / 16 ^ k := by
  classical
  obtain ⟨s,_,hs,hd⟩ := (isCompact_closedBall (0 : V) 1).finite_cover_balls
    (show (0 : ℝ) < 1 / 16 by norm_num)
  let E := hs.toFinset
  let c := (E.card : ℝ)
  have hc : 0 ≤ c := by unfold c; positivity
  refine ⟨c,hc,fun R hR k ↦ ?_⟩
  induction k with
  | zero =>
    refine ⟨{0},by simpa using Real.one_le_exp_iff.mpr hc,fun x hx ↦ ⟨0,by simp,?_⟩⟩
    simpa using hx
  | succ k ih =>
    obtain ⟨F,hF,hcov⟩ := ih
    let r := R / 16 ^ k
    have hr : 0 < r := by unfold r; positivity
    refine ⟨(F ×ˢ E).image (fun z ↦ z.1 + r • z.2),?_,?_⟩
    · refine (Nat.cast_le.mpr card_image_le).trans ?_
      rw [card_product,Nat.cast_mul]
      have hE : (E.card : ℝ) ≤ Real.exp c := by
        change c ≤ _
        linarith [Real.add_one_le_exp c]
      refine (mul_le_mul hF hE (by positivity) (Real.exp_pos _).le).trans_eq ?_
      rw [← Real.exp_add,Nat.cast_succ]
      congr 1
      ring
    intro x hx
    obtain ⟨y,hy,he⟩ := hcov x hx
    have hm : r⁻¹ • (x - y) ∈ Metric.closedBall (0 : V) 1 := by
      rw [Metric.mem_closedBall,dist_zero_right,norm_smul,Real.norm_of_nonneg (by positivity),
        inv_mul_le_iff₀ hr,mul_one]
      exact he
    obtain ⟨w,hw,hb⟩ := Set.mem_iUnion₂.mp (hd hm)
    refine ⟨y + r • w,mem_image.mpr ⟨(y,w),mem_product.mpr ⟨hy,by simpa [E] using hw⟩,rfl⟩,?_⟩
    rw [Metric.mem_ball,dist_eq_norm] at hb
    have hl := mul_le_mul_of_nonneg_left hb.le hr.le
    rw [← Real.norm_of_nonneg hr.le,← norm_smul,smul_sub,Real.norm_of_nonneg hr.le,
      smul_inv_smul₀ hr.ne',sub_sub] at hl
    exact hl.trans_eq (by unfold r; rw [pow_succ]; ring)

theorem finite_dimensional_nets (V : Type*) [NormedAddCommGroup V] [NormedSpace ℝ V]
    [FiniteDimensional ℝ V] : ∃ c : ℝ, 0 ≤ c ∧ BallNets V c := by
  obtain ⟨c,hc,hn⟩ := finite_dimensional_mesh V
  refine ⟨c,hc,fun R hR k ↦ ?_⟩
  obtain ⟨F,hF,hcov⟩ := hn R hR k
  refine ⟨F,hF.trans (Real.exp_le_exp.mpr (mul_le_mul_of_nonneg_left ?_ hc)),hcov⟩
  clear hF hcov
  induction k with
  | zero => norm_num
  | succ k ih => rw [Nat.cast_succ,pow_succ]; linarith [Nat.cast_nonneg (α := ℝ) k]

/-- A common envelope on the full class and oscillation control inside
each parameter ball. Centers need not themselves index a trial. -/
structure Oscillation (ν : Measure X) (f : ι → X → ℝ) (z : ι → V) (R L b : ℝ) : Prop where
  radius : ∀ i, ‖z i‖ ≤ R
  square : ∀ i, MemLp (f i) 2 ν
  globalBound : ∃ B : X → ℝ, MemLp B 2 ν ∧ (∫ x, B x ^ 2 ∂ν) ≤ b ^ 2 ∧
    ∀ᵐ x ∂ν, ∀ i, |f i x| ≤ B x
  cell : ∀ y : V, ∀ r : ℝ, 0 < r → r ≤ R → ∃ m W : X → ℝ,
    MemLp m 2 ν ∧ MemLp W 2 ν ∧ (∫ x, W x ^ 2 ∂ν) ≤ (L * r) ^ 2 ∧
      ∀ᵐ x ∂ν, ∀ i, ‖z i - y‖ ≤ r → |f i x - m x| ≤ W x

omit [NormedSpace ℝ V] in
theorem Oscillation.neg (h : Oscillation ν f z R L b) : Oscillation ν (-f) z R L b := by
  refine ⟨h.radius,fun i ↦ (h.square i).neg,?_,?_⟩
  · obtain ⟨B,hi,he,hd⟩ := h.globalBound
    exact ⟨B,hi,he,by simpa using hd⟩
  intro y r hr hR
  obtain ⟨m,W,hm,hw,he,hd⟩ := h.cell y r hr hR
  refine ⟨-m,W,hm.neg,hw,he,?_⟩
  filter_upwards [hd] with x hx
  intro i hi
  change |-f i x - -m x| ≤ _
  rw [neg_sub_neg,abs_sub_comm]
  exact hx i hi

theorem bracket_gap {m W g : X → ℝ} (hm : MemLp m 2 ν) (hw : MemLp W 2 ν)
    (hg : MemLp g 2 ν) (he : (∫ x, W x ^ 2 ∂ν) ≤ D ^ 2)
    (hd : ∀ᵐ x ∂ν, |g x - m x| ≤ W x) :
    (∫ x, (m x + W x - g x) ^ 2 ∂ν) ≤ (2 * D) ^ 2 := by
  refine (integral_mono_ae ((hm.add hw).sub hg).integrable_sq
    (hw.integrable_sq.const_mul (2 ^ 2 : ℝ)) ?_).trans ?_
  · filter_upwards [hd] with x hx
    simp only [Pi.sub_apply,Pi.add_apply,← mul_pow]
    exact pow_le_pow_left₀ (by linarith [(abs_le.mp hx).2]) (by linarith [(abs_le.mp hx).1]) 2
  rw [integral_const_mul,mul_pow]
  exact mul_le_mul_of_nonneg_left he (by norm_num)

theorem global_upper {B : X → ℝ} {a : ℝ} (hB : MemLp B 2 ν)
    (hf : ∀ i, MemLp (f i) 2 ν) (hc : 0 ≤ c)
    (he : (∫ x, B x ^ 2 ∂ν) ≤ a ^ 2) (hd : ∀ᵐ x ∂ν, ∀ i, |f i x| ≤ B x) :
    UpperNet ν f (fun _ ↦ B) (2 * a) c := by
  refine ⟨⟨{B},by simpa using Real.one_le_exp_iff.mpr hc,fun _ ↦ mem_singleton_self _⟩,
    fun _ ↦ hB,hd.mono fun _ h i ↦ (le_abs_self _).trans (h i),?_⟩
  intro i
  have ht : MemLp (fun _ : X ↦ (0 : ℝ)) 2 ν := MemLp.zero
  simpa only [zero_add] using bracket_gap ht hB (hf i) he
    (hd.mono fun x hx ↦ by simpa using hx i)

omit [NormedSpace ℝ V] in
theorem Oscillation.net (h : Oscillation ν f z R L b) (hn : BallNets V c)
    (hr : 0 < R) (k : ℕ) :
    ∃ u, UpperNet ν f u (2 * (L * (R / 16 ^ k))) (c * 2 ^ k) := by
  classical
  obtain ⟨F,hF,hcov⟩ := hn R hr k
  let r := R / 16 ^ k
  have hr' : 0 < r := by unfold r; positivity
  have hle : r ≤ R := div_le_self hr.le (one_le_pow₀ (by norm_num))
  choose m W hm hw he hd using fun y ↦ h.cell y r hr' hle
  choose y hy hy' using fun i ↦ hcov (z i) (h.radius i)
  let U := fun x ↦ m x + W x
  have hall : ∀ᵐ x ∂ν, ∀ i, |f i x - m (y i) x| ≤ W (y i) x := by
    filter_upwards [ae_all_iff.mpr fun p : ↥F ↦ hd p.val] with x hx
    exact fun i ↦ hx ⟨y i,hy i⟩ i (hy' i)
  refine ⟨U ∘ y,⟨F.image U,(Nat.cast_le.mpr card_image_le).trans hF,
    fun i ↦ mem_image.mpr ⟨_,hy i,rfl⟩⟩,fun i ↦ (hm _).add (hw _),?_,?_⟩
  · filter_upwards [hall] with x hx
    intro i
    exact sub_le_iff_le_add'.mp (abs_le.mp (hx i)).2
  exact fun i ↦ bracket_gap (hm _) (hw _) (h.square i) (he _) (hall.mono fun _ hx ↦ hx i)

omit [NormedSpace ℝ V] in
theorem Oscillation.chain (h : Oscillation ν f z R L b) (hn : BallNets V c)
    (hc : 0 ≤ c) (hr : 0 < R) (hb : 0 ≤ b) (hL : 0 ≤ L) (hd : b ≤ D)
    (hd' : b * (L * R) ≤ D ^ 2) : BracketChain ν f (2 * D) c := by
  obtain ⟨B,hi,he,hall⟩ := h.globalBound
  let G := hi.aemeasurable.mk B
  have hm : Measurable G := hi.aemeasurable.measurable_mk
  have hg : B =ᵐ[ν] G := hi.aemeasurable.ae_eq_mk
  have hi' := hi.ae_eq hg
  have he' : (∫ x, G x ^ 2 ∂ν) ≤ b ^ 2 :=
    (integral_congr_ae (hg.symm.pow_const 2)).trans_le he
  have hall' : ∀ᵐ x ∂ν, ∀ i, |f i x| ≤ G x := by
    filter_upwards [hall,hg] with x hx hy
    rwa [← hy]
  have ht := he'.trans (pow_le_pow_left₀ hb hd 2)
  refine ⟨h.square,⟨G,hm,hi',ht.trans (by nlinarith),global_upper hi' h.square le_rfl ht hall'⟩,?_⟩
  intro k
  rw [mul_div_assoc]
  by_cases hk : b ≤ D / 4 ^ k
  · exact ⟨_,global_upper hi' h.square (by positivity)
      (he'.trans (pow_le_pow_left₀ hb hk 2)) hall'⟩
  have hd0 := hb.trans hd
  have hh : L * (R / 16 ^ k) ≤ D / 4 ^ k := by
    have h4 : b * (L * (R / 16 ^ k)) ≤ (D / 4 ^ k) ^ 2 := by
      rw [← mul_div_assoc,← mul_div_assoc,div_pow,show ((4 : ℝ) ^ k) ^ 2 = 16 ^ k by
        rw [← pow_mul,mul_comm,pow_mul]; norm_num]
      exact div_le_div_of_nonneg_right hd' (by positivity)
    by_contra! hl
    have h5 := mul_lt_mul_of_pos_left hl (lt_of_le_of_lt (by positivity) (not_le.mp hk))
    nlinarith [mul_le_mul_of_nonneg_right (not_le.mp hk).le
      (show 0 ≤ D / 4 ^ k by positivity)]
  obtain ⟨u,hu⟩ := h.net hn hr k
  refine ⟨u,hu.finite,hu.square,hu.above,fun i ↦ (hu.gap i).trans ?_⟩
  exact pow_le_pow_left₀ (by positivity) (mul_le_mul_of_nonneg_left hh (by norm_num)) 2

variable [IsProbabilityMeasure P] [IsProbabilityMeasure ν] {n : ℕ}

omit [NormedSpace ℝ V] in
/-- Two one-sided chains bound the absolute process. D may be taken as
sqrt(b L R) when the global width b is at most L R and positive. -/
theorem Oscillation.maximal (h : Oscillation ν f z R L b) (hn : BallNets V c)
    (hc : 0 ≤ c) (hr : 0 < R) (hb : 0 ≤ b) (hL : 0 ≤ L) (hd : b ≤ D)
    (hd' : b * (L * R) ≤ D ^ 2) (hp : 0 < D) (S : IIDSample P ν) (hs : 0 < n) :
    ∃ B : Ω → ℝ, Integrable B P ∧ (∀ ω, 0 ≤ B ω) ∧
      (∫ ω, B ω ∂P) ≤ (48 * c + 24) * D ∧
      ∀ᵐ ω ∂P, ∀ i, |iidProcess S n (f i) ω| ≤ B ω := by
  obtain ⟨B,hB,h1,h2,h3⟩ := (h.chain hn hc hr hb hL hd hd').maximal S hs (by positivity) hc
  obtain ⟨C,hC,h4,h5,h6⟩ := (h.neg.chain hn hc hr hb hL hd hd').maximal S hs (by positivity) hc
  refine ⟨fun ω ↦ B ω + C ω,hB.add hC,fun ω ↦ add_nonneg (h1 ω) (h4 ω),?_,?_⟩
  · rw [integral_add hB hC]
    linarith
  filter_upwards [h3,h6] with ω hx hy
  intro i
  have he : iidProcess S n ((-f) i) ω = -iidProcess S n (f i) ω := by
    simp only [iidProcess,Pi.neg_apply,sum_neg_distrib,integral_neg]
    ring
  have hh := hy i
  rw [he] at hh
  exact abs_le.mpr ⟨by linarith [h1 ω],(hx i).trans (le_add_of_nonneg_right (h4 ω))⟩

section Local
open RealInnerProductSpace
variable {μ : Measure X} {p : X → ℝ} {Q : Set (X → ℝ)}
    {T : Submodule ℝ (Lp ℝ 2 μ)} [T.HasOrthogonalProjection] {d : ℕ}
    {s : X → EuclideanSpace ℝ (Fin d)} {a : (X → ℝ) → EuclideanSpace ℝ (Fin d)}
local notation "E" => EuclideanSpace ℝ (Fin d)

/-- The covering coordinates can differ from the tangent frame.
Only their dimension, radius factor and oscillation constant are fixed. -/
def LocalOscillationIn (V : Type*) [NormedAddCommGroup V] [NormedSpace ℝ V]
    (μ ν : Measure X) (p : X → ℝ) (Q : Set (X → ℝ))
    (s : X → E) (a : (X → ℝ) → E) : Prop :=
  ∃ (M L : ℝ), 0 < M ∧ 0 ≤ L ∧
    ∀ t : ℝ, 0 < t → ∃ ρ : ℝ, 0 < ρ ∧ ∀ r : ℝ, 0 < r → r ≤ ρ →
      ∃ z : {q ∈ Q | hellingerSq μ p q ≤ r ^ 2} → V,
        Oscillation ν (localClass μ p Q s a r) z (M * r) L (t * r)

def LocalOscillation (μ ν : Measure X) (p : X → ℝ) (Q : Set (X → ℝ))
    (s : X → E) (a : (X → ℝ) → E) : Prop :=
  ∃ m : ℕ, LocalOscillationIn (EuclideanSpace ℝ (Fin m)) μ ν p Q s a

omit [IsProbabilityMeasure ν] in
theorem FlatModel.empirical_of_oscillationIn [FiniteDimensional ℝ V]
    (H : FlatModel μ ν p Q s a T)
    (S : IIDSample P ν) (J : E →ₗᵢ[ℝ] Lp ℝ 2 μ)
    (hj : ∀ u, J u ∈ T) (hc : ∀ u : E, (∫ x, ⟪s x, u⟫ ∂ν) = 0)
    (ha : ∀ q ∈ Q, J (a q) = T.starProjection (chord μ p q))
    (h : LocalOscillationIn V μ ν p Q s a) :
    EmpiricalSmall S μ p Q (fun n ω ↦ J (normalizedScore S s n ω)) := by
  have : IsProbabilityMeasure ν := (S.law 0).isProbabilityMeasure_iff.mp inferInstance
  apply H.empirical_of_residual S J hj hc ha
  intro ε hε
  obtain ⟨M,L,hM,hL,hosc⟩ := h
  obtain ⟨c,hc',hnets⟩ := finite_dimensional_nets V
  let u := ε / (48 * c + 24)
  have hu : 0 < u := by unfold u; positivity
  let t := min u (u ^ 2 / (1 + L * M))
  have ht : 0 < t := by unfold t; positivity
  have he : t * (L * M) ≤ u ^ 2 := by
    have hx : t * (1 + L * M) ≤ u ^ 2 := (le_div_iff₀ (by positivity)).mp (min_le_right _ _)
    linarith
  obtain ⟨ρ,hρ,hh⟩ := hosc t ht
  refine ⟨ρ,hρ,fun r hr hrρ n hn ↦ ?_⟩
  obtain ⟨z,hz⟩ := hh r hr hrρ
  have hd : t * r * (L * (M * r)) ≤ (u * r) ^ 2 := by
    convert mul_le_mul_of_nonneg_right he (sq_nonneg r) using 1 <;> ring
  obtain ⟨B,hi,hp,hmean,hall⟩ := hz.maximal hnets hc' (by positivity) (by positivity) hL
    (mul_le_mul_of_nonneg_right (min_le_left _ _) hr.le) hd (by positivity) S hn
  refine ⟨fun ω ↦ Real.sqrt n * B ω,hi.const_mul _,
    ae_of_all _ fun ω ↦ mul_nonneg (Real.sqrt_nonneg _) (hp ω),?_,?_⟩
  · rw [integral_const_mul]
    refine (mul_le_mul_of_nonneg_left hmean (Real.sqrt_nonneg _)).trans_eq ?_
    unfold u
    field_simp
  filter_upwards [hall] with ω hω
  intro q hq hdist
  have hle := hω ⟨q,hq,hdist⟩
  rw [iidProcess, abs_mul, abs_of_pos (by positivity : 0 < (Real.sqrt n)⁻¹)] at hle
  exact (inv_mul_le_iff₀ (by positivity : 0 < Real.sqrt n)).mp hle

omit [IsProbabilityMeasure ν] in
theorem FlatModel.empirical_of_oscillation (H : FlatModel μ ν p Q s a T)
    (S : IIDSample P ν) (J : E →ₗᵢ[ℝ] Lp ℝ 2 μ)
    (hj : ∀ u, J u ∈ T) (hc : ∀ u : E, (∫ x, ⟪s x, u⟫ ∂ν) = 0)
    (ha : ∀ q ∈ Q, J (a q) = T.starProjection (chord μ p q))
    (h : LocalOscillation μ ν p Q s a) :
    EmpiricalSmall S μ p Q (fun n ω ↦ J (normalizedScore S s n ω)) := by
  obtain ⟨_,ho⟩ := h
  exact H.empirical_of_oscillationIn S J hj hc ha ho

end Local
end Asymptotics.Intrinsic
end
