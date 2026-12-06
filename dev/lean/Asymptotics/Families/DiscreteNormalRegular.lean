module

public import Asymptotics.Families.DiscreteNormal
public import Asymptotics.Families.DiscreteGammaRegular
import all Asymptotics.Families.DiscreteGammaRegular
public import Asymptotics.Face.StudentT
import all Asymptotics.Face.StudentT
import all Asymptotics.Families.DiscreteNormal
import all UnivariateML.Family.Discrete3DNorm
import Mathlib.MeasureTheory.Integral.Bochner.Set
import Mathlib.Analysis.Calculus.DSlope
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.LinearAlgebra.Matrix.Notation
import Asymptotics.Local.Uniform

set_option linter.style.header false

public section

open Set MeasureTheory ProbabilityTheory Filter Topology RealInnerProductSpace
open scoped ENNReal Matrix

namespace Asymptotics.DiscreteNormal

open UnivariateML.Discrete3DNorm

theorem law_probability {p : ℝ × ℝ} (hp : p ∈ workingDomain) :
    IsProbabilityMeasure (law p) := by
  have hη : 0 < p.2 := hp.2
  let S (k : ℤ) := Ioc ((k : ℝ)*p.2-p.1) (((k : ℝ)+1)*p.2-p.1)
  have hd : Pairwise (fun i j ↦ Disjoint (S i) (S j)) := by
    intro i j hij
    rw [Set.disjoint_left]
    intro z hi hj
    change _ < z ∧ z ≤ _ at hi hj
    rcases lt_or_gt_of_ne hij with h | h
    · have hh : (i : ℝ)+1 ≤ j := by exact_mod_cast (Int.add_one_le_iff.mpr h)
      nlinarith [mul_le_mul_of_nonneg_right hh hη.le]
    · have hh : (j : ℝ)+1 ≤ i := by exact_mod_cast (Int.add_one_le_iff.mpr h)
      nlinarith [mul_le_mul_of_nonneg_right hh hη.le]
  have hu : ⋃ k, S k = univ := by
    ext z
    simp only [mem_iUnion, mem_univ, iff_true]
    let x := (z+p.1)/p.2
    refine ⟨⌈x⌉-1, ?_⟩
    simp only [S, mem_Ioc, Int.cast_sub, Int.cast_one, sub_add_cancel]
    have h1 := Int.ceil_lt_add_one x
    have h2 := Int.le_ceil x
    have hx : x*p.2 = z+p.1 := div_mul_cancel₀ _ hη.ne'
    constructor <;> nlinarith [mul_lt_mul_of_pos_right h1 hη, mul_le_mul_of_nonneg_right h2 hη.le]
  have hs := hasSum_integral_iUnion (f := kernel) (fun k : ℤ ↦ measurableSet_Ioc (a := (k:ℝ)*p.2-p.1) (b := ((k:ℝ)+1)*p.2-p.1)) hd kernel_integrable.integrableOn
  rw [hu, setIntegral_univ] at hs
  have hc (k : ℤ) : intervalProb ((k:ℝ)*p.2-p.1) (((k:ℝ)+1)*p.2-p.1) =
      (∫ z in S k, kernel z) / gaussianTotal := by
    rw [intervalProb, intervalMass_eq_integral, intervalIntegral.integral_of_le (by linarith)]
  have hsum : HasSum (fun k : ℤ ↦ (∫ z in S k, kernel z) / gaussianTotal) (gaussianTotal / gaussianTotal) := hs.div_const gaussianTotal
  simp_rw [← hc] at hsum
  constructor
  rw [law, withDensity_apply _ MeasurableSet.univ, Measure.restrict_univ, lintegral_count,
    ← ENNReal.ofReal_tsum_of_nonneg (fun k ↦ (intervalProb_pos (by linarith)).le) hsum.summable,
    hsum.tsum_eq, div_self gaussianTotal_pos.ne', ENNReal.ofReal_one]

theorem standardPDF_eq (z : ℝ) : gaussianPDFReal 0 1 z = kernel z / gaussianTotal := by
  have htot : gaussianTotal = Real.sqrt (2*Real.pi) := by
    unfold gaussianTotal kernel
    convert integral_gaussian (b := 1/2) using 1
    · congr 1
      funext x
      congr 1
      ring
    · congr 1
      ring
  rw [htot, gaussianPDFReal_def, kernel]
  norm_num
  ring

theorem normal_cell_mass {p : ℝ × ℝ} (hp : p ∈ workingDomain) (k : ℤ) :
    gaussianReal 0 1 (Ioc ((k:ℝ)*p.2-p.1) (((k:ℝ)+1)*p.2-p.1)) =
      ENNReal.ofReal (intervalProb (k*p.2-p.1) ((k+1)*p.2-p.1)) := by
  have hη : 0 < p.2 := hp.2
  rw [gaussianReal_apply_eq_integral 0 one_ne_zero]
  simp_rw [standardPDF_eq]
  rw [integral_div, intervalProb, intervalMass_eq_integral,
    intervalIntegral.integral_of_le (by linarith)]

noncomputable def normalPartition {p : ℝ × ℝ} (hp : p ∈ workingDomain) :
    CellPartition.Partition (gaussianReal 0 1) (law p) := by
  have hη : 0 < p.2 := hp.2
  let S (k : ℤ) := Ioc ((k : ℝ)*p.2-p.1) (((k : ℝ)+1)*p.2-p.1)
  have hd : Pairwise (fun i j ↦ Disjoint (S i) (S j)) := by
    intro i j hij
    rw [Set.disjoint_left]
    intro z hi hj
    change _ < z ∧ z ≤ _ at hi hj
    rcases lt_or_gt_of_ne hij with h | h
    · have hh : (i : ℝ)+1 ≤ j := by exact_mod_cast (Int.add_one_le_iff.mpr h)
      nlinarith [mul_le_mul_of_nonneg_right hh hη.le]
    · have hh : (j : ℝ)+1 ≤ i := by exact_mod_cast (Int.add_one_le_iff.mpr h)
      nlinarith [mul_le_mul_of_nonneg_right hh hη.le]
  have hu : ⋃ k, S k = univ := by
    ext z
    simp only [mem_iUnion, mem_univ, iff_true]
    let x := (z+p.1)/p.2
    refine ⟨⌈x⌉-1, ?_⟩
    simp only [S, mem_Ioc, Int.cast_sub, Int.cast_one, sub_add_cancel]
    have h1 := Int.ceil_lt_add_one x
    have h2 := Int.le_ceil x
    have hx : x*p.2 = z+p.1 := div_mul_cancel₀ _ hη.ne'
    constructor <;> nlinarith [mul_lt_mul_of_pos_right h1 hη, mul_le_mul_of_nonneg_right h2 hη.le]
  refine { cell := S
           measurable_cell := fun _ ↦ measurableSet_Ioc
           disjoint_cell := hd
           cover := by rw [hu, Measure.restrict_univ]
           mass := ?_
           mass_pos := ?_ }
  · intro k
    rw [law, withDensity_apply _ (measurableSet_singleton k), lintegral_singleton,
      Measure.count_singleton, mul_one]
    exact (normal_cell_mass hp k).symm
  · intro k
    rw [normal_cell_mass hp k]
    exact ENNReal.ofReal_pos.mpr (intervalProb_pos (by linarith))

theorem normalPartition_average {p : ℝ × ℝ} (hp : p ∈ workingDomain) (k : ℤ)
    (f : ℝ → ℝ) :
    (normalPartition hp).average f k =
      (∫ z in (k*p.2-p.1)..((k+1)*p.2-p.1), f z * kernel z) /
        intervalMass (k*p.2-p.1) ((k+1)*p.2-p.1) := by
  have hη : 0 < p.2 := hp.2
  let a := (k:ℝ)*p.2-p.1
  let b := ((k:ℝ)+1)*p.2-p.1
  have hab : a < b := by dsimp [a,b]; linarith
  have hmass : (gaussianReal 0 1).real ((normalPartition hp).cell k) =
      intervalMass a b / gaussianTotal := by
    change (gaussianReal 0 1 (Ioc a b)).toReal = _
    rw [normal_cell_mass hp k, ENNReal.toReal_ofReal (intervalProb_pos hab).le]
    rfl
  unfold CellPartition.Partition.average
  rw [hmass]
  change (∫ z in Ioc a b, f z ∂gaussianReal 0 1) / _ = _
  rw [gaussianReal_of_var_ne_zero _ one_ne_zero, setIntegral_withDensity_eq_setIntegral_toReal_smul
    (measurable_gaussianPDF 0 1) (ae_of_all _ fun _ ↦ gaussianPDF_lt_top) f measurableSet_Ioc]
  have he : (∫ z in Ioc a b, (gaussianPDF 0 1 z).toReal • f z) =
      (∫ z in a..b, f z * kernel z) / gaussianTotal := by
    rw [intervalIntegral.integral_of_le hab.le, ← integral_div]
    apply setIntegral_congr_fun measurableSet_Ioc
    intro z hz
    change (gaussianPDF 0 1 z).toReal • f z = f z * kernel z / gaussianTotal
    rw [toReal_gaussianPDF, standardPDF_eq, smul_eq_mul]
    ring
  rw [he]
  change ((∫ z in a..b, f z * kernel z) / gaussianTotal) / (intervalMass a b / gaussianTotal) = (∫ z in a..b, f z * kernel z) / intervalMass a b
  field_simp [gaussianTotal_pos.ne', (intervalMass_pos hab).ne']

/-- The directional score from the two moving endpoints. -/
noncomputable def chartScore {d : ℕ} (A : EuclideanSpace ℝ (Fin d) →ᵃ[ℝ] (ℝ × ℝ))
    (q : EuclideanSpace ℝ (Fin d)) (k : ℤ) : EuclideanSpace ℝ (Fin d) :=
  WithLp.toLp 2 fun i ↦
    let p := A q
    let v := A.linear (EuclideanSpace.single i 1)
    intervalScore (k*p.2-p.1) ((k+1)*p.2-p.1) (k*v.2-v.1) ((k+1)*v.2-v.1)

theorem chartScore_measurable {d : ℕ} (A : EuclideanSpace ℝ (Fin d) →ᵃ[ℝ] (ℝ × ℝ))
    (q : EuclideanSpace ℝ (Fin d)) : Measurable (chartScore A q) := Measurable.of_discrete

/-- No nonzero working-coordinate direction has zero score in every cell.
When the scale direction is nonzero, choose the cell containing the zero
of the affine endpoint velocity. Otherwise use a cell entirely above zero. -/
theorem directional_rank {p v : ℝ × ℝ} (hp : p ∈ workingDomain)
    (hv : v ≠ 0) : ∃ k : ℤ,
    intervalScore (k*p.2-p.1) ((k+1)*p.2-p.1) (k*v.2-v.1) ((k+1)*v.2-v.1) ≠ 0 := by
  have hη : 0 < p.2 := hp.2
  by_cases h : v.2 = 0
  · have hv1 : v.1 ≠ 0 := by
      intro hz
      apply hv
      exact Prod.ext hz h
    let k : ℤ := ⌈p.1/p.2⌉
    refine ⟨k, ?_⟩
    have hk : 0 ≤ (k:ℝ)*p.2-p.1 := by
      have hh := (div_le_iff₀ hη).mp (Int.le_ceil (p.1/p.2))
      linarith
    have hlt : kernel (((k:ℝ)+1)*p.2-p.1) < kernel ((k:ℝ)*p.2-p.1) := by
      unfold kernel
      apply Real.exp_lt_exp.mpr
      nlinarith [sq_nonneg p.2, mul_pos hη hη, mul_nonneg hk hη.le]
    unfold intervalScore
    apply div_ne_zero _ (intervalMass_pos (by nlinarith)).ne'
    simp only [h, mul_zero, zero_sub, ← sub_mul]
    exact mul_ne_zero (sub_ne_zero.mpr hlt.ne) (neg_ne_zero.mpr hv1)
  · let x := v.1/v.2
    let k : ℤ := ⌊x⌋
    refine ⟨k, ?_⟩
    have hlo := Int.floor_le x
    have hhi := Int.lt_floor_add_one x
    have hx : x*v.2 = v.1 := div_mul_cancel₀ _ h
    unfold intervalScore
    apply div_ne_zero _ (intervalMass_pos (by nlinarith)).ne'
    have hka : 0 < kernel ((k:ℝ)*p.2-p.1) := Real.exp_pos _
    have hkb : 0 < kernel (((k:ℝ)+1)*p.2-p.1) := Real.exp_pos _
    rcases lt_or_gt_of_ne h with hn | hn
    · have ha : 0 ≤ (k:ℝ)*v.2-v.1 := by nlinarith [mul_le_mul_of_nonpos_right hlo hn.le]
      have hb : ((k:ℝ)+1)*v.2-v.1 < 0 := by nlinarith [mul_lt_mul_of_neg_right hhi hn]
      exact sub_ne_zero.mpr (lt_of_lt_of_le (mul_neg_of_pos_of_neg hkb hb)
        (mul_nonneg hka.le ha)).ne
    · have ha : (k:ℝ)*v.2-v.1 ≤ 0 := by nlinarith [mul_le_mul_of_nonneg_right hlo hn.le]
      have hb : 0 < ((k:ℝ)+1)*v.2-v.1 := by nlinarith [mul_lt_mul_of_pos_right hhi hn]
      exact sub_ne_zero.mpr (lt_of_le_of_lt (mul_nonpos_of_nonneg_of_nonpos hka.le ha)
        (mul_pos hkb hb)).ne'

noncomputable def velocity (p v : ℝ × ℝ) (z : ℝ) : ℝ :=
  (v.2/p.2)*z + (v.2/p.2)*p.1-v.1

noncomputable def rawScore (p v : ℝ × ℝ) (z : ℝ) : ℝ :=
  v.2/p.2 - z*velocity p v z

noncomputable def rawSecond (p v : ℝ × ℝ) (z : ℝ) : ℝ :=
  (rawScore p v z)^2 - (v.2/p.2)^2 - (velocity p v z)^2

noncomputable def dirScore (p v : ℝ × ℝ) (k : ℤ) : ℝ :=
  intervalScore (k*p.2-p.1) ((k+1)*p.2-p.1) (k*v.2-v.1) ((k+1)*v.2-v.1)

noncomputable def dirCurvature (p v : ℝ × ℝ) (k : ℤ) : ℝ :=
  (dirScore p v k)^2 +
    (((k+1)*p.2-p.1)*kernel ((k+1)*p.2-p.1)*((k+1)*v.2-v.1)^2 -
      (k*p.2-p.1)*kernel (k*p.2-p.1)*(k*v.2-v.1)^2) /
        intervalMass (k*p.2-p.1) ((k+1)*p.2-p.1)

theorem velocity_edge {p v : ℝ × ℝ} (hp : p ∈ workingDomain) (x : ℝ) :
    velocity p v (x*p.2-p.1) = x*v.2-v.1 := by
  have hη : 0 < p.2 := hp.2
  unfold velocity
  field_simp
  ring

theorem velocity_deriv (p v : ℝ × ℝ) (z : ℝ) :
    HasDerivAt (velocity p v) (v.2/p.2) z := by
  unfold velocity
  simpa only [mul_one, id_eq] using (((hasDerivAt_id z).const_mul (v.2/p.2)).add_const
    ((v.2/p.2)*p.1)).sub_const v.1

theorem rawScore_average {p v : ℝ × ℝ} (hp : p ∈ workingDomain) (k : ℤ) :
    dirScore p v k = (normalPartition hp).average (rawScore p v) k := by
  rw [normalPartition_average hp k]
  let a := (k:ℝ)*p.2-p.1
  let b := ((k:ℝ)+1)*p.2-p.1
  have hD (z : ℝ) : HasDerivAt (fun z ↦ kernel z * velocity p v z)
      (rawScore p v z * kernel z) z := by
    convert (kernel_deriv z).mul (velocity_deriv p v z) using 1
    unfold rawScore
    ring
  have hC : Continuous (fun z ↦ rawScore p v z * kernel z) := by
    unfold rawScore velocity
    fun_prop
  rw [intervalIntegral.integral_eq_sub_of_hasDerivAt (fun z _ ↦ hD z)
    (hC.intervalIntegrable a b)]
  rw [velocity_edge hp, velocity_edge hp]
  rfl

theorem rawSecond_average {p v : ℝ × ℝ} (hp : p ∈ workingDomain) (k : ℤ) :
    dirCurvature p v k = (dirScore p v k)^2 -
      (normalPartition hp).average (rawSecond p v) k := by
  rw [normalPartition_average hp k]
  let a := (k:ℝ)*p.2-p.1
  let b := ((k:ℝ)+1)*p.2-p.1
  have hD (z : ℝ) : HasDerivAt (fun z ↦ -z * kernel z * (velocity p v z)^2)
      (rawSecond p v z * kernel z) z := by
    convert (((hasDerivAt_id z).neg.mul (kernel_deriv z)).mul ((velocity_deriv p v z).pow 2)) using 1
    · rfl
    · unfold rawSecond rawScore
      simp only [Nat.reduceSubDiff, pow_one, Pi.pow_apply, Pi.mul_apply, Pi.neg_apply, id_eq]
      ring
  have hC : Continuous (fun z ↦ rawSecond p v z * kernel z) := by
    unfold rawSecond rawScore velocity
    fun_prop
  rw [intervalIntegral.integral_eq_sub_of_hasDerivAt (fun z _ ↦ hD z)
    (hC.intervalIntegrable a b)]
  rw [velocity_edge hp, velocity_edge hp]
  unfold dirCurvature
  ring

theorem rawScore_memLp (p v : ℝ × ℝ) : MemLp (rawScore p v) 2 (gaussianReal 0 1) := by
  let c := v.2/p.2
  let d := c*p.1-v.1
  let P : Polynomial ℝ := Polynomial.C c * (1-Polynomial.X^2)-Polynomial.C d*Polynomial.X
  have he : rawScore p v = fun z ↦ P.eval z := by
    funext z
    simp [P, rawScore, velocity, c, d]
    ring
  rw [he]
  apply (memLp_two_iff_integrable_sq (by fun_prop)).mpr
  have h : (fun z ↦ (P.eval z)^2) = fun z ↦ (P^2).eval z := by funext z; simp
  rw [h]
  exact Asymptotics.Face.StudentT.gaussian_poly_integrable (P^2)

theorem rawScore_centered (p v : ℝ × ℝ) :
    (∫ z, rawScore p v z ∂gaussianReal 0 1) = 0 := by
  let c := v.2/p.2
  let d := c*p.1-v.1
  have he : rawScore p v = fun z ↦ c*(1-z^2)-d*z := by
    funext z
    dsimp [rawScore, velocity, c, d]
    ring
  have h1 : Integrable (fun z : ℝ ↦ z) (gaussianReal 0 1) := by
    simpa using Asymptotics.Face.StudentT.gaussian_power_integrable 1
  have h2 := Asymptotics.Face.StudentT.gaussian_power_integrable 2
  have hi : Integrable (fun z : ℝ ↦ c*(1-z^2)) (gaussianReal 0 1) :=
    ((integrable_const 1).sub h2).const_mul _
  rw [he, integral_sub hi (h1.const_mul d), integral_const_mul, integral_const_mul,
    integral_sub (integrable_const _) h2, integral_const, probReal_univ, one_smul,
    Asymptotics.Face.StudentT.gaussian_even_moments.1, integral_id_gaussianReal]
  ring

theorem rawSecond_integrable_centered (p v : ℝ × ℝ) :
    Integrable (rawSecond p v) (gaussianReal 0 1) ∧
    (∫ z, rawSecond p v z ∂gaussianReal 0 1) = 0 := by
  let c := v.2/p.2
  let d := c*p.1-v.1
  have he : rawSecond p v = fun z ↦
      c^2*(z^4-3*z^2)+2*c*d*(z^3-2*z)+d^2*(z^2-1) := by
    funext z
    dsimp [rawSecond, rawScore, velocity, c, d]
    ring
  have h1 : Integrable (fun z : ℝ ↦ z) (gaussianReal 0 1) := by
    simpa using Asymptotics.Face.StudentT.gaussian_power_integrable 1
  have h2 := Asymptotics.Face.StudentT.gaussian_power_integrable 2
  have h3 := Asymptotics.Face.StudentT.gaussian_power_integrable 3
  have h4 := Asymptotics.Face.StudentT.gaussian_power_integrable 4
  have hA : Integrable (fun z : ℝ ↦ c^2*(z^4-3*z^2)) (gaussianReal 0 1) :=
    (h4.sub (h2.const_mul 3)).const_mul _
  have hB : Integrable (fun z : ℝ ↦ 2*c*d*(z^3-2*z)) (gaussianReal 0 1) :=
    (h3.sub (h1.const_mul 2)).const_mul _
  have hC : Integrable (fun z : ℝ ↦ d^2*(z^2-1)) (gaussianReal 0 1) :=
    (h2.sub (integrable_const 1)).const_mul _
  rw [he]
  refine ⟨(hA.add hB).add hC, ?_⟩
  change (∫ z, (((fun z : ℝ ↦ c^2*(z^4-3*z^2)) + fun z : ℝ ↦ 2*c*d*(z^3-2*z)) : ℝ → ℝ) z + d^2*(z^2-1) ∂gaussianReal 0 1) = 0
  rw [integral_add (hA.add hB) hC]
  simp only [Pi.add_apply]
  rw [integral_add hA hB, integral_const_mul, integral_const_mul, integral_const_mul,
    integral_sub h4 (h2.const_mul 3), integral_sub h3 (h1.const_mul 2),
    integral_sub h2 (integrable_const _), integral_const_mul, integral_const_mul,
    integral_const, probReal_univ, one_smul,
    Asymptotics.Face.StudentT.gaussian_even_moments.1,
    Asymptotics.Face.StudentT.gaussian_even_moments.2.1,
    Asymptotics.Face.StudentT.gaussian_moment 3, integral_id_gaussianReal]
  norm_num [Asymptotics.Face.StudentT.normalMgfFactor]

theorem dirScore_memLp {p v : ℝ × ℝ} (hp : p ∈ workingDomain) :
    MemLp (dirScore p v) 2 (law p) := by
  let := law_probability hp
  rw [show dirScore p v = (normalPartition hp).average (rawScore p v) from funext (rawScore_average hp)]
  exact (normalPartition hp).average_memLp (rawScore_memLp p v)

theorem dirScore_centered {p v : ℝ × ℝ} (hp : p ∈ workingDomain) :
    (∫ k, dirScore p v k ∂law p) = 0 := by
  let := law_probability hp
  simp_rw [rawScore_average hp]
  rw [CellPartition.Partition.average_integral _ ((rawScore_memLp p v).integrable (by norm_num)),
    rawScore_centered]

theorem dirCurvature_integral {p v : ℝ × ℝ} (hp : p ∈ workingDomain) :
    Integrable (dirCurvature p v) (law p) ∧
    (∫ k, dirCurvature p v k ∂law p) = Var[dirScore p v; law p] := by
  let := law_probability hp
  have hf := (dirScore_memLp hp (v := v)).integrable_sq
  have hg := (normalPartition hp).average_integrable (rawSecond_integrable_centered p v).1
  rw [show dirCurvature p v = fun k ↦ (dirScore p v k)^2 - (normalPartition hp).average (rawSecond p v) k from funext (rawSecond_average hp)]
  refine ⟨hf.sub hg, ?_⟩
  rw [integral_sub hf hg, CellPartition.Partition.average_integral _
    (rawSecond_integrable_centered p v).1, (rawSecond_integrable_centered p v).2,
    sub_zero, variance_eq_integral (dirScore_memLp hp (v := v)).aemeasurable, dirScore_centered hp]
  simp

theorem dirCurvature_pos {p v : ℝ × ℝ} (hp : p ∈ workingDomain) (hv : v ≠ 0) (k : ℤ) :
    0 < dirCurvature p v k := by
  have hη : 0 < p.2 := hp.2
  have hne : (k:ℝ)*v.2-v.1 ≠ 0 ∨ ((k:ℝ)+1)*v.2-v.1 ≠ 0 := by
    by_contra! h
    have h2 : v.2 = 0 := by linarith [h.1, h.2]
    have h1 : v.1 = 0 := by simpa [h2] using h.1
    exact hv (Prod.ext h1 h2)
  exact endpoint_information_pos (by nlinarith : (k:ℝ)*p.2-p.1 < ((k:ℝ)+1)*p.2-p.1) hne

theorem dirCurvature_nonneg {p v : ℝ × ℝ} (hp : p ∈ workingDomain) (k : ℤ) :
    0 ≤ dirCurvature p v k := by
  by_cases hv : v = 0
  · subst v
    simp [dirCurvature, dirScore, intervalScore]
  · exact (dirCurvature_pos hp hv k).le

noncomputable def dirInformation (p v : ℝ × ℝ) : ℝ := ∫ k, dirCurvature p v k ∂law p

theorem dirInformation_pos {p v : ℝ × ℝ} (hp : p ∈ workingDomain) (hv : v ≠ 0) :
    0 < dirInformation p v := by
  let := law_probability hp
  rw [dirInformation, integral_pos_iff_support_of_nonneg (dirCurvature_nonneg hp)
    (dirCurvature_integral hp (v := v)).1]
  have he : Function.support (dirCurvature p v) = univ := by
    ext k
    simp [(dirCurvature_pos hp hv k).ne']
  rw [he, measure_univ]
  exact zero_lt_one

theorem count_memLp {p : ℝ × ℝ} (hp : p ∈ workingDomain) :
    MemLp (fun k : ℤ ↦ (k:ℝ)) 2 (law p) := by
  let := law_probability hp
  let C := normalPartition hp
  have hη : 0 < p.2 := hp.2
  have hl : MemLp (fun z : ℝ ↦ (z+p.1)/p.2) 2 (gaussianReal 0 1) :=
    ((memLp_id_gaussianReal (μ := 0) (v := 1) 2).add (memLp_const p.1)).mul_const p.2⁻¹
  let f := fun z : ℝ ↦ (z+p.1)/p.2
  have hm := C.average_memLp hl
  have hi := hl.integrable (by norm_num)
  apply ((hm.norm).add (memLp_const 1)).mono' Measurable.of_discrete.aestronglyMeasurable
  filter_upwards with k
  have hlow : (k:ℝ) ≤ C.average f k := by
    unfold CellPartition.Partition.average
    apply (le_div_iff₀ (C.mass_real_pos k)).mpr
    have h := integral_mono_ae (integrable_const (k:ℝ)) hi.integrableOn
      ((ae_restrict_iff' (C.measurable_cell k)).mpr (ae_of_all _ fun z hz ↦
        (le_div_iff₀ hη).mpr (by
          have hh : (k:ℝ)*p.2-p.1 < z := hz.1
          linarith)))
    rw [integral_const, smul_eq_mul] at h
    have hmass : ((gaussianReal 0 1).restrict (C.cell k)).real univ =
      (gaussianReal 0 1).real (C.cell k) := by simp [measureReal_def]
    rw [hmass, mul_comm] at h
    exact h
  have hhigh : C.average f k ≤ (k:ℝ)+1 := by
    unfold CellPartition.Partition.average
    apply (div_le_iff₀ (C.mass_real_pos k)).mpr
    have h := integral_mono_ae hi.integrableOn (integrable_const ((k:ℝ)+1))
      ((ae_restrict_iff' (C.measurable_cell k)).mpr (ae_of_all _ fun z hz ↦
        (div_le_iff₀ hη).mpr (by
          have hh : z ≤ ((k:ℝ)+1)*p.2-p.1 := hz.2
          linarith)))
    rw [integral_const, smul_eq_mul] at h
    have hmass : ((gaussianReal 0 1).restrict (C.cell k)).real univ =
      (gaussianReal 0 1).real (C.cell k) := by simp [measureReal_def]
    rw [hmass, mul_comm] at h
    exact h
  change |(k:ℝ)| ≤ |C.average f k| + 1
  rw [abs_le]
  constructor <;> linarith [le_abs_self (C.average f k), neg_abs_le (C.average f k)]

theorem dirCurvature_bound {p v : ℝ × ℝ} (hp : p ∈ workingDomain) (k : ℤ) :
    dirCurvature p v k ≤ (v.2/p.2)^2 + (|v.2| *(|(k:ℝ)|+1)+|v.1|)^2 := by
  let := law_probability hp
  let C := normalPartition hp
  have hη : 0 < p.2 := hp.2
  have hj := C.average_sq_le (rawScore_memLp p v) k
  rw [← rawScore_average hp k] at hj
  have hvel : MemLp (velocity p v) 2 (gaussianReal 0 1) := by
    let f := fun z : ℝ ↦ v.2/p.2*z
    have hf : MemLp f 2 (gaussianReal 0 1) :=
      (memLp_id_gaussianReal (μ := 0) (v := 1) 2).const_mul _
    exact (hf.add (memLp_const _)).sub (memLp_const _)
  have he : C.average (rawSecond p v) k =
      C.average (fun z ↦ (rawScore p v z)^2) k - (v.2/p.2)^2 -
        C.average (fun z ↦ (velocity p v z)^2) k := by
    unfold CellPartition.Partition.average
    unfold rawSecond
    have hf := (rawScore_memLp p v).integrable_sq.integrableOn (s := C.cell k)
    have hv := hvel.integrable_sq.integrableOn (s := C.cell k)
    have hi : IntegrableOn (fun z ↦ (rawScore p v z)^2 - (v.2/p.2)^2) (C.cell k) (gaussianReal 0 1) := hf.sub (integrable_const _)
    rw [integral_sub hi hv, integral_sub hf (integrable_const _),
      integral_const, smul_eq_mul]
    have hmass : ((gaussianReal 0 1).restrict (C.cell k)).real univ =
      (gaussianReal 0 1).real (C.cell k) := by simp [measureReal_def]
    rw [hmass, sub_div, sub_div, mul_div_cancel_left₀ _ (C.mass_real_pos k).ne']
  let B := |v.2| *(|(k:ℝ)|+1)+|v.1|
  have hB : 0 ≤ B := by dsimp [B]; positivity
  have hbound : C.average (fun z ↦ (velocity p v z)^2) k ≤ B^2 := by
    unfold CellPartition.Partition.average
    apply (div_le_iff₀ (C.mass_real_pos k)).mpr
    have hb (z : ℝ) (hz : z ∈ C.cell k) : (velocity p v z)^2 ≤ B^2 := by
      let x := (z+p.1)/p.2
      have hx : (k:ℝ) ≤ x ∧ x ≤ (k:ℝ)+1 := by
        have h1 : (k:ℝ)*p.2-p.1 < z := hz.1
        have h2 : z ≤ ((k:ℝ)+1)*p.2-p.1 := hz.2
        exact ⟨(le_div_iff₀ hη).mpr (by linarith), (div_le_iff₀ hη).mpr (by linarith)⟩
      have hxa : |x| ≤ |(k:ℝ)|+1 := by
        rw [abs_le]
        constructor <;> linarith [le_abs_self (k:ℝ), neg_abs_le (k:ℝ), hx.1, hx.2]
      have hzx : x*p.2-p.1 = z := by dsimp [x]; field_simp; ring
      have hvz : velocity p v z = x*v.2-v.1 := hzx ▸ velocity_edge hp x
      have habs : |velocity p v z| ≤ B := by
        rw [hvz]
        apply (abs_sub _ _).trans
        rw [abs_mul]
        dsimp [B]
        nlinarith [mul_le_mul_of_nonneg_right hxa (abs_nonneg v.2)]
      have hs := mul_self_le_mul_self (abs_nonneg (velocity p v z)) habs
      rw [← pow_two, ← pow_two, sq_abs] at hs
      exact hs
    have h := integral_mono_ae hvel.integrable_sq.integrableOn (integrable_const (B^2))
      ((ae_restrict_iff' (C.measurable_cell k)).mpr (ae_of_all _ hb))
    rw [integral_const, smul_eq_mul] at h
    have hmass : ((gaussianReal 0 1).restrict (C.cell k)).real univ =
      (gaussianReal 0 1).real (C.cell k) := by simp [measureReal_def]
    rw [hmass, mul_comm] at h
    exact h
  rw [rawSecond_average hp, he]
  linarith

theorem lineLog_deriv {p v : ℝ × ℝ} (s : ℝ) (hp : p+s • v ∈ workingDomain) (k : ℤ) :
    HasDerivAt (fun t ↦ cellLog k (p+t • v)) (dirScore (p+s • v) v k) s := by
  let a := (k:ℝ)*p.2-p.1
  let b := ((k:ℝ)+1)*p.2-p.1
  let va := (k:ℝ)*v.2-v.1
  let vb := ((k:ℝ)+1)*v.2-v.1
  have he (t : ℝ) : (k:ℝ)*(p+t • v).2-(p+t • v).1 = a+va*t := by
    dsimp [a,va]
    ring
  have hf (t : ℝ) : ((k:ℝ)+1)*(p+t • v).2-(p+t • v).1 = b+vb*t := by
    dsimp [b,vb]
    ring
  have hη : 0 < (p+s • v).2 := hp.2
  have hab : a+va*s < b+vb*s := by rw [← he, ← hf]; nlinarith
  have h := ((lineMass_deriv a b va vb s).log (intervalMass_pos hab).ne').sub_const
    (Real.log gaussianTotal)
  convert h using 1
  · funext t
    unfold cellLog workingCellLog lineMass
    rw [he, hf]
  · unfold dirScore intervalScore lineMass
    rw [he,hf]

theorem dirScore_hasDerivAt {p v : ℝ × ℝ} (s : ℝ) (hp : p+s • v ∈ workingDomain) (k : ℤ) :
    HasDerivAt (fun t ↦ dirScore (p+t • v) v k) (-dirCurvature (p+s • v) v k) s := by
  let a := (k:ℝ)*p.2-p.1
  let b := ((k:ℝ)+1)*p.2-p.1
  let va := (k:ℝ)*v.2-v.1
  let vb := ((k:ℝ)+1)*v.2-v.1
  have he (t : ℝ) : (k:ℝ)*(p+t • v).2-(p+t • v).1 = a+va*t := by
    dsimp [a,va]; ring
  have hf (t : ℝ) : ((k:ℝ)+1)*(p+t • v).2-(p+t • v).1 = b+vb*t := by
    dsimp [b,vb]; ring
  have hη : 0 < (p+s • v).2 := hp.2
  have hab : a+va*s < b+vb*s := by rw [← he, ← hf]; nlinarith
  have hdN := ((((kernel_deriv (b+vb*s)).comp s (affine_deriv b vb s)).mul_const vb).sub
    (((kernel_deriv (a+va*s)).comp s (affine_deriv a va s)).mul_const va))
  have hdP := lineMass_deriv a b va vb s
  have hd := hdN.div hdP (intervalMass_pos hab).ne'
  convert hd using 1
  · funext t
    unfold dirScore intervalScore lineMass
    change _ = (kernel (b+vb*t)*vb - kernel (a+va*t)*va) / intervalMass (a+va*t) (b+vb*t)
    rw [he,hf]
  · unfold dirCurvature dirScore intervalScore lineMass
    rw [he,hf]
    change -(((kernel (b+vb*s)*vb-kernel (a+va*s)*va) /
      intervalMass (a+va*s) (b+vb*s))^2 +
      ((b+vb*s)*kernel (b+vb*s)*vb^2-(a+va*s)*kernel (a+va*s)*va^2) /
      intervalMass (a+va*s) (b+vb*s)) =
      ((-(b+vb*s)*kernel (b+vb*s)*vb*vb - (-(a+va*s)*kernel (a+va*s)*va*va)) *
      intervalMass (a+va*s) (b+vb*s) - (kernel (b+vb*s)*vb-kernel (a+va*s)*va) *
      (kernel (b+vb*s)*vb-kernel (a+va*s)*va)) / (intervalMass (a+va*s) (b+vb*s))^2
    field_simp [(intervalMass_pos hab).ne']
    ring

theorem dirScore_strictAnti {p v : ℝ × ℝ} (hv : v ≠ 0)
    {D : Set ℝ} (hD : Convex ℝ D) (hp : ∀ s ∈ D, p+s • v ∈ workingDomain) (k : ℤ) :
    StrictAntiOn (fun t ↦ dirScore (p+t • v) v k) D := by
  apply strictAntiOn_of_deriv_neg hD
  · intro s hs
    exact (dirScore_hasDerivAt s (hp s hs) k).continuousAt.continuousWithinAt
  · intro s hs
    have hs' := hp s (interior_subset hs)
    rw [(dirScore_hasDerivAt s hs' k).deriv]
    exact neg_neg_of_pos (dirCurvature_pos hs' hv k)

theorem curvature_envelope_integrable {p : ℝ × ℝ} (hp : p ∈ workingDomain) (v : ℝ × ℝ)
    (a : ℝ) :
    Integrable (fun k : ℤ ↦ (v.2/a)^2 + (|v.2| *(|(k:ℝ)|+1)+|v.1|)^2) (law p) := by
  let := law_probability hp
  have hm := (((count_memLp hp).norm.add (memLp_const 1)).const_mul |v.2|).add (memLp_const |v.1|)
  exact (integrable_const _).add hm.integrable_sq

theorem curvature_uniform_bound {p v : ℝ × ℝ} (hp : p ∈ workingDomain) {a : ℝ}
    (ha : 0 < a) (h : a ≤ p.2) (k : ℤ) :
    ‖dirCurvature p v k‖ ≤ (v.2/a)^2 + (|v.2| *(|(k:ℝ)|+1)+|v.1|)^2 := by
  rw [Real.norm_eq_abs, abs_of_nonneg (dirCurvature_nonneg hp k)]
  apply (dirCurvature_bound hp k).trans
  apply add_le_add_left
  have hp2 : 0 < p.2 := hp.2
  have he : |v.2/p.2| ≤ |v.2/a| := by
    rw [abs_div, abs_div, abs_of_pos hp2, abs_of_pos ha]
    exact div_le_div_of_nonneg_left (abs_nonneg _) ha h
  exact sq_le_sq.mpr he

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem affineLine_limit {b v : ℝ × ℝ} (hv : v ≠ 0) {D : Set ℝ} (hD : IsOpen D)
    (hc : Convex ℝ D) (hpos : ∀ s ∈ D, b+s • v ∈ workingDomain)
    {t l u a : ℝ} (hlt : l < t) (htu : t < u) (hK : Icc l u ⊆ D)
    (ha : 0 < a) (hη : ∀ s ∈ Icc l u, a ≤ (b+s • v).2)
    (sample : IIDSample P (law (b+t • v))) (m : EstimatorSequence Ω ℝ)
    (hmax : MaximizesInProbability sample (fun k s ↦ cellLog k (b+s • v)) D m) :
    Consistent P m.estimate t ∧
      TendstoInDistribution (rootNError m.estimate t) atTop id (fun _ ↦ P)
        (gaussianReal 0 ((dirInformation (b+t • v) v).toNNReal /
          ⟨(dirInformation (b+t • v) v)^2, sq_nonneg _⟩)) := by
  have ht : b+t • v ∈ workingDomain := hpos t (hK ⟨hlt.le,htu.le⟩)
  let ℓ := fun (k : ℤ) (s : ℝ) ↦ cellLog k (b+s • v)
  let g := fun (k : ℤ) (s : ℝ) ↦ dirScore (b+s • v) v k
  refine ScalarRegular.mle_limit hD hlt htu hK (dirInformation_pos ht hv) sample ℓ g
    (fun k s hs ↦ lineLog_deriv s (hpos s hs) k)
    (fun k ↦ dirScore_strictAnti hv hc hpos k) ?_ (dirScore_memLp ht)
    (dirScore_centered ht) (dirCurvature_integral ht).2.symm ?_
    (curvature_envelope_integrable ht v a) ?_ m hmax
  · intro k s hs
    exact (dirScore_hasDerivAt s (hpos s (hK hs)) k).differentiableAt
  · have he : (fun k ↦ deriv (g k) t) = fun k ↦ -dirCurvature (b+t • v) v k :=
      funext fun k ↦ (dirScore_hasDerivAt t ht k).deriv
    rw [he, integral_neg]
    rfl
  · intro k s hs
    rw [(dirScore_hasDerivAt s (hpos s (hK hs)) k).deriv, norm_neg]
    exact curvature_uniform_bound (hpos s (hK hs)) ha (hη s hs) k

/-- Mean held at c; the estimator is the positive inverse scale.
The result is for the reported standard deviation. -/
theorem heldMean_sd_limit (c : ℝ) {η : ℝ} (hη : 0 < η)
    (sample : IIDSample P (law ((0:ℝ × ℝ)+η • (c,1))))
    (m : EstimatorSequence Ω ℝ)
    (hmax : MaximizesInProbability sample (fun k s ↦ cellLog k ((0:ℝ × ℝ)+s • (c,1))) (Ioi 0) m) :
    Consistent P (fun n ↦ Inv.inv ∘ m.estimate n) η⁻¹ ∧
      TendstoInDistribution (rootNError (fun n ↦ Inv.inv ∘ m.estimate n) η⁻¹)
        atTop id (fun _ ↦ P) (gaussianReal 0
          (⟨(-(1:ℝ)/η^2)^2,sq_nonneg _⟩ *
            ((dirInformation ((0:ℝ × ℝ)+η • (c,1)) (c,1)).toNNReal /
              ⟨(dirInformation ((0:ℝ × ℝ)+η • (c,1)) (c,1))^2, sq_nonneg _⟩))) := by
  have hp (s : ℝ) (hs : s ∈ Ioi 0) : (0:ℝ × ℝ)+s • (c,1) ∈ workingDomain := by
    exact ⟨mem_univ _, by simpa using hs⟩
  have h := affineLine_limit (b := (0:ℝ × ℝ)) (v := (c,1)) (by simp)
    isOpen_Ioi (convex_Ioi 0) hp (l := η/2) (u := 2*η) (a := η/2)
    (by linarith) (by linarith) (fun s hs ↦ lt_of_lt_of_le (by positivity : 0 < η/2) hs.1)
    (by positivity) (fun s hs ↦ by simpa using hs.1) sample m hmax
  exact ScalarRegular.delta_scalar ((hasDerivAt_id η).inv hη.ne') measurable_inv h.2

/-- Standard deviation held at s; the estimator is scaled mean. -/
theorem heldSd_mean_limit {s : ℝ} (hs : 0 < s) (τ : ℝ)
    (sample : IIDSample P (law ((0,s⁻¹)+τ • (1,0)))) (m : EstimatorSequence Ω ℝ)
    (hmax : MaximizesInProbability sample (fun k u ↦ cellLog k ((0,s⁻¹)+u • (1,0))) univ m) :
    Consistent P (fun n ↦ (fun x ↦ s*x) ∘ m.estimate n) (s*τ) ∧
      TendstoInDistribution (rootNError (fun n ↦ (fun x ↦ s*x) ∘ m.estimate n) (s*τ))
        atTop id (fun _ ↦ P) (gaussianReal 0
          (⟨s^2,sq_nonneg _⟩ * ((dirInformation ((0,s⁻¹)+τ • (1,0)) (1,0)).toNNReal /
            ⟨(dirInformation ((0,s⁻¹)+τ • (1,0)) (1,0))^2, sq_nonneg _⟩))) := by
  have hp (u : ℝ) (_ : u ∈ (univ : Set ℝ)) : (0,s⁻¹)+u • (1,0) ∈ workingDomain :=
    ⟨mem_univ _, by simpa using inv_pos.mpr hs⟩
  have h := affineLine_limit (b := (0,s⁻¹)) (v := (1,0)) (by simp)
    isOpen_univ convex_univ hp (l := τ-1) (u := τ+1) (a := s⁻¹)
    (by linarith) (by linarith) (subset_univ _) (inv_pos.mpr hs)
    (fun u hu ↦ by simp) sample m hmax
  have hd : HasDerivAt (fun x : ℝ ↦ s*x) s τ := by
    simpa using (hasDerivAt_id τ).const_mul s
  exact ScalarRegular.delta_scalar hd (by fun_prop) h.2

local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

noncomputable def coords (q : V) : ℝ × ℝ := (q 0,q 1)

noncomputable def fullScore (p : ℝ × ℝ) (k : ℤ) : V :=
  WithLp.toLp 2 ![dirScore p (1,0) k, dirScore p (0,1) k]

theorem fullScore_projection (p : ℝ × ℝ) (k : ℤ) (v : V) :
    ⟪fullScore p k, v⟫ = dirScore p (coords v) k := by
  simp [fullScore, coords, dirScore, intervalScore, PiLp.inner_apply, RCLike.inner_apply, Fin.sum_univ_two]
  ring

noncomputable def fullInformation (p : ℝ × ℝ) : Matrix (Fin 2) (Fin 2) ℝ :=
  fun i j ↦ ∫ k, fullScore p k i * fullScore p k j ∂law p

theorem fullInformation_quad {p : ℝ × ℝ} (hp : p ∈ workingDomain) (v : V) :
    ⟪op (fullInformation p) v, v⟫ = dirInformation p (coords v) := by
  let := law_probability hp
  let Y := fullScore p
  have hproj (v : V) : MemLp (fun k ↦ ⟪Y k,v⟫) 2 (law p) := by
    simp_rw [Y, fullScore_projection]
    exact dirScore_memLp hp
  have hcoord (i : Fin 2) : MemLp (fun k ↦ Y k i) 2 (law p) := by
    convert hproj (EuclideanSpace.single i 1) using 1
    funext k
    simp [EuclideanSpace.inner_single_right]
  have hi (i j : Fin 2) : Integrable (fun k ↦ Y k i * Y k j) (law p) :=
    memLp_one_iff_integrable.mp ((hcoord i).fun_mul (hcoord j))
  have hsum (i : Fin 2) : Integrable (fun k ↦ ∑ j, (Y k i * Y k j) * v j) (law p) :=
    integrable_finsetSum _ fun j _ ↦ (hi i j).mul_const _
  have hquad : ⟪op (fullInformation p) v,v⟫ =
      ∫ k, ⟪Y k,v⟫^2 ∂law p := by
    simp only [PiLp.inner_apply, RCLike.inner_apply, conj_trivial]
    have hop (i : Fin 2) : (op (fullInformation p) v) i =
        ∑ j, (∫ k, Y k i * Y k j ∂law p) * v j :=
      congrFun (Matrix.ofLp_toEuclideanCLM _ _) i
    simp_rw [hop, ← integral_mul_const, ← integral_finsetSum _ (fun j _ ↦ (hi _ j).mul_const _),
      ← integral_const_mul, ← integral_finsetSum _ (fun i _ ↦ (hsum i).const_mul _)]
    apply integral_congr_ae
    exact ae_of_all _ fun k ↦ by simp [Fin.sum_univ_two]; ring
  rw [hquad]
  simp_rw [Y, fullScore_projection]
  rw [dirInformation, (dirCurvature_integral hp (v := coords v)).2,
    variance_eq_integral (dirScore_memLp hp (v := coords v)).aemeasurable, dirScore_centered hp]
  simp

theorem fullInformation_posDef {p : ℝ × ℝ} (hp : p ∈ workingDomain) :
    (fullInformation p).PosDef := by
  rw [Matrix.posDef_iff_dotProduct_mulVec]
  refine ⟨?_, ?_⟩
  · ext i j
    simp [fullInformation, Matrix.conjTranspose_apply, mul_comm]
  · intro w hw
    let v : V := WithLp.toLp 2 w
    have he : star w ⬝ᵥ (fullInformation p *ᵥ w) =
        ⟪op (fullInformation p) v,v⟫ := by
      simp only [PiLp.inner_apply, RCLike.inner_apply, dotProduct, conj_trivial, star_trivial]
      apply Finset.sum_congr rfl
      intro i _
      rw [show (op (fullInformation p) v) i = _ from
        congrFun (Matrix.ofLp_toEuclideanCLM _ _) i]
    rw [he, fullInformation_quad hp]
    apply dirInformation_pos hp
    intro h
    apply hw
    funext i
    fin_cases i
    · exact congrArg Prod.fst h
    · exact congrArg Prod.snd h

theorem fullScore_moments {p : ℝ × ℝ} (hp : p ∈ workingDomain) :
    ScoreMoments (law p) (fullScore p) (fullInformation p) := by
  refine ⟨fullInformation_posDef hp, Measurable.of_discrete, ?_, ?_, ?_⟩
  · intro v
    simp_rw [fullScore_projection]
    exact dirScore_memLp hp
  · intro v
    simp_rw [fullScore_projection]
    exact dirScore_centered hp
  · intro v
    simp_rw [fullScore_projection]
    rw [fullInformation_quad hp]
    exact (dirCurvature_integral hp).2.symm

/-- The directional sample log likelihood has a quadratic expansion on
the inverse-root-n scale. Cauchy's mean value theorem evaluates its
remainder at a divided difference of the summed score. A Banach strong
law controls those differences uniformly on a fixed neighbourhood. -/
theorem line_quadratic {p v : ℝ × ℝ} (hp : p ∈ workingDomain)
    (sample : IIDSample P (law p)) :
    TendstoInMeasure P (fun (n : ℕ) ω ↦
      (∑ i ∈ Finset.range n, (cellLog (sample.obs i ω) p -
        cellLog (sample.obs i ω) (p+(Real.sqrt (n:ℝ))⁻¹ • v))) +
      (Real.sqrt (n:ℝ))⁻¹ * ∑ i ∈ Finset.range n, dirScore p v (sample.obs i ω))
      atTop (fun _ ↦ dirInformation p v / 2) := by
  let δ := p.2 / (2*(|v.2|+1))
  have hη : 0 < p.2 := hp.2
  have hδ : 0 < δ := by dsimp [δ]; positivity
  let K := Icc (-δ) δ
  let : CompactSpace K := isCompact_iff_compactSpace.mp isCompact_Icc
  have h0 : (0:ℝ) ∈ K := ⟨by linarith, hδ.le⟩
  let z0 : K := ⟨0,h0⟩
  have hK (s : ℝ) (hs : s ∈ K) : p.2/2 ≤ (p+s • v).2 := by
    have hs' : |s| ≤ δ := abs_le.mpr hs
    have hδe : δ*(2*(|v.2|+1)) = p.2 := by
      dsimp [δ]
      exact div_mul_cancel₀ _ (by positivity)
    change p.2/2 ≤ p.2+s*v.2
    have hb : |s*v.2| ≤ δ*|v.2| := by
      rw [abs_mul]
      exact mul_le_mul_of_nonneg_right hs' (abs_nonneg _)
    nlinarith [neg_abs_le (s*v.2)]
  have hpK (s : ℝ) (hs : s ∈ K) : p+s • v ∈ workingDomain :=
    ⟨mem_univ _, lt_of_lt_of_le (by positivity : 0 < p.2/2) (hK s hs)⟩
  let g := fun (k : ℤ) (s : ℝ) ↦ dirScore (p+s • v) v k
  let B := fun (k : ℤ) ↦ (v.2/(p.2/2))^2 + (|v.2| *(|(k:ℝ)|+1)+|v.1|)^2
  have hB : Integrable B (law p) := curvature_envelope_integrable hp v (p.2/2)
  have hd (k : ℤ) (s : ℝ) (hs : s ∈ K) : DifferentiableAt ℝ (g k) s :=
    (dirScore_hasDerivAt s (hpK s hs) k).differentiableAt
  have hb (k : ℤ) (s : ℝ) (hs : s ∈ K) : ‖deriv (g k) s‖ ≤ B k := by
    rw [(dirScore_hasDerivAt s (hpK s hs) k).deriv, norm_neg]
    exact curvature_uniform_bound (hpK s hs) (by positivity) (hK s hs) k
  let f (k : ℤ) : C(K,ℝ) :=
    ⟨fun s ↦ dslope (g k) 0 s,
      ((continuousOn_dslope (Icc_mem_nhds (by linarith : -δ < 0) hδ)).mpr
        ⟨fun s hs ↦ (hd k s hs).continuousAt.continuousWithinAt, hd k 0 h0⟩).domRestrict⟩
  have hf : Measurable f := Measurable.of_discrete
  have hfi : Integrable f (law p) := hB.mono' hf.aestronglyMeasurable
    (ae_of_all _ fun k ↦ (ContinuousMap.norm_le (f k)
      ((norm_nonneg _).trans (hb k 0 h0))).mpr
      fun s ↦ ScalarRegular.dslope_bound h0 (hd k) (hb k) s s.prop)
  let W : C(K,ℝ) := ∫ k, f k ∂law p
  have hW : W z0 = -dirInformation p v := by
    have h := (ContinuousMap.evalCLM ℝ z0 (M := ℝ)).integral_comp_comm hfi
    change (∫ k, f k z0 ∂law p) = W z0 at h
    rw [← h]
    change (∫ k, dslope (g k) 0 0 ∂law p) = _
    simp only [dslope_same]
    have he (k : ℤ) : deriv (g k) 0 = -dirCurvature p v k := by
      simpa [g] using (dirScore_hasDerivAt 0 (hpK 0 h0) k).deriv
    simp_rw [he, integral_neg, dirInformation]
  let t (n : ℕ) := (Real.sqrt (n:ℝ))⁻¹
  have ht : Tendsto t atTop (𝓝 0) :=
    (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop).inv_tendsto_atTop
  have hm (n : ℕ) (s : ℝ) : AEMeasurable (fun ω ↦
      ∑ i ∈ Finset.range n, cellLog (sample.obs i ω) (p+s • v)) P :=
    Finset.aemeasurable_fun_sum _ fun i _ ↦
      (Measurable.of_discrete : Measurable (fun k : ℤ ↦ cellLog k (p+s • v))).comp_aemeasurable
        (sample.law i).aemeasurable
  apply tendstoInMeasure_of_tendsto_ae
  · intro n
    have h := ((hm n 0).sub (hm n (t n))).add
      ((ScalarRegular.summed_aemeasurable sample g n 0).const_mul (t n))
    convert h.aestronglyMeasurable using 1
    funext ω
    simp [ScalarRegular.summed, g, t, Finset.sum_sub_distrib]
  filter_upwards [sample.empiricalMean_tendsto_ae hf hfi] with ω hω
  let M (n : ℕ) := empiricalMean sample f n ω
  rw [Metric.tendsto_nhds]
  intro ε hε
  obtain ⟨ζ,hζ,hWζ⟩ := Metric.continuousAt_iff.mp W.continuous.continuousAt ε hε
  filter_upwards [ht.eventually (Iio_mem_nhds hδ), ht.eventually (Iio_mem_nhds hζ),
      eventually_gt_atTop (0:ℕ), (Metric.tendsto_nhds.mp hω) ε hε] with n hnδ hnζ hn0 hM
  have htn : 0 < t n := inv_pos.mpr (Real.sqrt_pos.mpr (Nat.cast_pos.mpr hn0))
  let L := fun s : ℝ ↦ ∑ i ∈ Finset.range n, cellLog (sample.obs i ω) (p+s • v)
  let S := fun s : ℝ ↦ ∑ i ∈ Finset.range n, g (sample.obs i ω) s
  let F := fun s : ℝ ↦ L 0-L s+s*S 0
  have hL (s : ℝ) (hs : s ∈ Icc 0 (t n)) : HasDerivAt L (S s) s :=
    HasDerivAt.fun_sum (u := Finset.range n) fun i _ ↦
      lineLog_deriv s (hpK s ⟨by linarith [hs.1], hs.2.trans hnδ.le⟩) (sample.obs i ω)
  have hF (s : ℝ) (hs : s ∈ Icc 0 (t n)) : HasDerivAt F (S 0-S s) s := by
    convert ((hasDerivAt_const s (L 0)).sub (hL s hs)).add
      ((hasDerivAt_id s).mul_const (S 0)) using 1
    · rfl
    · ring
  obtain ⟨c,hc,he⟩ := exists_ratio_hasDerivAt_eq_ratio_slope F (fun s ↦ S 0-S s) htn
    (fun s hs ↦ (hF s hs).continuousAt.continuousWithinAt)
    (fun s hs ↦ hF s (Ioo_subset_Icc_self hs))
    (fun s : ℝ ↦ s^2) (fun s ↦ 2*s) (by fun_prop)
    (fun s _ ↦ by simpa only [Pi.pow_def, id_eq, Nat.reduceSubDiff, Nat.cast_ofNat, pow_one, mul_one] using (hasDerivAt_id s).pow 2)
  let c' : K := ⟨c, ⟨by linarith [hc.1], hc.2.le.trans hnδ.le⟩⟩
  have hMc : M n c' = (n:ℝ)⁻¹ * ∑ i ∈ Finset.range n, dslope (g (sample.obs i ω)) 0 c := by
    change (ContinuousMap.evalCLM ℝ c' (M := ℝ)) (empiricalMean sample f n ω) = _
    rw [empiricalMean, map_smul, map_sum]
    simp [f, c', smul_eq_mul]
    exact Or.inl (Finset.sum_congr rfl fun _ _ ↦ rfl)
  have hSc : S c-S 0 = c * ∑ i ∈ Finset.range n, dslope (g (sample.obs i ω)) 0 c := by
    unfold S
    rw [Finset.mul_sum, ← Finset.sum_sub_distrib]
    apply Finset.sum_congr rfl
    intro i _
    simpa [smul_eq_mul] using (sub_smul_dslope (g (sample.obs i ω)) 0 c).symm
  have hF0 : F 0 = 0 := by simp [F]
  rw [hF0, zero_pow (by decide : 2 ≠ 0), sub_zero, sub_zero] at he
  have htn2 : (t n)^2 = (n:ℝ)⁻¹ := by
    simp [t, inv_pow, Real.sq_sqrt (Nat.cast_nonneg n)]
  have hEq : F (t n) = -(M n c')/2 := by
    rw [hMc]
    have hh : (t n)^2 * (-(c * ∑ i ∈ Finset.range n, dslope (g (sample.obs i ω)) 0 c)) =
        F (t n) * (2*c) := by
      rw [← hSc, neg_sub]
      exact he
    rw [htn2] at hh
    apply (mul_right_cancel₀ hc.1.ne' : _ * c = _ * c → _)
    linarith only [hh]
  have hnear : dist c' z0 < ζ := by
    change |c-0| < ζ
    rw [sub_zero, abs_of_pos hc.1]
    exact hc.2.trans hnζ
  have hWclose := hWζ hnear
  have hMclose := (ContinuousMap.norm_coe_le_norm (M n-W) c').trans_lt
    (by simpa [dist_eq_norm, M, W] using hM)
  change |M n c'-W c'| < ε at hMclose
  rw [Real.dist_eq, hW] at hWclose
  have htri := abs_add_le (M n c'-W c') (W c'+dirInformation p v)
  have hh : |M n c'+dirInformation p v| < 2*ε := by
    rw [sub_neg_eq_add] at hWclose
    rw [show M n c'-W c'+(W c'+dirInformation p v) = M n c'+dirInformation p v by ring] at htri
    linarith
  have hsum : (∑ i ∈ Finset.range n, (cellLog (sample.obs i ω) p -
        cellLog (sample.obs i ω) (p+t n • v))) +
      t n*(∑ i ∈ Finset.range n, dirScore p v (sample.obs i ω)) = F (t n) := by
    simp [F,L,S,g,Finset.sum_sub_distrib]
  rw [Real.dist_eq]
  change |(∑ i ∈ Finset.range n, (cellLog (sample.obs i ω) p -
        cellLog (sample.obs i ω) (p+t n • v))) +
      t n*(∑ i ∈ Finset.range n, dirScore p v (sample.obs i ω)) - dirInformation p v/2| < ε
  rw [hsum,hEq, show -(M n c')/2-dirInformation p v/2 =
    -(M n c'+dirInformation p v)/2 by ring, abs_div, abs_neg]
  norm_num
  linarith

noncomputable def fullLogDensity (k : ℤ) (q : V) : ℝ := cellLog k (coords q)

theorem fullLogDensity_concave (k : ℤ) :
    ConcaveOn ℝ {q : V | 0 < q 1} (fullLogDensity k) := by
  let A : V →ₗ[ℝ] (ℝ × ℝ) :=
    (EuclideanSpace.proj (𝕜 := ℝ) (0 : Fin 2)).toLinearMap.prod
      (EuclideanSpace.proj (𝕜 := ℝ) (1 : Fin 2)).toLinearMap
  have h := (cellLog_concave k).comp_linearMap A
  have hD : A ⁻¹' workingDomain = {q : V | 0 < q 1} := by
    ext q
    simp [A, workingDomain]
  rw [hD] at h
  exact h

theorem full_mle_limit (t : InteriorPoint V) (hD : t.domain = {q : V | 0 < q 1})
    (sample : IIDSample P (law (coords t.truth))) (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample fullLogDensity t.domain m) :
    Consistent P m.estimate t.truth ∧ Efficient P m.estimate t.truth (fullInformation (coords t.truth)) := by
  have hη : 0 < t.truth 1 := by
    have ht : t.truth ∈ {q : V | 0 < q 1} := by rw [← hD]; exact t.truth_mem
    exact ht
  have hp : coords t.truth ∈ workingDomain := ⟨mem_univ _,hη⟩
  have H : RegularConcaveLikelihood sample t fullLogDensity (fullScore (coords t.truth))
      (fullInformation (coords t.truth)) :=
    { toScoreMoments := fullScore_moments hp
      concave := fun k ↦ by rw [hD]; exact fullLogDensity_concave k
      pointwise := ?_ }
  · exact (H.mle_limit m hmax).2
  · intro v
    have h := line_quadratic (v := coords v) hp sample
    rw [← fullInformation_quad hp v] at h
    refine h.congr (fun n ↦ ae_of_all _ fun ω ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
    unfold fullLogDensity normalizedScore
    simp only [real_inner_smul_left, sum_inner, fullScore_projection]
    rfl

noncomputable def toReported (q : V) : V :=
  WithLp.toLp 2 ![q 0/q 1, (q 1)⁻¹]

noncomputable def reportedJacobian (q : V) : Matrix (Fin 2) (Fin 2) ℝ :=
  !![(q 1)⁻¹, -(q 0)/(q 1)^2; 0, -((q 1)^2)⁻¹]

theorem toReported_measurable : Measurable toReported := by
  apply (WithLp.measurable_toLp 2 (Fin 2 → ℝ)).comp
  apply Measurable.of_eval
  intro i
  fin_cases i
  · change Measurable (fun q : V ↦ q 0/q 1)
    fun_prop
  · change Measurable (fun q : V ↦ (q 1)⁻¹)
    fun_prop

theorem reported_derivative {q : V} (hq : 0 < q 1) :
    HasFDerivAt toReported (op (reportedJacobian q)) q := by
  let pr := PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 2 ↦ ℝ)
  have hi : HasFDerivAt (fun z : V ↦ (z 1)⁻¹)
      (-((q 1)^2)⁻¹ • pr 1) q :=
    (hasDerivAt_inv hq.ne').comp_hasFDerivAt q (pr 1).hasFDerivAt
  rw [← hasFDerivWithinAt_univ, hasFDerivWithinAt_piLp]
  intro i
  fin_cases i
  · apply HasFDerivAt.hasFDerivWithinAt
    have hh := ((pr 0).hasFDerivAt (x := q)).mul hi
    have hf : (fun z : V ↦ toReported z 0) = fun z ↦ z 0 * (z 1)⁻¹ := by
      funext z
      exact div_eq_mul_inv _ _
    change HasFDerivAt (fun z : V ↦ toReported z 0) ((pr 0).comp (op (reportedJacobian q))) q
    rw [hf]
    convert hh using 1
    · rfl
    ext z : 1
    change (op (reportedJacobian q) z) 0 = _
    rw [show (op (reportedJacobian q) z) 0 =
      (reportedJacobian q *ᵥ z.ofLp) 0 from congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
    simp [reportedJacobian, pr, Matrix.mulVec, dotProduct, Fin.sum_univ_two]
    ring
  · apply HasFDerivAt.hasFDerivWithinAt
    change HasFDerivAt (fun z : V ↦ (z 1)⁻¹) ((pr 1).comp (op (reportedJacobian q))) q
    convert hi using 1
    ext z : 1
    change (op (reportedJacobian q) z) 1 = _
    rw [show (op (reportedJacobian q) z) 1 =
      (reportedJacobian q *ᵥ z.ofLp) 1 from congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
    simp [reportedJacobian, pr, Matrix.mulVec, dotProduct, Fin.sum_univ_two]

theorem reportedJacobian_unit {q : V} (hq : 0 < q 1) : IsUnit (reportedJacobian q) := by
  rw [Matrix.isUnit_iff_isUnit_det, reportedJacobian, Matrix.det_fin_two]
  apply isUnit_iff_ne_zero.mpr
  simp
  exact hq.ne'

theorem full_reported_limit (t : InteriorPoint V) (hD : t.domain = {q : V | 0 < q 1})
    (sample : IIDSample P (law (coords t.truth))) (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample fullLogDensity t.domain m) :
    Consistent P (fun n ↦ toReported ∘ m.estimate n) (toReported t.truth) ∧
      Efficient P (fun n ↦ toReported ∘ m.estimate n) (toReported t.truth)
        (Reparam.targetInformation (reportedJacobian t.truth) (fullInformation (coords t.truth))) := by
  have hη : 0 < t.truth 1 := by
    have ht : t.truth ∈ {q : V | 0 < q 1} := by rw [← hD]; exact t.truth_mem
    exact ht
  have h := full_mle_limit t hD sample m hmax
  have he := Reparam.efficient_map (reported_derivative hη) toReported_measurable
    (reportedJacobian_unit hη) h.2
  let m' : EstimatorSequence Ω V := ⟨fun n ↦ toReported ∘ m.estimate n,
    fun n ↦ toReported_measurable.comp (m.measurable_estimate n)⟩
  exact ⟨consistent_of_rootN_limit (m := m') he.2, he⟩

end Asymptotics.DiscreteNormal

end
