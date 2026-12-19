module

public import Asymptotics.Families.StudentKernelCurvature
public import Asymptotics.Families.Supp3STDirectLip

set_option linter.style.header false

/-! # Skew-t log kernels on lines in the physical parameters

The two variables in the weight are the observation and the integration
variable of the CDF. A translation keeps the latter's domain fixed.

## Deviations

These estimates apply on the local box in direct coordinates. They
include zero slant and both signs of the step.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.SkewTFace
noncomputable section
open Twopiece3NormalDirect Supp3STDirectLip SkewStudentNormalCDF
open Singular.SkewNormal (directDomain)
open Twopiece3NormalStandardLip StudentKernelCurvature Face.Lines

def cut (x : ℝ) (q : V) := movingArg (q 2) (z x q) (q 3)
def dfArg (q : V) := q 3 / (1 + q 3)
def baseLog (x : ℝ) (q : V) := log (kernelExt (q 3) (z x q)) - log (q 1) + log 2

def lineBox (p : N) := domain ∩ Metric.closedBall (truth p) (localRadius p)

variable {p : N} {q : V} {w : V}

theorem df_mem (hp : p ∈ directDomain) (hq : q ∈ lineBox p) : dfArg q ∈ Icc (0 : ℝ) 1 := by
  have h := shape_arg_mem (t := q 3)
    ⟨hq.1.2.1, (local_box hp hq.2).2.2.2.2.trans (by norm_num)⟩
  exact ⟨h.1, h.2.trans (by norm_num)⟩

theorem decompose (hp : p ∈ directDomain) (hq : q ∈ lineBox p) (x : ℝ) :
    ell x q = baseLog x q + log (ordinaryCDFExt (dfArg q) (cut x q)) := by
  classical
  rw [ell, ite_eq_left (valid_of_domain hq.1 x), arg, extension_decomp
    (t := q 3) ⟨hq.1.2.1, (local_box hp hq.2).2.2.2.2.trans (by norm_num)⟩]
  unfold baseLog Twopiece3StudentPartials.kernelLog Twopiece3StudentPartials.cdfLog dfArg cut
  ring

structure Index (p : N) where
  x : ℝ
  y : ℝ
  q : V
  mem : q ∈ lineBox p

def lines (p : N) (w : V) : Face.Lines (Index p) where
  weight i := (1 + i.x ^ 2) * (1 + i.y ^ 2)
  one i := one_le_mul_of_one_le_of_one_le (le_add_of_nonneg_right (sq_nonneg _))
    (le_add_of_nonneg_right (sq_nonneg _))
  steps i := {u | i.q + u • w ∈ lineBox p}
  zero i := by simpa using i.mem

def trial (w : V) (i : Index p) (u : ℝ) := i.q + u • w

theorem coord (hp : p ∈ directDomain) (w : V) (j : Fin 4) :
    (lines p w).Jet (fun i u ↦ trial w i u j) := by
  apply Jet.affine (lines p w) (fun i ↦ i.q j) (w j) (M := localBound p)
  intro i u hu
  change |trial w i u j| ≤ localBound p
  have h : trial w i u ∈ lineBox p := hu
  obtain ⟨_, h₁, h₀, h₂, _⟩ := local_box hp h.2
  fin_cases j
  · exact h₀
  · exact (abs_of_pos h.1.1).le.trans h₁
  · exact h₂
  · refine (abs_of_nonneg h.1.2.1).le.trans (h.1.2.2.trans ?_)
    unfold localBound
    linarith [abs_nonneg (p 0), abs_nonneg (p 1), abs_nonneg (p 2)]

theorem residual (hp : p ∈ directDomain) (w : V) :
    (lines p w).Jet (fun i u ↦ z i.x (trial w i u)) := by
  have a : (lines p w).Jet (fun i _ ↦ i.x) := by
    apply Jet.fixed (Major.weight _)
    intro i
    refine le_trans ?_ (le_mul_of_one_le_right (by positivity : 0 ≤ 1 + i.x ^ 2)
      (le_add_of_nonneg_right (sq_nonneg i.y)))
    nlinarith [sq_abs i.x, sq_nonneg (|i.x| - 1)]
  have b := inverse (coord hp w 1) (half_pos hp)
    (fun i u hu ↦ (local_box hp (show trial w i u ∈ lineBox p from hu).2).1)
  simpa only [z, div_eq_mul_inv] using (a.sub (coord hp w 0)).mul b

theorem moving_cut (hp : p ∈ directDomain) (w : V) :
    (lines p w).Jet (fun i u ↦ cut i.x (trial w i u)) := by
  have a := residual hp w
  have b := coord hp w 3
  have c := Jet.const (lines p w) 1
  have h (i : Index p) (u : ℝ) (hu : u ∈ (lines p w).steps i) : 0 ≤ trial w i u 3 :=
    (show trial w i u ∈ lineBox p from hu).1.2.1
  have d := (c.add b).comp sqrt_regular (convex_Ici _) nonempty_Ici
    (fun i u hu ↦ le_add_of_nonneg_right (h i u hu))
  have e := (c.add (b.mul (a.mul a))).comp sqrt_regular (convex_Ici _) nonempty_Ici
    (fun i u hu ↦ le_add_of_nonneg_right (mul_nonneg (h i u hu) (mul_self_nonneg _)))
  have j := inverse e zero_lt_one (fun i u hu ↦ by
    simpa using sqrt_le_sqrt (le_add_of_nonneg_right
      (mul_nonneg (h i u hu) (mul_self_nonneg (z i.x (trial w i u)))) : (1 : ℝ) ≤ _))
  refine (((coord hp w 2).mul a).mul (d.mul j)).congr ?_
  intro i u hu
  simp only [cut, movingArg, Twopiece3NormalMovingArg.sqrtRatio_eq (h i u hu), ← sq]

theorem base_jet (hp : p ∈ directDomain) (w : V) :
    (lines p w).Jet (fun i u ↦ baseLog i.x (trial w i u)) := by
  have k := kernel_log (coord hp w 3) (residual hp w)
    (fun i u hu ↦ (show trial w i u ∈ lineBox p from hu).1.2)
  have s := (coord hp w 1).comp (log_regular (half_pos hp)) (convex_Ici _) nonempty_Ici
    (fun i u hu ↦ (local_box hp (show trial w i u ∈ lineBox p from hu).2).1)
  exact (k.sub s).add (.const _ _)

def latent (w : V) (i : Index p) (u : ℝ) :=
  log (kernelExt (dfArg (trial w i u)) (i.y + (cut i.x (trial w i u) - cut i.x i.q)))

theorem latent_jet (hp : p ∈ directDomain) (w : V) : (lines p w).Jet (latent w) := by
  have b := coord hp w 3
  have d := inverse ((Jet.const _ 1).add b) zero_lt_one
    (fun i u hu ↦ le_add_of_nonneg_right (show trial w i u ∈ lineBox p from hu).1.2.1)
  have a : (lines p w).Jet (fun i u ↦ dfArg (trial w i u)) := by
    simpa only [dfArg, div_eq_mul_inv] using b.mul d
  have y : (lines p w).Jet (fun i _ ↦ i.y) := by
    apply Jet.fixed (Major.weight _)
    intro i
    refine le_trans ?_ (le_mul_of_one_le_left (by positivity : 0 ≤ 1 + i.y ^ 2)
      (le_add_of_nonneg_right (sq_nonneg i.x)))
    nlinarith [sq_abs i.y, sq_nonneg (|i.y| - 1)]
  have c := moving_cut hp w
  have e : (lines p w).Jet (fun i _ ↦ cut i.x i.q) := by
    obtain ⟨A, hA, h⟩ := c
    refine Jet.fixed hA fun i ↦ ?_
    obtain ⟨_, he⟩ := h i
    simpa [trial] using (he 0 ((lines p w).zero i)).1
  exact kernel_log a (y.add (c.sub e)) (fun i u hu ↦ df_mem hp hu)

end
end Asymptotics.SkewTFace
end
