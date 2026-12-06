module
public import Asymptotics.Families.SgedHalfHeldChart
public import Asymptotics.Families.SgedKernelLaw
import Mathlib.Analysis.Calculus.Deriv.MeanValue
import Mathlib.Analysis.SpecialFunctions.Log.Deriv
import Mathlib.Analysis.SpecialFunctions.Sqrt

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.HalfFaceLaplaceHeld
open SgedHalfHeldChart SgedRegular

/-- Standardized all-held Laplace slice: true mean and SD are both
one, and the right half trace has join zero. z is left/right width. -/
noncomputable def h (z : ℝ) := sqrt (1+z^2)
noncomputable def left (z : ℝ) := z/h z
noncomputable def right (z : ℝ) := 1/h z
noncomputable def joinZ (z : ℝ) := 1-(1-z)/h z

theorem hpos (z : ℝ) : 0<h z := sqrt_pos.mpr (by positivity)

theorem hsq (z : ℝ) : h z^2=1+z^2 := sq_sqrt (by positivity)

theorem hge (z : ℝ) : 1≤h z := by
  have hh := hsq z
  nlinarith [sq_nonneg z,hpos z]

theorem laplace_moments :
    halfMoment 1=1 ∧ secondMoment 1=2 := by
  have h₂ : Gamma (2:ℝ)=1 := by simpa using Gamma_nat_eq_factorial 1
  have h₃ : Gamma (3:ℝ)=2 := by simpa using Gamma_nat_eq_factorial 2
  norm_num [halfMoment,secondMoment,UnivariateML.TwoPieceSGED.halfMoment,h₂,h₃]

theorem chart_z {z : ℝ} (hz : 0≤z) :
    let w := z/(1+z)
    leftWidth 1 1 w = left z ∧ rightWidth 1 1 w=right z ∧
      SgedHalfHeldChart.join 1 1 1 w=joinZ z := by
  let w := z/(1+z)
  have hz' : 0<1+z := by positivity
  have hh : sdFactor 1 w=h z/(1+z) := by
    unfold sdFactor
    have hf : varianceFactor 1 w=(h z/(1+z))^2 := by
      unfold varianceFactor w
      rw [laplace_moments.1,laplace_moments.2,div_pow,hsq]
      field_simp [hz'.ne']
      ring
    rw [hf,sqrt_sq (div_nonneg (hpos z).le hz'.le)]
  have ht : total 1 1 w=(1+z)/h z := by
    rw [total,hh]
    field_simp [(hpos z).ne',hz'.ne']
  have ha : leftWidth 1 1 w=left z := by
    unfold leftWidth left
    rw [ht]
    dsimp [w]
    field_simp [(hpos z).ne',hz'.ne']
  have hb : rightWidth 1 1 w=right z := by
    unfold rightWidth right
    rw [ht]
    dsimp [w]
    field_simp [(hpos z).ne',hz'.ne']
    <;> ring
  refine ⟨ha,hb,?_⟩
  unfold SgedHalfHeldChart.join joinZ
  rw [laplace_moments.1,ha,hb]
  unfold right left
  ring

/-- Exact per-observation contrast on the uncrossed stratum. -/
noncomputable def uncrossed (M z : ℝ) :=
  log (h z)-log (1+z)+z+(1-h z)*(M-1)

theorem exact_uncrossed {z x : ℝ} (hz : 0<z) (hx : joinZ z≤x) :
    SgedKernel.logDensity x (1,joinZ z,left z,right z)+x=uncrossed x z := by
  have hw : 0<1+z := by positivity
  have hg := hpos z
  have hd : SgedKernel.width (1,joinZ z,left z,right z)=(1+z)/h z := by
    unfold SgedKernel.width left right
    ring
  have hmem : (1,joinZ z,left z,right z)∈SgedKernel.domain := by
    exact ⟨le_rfl,div_pos hz hg,div_pos one_pos hg⟩
  unfold SgedKernel.logDensity
  rw [SgedKernel.loss_right hmem hx,hd,log_div hw.ne' hg.ne',Real.rpow_one]
  have hg₂ : Gamma (2:ℝ)=1 := by simpa using Gamma_nat_eq_factorial 1
  norm_num [hg₂,uncrossed,right,joinZ]
  field_simp [hg.ne']
  ring

theorem derivative_h (z : ℝ) : HasDerivAt h (z/h z) z := by
  have hd := ((hasDerivAt_id z).pow 2).const_add 1
  have hh := hd.sqrt (by positivity : 1+z^2≠0)
  convert hh using 1
  · funext x
    simp [h,id_eq,add_comm]
  · unfold h
    simp only [id_eq,Pi.pow_apply]
    field_simp [(sqrt_pos.mpr (show 0<1+z^2 by positivity)).ne']
    ring

theorem derivative_uncrossed (M : ℝ) {z : ℝ} (hz : 0≤z) :
    HasDerivAt (uncrossed M)
      (z/(1+z)+z/(1+z^2)-z/h z*(M-1)) z := by
  have hh := (derivative_h z).log (hpos z).ne'
  have h1 := ((hasDerivAt_id z).const_add 1).log (by positivity : 1+z≠0)
  have h2 := ((derivative_h z).const_sub 1).const_mul (M-1)
  have h3 := (((hasDerivAt_const z (1:ℝ)).sub (derivative_h z)).mul_const (M-1))
  have hd := ((hh.sub h1).add (hasDerivAt_id z)).add h3
  convert hd using 1
  · funext x; simp [uncrossed,id_eq]
  · simp only [id_eq,one_mul,zero_sub,neg_mul]
    have he : z/h z/h z=z/(1+z^2) := by
      rw [div_div,← sq,hsq]
    rw [he]
    field_simp [show 1+z≠0 by positivity,show 1+z^2≠0 by positivity]
    ring

/-- The second-order survivor contribution resolves the first-order flat
uncrossed profile in the inward direction when the sample mean is near
the true mean. This is an exact monotonicity result, not a Taylor
approximation. -/
theorem uncrossed_strictMono {M : ℝ} (hM : M≤3/2) :
    StrictMonoOn (uncrossed M) (Icc (0:ℝ) 1) := by
  apply strictMonoOn_of_deriv_pos (convex_Icc _ _)
  · unfold uncrossed h
    apply ContinuousOn.add
    · apply ContinuousOn.add
      · apply ContinuousOn.sub
        · exact (continuous_sqrt.comp (by fun_prop)).continuousOn.log
            (fun x hx ↦ (hpos x).ne')
        · exact (continuous_const.add continuous_id).continuousOn.log
            (fun x hx ↦ by have hh : 0≤x := hx.1; exact (show 0<1+x by linarith).ne')
      · exact continuous_id.continuousOn
    · fun_prop
  · intro z hz
    rw [interior_Icc] at hz
    have hz0 : 0<z := hz.1
    have hz1 : z<1 := hz.2
    rw [(derivative_uncrossed M hz0.le).deriv]
    have hA : z/2≤z/(1+z) := by
      apply div_le_div_of_nonneg_left hz0.le (by positivity)
      linarith
    have hB : z/h z≤z := by
      simpa using div_le_self hz0.le (hge z)
    have hC : z/h z*(M-1)≤z/2 := by
      calc
        _ ≤ z/h z*(1/2) := mul_le_mul_of_nonneg_left (by linarith) (div_nonneg hz0.le (hpos z).le)
        _ ≤ _ := by linarith [mul_le_mul_of_nonneg_right hB (by norm_num : 0≤(1/2:ℝ))]
    linarith [div_pos hz0 (show 0<1+z^2 by positivity)]

theorem sample_uncrossed {n : ℕ} (hn : 0<n) (x : Fin n→ℝ) {z : ℝ}
    (hz : 0<z) (hx : ∀ i,joinZ z≤x i) :
    (∑ i : Fin n,(SgedKernel.logDensity (x i) (1,joinZ z,left z,right z)+x i))=
      (n:ℝ)*uncrossed ((∑ i,x i)/(n:ℝ)) z := by
  have he : ∀ i : Fin n, SgedKernel.logDensity (x i) (1,joinZ z,left z,right z)+x i=uncrossed (x i) z := fun i ↦ exact_uncrossed hz (hx i)
  simp_rw [he]
  unfold uncrossed
  simp_rw [Finset.sum_add_distrib,Finset.sum_sub_distrib,Finset.sum_const,nsmul_eq_mul,
    ← Finset.mul_sum]
  simp [Finset.sum_sub_distrib,Finset.sum_const,nsmul_eq_mul]
  field_simp [Nat.cast_ne_zero.mpr hn.ne']
  <;> ring

/-- A finite-sample strict comparison on the all-held half-Laplace
slice. Any larger admissible uncrossed join increases the likelihood
if the standardized empirical mean is at most 3/2. -/
theorem uncrossed_sample_increase {n : ℕ} (hn : 0<n) (x : Fin n→ℝ)
    (hM : (∑ i,x i)/(n:ℝ)≤3/2) {s t : ℝ} (hs : 0<s)
    (hst : s<t) (ht : t≤1)
    (hxs : ∀ i,joinZ s≤x i) (hxt : ∀ i,joinZ t≤x i) :
    (∑ i : Fin n,SgedKernel.logDensity (x i) (1,joinZ s,left s,right s)) <
      ∑ i : Fin n,SgedKernel.logDensity (x i) (1,joinZ t,left t,right t) := by
  have h := (uncrossed_strictMono hM) ⟨hs.le,hst.le.trans ht⟩
    ⟨hs.le.trans hst.le,ht⟩ hst
  have h' := mul_lt_mul_of_pos_left h (Nat.cast_pos.mpr hn : 0<(n:ℝ))
  rw [← sample_uncrossed hn x hs hxs,← sample_uncrossed hn x (hs.trans hst) hxt] at h'
  simp only [Finset.sum_add_distrib] at h'
  linarith

#print axioms uncrossed_sample_increase
#print axioms chart_z
#print axioms exact_uncrossed
#print axioms uncrossed_strictMono
end Asymptotics.HalfFaceLaplaceHeld
end
