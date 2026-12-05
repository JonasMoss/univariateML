module

public import Asymptotics.Families.SkewStudentNormalInformation
import Mathlib.Analysis.Calculus.ContDiff.Operations

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology
open scoped ContDiff

namespace Asymptotics.Twopiece2NormalSeam
open SkewStudentNormalCDF

/-- Joint extension on an open neighborhood of every finite observation
at the normal seam. No global observation envelope is implied. -/
noncomputable def extension (q : ℝ × (ℝ × ℝ)) :=
  log (kernelExt q.1 q.2.2 * (2 * movingCDFExt q.2.1 q.2.2 q.1))

noncomputable def arg (q : ℝ × (ℝ × ℝ)) :=
  (q.1/(1+q.1), movingArg q.2.1 q.2.2 q.1)

def baseDomain : Set (ℝ × (ℝ × ℝ)) :=
  {q | -1 < q.1 ∧ -1 < q.1*q.2.2^2}

theorem base_open : IsOpen baseDomain := by
  exact (isOpen_lt continuous_const continuous_fst).inter
    (isOpen_lt continuous_const (show Continuous (fun q : ℝ × (ℝ × ℝ) ↦ q.1*q.2.2^2) by fun_prop))

theorem arg_smooth : ContDiffOn ℝ 1 arg baseDomain := by
  have ht : ContDiffOn ℝ 1 (fun q : ℝ × (ℝ × ℝ) ↦ q.1) baseDomain := contDiff_fst.contDiffOn
  have ha : ContDiffOn ℝ 1 (fun q : ℝ × (ℝ × ℝ) ↦ q.2.1) baseDomain := by fun_prop
  have hz : ContDiffOn ℝ 1 (fun q : ℝ × (ℝ × ℝ) ↦ q.2.2) baseDomain := by fun_prop
  have h1 := contDiffOn_const (c := (1:ℝ)) (s := baseDomain) (n := (1:ℕ∞ω)) (𝕜 := ℝ)
  have hd := h1.add (ht.mul (hz.pow 2))
  have hn := h1.add ht
  have hpos (q : ℝ × (ℝ × ℝ)) (hq : q∈baseDomain) : 0<1+q.1*q.2.2^2 := by
    linarith [hq.2]
  have hp (q : ℝ × (ℝ × ℝ)) (hq : q∈baseDomain) : 0<1+q.1 := by
    linarith [hq.1]
  unfold arg movingArg
  exact (ht.div hn (fun q hq ↦ (hp q hq).ne')).prodMk
    ((ha.mul hz).mul ((hn.div hd (fun q hq ↦ (hpos q hq).ne')).sqrt
      (fun q hq ↦ (div_pos (hp q hq) (hpos q hq)).ne')))

noncomputable def argDomain : Set (ℝ × (ℝ × ℝ)) := baseDomain ∩ arg ⁻¹' kernelDomain

theorem argDomain_open : IsOpen argDomain :=
  arg_smooth.continuousOn.isOpen_inter_preimage base_open kernelDomain_open

theorem argDomain_seam (a z : ℝ) : (0,(a,z))∈argDomain := by
  simp [argDomain,baseDomain,arg,movingArg,kernelDomain]

theorem cdf_smooth : ContDiffOn ℝ 1 (fun q : ℝ × (ℝ × ℝ) ↦
    movingCDFExt q.2.1 q.2.2 q.1) argDomain :=
  ordinaryCDFExt_contDiff.comp (arg_smooth.mono inter_subset_left)
    (fun _ hq ↦ hq.2)

noncomputable def domain : Set (ℝ × (ℝ × ℝ)) := argDomain ∩
  {q | 0 < movingCDFExt q.2.1 q.2.2 q.1}

theorem domain_open : IsOpen domain :=
  cdf_smooth.continuousOn.isOpen_inter_preimage argDomain_open isOpen_Ioi

theorem seam_mem (a z : ℝ) : (0,(a,z))∈domain := by
  refine ⟨argDomain_seam a z,?_⟩
  simpa [movingCDFExt,movingArg_zero,ordinaryCDFExt_zero] using
    UnivariateML.SkewLSGaussian.cdf_pos (a*z)

theorem extension_smooth : ContDiffOn ℝ 1 extension domain := by
  have hk : ContDiffOn ℝ 1 (fun q : ℝ × (ℝ × ℝ) ↦ kernelExt q.1 q.2.2) domain :=
    kernel_contDiff.comp (show ContDiffOn ℝ 1 (fun q : ℝ × (ℝ × ℝ) ↦ (q.1,q.2.2)) domain by fun_prop) (fun q hq ↦ hq.1.1)
  exact (hk.mul (contDiffOn_const.mul (cdf_smooth.mono inter_subset_left))).log
    (fun q hq ↦ (mul_pos (exp_pos _) (mul_pos (by norm_num) hq.2)).ne')


/-- Uniform gradient convergence on every compact slant/standardized-data
set. The missing tail estimate cannot be obtained by compactness alone. -/
theorem compact_gradient {K : Set (ℝ × ℝ)} (hK : IsCompact K) (ε : ℝ) (hε : 0<ε) :
    ∀ᶠ t : ℝ in 𝓝 0, ∀ y∈K, (t,y)∈domain ∧
      ‖fderiv ℝ extension (t,y)-fderiv ℝ extension (0,y)‖<ε := by
  have hg := extension_smooth.continuousOn_fderiv_of_isOpen domain_open (by norm_num)
  apply hK.eventually_forall_of_forall_eventually
  intro y hy
  have hy' := seam_mem y.1 y.2
  have hc : ContinuousAt (fderiv ℝ extension) (0,y) :=
    hg.continuousAt (domain_open.mem_nhds hy')
  have hz : ContinuousAt (fun q : ℝ × (ℝ × ℝ) ↦ fderiv ℝ extension (0,q.2)) (0,y) :=
    hc.comp (f := fun q : ℝ × (ℝ × ℝ) ↦ ((0:ℝ),q.2)) (show ContinuousAt (fun q : ℝ × (ℝ × ℝ) ↦ ((0:ℝ),q.2)) (0,y) by fun_prop)
  have hdiff := (hc.sub hz).norm
  have hsmall : ∀ᶠ q : ℝ × (ℝ × ℝ) in 𝓝 (0,y),
      ‖fderiv ℝ extension q-fderiv ℝ extension (0,q.2)‖<ε := by
    have hh : ∀ᶠ r : ℝ in 𝓝 (‖(fderiv ℝ extension - fun q : ℝ × (ℝ × ℝ) ↦ fderiv ℝ extension (0,q.2)) (0,y)‖), r<ε := by
      simp only [Pi.sub_apply,sub_self,norm_zero]
      exact Iio_mem_nhds hε
    exact hdiff.tendsto.eventually hh
  filter_upwards [domain_open.mem_nhds hy',hsmall] with q hq hq'
  exact ⟨hq,hq'⟩

/-- The extension agrees with the standardized physical log likelihood
on the nonnegative seam chart. -/
theorem log_chart_eq (m η a x t : ℝ) (ht : t∈Icc (0:ℝ) 1)
    (hq : (t,(a,(x-m)*exp (-η)))∈domain) :
    SkewStudentCDF.chartLog x (shapeChart m η a t) =
      -η+extension (t,(a,(x-m)*exp (-η))) := by
  unfold SkewStudentCDF.chartLog extension
  rw [shapeChart_density_eq m η a x t ht, mul_assoc]
  dsimp only [Prod.fst, Prod.snd]
  have hp : 0<kernelExt t ((x-m)*exp (-η)) := exp_pos _
  have hc : 0<movingCDFExt a ((x-m)*exp (-η)) t := hq.2
  rw [log_mul (exp_pos _).ne' (mul_pos hp (mul_pos (by norm_num) hc)).ne',log_exp]

end Asymptotics.Twopiece2NormalSeam
