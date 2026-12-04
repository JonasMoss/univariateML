module

public import Asymptotics.Families.StudentSmallDfConfine
public import UnivariateML.Family.StudentSkew
import all UnivariateML.Family.StudentSkew
import all Asymptotics.Families.Gamma
import Mathlib.Analysis.Calculus.ParametricIntegral
import Mathlib.Analysis.SpecialFunctions.Sqrt

set_option linter.style.header false

/-! # Joint smoothness of the Azzalini skew-Student CDF multiplier -/

@[expose] public section

open Set Filter Topology MeasureTheory Real
open scoped ContDiff ENNReal NNReal

namespace Asymptotics.SkewStudentCDF


open UnivariateML.StudentSkew (studentCDF)

theorem density_mass {v : ℝ} (hv : 0 < v) :
    (∫ x, UnivariateML.TDist.density 0 v 1 x) = 1 := by
  let q : StudentCommon.V := WithLp.toLp 2 ![0,0,v⁻¹]
  have ht : 0 < q 2 := inv_pos.mpr hv
  have he (x : ℝ) := StudentSmallDf.logDensity_eq_tdist x (q := q) ht
  have h := StudentSmallDf.density_integral (p := q) ht.le
  simp_rw [he] at h
  simpa [q, inv_inv, Real.exp_zero] using h

theorem cdf_interval {v : ℝ} (hv : 0 < v) (z : ℝ) :
    studentCDF v z = 1/2 + ∫ y in (0:ℝ)..z, UnivariateML.TDist.density 0 v 1 y := by
  have hi := UnivariateML.StudentSkew.student_integrable hv
  have hz := UnivariateML.StudentSkew.cdf_zero hv
  unfold studentCDF at hz ⊢
  rw [density_mass hv, div_one] at hz ⊢
  rw [← intervalIntegral.integral_Iic_sub_Iic hi.integrableOn hi.integrableOn,hz]
  ring

theorem cdf_unit {v : ℝ} (hv : 0 < v) (z : ℝ) :
    studentCDF v z = 1/2 + z * ∫ u in Ioc (0:ℝ) 1, UnivariateML.TDist.density 0 v 1 (z*u) := by
  rw [cdf_interval hv]
  congr 1
  rw [← intervalIntegral.integral_of_le (by norm_num : (0:ℝ) ≤ 1)]
  simpa using (intervalIntegral.smul_integral_comp_mul_right
    (f := UnivariateML.TDist.density 0 v 1) (a := 0) (b := 1) z).symm

def domain : Set (ℝ × ℝ) := {p | 0 < p.1}

theorem domain_open : IsOpen domain := isOpen_lt continuous_const continuous_fst

theorem normalizer_contDiff {n : ℕ∞} :
    ContDiffOn ℝ n UnivariateML.TDist.logNormalizer (Ioi 0) := by
  intro v hv
  have hv' : 0 < v := hv
  have h1 : AnalyticAt ℝ (fun v : ℝ ↦ (v+1)/2) v :=
    (analyticAt_id.add analyticAt_const).div_const
  have h2 : AnalyticAt ℝ (fun v : ℝ ↦ v/2) v := analyticAt_id.div_const
  have ha := (Asymptotics.Gamma.analyticAt_logGamma (show 0 < (v+1)/2 by positivity)).comp (f := fun v : ℝ ↦ (v+1)/2) h1
  have hb := (Asymptotics.Gamma.analyticAt_logGamma (show 0 < v/2 by positivity)).comp (f := fun v : ℝ ↦ v/2) h2
  have hc : AnalyticAt ℝ (fun v : ℝ ↦ v*π) v := analyticAt_id.mul analyticAt_const
  have hd := (hc.log (show 0 < v*π by positivity)).div_const (c := 2)
  exact ((ha.sub hb).sub hd).contDiffAt.contDiffWithinAt

theorem cdf_contDiff {n : ℕ∞} :
    ContDiffOn ℝ n (fun p : ℝ × ℝ ↦ studentCDF p.1 p.2) domain := by
  let f (p : ℝ × ℝ) (u : ℝ) := UnivariateML.TDist.density 0 p.1 1 (p.2*u)
  have hF : ContDiffOn ℝ n f.uncurry (domain ×ˢ Icc (0:ℝ) 1) := by
    have hv (q : (ℝ × ℝ) × ℝ) (hq : q ∈ domain ×ˢ Icc (0:ℝ) 1) : 0 < q.1.1 := hq.1
    have hν : ContDiffOn ℝ n (fun q : (ℝ × ℝ) × ℝ ↦ q.1.1) (domain ×ˢ Icc (0:ℝ) 1) := by fun_prop
    have hz : ContDiffOn ℝ n (fun q : (ℝ × ℝ) × ℝ ↦ q.1.2*q.2) (domain ×ˢ Icc (0:ℝ) 1) := by fun_prop
    have hN := normalizer_contDiff.comp hν (fun q hq ↦ hv q hq)
    have hD := ((contDiffOn_const (c := (1:ℝ))).add ((hz.pow 2).div hν (fun q hq ↦ (hv q hq).ne')))
    have hlog := hD.log (fun q hq ↦ by
      change 1+(q.1.2*q.2)^2/q.1.1 ≠ 0
      positivity [hv q hq])
    have hcoef := (hν.add (contDiffOn_const (c := (1:ℝ)))).div_const 2
    have hh := (hN.sub (hcoef.mul hlog)).exp
    apply hh.congr
    intro q hq
    simp [f,Function.uncurry,UnivariateML.TDist.density]
  have hi := ContDiffOn.parametric_integral (μ := volume) domain_open isCompact_Icc
    (show Ioc (0:ℝ) 1 ⊆ Icc 0 1 from Ioc_subset_Icc_self) hF
    (by simp : volume (Ioc (0:ℝ) 1) ≠ ⊤)
  have h := (contDiffOn_const (c := (1/2:ℝ))).add (contDiff_snd.contDiffOn.mul hi)
  apply h.congr
  intro p hp
  exact cdf_unit hp p.2

theorem logCDF_contDiff {n : ℕ∞} :
    ContDiffOn ℝ n (fun p : ℝ × ℝ ↦ log (studentCDF p.1 p.2)) domain :=
  cdf_contDiff.log (fun p hp ↦ (UnivariateML.StudentSkew.cdf_pos hp p.2).ne')

theorem argument_bound {v : ℝ} (hv : 0 < v) (a z : ℝ) :
    |a*z*sqrt ((v+1)/(v+z^2))| ≤ |a| * sqrt (v+1) := by
  have hD : 0 < v+z^2 := by positivity
  have ha : 0 ≤ (v+1)/(v+z^2) := by positivity
  rw [abs_mul,abs_mul,abs_of_nonneg (sqrt_nonneg _),mul_assoc]
  apply mul_le_mul_of_nonneg_left _ (abs_nonneg a)
  apply (sq_le_sq₀ (by positivity) (sqrt_nonneg _)).mp
  rw [mul_pow,sq_abs,sq_sqrt ha,sq_sqrt (by positivity : 0 ≤ v+1)]
  have h := mul_le_mul_of_nonneg_left (show z^2/(v+z^2) ≤ 1 from
    (div_le_one hD).mpr (by linarith)) (show 0 ≤ v+1 by positivity)
  linarith only [h, show z^2*((v+1)/(v+z^2)) = (v+1)*(z^2/(v+z^2)) by ring]

/-- A compact argument rectangle has a positive CDF minimum, uniformly in df. -/
theorem cdf_compact_lower {K : Set (ℝ × ℝ)} (hK : IsCompact K)
    (hdom : K ⊆ domain) :
    ∃ c > (0:ℝ), ∀ q ∈ K, c ≤ studentCDF q.1 q.2 := by
  by_cases h : K.Nonempty
  · obtain ⟨q,hq,hmin⟩ := hK.exists_isMinOn h
      ((cdf_contDiff (n := 0)).continuousOn.mono hdom)
    exact ⟨_,UnivariateML.StudentSkew.cdf_pos (hdom hq) q.2,fun r hr ↦ hmin hr⟩
  · exact ⟨1,one_pos,fun q hq ↦ False.elim (h ⟨q,hq⟩)⟩

theorem cdf_le_one {v : ℝ} (hv : 0 < v) (z : ℝ) : studentCDF v z ≤ 1 := by
  have h := UnivariateML.StudentSkew.cdf_reflect hv z
  linarith [UnivariateML.StudentSkew.cdf_pos hv (-z)]

/-- Physical coordinates (location, scale, slant, raw df). -/
abbrev V := EuclideanSpace ℝ (Fin 4)

def physicalDomain : Set V := {p | 0 < p 1 ∧ 0 < p 3}

theorem physicalDomain_open : IsOpen physicalDomain :=
  (isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 1)).inter
    (isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 3))

def obsCircle : Set (ℝ × ℝ) := {w | w.1^2+w.2^2=1}

theorem obsCircle_compact : IsCompact obsCircle := by
  have hc : IsClosed obsCircle := isClosed_eq (by fun_prop) continuous_const
  refine (isCompact_Icc (a := ((-1:ℝ),(-1:ℝ))) (b := ((1:ℝ),(1:ℝ)))).of_isClosed_subset hc ?_
  intro w hw
  have h : w.1^2+w.2^2=1 := hw
  simp only [mem_Icc,Prod.le_def]
  constructor <;> constructor <;> nlinarith [sq_nonneg w.1,sq_nonneg w.2]

noncomputable def observation (x : ℝ) : ℝ × ℝ :=
  (1/sqrt (1+x^2), x/sqrt (1+x^2))

theorem observation_mem (x : ℝ) : observation x ∈ obsCircle := by
  have h : 0 < 1+x^2 := by positivity
  change (1/sqrt (1+x^2))^2+(x/sqrt (1+x^2))^2=1
  rw [div_pow,div_pow,sq_sqrt h.le]
  field_simp

noncomputable def denominator (q : V × (ℝ × ℝ)) : ℝ :=
  q.1 3*(q.1 1*q.2.1)^2+(q.2.2-q.1 0*q.2.1)^2

def extendedDomain : Set (V × (ℝ × ℝ)) :=
  {q | q.1 ∈ physicalDomain ∧ 0 < denominator q}

theorem denominator_pos {p : V} (hp : p ∈ physicalDomain)
    {w : ℝ × ℝ} (hw : w ∈ obsCircle) : 0 < denominator (p,w) := by
  have hs : 0 < p 1 := hp.1
  have hv : 0 < p 3 := hp.2
  by_cases hu : w.1=0
  · have h : w.1^2+w.2^2=1 := hw
    have h' : w.2^2=1 := by simpa [hu] using h
    simp [denominator,hu,h']
  · have h := mul_pos hv (sq_pos_of_ne_zero (mul_ne_zero hs.ne' hu))
    exact h.trans_le (le_add_of_nonneg_right (sq_nonneg _))

theorem extendedDomain_open : IsOpen extendedDomain := by
  have hD : Continuous denominator := by unfold denominator; fun_prop
  exact (physicalDomain_open.preimage continuous_fst).inter (isOpen_lt continuous_const hD)

noncomputable def extendedArg (q : V × (ℝ × ℝ)) : ℝ :=
  q.1 2*(q.2.2-q.1 0*q.2.1)*sqrt ((q.1 3+1)/denominator q)

noncomputable def correction (q : V × (ℝ × ℝ)) : ℝ :=
  log 2 + log (studentCDF (q.1 3+1) (extendedArg q))

theorem correction_contDiff {n : ℕ∞} :
    ContDiffOn ℝ n correction extendedDomain := by
  have hc (i : Fin 4) : ContDiff ℝ n (fun q : V × (ℝ × ℝ) ↦ q.1 i) :=
    ((PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 4 ↦ ℝ) i).contDiff).comp contDiff_fst
  have hν : ContDiff ℝ n (fun q : V × (ℝ × ℝ) ↦ q.1 3+1) :=
    (hc 3).add contDiff_const
  have hu : ContDiff ℝ n (fun q : V × (ℝ × ℝ) ↦ q.2.1) := by fun_prop
  have hw : ContDiff ℝ n (fun q : V × (ℝ × ℝ) ↦ q.2.2) := by fun_prop
  have hres := hw.sub ((hc 0).mul hu)
  have hD : ContDiff ℝ n denominator :=
    ((hc 3).mul (((hc 1).mul hu).pow 2)).add (hres.pow 2)
  have hR := hν.contDiffOn.div hD.contDiffOn
    (fun q (hq : q ∈ extendedDomain) ↦ hq.2.ne')
  have hS := hR.sqrt (fun q (hq : q ∈ extendedDomain) ↦ by
    change (q.1 3+1)/denominator q ≠ 0
    exact (div_pos (by linarith [hq.1.2]) hq.2).ne')
  have hP : ContDiff ℝ n (fun q : V × (ℝ × ℝ) ↦
      q.1 2*(q.2.2-q.1 0*q.2.1)) := (hc 2).mul hres
  have hA : ContDiffOn ℝ n extendedArg extendedDomain := hP.contDiffOn.mul hS
  have hpair := hν.contDiffOn.prodMk hA
  have h := logCDF_contDiff.comp hpair (fun q (hq : q ∈ extendedDomain) ↦
    show 0 < q.1 3+1 by linarith [hq.1.2])
  exact (contDiffOn_const (c := log 2)).add h

/-- The first two joint derivatives are uniformly bounded over the entire
observation line and a compact interior parameter set. -/
theorem correction_compact_derivatives {K : Set V} (hK : IsCompact K)
    (hdom : K ⊆ physicalDomain) :
    ∃ C ≥ (0:ℝ), ∀ p ∈ K, ∀ x : ℝ,
      ‖fderiv ℝ correction (p,observation x)‖ ≤ C ∧
      ‖fderiv ℝ (fderiv ℝ correction) (p,observation x)‖ ≤ C := by
  have hsub : K ×ˢ obsCircle ⊆ extendedDomain := fun q hq ↦
    ⟨hdom hq.1,denominator_pos (hdom hq.1) hq.2⟩
  have h1 : ContDiffOn ℝ 1 (fderiv ℝ correction) extendedDomain :=
    ((contDiffOn_succ_iff_fderiv_of_isOpen extendedDomain_open).mp
      (correction_contDiff (n := 2))).2.2
  have hc1 := h1.continuousOn
  have hc2 := h1.continuousOn_fderiv_of_isOpen extendedDomain_open (by norm_num)
  obtain ⟨B,hB⟩ := ((hK.prod obsCircle_compact).image_of_continuousOn
    (hc1.mono hsub)).isBounded.exists_norm_le
  obtain ⟨D,hD⟩ := ((hK.prod obsCircle_compact).image_of_continuousOn
    (hc2.mono hsub)).isBounded.exists_norm_le
  refine ⟨|B|+|D|,by positivity,fun p hp x ↦ ?_⟩
  have hq : (p,observation x) ∈ K ×ˢ obsCircle := ⟨hp,observation_mem x⟩
  exact ⟨(hB _ ⟨_,hq,rfl⟩).trans (by linarith [le_abs_self B,abs_nonneg D]),
    (hD _ ⟨_,hq,rfl⟩).trans (by linarith [le_abs_self D,abs_nonneg B])⟩

noncomputable def arg (v a z : ℝ) : ℝ := a*z*sqrt ((v+1)/(v+z^2))

theorem arg_neg (v a z : ℝ) : arg v a (-z) = -arg v a z := by
  simp [arg]

noncomputable def kernel (v a z : ℝ) : ℝ :=
  UnivariateML.TDist.density 0 v 1 z*studentCDF (v+1) (arg v a z)

theorem kernel_integrable {v : ℝ} (hv : 0 < v) (a : ℝ) : Integrable (kernel v a) := by
  have harg : Continuous (arg v a) := by
    unfold arg
    exact (continuous_const.mul continuous_id).mul
      ((continuous_const.div (continuous_const.add (continuous_id.pow 2))
        (fun z ↦ by change v+z^2 ≠ 0; positivity)).sqrt)
  apply (UnivariateML.StudentSkew.student_integrable hv).mono'
    ((UnivariateML.StudentSkew.student_continuous hv).mul
      ((UnivariateML.StudentSkew.cdf_continuous (by positivity : 0 < v+1)).comp harg)).aestronglyMeasurable
  filter_upwards [] with z
  change ‖kernel v a z‖ ≤ UnivariateML.TDist.density 0 v 1 z
  unfold kernel UnivariateML.TDist.density
  rw [Real.norm_eq_abs,abs_of_nonneg (mul_nonneg (exp_pos _).le
    (UnivariateML.StudentSkew.cdf_pos (by positivity : 0 < v+1) _).le)]
  exact mul_le_of_le_one_right (exp_pos _).le (cdf_le_one (by positivity) _)

theorem kernel_integral {v : ℝ} (hv : 0 < v) (a : ℝ) : (∫ z, kernel v a z) = 1/2 := by
  have hf := kernel_integrable hv a
  have hg : Integrable (fun z ↦ kernel v a (-z)) :=
    (Measure.measurePreserving_neg (volume : Measure ℝ)).integrable_comp_of_integrable hf
  have h' : (∫ z, kernel v a (-z)) = ∫ z, kernel v a z := by
    simpa [neg_mul,smul_eq_mul] using Measure.integral_comp_mul_left (kernel v a) (-1)
  have hsum (z : ℝ) : kernel v a z+kernel v a (-z)=UnivariateML.TDist.density 0 v 1 z := by
    unfold kernel
    rw [arg_neg,UnivariateML.StudentSkew.student_even,UnivariateML.StudentSkew.cdf_reflect (by positivity : 0 < v+1)]
    ring
  have h : (∫ z, kernel v a z)+(∫ z, kernel v a (-z))=1 := by
    rw [← integral_add hf hg]
    simp_rw [hsum]
    exact density_mass hv
  linarith

noncomputable def density (x : ℝ) (p : V) : ℝ :=
  (2/p 1)*kernel (p 3) (p 2) ((x-p 0)/p 1)

theorem density_pos (x : ℝ) {p : V} (hp : p ∈ physicalDomain) : 0 < density x p := by
  unfold density kernel
  exact mul_pos (div_pos two_pos hp.1) (mul_pos (exp_pos _)
    (UnivariateML.StudentSkew.cdf_pos (by linarith [hp.2]) _))

theorem density_integral {p : V} (hp : p ∈ physicalDomain) : (∫ x, density x p)=1 := by
  let f := kernel (p 3) (p 2)
  change (∫ x, (2/p 1)*f ((x-p 0)/p 1))=1
  rw [integral_const_mul,integral_sub_right_eq_self (fun x ↦ f (x/p 1)),
    Measure.integral_comp_div,abs_of_pos hp.1,smul_eq_mul]
  rw [show (∫ z, f z)=1/2 from kernel_integral hp.2 _]
  field_simp [hp.1.ne']

theorem extendedArg_eq (x : ℝ) {p : V} (hp : p ∈ physicalDomain) :
    extendedArg (p,observation x) = arg (p 3) (p 2) ((x-p 0)/p 1) := by
  have hs := hp.1
  have hv := hp.2
  have hx : 0 < sqrt (1+x^2) := sqrt_pos.mpr (by positivity)
  let r := (x-p 0)/p 1
  have hres : (observation x).2-p 0*(observation x).1 = (p 1/sqrt (1+x^2))*r := by
    dsimp [observation,r]
    field_simp
  have hden : denominator (p,observation x) = (p 1/sqrt (1+x^2))^2*(p 3+r^2) := by
    unfold denominator
    rw [hres]
    dsimp [observation,r]
    ring
  have hscale : 0 < p 1/sqrt (1+x^2) := div_pos hs hx
  unfold extendedArg arg
  rw [hres,hden,show (p 3+1)/((p 1/sqrt (1+x^2))^2*(p 3+r^2)) =
      ((p 1/sqrt (1+x^2))⁻¹)^2*((p 3+1)/(p 3+r^2)) by
        field_simp [hscale.ne',show p 3+r^2 ≠ 0 by positivity] <;> ring]
  rw [sqrt_mul (sq_nonneg _),sqrt_sq (inv_pos.mpr hscale).le]
  change p 2*(p 1/sqrt (1+x^2)*r)*((p 1/sqrt (1+x^2))⁻¹*sqrt ((p 3+1)/(p 3+r^2))) =
    p 2*r*sqrt ((p 3+1)/(p 3+r^2))
  field_simp [hscale.ne']
  <;> ring

noncomputable def logDensity (x : ℝ) (p : V) : ℝ :=
  log (density x p)

noncomputable def studentProject (p : V) : StudentCommon.V :=
  WithLp.toLp 2 ![p 0,log (p 1),(p 3)⁻¹]

theorem density_eq_student (x : ℝ) {p : V} (hp : p ∈ physicalDomain) :
    density x p = StudentCommon.density (studentProject p) x *
      (2*studentCDF (p 3+1) (arg (p 3) (p 2) ((x-p 0)/p 1))) := by
  have ht : 0 < (studentProject p) 2 := inv_pos.mpr hp.2
  rw [StudentCommon.density,StudentSmallDf.logDensity_eq_tdist x ht]
  change density x p = UnivariateML.TDist.density (p 0) ((p 3)⁻¹)⁻¹ (exp (log (p 1))) x * _
  rw [inv_inv,exp_log hp.1]
  unfold density kernel UnivariateML.TDist.density
  simp only [sub_zero,log_one,one_pow,mul_one]
  rw [show ((x-p 0)/p 1)^2/p 3=(x-p 0)^2/(p 3*(p 1)^2) by ring,
    show UnivariateML.TDist.logNormalizer (p 3)-log (p 1)-
      (p 3+1)/2*log (1+(x-p 0)^2/(p 3*(p 1)^2)) =
      (UnivariateML.TDist.logNormalizer (p 3)-(p 3+1)/2*log (1+(x-p 0)^2/(p 3*(p 1)^2)))-log (p 1) by ring,
    ]
  simp only [Real.exp_sub, exp_log hp.1]
  ring

theorem logDensity_eq (x : ℝ) {p : V} (hp : p ∈ physicalDomain) :
    logDensity x p = Face.StudentT.logDensity x (studentProject p)+correction (p,observation x) := by
  unfold logDensity
  rw [density_eq_student x hp,StudentCommon.density,Real.log_mul (exp_pos _).ne'
    (mul_pos two_pos (UnivariateML.StudentSkew.cdf_pos (by linarith [hp.2]) _)).ne',
    Real.log_mul two_ne_zero (UnivariateML.StudentSkew.cdf_pos (by linarith [hp.2]) _).ne']
  rw [log_exp]
  unfold correction
  rw [extendedArg_eq x hp]

theorem density_upper (x : ℝ) {p : V} (hp : p ∈ physicalDomain) :
    density x p ≤ 2*StudentCommon.density (studentProject p) x := by
  rw [density_eq_student x hp]
  have h := cdf_le_one (by linarith [hp.2] : 0 < p 3+1) (arg (p 3) (p 2) ((x-p 0)/p 1))
  have hD : 0 ≤ StudentCommon.density (studentProject p) x := (exp_pos _).le
  nlinarith [mul_nonneg hD (sub_nonneg.mpr h)]

theorem logDensity_upper (x : ℝ) {p : V} (hp : p ∈ physicalDomain) :
    logDensity x p ≤ Face.StudentT.logDensity x (studentProject p)+log 2 := by
  rw [logDensity_eq x hp]
  unfold correction
  have hv : 0 < p 3+1 := by linarith [hp.2]
  have h := log_nonpos (UnivariateML.StudentSkew.cdf_pos hv (extendedArg (p,observation x))).le
    (cdf_le_one hv (extendedArg (p,observation x)))
  change Face.StudentT.logDensity x (studentProject p) + (log 2 + log (studentCDF (p 3+1) (extendedArg (p,observation x)))) ≤ _
  linarith

end Asymptotics.SkewStudentCDF
