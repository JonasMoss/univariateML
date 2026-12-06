module

public import Asymptotics.Singular.SkewNormal
public import Mathlib.Analysis.Calculus.IteratedDeriv.FaaDiBruno
public import Mathlib.Analysis.Calculus.Taylor
public import Mathlib.Analysis.SpecialFunctions.Sqrt
public import Mathlib.Analysis.Calculus.Deriv.Prod
public import Mathlib.Analysis.Calculus.Deriv.Inverse

set_option linter.style.header false

public section

open Real Set Filter Topology RealInnerProductSpace
open UnivariateML.SkewLSGaussian (φ Φ phi_formula phi_pos phi_hasDerivAt cdf_pos cdf_zero cdf_hasDerivAt)
open Asymptotics
open scoped ContDiff

namespace Asymptotics.Singular.SkewNormal

/-- The smooth log-density correction in the auxiliary t coordinate. -/
@[expose] noncomputable def zAux (y t : ℝ) : ℝ := (y+t)/sqrt (1+t^2)
@[expose] noncomputable def uAux (y t : ℝ) : ℝ := alphaOfT t * zAux y t
@[expose] noncomputable def correction (y t : ℝ) : ℝ :=
  -log (1+t^2)/2 -(zAux y t ^ 2-y^2)/2 + log (2*Φ (uAux y t))

@[expose] noncomputable def millsRatio (u : ℝ) : ℝ := φ u / Φ u

theorem millsRatio_hasDerivAt (u : ℝ) :
    HasDerivAt millsRatio (-u*millsRatio u-millsRatio u^2) u := by
  convert (phi_hasDerivAt u).div (cdf_hasDerivAt u) (cdf_pos u).ne' using 1
  · funext t; simp [millsRatio,div_eq_mul_inv]
  · unfold millsRatio
    field_simp [(cdf_pos u).ne']

theorem millsRatio_zero : millsRatio 0 = b := by
  rw [millsRatio,cdf_zero,phi_formula,b]
  simp only [zero_pow (by decide : (2:ℕ) ≠ 0), zero_div, neg_zero, exp_zero, mul_one]
  have hp : 0 < sqrt (2*π) := sqrt_pos.mpr (by positivity)
  have hq : 0 < sqrt (2/π) := sqrt_pos.mpr (by positivity)
  have h : sqrt (2/π) * sqrt (2*π) = 2 := by
    rw [← sqrt_mul (by positivity : 0 ≤ 2/π)]
    rw [show 2/π*(2*π) = 4 by field_simp [pi_ne_zero]; ring]
    exact (sqrt_eq_iff_mul_self_eq (by norm_num) (by norm_num)).2 (by norm_num)
  symm
  apply (eq_div_iff (show (1/2:ℝ) ≠ 0 by norm_num)).mpr
  field_simp [hp.ne']
  nlinarith [h]

private theorem phi_smooth (n : ℕ) : ContDiff ℝ n φ := by
  rw [funext phi_formula]
  fun_prop

private theorem cdf_smooth (n : ℕ) : ContDiff ℝ n Φ := by
  induction n with
  | zero => exact contDiff_zero.mpr (continuous_iff_continuousAt.mpr fun x ↦ (cdf_hasDerivAt x).continuousAt)
  | succ n ih =>
    rw [Nat.cast_succ,contDiff_succ_iff_deriv]
    refine ⟨fun x ↦ (cdf_hasDerivAt x).differentiableAt, by simp, ?_⟩
    rw [show deriv Φ = φ from funext fun x ↦ (cdf_hasDerivAt x).deriv]
    exact phi_smooth n

private theorem logCDF_smooth (n : ℕ) : ContDiff ℝ n (fun u ↦ log (2*Φ u)) := by
  apply ContDiff.log (contDiff_const.mul (cdf_smooth n))
  intro u
  positivity [cdf_pos u]

private theorem logCDF_hasDerivAt (u : ℝ) :
    HasDerivAt (fun u ↦ log (2*Φ u)) (millsRatio u) u := by
  convert ((cdf_hasDerivAt u).const_mul 2).log (by positivity [cdf_pos u]) using 1
  unfold millsRatio
  field_simp [(cdf_pos u).ne']

/-- A short real jet, used only to record the three ordinary derivatives
in the smooth auxiliary coordinate. -/
private structure Jet3 (f : ℝ → ℝ) (x v d₁ d₂ d₃ : ℝ) : Prop where
  smooth : ContDiffAt ℝ 3 f x
  value : f x = v
  first : deriv f x = d₁
  second : iteratedDeriv 2 f x = d₂
  third : iteratedDeriv 3 f x = d₃

private theorem Jet3.mul {f g : ℝ → ℝ} {x v a b c w d e j : ℝ}
    (hf : Jet3 f x v a b c) (hg : Jet3 g x w d e j) :
    Jet3 (fun t ↦ f t*g t) x (v*w) (a*w+v*d) (b*w+2*a*d+v*e)
      (c*w+3*b*d+3*a*e+v*j) := by
  refine ⟨hf.smooth.mul hg.smooth,by rw [hf.value,hg.value],?_,?_,?_⟩
  · rw [deriv_fun_mul (hf.smooth.differentiableAt (by norm_num))
      (hg.smooth.differentiableAt (by norm_num)),hf.value,hg.value,hf.first,hg.first]
  · rw [iteratedDeriv_fun_mul (hf.smooth.of_le (by norm_num)) (hg.smooth.of_le (by norm_num))]
    norm_num [Finset.sum_range_succ,iteratedDeriv_zero,iteratedDeriv_one,hf.value,hg.value,
      hf.first,hg.first,hf.second,hg.second]
    ring
  · rw [iteratedDeriv_fun_mul hf.smooth hg.smooth]
    norm_num [Finset.sum_range_succ,iteratedDeriv_zero,iteratedDeriv_one,hf.value,hg.value,
      hf.first,hg.first,hf.second,hg.second,hf.third,hg.third]
    ring

private theorem Jet3.add {f g : ℝ → ℝ} {x v a b c w d e j : ℝ}
    (hf : Jet3 f x v a b c) (hg : Jet3 g x w d e j) :
    Jet3 (fun t ↦ f t+g t) x (v+w) (a+d) (b+e) (c+j) := by
  refine ⟨hf.smooth.add hg.smooth,by rw [hf.value,hg.value],?_,?_,?_⟩
  · rw [deriv_fun_add (hf.smooth.differentiableAt (by norm_num))
      (hg.smooth.differentiableAt (by norm_num)),hf.first,hg.first]
  · rw [iteratedDeriv_fun_add (hf.smooth.of_le (by norm_num)) (hg.smooth.of_le (by norm_num)),hf.second,hg.second]
  · rw [iteratedDeriv_fun_add hf.smooth hg.smooth,hf.third,hg.third]

private theorem Jet3.const (x v : ℝ) : Jet3 (fun _ ↦ v) x v 0 0 0 := by
  exact ⟨contDiffAt_const,rfl,by simp,by simp [iteratedDeriv_const],by simp [iteratedDeriv_const]⟩

private theorem Jet3.id : Jet3 (fun x : ℝ ↦ x) 0 0 1 0 0 := by
  exact ⟨contDiff_id.contDiffAt,rfl,by simp,by simp [iteratedDeriv_fun_id],by simp [iteratedDeriv_fun_id]⟩

private theorem Jet3.comp {f g : ℝ → ℝ} {x v a b c w d e j : ℝ}
    (hf : Jet3 f x v a b c) (hg : Jet3 g v w d e j) :
    Jet3 (fun t ↦ g (f t)) x w (d*a) (e*a^2+d*b) (j*a^3+3*e*b*a+d*c) := by
  have hgs : ContDiffAt ℝ 3 g (f x) := hf.value ▸ hg.smooth
  change Jet3 (g ∘ f) x w _ _ _
  refine ⟨hgs.comp x hf.smooth,by rw [Function.comp_apply,hf.value,hg.value],?_,?_,?_⟩
  · rw [deriv_comp x (hgs.differentiableAt (by norm_num)) (hf.smooth.differentiableAt (by norm_num)),
      hf.value,hf.first,hg.first]
  · rw [iteratedDeriv_comp_two (hgs.of_le (by norm_num)) (hf.smooth.of_le (by norm_num)),
      hf.value,hf.first,hf.second,hg.first,hg.second]
  · rw [iteratedDeriv_comp_three hgs hf.smooth,hf.value,hf.first,hf.second,hf.third,
      hg.first,hg.second,hg.third]

private theorem Jet3.congr {f g : ℝ → ℝ} {x v a b c : ℝ}
    (hf : Jet3 f x v a b c) (h : f = g) : Jet3 g x v a b c := h ▸ hf

private theorem squareJet : Jet3 (fun t : ℝ ↦ t^2) 0 0 0 2 0 := by
  refine ⟨(contDiff_id.pow 2).contDiffAt,by norm_num,by norm_num [deriv_pow],
    by norm_num [iteratedDeriv_pow],by norm_num [iteratedDeriv_pow]⟩

/-- The jet of any smooth function of a quadratic at zero needs only
its first derivative. -/
private theorem quadJet {f : ℝ → ℝ} {v a : ℝ} (hf : ContDiffAt ℝ 3 f 0)
    (hv : f 0 = v) (ha : deriv f 0 = a) :
    Jet3 (fun t ↦ f (t^2)) 0 v 0 (2*a) 0 := by
  have h : Jet3 f 0 v a (iteratedDeriv 2 f 0) (iteratedDeriv 3 f 0) :=
    ⟨hf,hv,ha,rfl,rfl⟩
  convert squareJet.comp h using 1 <;> ring

private theorem wJet : Jet3 (fun t : ℝ ↦ (sqrt (1+t^2))⁻¹) 0 1 0 (-1) 0 := by
  have hd : HasDerivAt (fun s : ℝ ↦ (sqrt (1+s))⁻¹) (-1/2) 0 := by
    convert ((((hasDerivAt_id (0:ℝ)).const_add 1).sqrt (by norm_num)).inv (by norm_num)) using 1
    · rfl
    · norm_num [id]
  convert quadJet (f := fun s ↦ (sqrt (1+s))⁻¹) (v := 1) (a := -1/2)
    (by fun_prop (disch := norm_num)) (by norm_num) hd.deriv using 1 <;> norm_num

private theorem vJet : Jet3 (fun t : ℝ ↦ (sqrt (b^2-c*t^2))⁻¹) 0 b⁻¹ 0 (c/b^3) 0 := by
  have hb := b_pos
  have hs : sqrt (b^2) = b := sqrt_sq hb.le
  have hn : b^2 ≠ 0 := pow_ne_zero 2 hb.ne'
  have hd : HasDerivAt (fun s : ℝ ↦ (sqrt (b^2-c*s))⁻¹) (c/(2*b^3)) 0 := by
    have hh := (((hasDerivAt_id (0:ℝ)).const_mul c).const_sub (b^2)).sqrt (by simpa using hn)
    convert hh.inv (by simp [hs,hb.ne']) using 1
    · rfl
    · simp [hs,id]
      field_simp [hb.ne']
  have hc : ContDiffAt ℝ 3 (fun s : ℝ ↦ (sqrt (b^2-c*s))⁻¹) 0 := by
    apply ContDiffAt.inv
    · apply ContDiffAt.sqrt
      · fun_prop
      · simp [hn]
    · simp [hs,hb.ne']
  convert quadJet (v := b⁻¹) (a := c/(2*b^3)) hc (by simp [hs]) hd.deriv using 1
  ring

private theorem logQuadJet : Jet3 (fun t : ℝ ↦ log (1+t^2)) 0 0 0 2 0 := by
  have hd : HasDerivAt (fun s : ℝ ↦ log (1+s)) 1 0 := by
    convert ((hasDerivAt_id (0:ℝ)).const_add 1).log (by norm_num) using 1
    all_goals norm_num [id]
  convert quadJet (f := fun s ↦ log (1+s)) (v := 0) (a := 1)
    (by fun_prop (disch := norm_num)) (by norm_num) hd.deriv using 1 <;> norm_num

private theorem zJet (y : ℝ) : Jet3 (zAux y) 0 y 1 (-y) (-3) := by
  have h := ((Jet3.const 0 y).add Jet3.id).mul wJet
  convert h using 1 <;> first | (funext t; simp [zAux,div_eq_mul_inv]) | ring

private theorem aJet : Jet3 alphaOfT 0 0 b⁻¹ 0 (3*c/b^3) := by
  have h := Jet3.id.mul vJet
  convert h using 1 <;> first | (funext t; simp [alphaOfT,div_eq_mul_inv]) | ring

private theorem uJet (y : ℝ) : Jet3 (uAux y) 0 0 (y/b) (2/b) (3*c*y/b^3-3*y/b) := by
  have h := aJet.mul (zJet y)
  convert h using 1 <;> first | rfl | ring

private theorem logCDF_jet : Jet3 (fun u ↦ log (2*Φ u)) 0 0 b (-b^2) (2*b^3-b) := by
  have he : deriv (fun u ↦ log (2*Φ u)) = millsRatio :=
    funext fun u ↦ (logCDF_hasDerivAt u).deriv
  have hr : deriv millsRatio = fun u ↦ -u*millsRatio u-millsRatio u^2 :=
    funext fun u ↦ (millsRatio_hasDerivAt u).deriv
  refine ⟨(logCDF_smooth 3).contDiffAt,by simp [cdf_zero],by rw [he,millsRatio_zero],?_,?_⟩
  · rw [iteratedDeriv_succ',iteratedDeriv_one,he,hr]
    simp [millsRatio_zero]
  · rw [iteratedDeriv_succ',iteratedDeriv_succ',iteratedDeriv_one,he,hr]
    have h := (((hasDerivAt_id (0:ℝ)).neg.mul (millsRatio_hasDerivAt 0)).sub
      ((millsRatio_hasDerivAt 0).pow 2))
    change deriv (-id * millsRatio - millsRatio^2) 0 = _
    rw [h.deriv]
    simp [millsRatio_zero,id]
    ring

/-- All cancellations at symmetry take place before the signed cube
is inverted. These are ordinary one-variable derivatives in t. -/
theorem correction_jet (y : ℝ) :
    correction y 0 = 0 ∧ deriv (correction y) 0 = 0 ∧
    iteratedDeriv 2 (correction y) 0 = 0 ∧
    iteratedDeriv 3 (correction y) 0 = k*(y^3-3*y) := by
  have h := (((Jet3.const 0 (-1/2)).mul logQuadJet).add
    ((Jet3.const 0 (-1/2)).mul (((zJet y).mul (zJet y)).add (Jet3.const 0 (-y^2))))).add
    ((uJet y).comp logCDF_jet)
  have hh : Jet3 (correction y) 0 0 0 0 (k*(y^3-3*y)) := by
    convert h using 1
    · funext t; unfold correction; ring
    all_goals
      have hb := b_pos.ne'
      have hb2 := b_sq
      have hp := pi_ne_zero
      try simp only [c,k]
      field_simp [hb]
      ring_nf
      try rw [b_sq]
      try field_simp [hp]
      <;> ring
  exact ⟨hh.value,hh.first,hh.second,hh.third⟩


@[expose] noncomputable def tDomain : Set ℝ := {t | 0 < b^2-c*t^2}

theorem tDomain_open : IsOpen tDomain := by
  exact isOpen_lt continuous_const (by fun_prop)

theorem zero_mem_tDomain : (0:ℝ) ∈ tDomain := by
  change 0 < b^2-c*0^2
  simp [sq_pos_of_pos b_pos]

theorem tDomain_convex : Convex ℝ tDomain := by
  have he : tDomain = Ioo (-(b/sqrt c)) (b/sqrt c) := by
    ext t
    exact (t_valid_iff t).trans abs_lt
  rw [he]
  exact convex_Ioo _ _

/-- Smoothness of the joint auxiliary-coordinate correction on its open
domain. The singularity is entirely due to cubing t. -/
theorem correction_smoothAt (n : ℕ) (q : ℝ × ℝ) (hq : q.2 ∈ tDomain) :
    ContDiffAt ℝ n (fun p : ℝ × ℝ ↦ correction p.1 p.2) q := by
  have ht : 0 < b^2-c*q.2^2 := hq
  have hz : ContDiffAt ℝ n (fun p : ℝ × ℝ ↦ zAux p.1 p.2) q := by
    unfold zAux
    exact (contDiffAt_fst.add contDiffAt_snd).div
      ((contDiffAt_const.add (contDiffAt_snd.pow 2)).sqrt (by positivity)) (by positivity)
  have ha : ContDiffAt ℝ n (fun p : ℝ × ℝ ↦ alphaOfT p.2) q := by
    unfold alphaOfT
    exact contDiffAt_snd.div
      ((contDiffAt_const.sub (contDiffAt_const.mul (contDiffAt_snd.pow 2))).sqrt ht.ne')
      (sqrt_pos.mpr ht).ne'
  have hu : ContDiffAt ℝ n (fun p : ℝ × ℝ ↦ uAux p.1 p.2) q := ha.mul hz
  have hg : ContDiffAt ℝ n (fun p : ℝ × ℝ ↦ log (2*Φ (uAux p.1 p.2))) q :=
    (logCDF_smooth n).contDiffAt.comp q hu
  have hlog : ContDiffAt ℝ n (fun p : ℝ × ℝ ↦ log (1+p.2^2)) q :=
    (contDiffAt_const.add (contDiffAt_snd.pow 2)).log (by positivity)
  unfold correction
  exact ((hlog.neg.div_const 2).sub ((hz.pow 2).sub (contDiffAt_fst.pow 2) |>.div_const 2)).add hg

theorem correction_smoothAt_t (n : ℕ) (y t : ℝ) (ht : t ∈ tDomain) :
    ContDiffAt ℝ n (correction y) t :=
  (correction_smoothAt n (y,t) ht).comp t (contDiffAt_const.prodMk contDiffAt_id)

/-- The derivative in the second coordinate of a jointly smooth function. -/
private noncomputable def partialT (f : ℝ × ℝ → ℝ) (p : ℝ × ℝ) : ℝ :=
  fderiv ℝ f p (0,1)

private theorem partialT_deriv {f : ℝ × ℝ → ℝ} {y t : ℝ}
    (hf : DifferentiableAt ℝ f (y,t)) :
    deriv (fun u ↦ f (y,u)) t = partialT f (y,t) := by
  have h := hf.hasFDerivAt.comp_hasDerivAt t
    (HasDerivAt.prodMk (hasDerivAt_const t y) (hasDerivAt_id t))
  exact h.deriv

private theorem partialT_smooth {s : Set (ℝ × ℝ)} (hs : IsOpen s)
    {f : ℝ × ℝ → ℝ} {n : ℕ}
    (hf : ContDiffOn ℝ (n+1:ℕ) f s) : ContDiffOn ℝ n (partialT f) s := by
  unfold partialT
  apply ContDiffOn.clm_apply (hf.fderiv_of_isOpen hs (by exact_mod_cast (le_refl (n+1)))) contDiffOn_const

private theorem partialT_iterated {s : Set (ℝ × ℝ)} (hs : IsOpen s)
    {f : ℝ × ℝ → ℝ} (n : ℕ)
    (hf : ContDiffOn ℝ n f s) (y t : ℝ) (hyt : (y,t) ∈ s) :
    iteratedDeriv n (fun u ↦ f (y,u)) t = (partialT^[n]) f (y,t) := by
  induction n generalizing f with
  | zero => rfl
  | succ n ih =>
    rw [iteratedDeriv_succ', Function.iterate_succ_apply]
    have hfp : ContDiffOn ℝ n (partialT f) s := partialT_smooth hs (by simpa using hf)
    have hset : {u : ℝ | (y,u) ∈ s} ∈ 𝓝 t :=
      (continuous_const.prodMk continuous_id).continuousAt (hs.mem_nhds hyt)
    have he : deriv (fun u ↦ f (y,u)) =ᶠ[𝓝 t] fun u ↦ partialT f (y,u) := by
      filter_upwards [hset] with u hu
      exact partialT_deriv ((hf.contDiffAt (hs.mem_nhds hu)).differentiableAt (by norm_cast))
    rw [he.iteratedDeriv_eq n]
    exact ih hfp

/-- Joint continuity of fixed-order t derivatives, including at t=0. -/
theorem correction_iterated_continuousOn (n : ℕ) :
    ContinuousOn (fun p : ℝ × ℝ ↦ iteratedDeriv n (correction p.1) p.2)
      {p | p.2 ∈ tDomain} := by
  let s : Set (ℝ × ℝ) := {p | p.2 ∈ tDomain}
  let f : ℝ × ℝ → ℝ := fun p ↦ correction p.1 p.2
  have hs : IsOpen s := tDomain_open.preimage continuous_snd
  have hf (m : ℕ) : ContDiffOn ℝ m f s := fun p hp ↦
    (correction_smoothAt m p hp).contDiffWithinAt
  have hiter (m j : ℕ) : ContDiffOn ℝ (m:ℕ) ((partialT^[j]) f) s := by
    induction j generalizing m with
    | zero => exact hf m
    | succ j ih =>
      rw [Function.iterate_succ_apply']
      exact partialT_smooth hs (ih (m+1))
  apply (hiter 0 n).continuousOn.congr
  intro p hp
  exact partialT_iterated hs n (hf n) p.1 p.2 hp


private theorem tSegment {t : ℝ} (ht : t ∈ tDomain) : uIcc 0 t ⊆ tDomain := by
  rw [← segment_eq_uIcc]
  exact tDomain_convex.segment_subset zero_mem_tDomain ht

/-- Lagrange identities with all lower order terms canceled. -/
theorem correction_lagrange (y t : ℝ) (ht : t ∈ tDomain) (ht0 : t ≠ 0) :
    ∃ s ∈ uIoo 0 t, correction y t = iteratedDeriv 3 (correction y) s * t^3 / 6 := by
  have hsm : ContDiffOn ℝ 3 (correction y) (uIcc 0 t) :=
    fun u hu ↦ (correction_smoothAt_t 3 y u (tSegment ht hu)).contDiffWithinAt
  obtain ⟨s,hs,he⟩ := taylor_mean_remainder_lagrange_iteratedDeriv (n := 2) ht0.symm hsm
  have huniq := uniqueDiffOn_uIcc ht0.symm
  have hz := left_mem_uIcc (a := (0:ℝ)) (b := t)
  have h1 := iteratedDerivWithin_eq_iteratedDeriv (n := 1) huniq
    (correction_smoothAt_t 1 y 0 zero_mem_tDomain) hz
  have h2 := iteratedDerivWithin_eq_iteratedDeriv (n := 2) huniq
    (correction_smoothAt_t 2 y 0 zero_mem_tDomain) hz
  obtain ⟨h0,hfirst,hsecond,_⟩ := correction_jet y
  simp only [taylorWithinEval_succ,taylor_within_zero_eval,h1,h2,iteratedDeriv_one,
    h0,hfirst,hsecond,smul_zero,add_zero,sub_zero] at he
  refine ⟨s,hs,?_⟩
  norm_num at he ⊢
  exact he

theorem correction_deriv_lagrange (y t : ℝ) (ht : t ∈ tDomain) (ht0 : t ≠ 0) :
    ∃ s ∈ uIoo 0 t, deriv (correction y) t = iteratedDeriv 3 (correction y) s * t^2 / 2 := by
  have hsm : ContDiffOn ℝ 3 (correction y) tDomain :=
    fun u hu ↦ (correction_smoothAt_t 3 y u hu).contDiffWithinAt
  have hd : ContDiffOn ℝ 2 (deriv (correction y)) tDomain :=
    hsm.deriv_of_isOpen tDomain_open (by norm_num)
  obtain ⟨s,hs,he⟩ := taylor_mean_remainder_lagrange_iteratedDeriv (n := 1) ht0.symm
    (hd.mono (tSegment ht))
  have h1 := iteratedDerivWithin_eq_iteratedDeriv (n := 1) (uniqueDiffOn_uIcc ht0.symm)
    ((hd.contDiffAt (tDomain_open.mem_nhds zero_mem_tDomain)).of_le (by norm_num)) left_mem_uIcc
  obtain ⟨_,hfirst,hsecond,_⟩ := correction_jet y
  rw [iteratedDeriv_one, ← iteratedDeriv_one (f := correction y),
    ← iteratedDeriv_succ] at h1
  rw [iteratedDerivWithin_one, iteratedDeriv_one] at h1
  have h2 : iteratedDeriv 2 (deriv (correction y)) = iteratedDeriv 3 (correction y) :=
    (iteratedDeriv_succ' (n := 2)).symm
  simp only [taylorWithinEval_succ,taylor_within_zero_eval,iteratedDerivWithin_one,h1,hfirst,hsecond,
    smul_zero,add_zero,sub_zero,h2] at he
  refine ⟨s,hs,?_⟩
  norm_num at he ⊢
  rw [h1,hsecond,mul_zero,sub_zero] at he
  exact he

@[expose] noncomputable def correctionQuotient (y t : ℝ) : ℝ :=
  if t = 0 then k*(y^3-3*y)/6 else correction y t / t^3
@[expose] noncomputable def derivQuotient (y t : ℝ) : ℝ :=
  if t = 0 then k*(y^3-3*y)/2 else deriv (correction y) t / t^2

private theorem removableQuotient_continuousOn
    (f D : ℝ × ℝ → ℝ) (n : ℕ)
    (hf : ContinuousOn f {p | p.2 ∈ tDomain})
    (hD : ContinuousOn D {p | p.2 ∈ tDomain})
    (hw : ∀ y t, t ∈ tDomain → t ≠ 0 → ∃ s ∈ uIoo 0 t,
      f (y,t)/t^n = D (y,s)) :
    ContinuousOn (fun p : ℝ × ℝ ↦ if p.2 = 0 then D p else f p/p.2^n)
      {p | p.2 ∈ tDomain} := by
  let A : Set (ℝ × ℝ) := {p | p.2 ∈ tDomain}
  have hA : IsOpen A := tDomain_open.preimage continuous_snd
  intro p hp
  apply ContinuousAt.continuousWithinAt
  by_cases h : p.2 = 0
  · rcases p with ⟨y,t⟩
    change t = 0 at h
    subst t
    apply Metric.continuousAt_iff.mpr
    intro ε he
    obtain ⟨δ,hδ,hnear⟩ := Metric.continuousAt_iff.mp
      (hD.continuousAt (hA.mem_nhds hp)) ε he
    obtain ⟨r,hr,hrA⟩ := Metric.mem_nhds_iff.mp (hA.mem_nhds hp)
    refine ⟨min δ r,lt_min hδ hr,?_⟩
    intro q hq
    have hqA : q ∈ A := hrA (Metric.mem_ball.mpr (hq.trans_le (min_le_right _ _)))
    have hqδ := hq.trans_le (min_le_left _ _)
    change dist (if q.2 = 0 then D q else f q/q.2^n) (if (0:ℝ)=0 then D (y,0) else _) < ε
    simp only [if_pos rfl]
    by_cases hq0 : q.2 = 0
    · rw [if_pos hq0]
      exact hnear hqδ
    · rw [if_neg hq0]
      obtain ⟨s,hs,heq⟩ := hw q.1 q.2 hqA hq0
      have hs' : |s| ≤ |q.2| := by
        simpa using abs_sub_left_of_mem_uIcc (a := (0:ℝ)) (b := q.2) (c := s) (Ioo_subset_Icc_self hs)
      have heq' : f q/q.2^n = D (q.1,s) := heq
      rw [heq']
      apply hnear
      rw [Prod.dist_eq, max_lt_iff] at hqδ ⊢
      exact ⟨hqδ.1, (show dist s 0 ≤ dist q.2 0 by simpa [Real.dist_eq] using hs').trans_lt hqδ.2⟩
  · have hh : ContinuousAt (fun p : ℝ × ℝ ↦ f p/p.2^n) p :=
      (hf.continuousAt (hA.mem_nhds hp)).div (continuous_snd.pow n).continuousAt (pow_ne_zero _ h)
    apply hh.congr
    filter_upwards [(isOpen_ne.preimage continuous_snd).mem_nhds h] with q hq
    exact (if_neg hq).symm

theorem correctionQuotient_continuousOn :
    ContinuousOn (fun p : ℝ × ℝ ↦ correctionQuotient p.1 p.2) {p | p.2 ∈ tDomain} := by
  let D (p : ℝ × ℝ) := iteratedDeriv 3 (correction p.1) p.2 / 6
  have hD : ContinuousOn D {p | p.2 ∈ tDomain} :=
    (correction_iterated_continuousOn 3).div_const _
  have hf : ContinuousOn (fun p : ℝ × ℝ ↦ correction p.1 p.2) {p | p.2 ∈ tDomain} :=
    fun p hp ↦ (correction_smoothAt 0 p hp).continuousAt.continuousWithinAt
  refine (removableQuotient_continuousOn _ D 3 hf hD (fun y t ht ht0 ↦ ?_)).congr ?_
  · obtain ⟨s,hs,he⟩ := correction_lagrange y t ht ht0
    refine ⟨s,hs,?_⟩
    dsimp only
    rw [he]
    dsimp [D]
    field_simp [ht0]
  · intro p hp
    by_cases h : p.2 = 0
    · simp [correctionQuotient,h,D,(correction_jet p.1).2.2.2]
    · simp [correctionQuotient,h]

theorem derivQuotient_continuousOn :
    ContinuousOn (fun p : ℝ × ℝ ↦ derivQuotient p.1 p.2) {p | p.2 ∈ tDomain} := by
  let D (p : ℝ × ℝ) := iteratedDeriv 3 (correction p.1) p.2 / 2
  have hD : ContinuousOn D {p | p.2 ∈ tDomain} :=
    (correction_iterated_continuousOn 3).div_const _
  have hf : ContinuousOn (fun p : ℝ × ℝ ↦ deriv (correction p.1) p.2) {p | p.2 ∈ tDomain} := by
    simpa only [iteratedDeriv_one] using correction_iterated_continuousOn 1
  refine (removableQuotient_continuousOn _ D 2 hf hD (fun y t ht ht0 ↦ ?_)).congr ?_
  · obtain ⟨s,hs,he⟩ := correction_deriv_lagrange y t ht ht0
    refine ⟨s,hs,?_⟩
    dsimp only
    rw [he]
    dsimp [D]
    field_simp [ht0]
  · intro p hp
    by_cases h : p.2 = 0
    · simp [derivQuotient,h,D,(correction_jet p.1).2.2.2]
    · simp [derivQuotient,h]


theorem tOfGamma_zero : tOfGamma 0 = 0 := by
  have h := tOfGamma_gammaOfT 0
  simpa [gammaOfT] using h

theorem tOfGamma_ne_zero {g : ℝ} (hg : g ≠ 0) : tOfGamma g ≠ 0 := by
  intro h
  have he := gammaOfT_tOfGamma g
  rw [h] at he
  exact hg (by simpa [gammaOfT] using he.symm)

theorem tOfGamma_hasDerivAt {g : ℝ} (hg : g ≠ 0) :
    HasDerivAt tOfGamma (1/(3*k*(tOfGamma g)^2)) g := by
  have hf : HasDerivAt gammaOfT (3*k*(tOfGamma g)^2) (tOfGamma g) := by
    convert (((hasDerivAt_id (tOfGamma g)).pow 3).const_mul k) using 1
    · rfl
    · simp [id]; ring
  exact (HasDerivAt.of_local_left_inverse continuous_tOfGamma.continuousAt hf
    (by positivity [k_pos, sq_pos_of_ne_zero (tOfGamma_ne_zero hg)])
    (Eventually.of_forall gammaOfT_tOfGamma)).congr_deriv (by simp [one_div])

/-- The nuisance derivative of the full log kernel in y. -/
@[expose] noncomputable def nuisanceDerivative (y t : ℝ) : ℝ :=
  (-zAux y t + alphaOfT t*millsRatio (uAux y t))/sqrt (1+t^2)

theorem nuisanceDerivative_zero (y : ℝ) : nuisanceDerivative y 0 = -y := by
  simp [nuisanceDerivative,zAux,alphaOfT]

theorem nuisanceDerivative_continuousOn :
    ContinuousOn (fun p : ℝ × ℝ ↦ nuisanceDerivative p.1 p.2) {p | p.2 ∈ tDomain} := by
  have hz : Continuous (fun p : ℝ × ℝ ↦ zAux p.1 p.2) := by
    unfold zAux
    apply (continuous_fst.add continuous_snd).div
      (continuous_const.add (continuous_snd.pow 2)).sqrt
    intro p; exact (sqrt_pos.mpr (by positivity : 0 < 1+p.2^2)).ne'
  have ha : ContinuousOn (fun p : ℝ × ℝ ↦ alphaOfT p.2) {p | p.2 ∈ tDomain} := by
    unfold alphaOfT
    apply continuous_snd.continuousOn.div
      (continuous_const.sub (continuous_const.mul (continuous_snd.pow 2))).sqrt.continuousOn
    intro p hp
    exact (sqrt_pos.mpr hp).ne'
  have hu : ContinuousOn (fun p : ℝ × ℝ ↦ uAux p.1 p.2) {p | p.2 ∈ tDomain} :=
    ha.mul hz.continuousOn
  have hm : Continuous millsRatio := continuous_iff_continuousAt.mpr
    fun u ↦ (millsRatio_hasDerivAt u).continuousAt
  unfold nuisanceDerivative
  exact (hz.continuousOn.neg.add (ha.mul (hm.comp_continuousOn hu))).div
    (continuous_const.add (continuous_snd.pow 2)).sqrt.continuousOn (fun p _ ↦ by positivity)

theorem correction_hasDerivAt_y (y t : ℝ) :
    HasDerivAt (fun y ↦ correction y t) (nuisanceDerivative y t+y) y := by
  have hz : HasDerivAt (fun y ↦ zAux y t) (1/sqrt (1+t^2)) y := by
    convert ((hasDerivAt_id y).add_const t).div_const (sqrt (1+t^2)) using 1 <;> rfl
  have hu : HasDerivAt (fun y ↦ uAux y t) (alphaOfT t*(1/sqrt (1+t^2))) y :=
    hz.const_mul _
  have hg := (logCDF_hasDerivAt (uAux y t)).comp y hu
  have hh := ((hasDerivAt_const y (-log (1+t^2)/2)).sub
    (((hz.pow 2).sub ((hasDerivAt_id y).pow 2)).div_const 2)).add hg
  convert hh using 1
  · rfl
  · simp [nuisanceDerivative, id, div_eq_mul_inv]; ring

theorem correction_factor (y t : ℝ) :
    correction y t = t^3 * correctionQuotient y t := by
  by_cases h : t = 0
  · simp [h,(correction_jet y).1]
  · rw [correctionQuotient,ite_eq_right h]
    field_simp [h]


@[expose] noncomputable def centeredCorrection (p : ℝ × ℝ) : ℝ :=
  correction p.1 (tOfGamma p.2)

private theorem fderiv_correction_apply (y t : ℝ) (ht : t ∈ tDomain)
    (v : ℝ × ℝ) :
    fderiv ℝ (fun p : ℝ × ℝ ↦ correction p.1 p.2) (y,t) v =
      (nuisanceDerivative y t+y)*v.1 + deriv (correction y) t*v.2 := by
  let f : ℝ × ℝ → ℝ := fun p ↦ correction p.1 p.2
  let L := fderiv ℝ f (y,t)
  have hd := (correction_smoothAt 1 (y,t) ht).differentiableAt (by norm_num)
  have ht' : L (0,1) = deriv (correction y) t := (partialT_deriv hd).symm
  have hy' : L (1,0) = nuisanceDerivative y t+y := by
    have h := hd.hasFDerivAt.comp_hasDerivAt y
      (HasDerivAt.prodMk (hasDerivAt_id y) (hasDerivAt_const y t))
    exact h.deriv.symm.trans (correction_hasDerivAt_y y t).deriv
  change L v = _
  have hv : v = v.1 • ((1,0) : ℝ × ℝ) + v.2 • ((0,1) : ℝ × ℝ) := by
    ext <;> simp
  conv_lhs => rw [hv]
  rw [map_add,map_smul,map_smul,hy',ht']
  simp [smul_eq_mul]
  ring

/-- The continuous Fréchet first derivative in (y, signed skewness),
including the formerly singular plane. -/
theorem centeredCorrection_hasFDerivAt (p : ℝ × ℝ) (hp : |p.2| < gstar) :
    HasFDerivAt centeredCorrection
      ((nuisanceDerivative p.1 (tOfGamma p.2)+p.1) • ContinuousLinearMap.fst ℝ ℝ ℝ +
        (derivQuotient p.1 (tOfGamma p.2)/(3*k)) • ContinuousLinearMap.snd ℝ ℝ ℝ) p := by
  let T (q : ℝ × ℝ) := (q.1,tOfGamma q.2)
  have hT : Continuous T := continuous_fst.prodMk (continuous_tOfGamma.comp continuous_snd)
  have ht : (T p).2 ∈ tDomain := (gamma_valid_iff _).mpr hp
  by_cases h : p.2 = 0
  · let A (q : ℝ × ℝ) := correctionQuotient q.1 (tOfGamma q.2)/k
    have hA : ContinuousAt A p := by
      have hc := correctionQuotient_continuousOn.continuousAt
        ((tDomain_open.preimage continuous_snd).mem_nhds ht)
      exact (hc.comp hT.continuousAt).div_const k
    have hfactor (q : ℝ × ℝ) : centeredCorrection q = q.2 * A q := by
      unfold centeredCorrection A
      rw [correction_factor, tOfGamma_cube]
      ring
    have hsmall : (fun q ↦ A q - A p) =o[𝓝 p] (fun _ ↦ (1:ℝ)) :=
      (isLittleO_one_iff ℝ).mpr (by
        have he := hA.tendsto.sub (tendsto_const_nhds (x := A p))
        simpa using he)
    have hbig : (fun q : ℝ × ℝ ↦ q.2-p.2) =O[𝓝 p] (fun q ↦ q-p) :=
      (hasFDerivAt_snd (𝕜 := ℝ) (p := p)).isBigO_sub
    have hh : HasFDerivAt centeredCorrection (A p • ContinuousLinearMap.snd ℝ ℝ ℝ) p := by
      rw [hasFDerivAt_iff_isLittleO]
      rw [← isLittleO_norm_right]
      refine (hsmall.mul_isBigO hbig.norm_right).congr (fun q ↦ ?_) (fun q ↦ one_mul _)
      rw [hfactor q,hfactor p,h]
      simp [h]
      ring
    convert hh using 1
    apply ContinuousLinearMap.ext
    intro v
    simp [h,tOfGamma_zero,nuisanceDerivative_zero,correctionQuotient,derivQuotient,A]
    field_simp [k_pos.ne']
    left; ring
  · have hd := (correction_smoothAt 1 (T p) ht).differentiableAt (by norm_num)
    have htder := (tOfGamma_hasDerivAt h).comp_hasFDerivAt p (hasFDerivAt_snd (𝕜 := ℝ) (p := p))
    have hTd := (hasFDerivAt_fst (𝕜 := ℝ) (p := p)).prodMk htder
    have hh := hd.hasFDerivAt.comp p hTd
    convert hh using 1
    · rfl
    · apply ContinuousLinearMap.ext
      intro v
      simp only [add_apply,smul_apply,smul_eq_mul,ContinuousLinearMap.comp_apply,
        ContinuousLinearMap.prod_apply,T]
      change (nuisanceDerivative p.1 (tOfGamma p.2)+p.1)*v.1 +
        (derivQuotient p.1 (tOfGamma p.2)/(3*k))*v.2 =
        fderiv ℝ (fun p : ℝ × ℝ ↦ correction p.1 p.2) (p.1,tOfGamma p.2)
          (v.1, (1/(3*k*(tOfGamma p.2)^2))*v.2)
      rw [fderiv_correction_apply _ _ ht]
      simp [derivQuotient,tOfGamma_ne_zero h,smul_eq_mul]
      field_simp [k_pos.ne',tOfGamma_ne_zero h]
      ring


local notation "V" => EuclideanSpace ℝ (Fin 3)

theorem logDensity_kernel (x : ℝ) {p : V} (hp : p ∈ centeredDomain) :
    logDensity x p =
      -log (p 1) - log (sqrt (2*π)) - ((x-p 0)/p 1)^2/2 +
        centeredCorrection ((x-p 0)/p 1,p 2) := by
  let y := (x-p 0)/p 1
  let t := tOfGamma (p 2)
  have hσ : 0 < p 1 := hp.1
  have hs : 0 < sqrt (1+t^2) := sqrt_pos.mpr (by positivity)
  have hz : (x-(p 0-p 1*t))/(p 1*sqrt (1+t^2)) = zAux y t := by
    unfold zAux y
    field_simp [hσ.ne',hs.ne']
    ring
  change log (2/(p 1*sqrt (1+t^2))*φ ((x-(p 0-p 1*t))/(p 1*sqrt (1+t^2))) *
    Φ (alphaOfT t*((x-(p 0-p 1*t))/(p 1*sqrt (1+t^2))))) = _
  rw [hz]
  change log (2/(p 1*sqrt (1+t^2))*φ (zAux y t)*Φ (uAux y t)) =
    -log (p 1)-log (sqrt (2*π))-y^2/2+correction y t
  have hφ := phi_pos (zAux y t)
  have hΦ := cdf_pos (uAux y t)
  have hnorm : 0 < sqrt (2*π) := sqrt_pos.mpr (by positivity)
  rw [log_mul (by positivity [hσ,hs,hφ]) hΦ.ne',
    log_mul (by positivity [hσ,hs]) hφ.ne',
    log_div (by norm_num) (mul_ne_zero hσ.ne' hs.ne'),
    log_mul hσ.ne' hs.ne', phi_formula,
    log_mul (by positivity) (exp_ne_zero _), log_div one_ne_zero hnorm.ne', log_one, zero_sub,
    log_exp, log_sqrt (by positivity : 0 ≤ 1+t^2)]
  rw [correction, log_mul (by norm_num) hΦ.ne']
  ring

@[expose] noncomputable def fullScore (x : ℝ) (p : V) : V :=
  let y := (x-p 0)/p 1
  let t := tOfGamma (p 2)
  let D := nuisanceDerivative y t
  WithLp.toLp 2 ![-D/p 1,-(1+y*D)/p 1,derivQuotient y t/(3*k)]

theorem fullScore_symmetry (x μ σ : ℝ) :
    fullScore x (WithLp.toLp 2 ![μ,σ,0]) =
      WithLp.toLp 2 ![((x-μ)/σ)/σ,(((x-μ)/σ)^2-1)/σ,
        (((x-μ)/σ)^3-3*((x-μ)/σ))/6] := by
  ext i
  fin_cases i <;> simp [fullScore,tOfGamma_zero,nuisanceDerivative_zero,derivQuotient]
  · ring
  · field_simp [k_pos.ne']
    <;> ring

private noncomputable def axis (i : Fin 3) : V := EuclideanSpace.single i 1
private theorem coord_hasFDeriv (i : Fin 3) (p : V) :
    HasFDerivAt (fun p : V ↦ p i) (innerSL ℝ (axis i)) p := by
  have he : (fun p : V ↦ p i) = innerSL ℝ (axis i) := by
    funext p
    simp [axis,EuclideanSpace.inner_single_left]
  rw [he]
  exact ContinuousLinearMap.hasFDerivAt _

/-- Actual Frechet derivative of the centred log density on the open
centred domain, not merely a candidate derivative at the origin. -/
theorem logDensity_hasFDerivAt (x : ℝ) {p : V} (hp : p ∈ centeredDomain) :
    HasFDerivAt (logDensity x) (innerSL ℝ (fullScore x p)) p := by
  let y (p : V) := (x-p 0)/p 1
  have hσ : 0 < p 1 := hp.1
  have hy := ((coord_hasFDeriv 0 p).const_sub x).mul ((hasDerivAt_inv hσ.ne').comp_hasFDerivAt p (coord_hasFDeriv 1 p))
  have hg := coord_hasFDeriv 2 p
  have hy' := hy.congr_of_eventuallyEq (show y =ᶠ[𝓝 p] (fun q : V ↦ (x-q 0)*(q 1)⁻¹) from
    Eventually.of_forall fun q ↦ by simp [y,div_eq_mul_inv])
  have hpair := hy'.prodMk hg
  have hc := (centeredCorrection_hasFDerivAt (y p,p 2) hp.2).comp p hpair
  have hlog := (coord_hasFDeriv 1 p).log hσ.ne'
  have hnorm := (hy'.pow 2).const_mul (1/2:ℝ)
  have hh := ((hlog.neg.sub_const (log (sqrt (2*π)))).sub hnorm).add hc
  have hformula : logDensity x =ᶠ[𝓝 p] fun q ↦
      -log (q 1)-log (sqrt (2*π))- y q^2/2+centeredCorrection (y q,q 2) := by
    filter_upwards [centeredDomain_open.mem_nhds hp] with q hq
    exact logDensity_kernel x hq
  have hfunc : (fun q : V ↦ -log (q 1)-log (sqrt (2*π))- y q^2/2+centeredCorrection (y q,q 2)) =
      (fun q ↦ -(log (q 1))-log (sqrt (2*π))-(1/2:ℝ)*((x-q 0)/q 1)^2 +
        centeredCorrection ((x-q 0)/q 1,q 2)) := by
    funext q; dsimp [y]; ring
  have he := hformula.trans (Eventually.of_forall fun q ↦ congrFun hfunc q)
  convert hh.congr_of_eventuallyEq he using 1
  ext v
  simp [fullScore,y,axis,PiLp.inner_apply,Fin.sum_univ_three,Real.inner_apply,smul_eq_mul]
  field_simp [hσ.ne']
  ring

/-- The actual score is jointly continuous in the observation and the
parameter on the open centred domain. -/
theorem fullScore_continuousOn :
    ContinuousOn (fun q : ℝ × V ↦ fullScore q.1 q.2) {q | q.2 ∈ centeredDomain} := by
  let s : Set (ℝ × V) := {q | q.2 ∈ centeredDomain}
  let y (q : ℝ × V) := (q.1-q.2 0)/q.2 1
  let t (q : ℝ × V) := tOfGamma (q.2 2)
  have hcoord (i : Fin 3) : Continuous (fun q : ℝ × V ↦ q.2 i) :=
    (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) i).comp continuous_snd
  have hy : ContinuousOn y s :=
    (continuous_fst.sub (hcoord 0)).continuousOn.div (hcoord 1).continuousOn
      (fun q hq ↦ (show 0 < q.2 1 from hq.1).ne')
  have ht : Continuous t := continuous_tOfGamma.comp (hcoord 2)
  have hpair : ContinuousOn (fun q : ℝ × V ↦ (y q,t q)) s := hy.prodMk ht.continuousOn
  have hmaps : MapsTo (fun q : ℝ × V ↦ (y q,t q)) s {p | p.2 ∈ tDomain} :=
    fun q hq ↦ (gamma_valid_iff _).mpr hq.2
  have hd := nuisanceDerivative_continuousOn.comp hpair hmaps
  have hs := derivQuotient_continuousOn.comp hpair hmaps
  unfold fullScore
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp_continuousOn
  apply continuousOn_pi.mpr
  intro i
  fin_cases i <;> dsimp
  · exact hd.neg.div (hcoord 1).continuousOn (fun q hq ↦ (show 0 < q.2 1 from hq.1).ne')
  · exact (continuousOn_const.add (hy.mul hd)).neg.div
      (hcoord 1).continuousOn (fun q hq ↦ (show 0 < q.2 1 from hq.1).ne')
  · exact hs.div_const _

end Asymptotics.Singular.SkewNormal
end
