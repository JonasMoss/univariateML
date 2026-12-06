module

public import Asymptotics.Families.SkewStudentLocal
import all UnivariateML.Family.StudentSkew
import Mathlib.Analysis.Calculus.MeanValue

set_option linter.style.header false

/-! # Skew Student score rank, from the two polynomial tails -/
@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped InnerProductSpace ContDiff

namespace Asymptotics.SkewStudentCDF

open UnivariateML.StudentSkew (studentCDF cdf_pos cdf_hasDerivAt)

local notation "inl" => ContinuousLinearMap.inl ℝ V (ℝ×ℝ)
local notation "pr" => PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 4 ↦ ℝ)

theorem tailFun_eq_extendedLog (p : V) (hp : p∈physicalDomain) (d u : ℝ) :
    tailFun p d u=extendedLog (p,(u,d)) := by
  unfold tailFun extendedLog denominator
  congr 2
  field_simp [hp.1.ne',hp.2.ne']
  <;> ring

theorem joint_mem_tail {p : V} (hp : p∈physicalDomain) {d u : ℝ} (hd : d^2=1) :
    (p,(u,d))∈extendedDomain := by
  refine ⟨hp,?_⟩
  by_cases hu : u=0
  · simp [denominator,hu,hd]
  · exact (mul_pos hp.2 (sq_pos_of_ne_zero (mul_ne_zero hp.1.ne' hu))).trans_le
      (le_add_of_nonneg_right (sq_nonneg _))

theorem tail_score_relation {p : V} (hp : p∈physicalDomain) {d : ℝ} (hd : d^2=1)
    {t : ℝ} (ht : 0<t) (v : V) :
    ⟪gradient (d*t) p,v⟫_ℝ+log t*v 3=⟪jointGrad (p,(t⁻¹,d)),v⟫_ℝ := by
  let w : ℝ×ℝ := (t⁻¹,d)
  have hm : (p,w)∈extendedDomain := joint_mem_tail hp hd
  have hf : HasFDerivAt (fun q : V ↦ (q,w)) inl p :=
    (hasFDerivAt_id p).prodMk (hasFDerivAt_const w p)
  have h := ((extendedLog_smooth.differentiableOn (by norm_num) _ hm).differentiableAt
    (extendedDomain_open.mem_nhds hm)).hasFDerivAt.comp p hf
  have h' := (log_deriv (d*t) hp).add (((pr 3).hasFDerivAt (x := p)).add_const 1 |>.mul_const (log t))
  have he : (fun q : V ↦ logDensity (d*t) q+(q 3+1)*log t)=ᶠ[𝓝 p]
      (fun q ↦ extendedLog (q,w)) := by
    filter_upwards [physicalDomain_open.mem_nhds hp] with q hq
    rw [tailFun_eq q hq d ht,tailFun_eq_extendedLog q hq]
  have hh := (h'.congr_of_eventuallyEq he.symm).unique h
  have hv := congrArg (fun f : V →L[ℝ] ℝ ↦ f v) hh
  change ⟪gradient (d*t) p,v⟫_ℝ+log t*v 3=fderiv ℝ extendedLog (p,w) (inl v) at hv
  rw [← jointGrad_inner] at hv
  exact hv

theorem tail_joint_limit {p : V} (hp : p∈physicalDomain) {d : ℝ} (hd : d^2=1) (v : V) :
    Tendsto (fun t : ℝ ↦ ⟪jointGrad (p,(t⁻¹,d)),v⟫_ℝ) atTop
      (𝓝 ⟪jointGrad (p,(0,d)),v⟫_ℝ) := by
  have hmem : (p,((0:ℝ),d))∈extendedDomain := joint_mem_tail hp hd
  have hc := (jointGrad_smooth.continuousOn _ hmem).continuousAt (extendedDomain_open.mem_nhds hmem)
  have h : Tendsto (fun t : ℝ ↦ (p,(t⁻¹,d))) atTop (𝓝 (p,((0:ℝ),d))) :=
    tendsto_const_nhds.prodMk_nhds (tendsto_inv_atTop_zero.prodMk_nhds tendsto_const_nhds)
  exact (hc.tendsto.comp h).inner tendsto_const_nhds

theorem tail_score_df_zero {p v : V} (hp : p∈physicalDomain) {k : ℝ}
    (h : ∀ x, ⟪gradient x p,v⟫_ℝ=k) : v 3=0 := by
  have hlim := (tail_joint_limit hp (d := 1) (by norm_num) v).div_atTop tendsto_log_atTop
  have h' := (tendsto_const_nhds (x := k)).div_atTop tendsto_log_atTop
  have h'' := h'.add_const (v 3)
  rw [zero_add] at h''
  have hh : Tendsto (fun t : ℝ ↦ ⟪jointGrad (p,(t⁻¹,1)),v⟫_ℝ/log t) atTop (𝓝 (v 3)) := by
    refine h''.congr' ?_
    filter_upwards [eventually_gt_atTop (1:ℝ)] with t ht
    rw [← tail_score_relation hp (by norm_num) (by linarith : 0<t) v,h]
    field_simp [(log_pos ht).ne']
  exact tendsto_nhds_unique hh hlim

/-- Derivative in the slant argument of the log Student CDF. -/
noncomputable def mills (v z : ℝ) := UnivariateML.TDist.density 0 v 1 z/studentCDF v z

theorem mills_pos {v : ℝ} (hv : 0<v) (z : ℝ) : 0<mills v z :=
  div_pos (exp_pos _) (cdf_pos hv _)

theorem logCDF_deriv {v : ℝ} (hv : 0<v) (z : ℝ) :
    HasDerivAt (fun y ↦ log (studentCDF v y)) (mills v z) z := by
  have h := (cdf_hasDerivAt hv z).log (cdf_pos hv z).ne'
  rw [density_mass hv,div_one] at h
  exact h

theorem tail_endpoint_score {p v : V} (hp : p∈physicalDomain) {d : ℝ} (hd : d^2=1)
    (hv : v 3=0) :
    ⟪jointGrad (p,(0,d)),v⟫_ℝ =
      p 3*v 1/p 1+v 2*d*sqrt (p 3+1)*mills (p 3+1) (p 2*d*sqrt (p 3+1)) := by
  let q (s : ℝ) := p+s•v
  let w : ℝ×ℝ := (0,d)
  have hq : HasDerivAt q v 0 := by
    convert (hasDerivAt_const (0:ℝ) p).add ((hasDerivAt_id (0:ℝ)).smul_const v) using 1
    · rfl
    · simp
  have hq0 : q 0=p := by simp [q]
  have hqm : ∀ᶠ s in 𝓝 0, q s∈physicalDomain := by
    apply hq.continuousAt
    simpa [hq0] using physicalDomain_open.mem_nhds hp
  have hcoord (i : Fin 4) : HasDerivAt (fun s ↦ q s i) (v i) 0 :=
    (pr i).hasFDerivAt.comp_hasDerivAt 0 hq
  have hmem : (p,w)∈extendedDomain := joint_mem_tail hp hd
  have hmap : HasFDerivAt (fun r : V ↦ (r,w)) inl p :=
    (hasFDerivAt_id p).prodMk (hasFDerivAt_const w p)
  have hF := ((extendedLog_smooth.differentiableOn (by norm_num) _ hmem).differentiableAt
    (extendedDomain_open.mem_nhds hmem)).hasFDerivAt.comp p hmap
  have h1 := hF.comp_hasDerivAt_of_eq (0:ℝ) hq hq0.symm
  have h2 := (hcoord 1).log (by rw [hq0]; exact hp.1.ne')
  have h3 := (hcoord 2).mul_const (d*sqrt (p 3+1))
  have h4 := (logCDF_deriv (by linarith [hp.2] : 0<p 3+1)
    (p 2*d*sqrt (p 3+1))).comp_of_eq (0:ℝ) h3 (by rw [hq0]; ring)
  let C := UnivariateML.TDist.logNormalizer (p 3)+(p 3+1)/2*log (p 3)+log 2
  have h5 := ((h2.const_mul (p 3)).const_add C).add h4
  have hEq : (fun s ↦ extendedLog (q s,w))=ᶠ[𝓝 0]
      (fun s ↦ C+p 3*log (q s 1)+log (studentCDF (p 3+1) (q s 2*(d*sqrt (p 3+1))))) := by
    filter_upwards [hqm] with s hs
    rw [← tailFun_eq_extendedLog _ hs,tailFun_zero hs hd]
    have hv' : q s 3=p 3 := by simp [q,hv]
    rw [hv']
    dsimp [C]
    rw [mul_assoc (q s 2) d]
    ring
  have h5' : HasDerivAt
      (fun s ↦ C+p 3*log (q s 1)+log (studentCDF (p 3+1) (q s 2*(d*sqrt (p 3+1)))))
      (p 3*v 1/p 1+v 2*d*sqrt (p 3+1)*mills (p 3+1) (p 2*d*sqrt (p 3+1))) 0 := by
    convert h5 using 1
    · funext s
      rfl
    · rw [hq0]
      ring
  have hEq' := h1.unique (h5'.congr_of_eventuallyEq hEq)
  change fderiv ℝ extendedLog (p,w) (inl v) = _ at hEq'
  rw [← jointGrad_inner] at hEq'
  exact hEq'

theorem tail_slant_scale_relation {p v : V} (hp : p∈physicalDomain) {k : ℝ}
    (h : ∀ x, ⟪gradient x p,v⟫_ℝ=k) (hv : v 3=0) :
    v 2=0 ∧ k=p 3*v 1/p 1 := by
  have ht (d : ℝ) (hd : d^2=1) : ⟪jointGrad (p,(0,d)),v⟫_ℝ=k := by
    have hlim := tail_joint_limit hp hd v
    have hconst : Tendsto (fun t : ℝ ↦ ⟪jointGrad (p,(t⁻¹,d)),v⟫_ℝ) atTop (𝓝 k) := by
      refine tendsto_const_nhds.congr' ?_
      filter_upwards [eventually_gt_atTop (0:ℝ)] with t ht
      rw [← tail_score_relation hp hd ht v,h,hv,mul_zero,add_zero]
    exact tendsto_nhds_unique hlim hconst
  have hplus := tail_endpoint_score hp (d := 1) (by norm_num) hv
  have hminus := tail_endpoint_score hp (d := -1) (by norm_num) hv
  rw [ht 1 (by norm_num)] at hplus
  rw [ht (-1) (by norm_num)] at hminus
  simp only [mul_one,mul_neg,neg_mul] at hplus hminus
  let u := p 2*sqrt (p 3+1)
  let a := sqrt (p 3+1)*mills (p 3+1) u
  let b := sqrt (p 3+1)*mills (p 3+1) (-u)
  have ha : 0<a := mul_pos (sqrt_pos.mpr (by linarith [hp.2])) (mills_pos (by linarith [hp.2]) _)
  have hb : 0<b := mul_pos (sqrt_pos.mpr (by linarith [hp.2])) (mills_pos (by linarith [hp.2]) _)
  have he : v 2*(a+b)=0 := by dsimp [a,b,u]; linarith only [hplus,hminus]
  have hv2 := (mul_eq_zero.mp he).resolve_right (add_pos ha hb).ne'
  exact ⟨hv2,by simpa [hv2] using hplus⟩

noncomputable def baseLog (v a z : ℝ) : ℝ :=
  log 2+UnivariateML.TDist.logNormalizer v-(v+1)/2*log (1+z^2/v)+
    log (studentCDF (v+1) (arg v a z))

theorem baseLog_differentiable {v : ℝ} (hv : 0<v) (a : ℝ) : Differentiable ℝ (baseLog v a) := by
  intro z
  have hD : DifferentiableAt ℝ (fun z : ℝ ↦ v+z^2) z := by fun_prop
  have hA : DifferentiableAt ℝ (arg v a) z := by
    unfold arg
    have hc : DifferentiableAt ℝ (fun _ : ℝ ↦ v+1) z := differentiableAt_const _
    have hR := hc.div hD (by positivity : v+z^2≠0)
    have hS : DifferentiableAt ℝ (fun z : ℝ ↦ sqrt ((v+1)/(v+z^2))) z :=
      hR.sqrt (by positivity : (v+1)/(v+z^2)≠0)
    exact (differentiableAt_id.const_mul a).mul hS
  have hL := (logCDF_deriv (by positivity : 0<v+1) (arg v a z)).differentiableAt.comp z hA
  have hB : DifferentiableAt ℝ (fun z : ℝ ↦ log (1+z^2/v)) z :=
    (by fun_prop : DifferentiableAt ℝ (fun z : ℝ ↦ 1+z^2/v) z).log (by positivity)
  have hc : DifferentiableAt ℝ (fun _ : ℝ ↦ log 2+UnivariateML.TDist.logNormalizer v) z := differentiableAt_const _
  exact (hc.sub (hB.const_mul ((v+1)/2))).add hL

theorem locscale_log_eq (x : ℝ) {p : V} (hp : p∈physicalDomain) :
    logDensity x p=-log (p 1)+baseLog (p 3) (p 2) ((x-p 0)/p 1) := by
  rw [direct_log_formula x hp]
  unfold baseLog
  rw [show ((x-p 0)/p 1)^2/p 3=(x-p 0)^2/(p 3*(p 1)^2) by ring]
  ring

theorem location_scale_projection {p v : V} (hp : p∈physicalDomain)
    (hva : v 2=0) (hvd : v 3=0) (y : ℝ) :
    ⟪gradient (p 0+p 1*y) p,v⟫_ℝ = -v 1/p 1-
      deriv (baseLog (p 3) (p 2)) y*((v 0+y*v 1)/p 1) := by
  let x := p 0+p 1*y
  let q (s : ℝ) := p+s•v
  have hq : HasDerivAt q v 0 := by
    convert (hasDerivAt_const (0:ℝ) p).add ((hasDerivAt_id (0:ℝ)).smul_const v) using 1
    · rfl
    · simp
  have hq0 : q 0=p := by simp [q]
  have hqm : ∀ᶠ s in 𝓝 0, q s∈physicalDomain := by
    apply hq.continuousAt
    simpa [hq0] using physicalDomain_open.mem_nhds hp
  have hcoord (i : Fin 4) : HasDerivAt (fun s ↦ q s i) (v i) 0 :=
    (pr i).hasFDerivAt.comp_hasDerivAt 0 hq
  have h1 := (log_deriv x hp).comp_hasDerivAt_of_eq (0:ℝ) hq hq0.symm
  have h2 := ((hcoord 1).log (by rw [hq0]; exact hp.1.ne')).neg
  have hy := ((hcoord 0).const_sub x).div (hcoord 1) (by rw [hq0]; exact hp.1.ne')
  have hy0 : (x-q 0 0)/q 0 1=y := by rw [hq0]; dsimp [x]; field_simp [hp.1.ne']; ring
  have h3 := ((baseLog_differentiable hp.2 (p 2) y).hasDerivAt).comp_of_eq (0:ℝ) hy hy0.symm
  have h4 := h2.add h3
  have he : (fun s ↦ logDensity x (q s))=ᶠ[𝓝 0]
      (fun s ↦ -log (q s 1)+baseLog (p 3) (p 2) ((x-q s 0)/q s 1)) := by
    filter_upwards [hqm] with s hs
    rw [locscale_log_eq x hs]
    have hqa : q s 2=p 2 := by simp [q,hva]
    have hqd : q s 3=p 3 := by simp [q,hvd]
    rw [hqa,hqd]
  have h4' : HasDerivAt
      (fun s ↦ -log (q s 1)+baseLog (p 3) (p 2) ((x-q s 0)/q s 1))
      (-v 1/p 1-deriv (baseLog (p 3) (p 2)) y*((v 0+y*v 1)/p 1)) 0 := by
    convert h4 using 1
    · funext s
      rfl
    · rw [hq0]
      dsimp [x]
      field_simp [hp.1.ne']
      ring
  exact h1.unique (h4'.congr_of_eventuallyEq he)

theorem baseLog_nonconstant {p : V} (hp : p∈physicalDomain) :
    ∃ y : ℝ, deriv (baseLog (p 3) (p 2)) y≠0 := by
  by_contra! h
  have hconst := is_const_of_deriv_eq_zero (baseLog_differentiable hp.2 (p 2)) h
  have he (x : ℝ) : logDensity x p=-log (p 1)+baseLog (p 3) (p 2) 0 := by
    rw [locscale_log_eq x hp,hconst ((x-p 0)/p 1) 0]
  have hlim := log_atTop_atBot hp
  obtain ⟨x,hx⟩ := eventually_atTop.mp (hlim.eventually_lt_atBot (-log (p 1)+baseLog (p 3) (p 2) 0))
  have hh := hx x le_rfl
  rw [he] at hh
  exact (lt_irrefl _) hh

theorem gradient_independent {p v : V} (hp : p∈physicalDomain)
    {k : ℝ} (h : ∀ x, ⟪gradient x p,v⟫_ℝ=k) : v=0 := by
  have hvd := tail_score_df_zero hp h
  obtain ⟨hva,hk⟩ := tail_slant_scale_relation hp h hvd
  have hEq (y : ℝ) : k=-v 1/p 1-
      deriv (baseLog (p 3) (p 2)) y*((v 0+y*v 1)/p 1) := by
    rw [← h (p 0+p 1*y)]
    exact location_scale_projection hp hva hvd y
  have hvs : v 1=0 := by
    by_contra hn
    have hh := hEq (-v 0/v 1)
    have he : v 0+(-v 0/v 1)*v 1=0 := by field_simp [hn] <;> ring
    rw [he,zero_div,mul_zero,sub_zero] at hh
    have hzero : (p 3+1)*v 1=0 := by
      rw [hk] at hh
      field_simp [hp.1.ne'] at hh
      exfalso
      linarith [hp.2]
    exact hn ((mul_eq_zero.mp hzero).resolve_left (by linarith [hp.2]))
  have hk0 : k=0 := by simp [hk,hvs]
  obtain ⟨y,hy⟩ := baseLog_nonconstant hp
  have hh := hEq y
  rw [hvs,hk0,mul_zero,neg_zero,zero_div,add_zero,zero_sub] at hh
  have hh' : deriv (baseLog (p 3) (p 2)) y*(v 0/p 1)=0 := by linarith
  have hvm : v 0=0 := (div_eq_zero_iff.mp ((mul_eq_zero.mp hh').resolve_left hy)).resolve_right hp.1.ne'
  ext i
  fin_cases i <;> assumption

end Asymptotics.SkewStudentCDF
