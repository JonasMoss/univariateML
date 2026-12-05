module

public import Asymptotics.Families.NIGBesselLocal
public import Asymptotics.Families.NIGFaceSeparation
public import Asymptotics.Families.LocalDensity
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.Analysis.Calculus.Gradient.Basic
import Mathlib.Analysis.Calculus.FDeriv.CompCLM
import Mathlib.Analysis.InnerProductSpace.Dual
import UnivariateML.Family.NIG3Uniqueness

set_option linter.style.header false

@[expose] public section

open Set Filter Topology Real MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal Matrix InnerProductSpace
open UnivariateML.NIG2Escape UnivariateML.NIGExponent UnivariateML.NIGCollapse UnivariateML.NIGBessel

namespace Asymptotics.NIGDistinctEscape

abbrev V := EuclideanSpace ℝ (Fin 4)
local notation "pr" => PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 4 ↦ ℝ)

def coords (p : V) : Param := (p 0,p 1,p 2,p 3)
def report (p : Param) : V := WithLp.toLp 2 ![p.1,p.2.1,p.2.2.1,p.2.2.2]

theorem coords_report (p : Param) : coords (report p)=p := by rcases p with ⟨a,b,d,m⟩; rfl
theorem report_coords (p : V) : report (coords p)=p := by
  ext i; fin_cases i <;> rfl

def regularDomain : Set V := coords ⁻¹' feasible

theorem regularDomain_open : IsOpen regularDomain :=
  (isOpen_lt continuous_const (pr 2).continuous).inter
    (isOpen_lt (pr 1).continuous.abs (pr 0).continuous)

noncomputable def Y (x : ℝ) (p : V) := x-p 3
noncomputable def Q (x : ℝ) (p : V) := q (p 2) (Y x p)
noncomputable def G (p : V) := √((p 0)^2-(p 1)^2)

theorem alpha_pos {p : V} (hp : p∈regularDomain) : 0<p 0 :=
  (abs_nonneg (p 1)).trans_lt hp.2
theorem delta_pos {p : V} (hp : p∈regularDomain) : 0<p 2 := hp.1
theorem Q_pos {p : V} (hp : p∈regularDomain) (x : ℝ) : 0<Q x p := by
  unfold Q q
  have hd := delta_pos hp
  positivity
theorem G_pos {p : V} (hp : p∈regularDomain) : 0<G p := by
  unfold G
  apply sqrt_pos.mpr
  have h := pow_lt_pow_left₀ (show |p 1|<p 0 from hp.2) (abs_nonneg _) (by decide : 2≠0)
  rw [sq_abs] at h
  linarith

noncomputable def reportedLog (x : ℝ) (p : V) := nigLog x (coords p)

noncomputable def coreSlope (x : ℝ) (p : V) :=
  p 0*(besselRatio (p 0*Q x p)-1)-2/Q x p

noncomputable def reportedScore (x : ℝ) (p : V) : V :=
  WithLp.toLp 2 ![
    Q x p*(besselRatio (p 0*Q x p)-1)+p 2*p 0/G p,
    Y x p-p 2*p 1/G p,
    1/p 2+p 2/Q x p*coreSlope x p+G p,
    -(Y x p/Q x p)*coreSlope x p-p 1]

theorem reportedLog_formula {p : V} (hp : p∈regularDomain) (x : ℝ) :
    reportedLog x p=log (p 2)-log π-2*log (Q x p)+log (scaled (p 0*Q x p))-
      p 0*Q x p+p 1*Y x p+p 2*G p := by
  have hQ := Q_pos hp x
  have hd := delta_pos hp
  have ha := alpha_pos hp
  have hs := zero_lt_one.trans_le (scaled_small_bounds (mul_pos ha hQ).le).1
  change log (density (p 0) (p 1) (p 2) (Y x p))=_
  unfold density prefactor exponent
  change log (p 2*scaled (p 0*Q x p)/(π*(Q x p)^2)*exp (-(p 0*Q x p-p 1*Y x p-p 2*G p)))=_
  rw [log_mul (by positivity) (exp_pos _).ne',log_exp,
    log_div (by positivity : p 2*scaled (p 0*Q x p)≠0) (by positivity : π*(Q x p)^2≠0),
    log_mul hd.ne' hs.ne',log_mul pi_ne_zero (pow_ne_zero _ hQ.ne'),log_pow]
  ring

theorem reportedLog_deriv {p : V} (hp : p∈regularDomain) (x : ℝ) :
    HasFDerivAt (reportedLog x) (innerSL ℝ (reportedScore x p)) p := by
  have ha := alpha_pos hp
  have hd := delta_pos hp
  have hQ := Q_pos hp x
  have hG := G_pos hp
  have h0 := (pr 0).hasFDerivAt (x:=p)
  have h1 := (pr 1).hasFDerivAt (x:=p)
  have h2 := (pr 2).hasFDerivAt (x:=p)
  have h3 := (pr 3).hasFDerivAt (x:=p)
  have hY := h3.const_sub x
  have hQ' := ((h2.pow 2).add (hY.pow 2)).sqrt (show (p 2)^2+(x-p 3)^2≠0 by positivity)
  have hG' := ((h0.pow 2).sub (h1.pow 2)).sqrt
    (show (p 0)^2-(p 1)^2≠0 from by
      have hh := pow_lt_pow_left₀ (show |p 1|<p 0 from hp.2) (abs_nonneg _) (by decide : 2≠0)
      rw [sq_abs] at hh; linarith)
  have hZ := h0.mul hQ'
  have hB := (log_scaled_deriv (mul_pos ha hQ)).comp_hasFDerivAt p hZ
  have H := (((((((h2.log hd.ne').sub_const (log π)).sub ((hQ'.log hQ.ne').const_mul 2)).add hB).sub hZ).add (h1.mul hY)).add (h2.mul hG'))
  have he : reportedLog x =ᶠ[𝓝 p] fun p ↦ log (p 2)-log π-2*log (Q x p)+log (scaled (p 0*Q x p))-
      p 0*Q x p+p 1*Y x p+p 2*G p := by
    filter_upwards [regularDomain_open.mem_nhds hp] with w hw
    exact reportedLog_formula hw x
  refine (H.congr_of_eventuallyEq he).congr_fderiv ?_
  ext v
  simp [reportedScore,coreSlope,PiLp.inner_apply,Fin.sum_univ_four, Q,Y,G,q]
  field_simp [hd.ne',show √((p 2)^2+(x-p 3)^2)≠0 from hQ.ne',
    show √((p 0)^2-(p 1)^2)≠0 from hG.ne']
  ring

theorem coreSlope_neg {p : V} (hp : p∈regularDomain) (x : ℝ) :
    coreSlope x p < 0 := by
  have ha := alpha_pos hp
  have hQ := Q_pos hp x
  have h := (besselRatio_bounds (mul_pos ha hQ)).2
  have hh : p 0*besselRatio (p 0*Q x p)≤1/(2*Q x p) := by
    calc _ ≤ p 0*(1/(2*(p 0*Q x p))) := mul_le_mul_of_nonneg_left h ha.le
      _ = _ := by field_simp [ha.ne',hQ.ne']
  unfold coreSlope
  have he : 0<1/(2*Q x p) := by positivity
  have he' : 2/Q x p=4*(1/(2*Q x p)) := by ring
  linarith

theorem Q_tendsto_atTop {p : V} (hp : p∈regularDomain) :
    Tendsto (fun t : ℝ ↦ Q (p 3+t) p) atTop atTop := by
  apply tendsto_atTop_mono' _ (f₁:=fun t : ℝ ↦ t)
    (eventually_gt_atTop (0:ℝ) |>.mono fun t ht ↦ ?_) tendsto_id
  have h := Q_pos hp (p 3+t)
  apply (sq_le_sq₀ ht.le h.le).mp
  unfold Q q Y
  rw [show p 3+t-p 3=t by ring,sq_sqrt (by positivity)]
  nlinarith [sq_nonneg (p 2)]

theorem coreSlope_limit {p : V} (hp : p∈regularDomain) :
    Tendsto (fun t : ℝ ↦ coreSlope (p 3+t) p) atTop (𝓝 (-p 0)) := by
  have ha := alpha_pos hp
  have hQ := Q_tendsto_atTop hp
  have hZ := hQ.const_mul_atTop ha
  have hr : Tendsto besselRatio atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      (show Tendsto (fun t : ℝ ↦ 1/(2*t)) atTop (𝓝 0) from by
        simpa [div_eq_mul_inv,mul_inv_rev,mul_comm] using tendsto_inv_atTop_zero.const_mul (2:ℝ)⁻¹)
    · filter_upwards [eventually_gt_atTop (0:ℝ)] with t ht
      exact (besselRatio_bounds ht).1.le
    · filter_upwards [eventually_gt_atTop (0:ℝ)] with t ht
      exact (besselRatio_bounds ht).2
  have hh := (((hr.comp hZ).sub_const 1).const_mul (p 0)).sub
    ((tendsto_inv_atTop_zero.comp hQ).const_mul 2)
  simpa [coreSlope,div_eq_mul_inv,Function.comp_def] using hh

theorem reportedScore_independent {p : V} (hp : p∈regularDomain) (v : V)
    (h : ∃ c : ℝ, ∀ x, ⟪reportedScore x p,v⟫_ℝ=c) : v=0 := by
  obtain ⟨c,hc⟩ := h
  have hd := delta_pos hp
  have ha := alpha_pos hp
  have hG := G_pos hp
  have hQ := Q_pos hp
  have hlimQ := Q_tendsto_atTop hp
  have hlimK := coreSlope_limit hp
  have hsym (t : ℝ) : Q (p 3-t) p=Q (p 3+t) p := by
    unfold Q q Y
    congr 2
    ring
  have hsymK (t : ℝ) : coreSlope (p 3-t) p=coreSlope (p 3+t) p := by
    simp only [coreSlope,hsym]
  have hodd (t : ℝ) (ht : t≠0) : v 1=coreSlope (p 3+t) p/Q (p 3+t) p*v 3 := by
    have h1 := hc (p 3+t)
    have h2 := hc (p 3-t)
    simp only [PiLp.inner_apply,Fin.sum_univ_four,Real.inner_apply] at h1 h2
    change (Q (p 3+t) p*(besselRatio (p 0*Q (p 3+t) p)-1)+p 2*p 0/G p)*v 0+
      (Y (p 3+t) p-p 2*p 1/G p)*v 1+
      (1/p 2+p 2/Q (p 3+t) p*coreSlope (p 3+t) p+G p)*v 2+
      (-(Y (p 3+t) p/Q (p 3+t) p)*coreSlope (p 3+t) p-p 1)*v 3=c at h1
    change (Q (p 3-t) p*(besselRatio (p 0*Q (p 3-t) p)-1)+p 2*p 0/G p)*v 0+
      (Y (p 3-t) p-p 2*p 1/G p)*v 1+
      (1/p 2+p 2/Q (p 3-t) p*coreSlope (p 3-t) p+G p)*v 2+
      (-(Y (p 3-t) p/Q (p 3-t) p)*coreSlope (p 3-t) p-p 1)*v 3=c at h2
    rw [hsym,hsymK] at h2
    simp only [Y] at h1 h2
    have he : p 3+t-p 3=t := by ring
    have he' : p 3-t-p 3= -t := by ring
    rw [he] at h1
    rw [he'] at h2
    have hh : 2*t*(v 1-coreSlope (p 3+t) p/Q (p 3+t) p*v 3)=0 := by
      linear_combination h1-h2
    exact sub_eq_zero.mp ((mul_eq_zero.mp hh).resolve_left (mul_ne_zero (by norm_num) ht))
  have hlimodd := (hlimK.mul (tendsto_inv_atTop_zero.comp hlimQ)).mul_const (v 3)
  simp only [mul_zero,zero_mul] at hlimodd
  have hodd' : Tendsto (fun _ : ℝ ↦ v 1) atTop (𝓝 0) := by
    apply hlimodd.congr'
    filter_upwards [eventually_gt_atTop (0:ℝ)] with t ht
    exact (hodd t ht.ne').symm
  have hv1 : v 1=0 := tendsto_nhds_unique tendsto_const_nhds hodd'
  have hv3 : v 3=0 := by
    have hh := hodd 1 one_ne_zero
    rw [hv1] at hh
    exact (mul_eq_zero.mp hh.symm).resolve_left (div_ne_zero (coreSlope_neg hp _).ne (hQ _).ne')
  have heven (t : ℝ) :
      v 0*(Q (p 3+t) p*(besselRatio (p 0*Q (p 3+t) p)-1)+p 2*p 0/G p)+
        v 2*(1/p 2+p 2/Q (p 3+t) p*coreSlope (p 3+t) p+G p)=c := by
    simpa [reportedScore,PiLp.inner_apply,Fin.sum_univ_four,hv1,hv3] using hc (p 3+t)
  have hR : Tendsto (fun t : ℝ ↦ besselRatio (p 0*Q (p 3+t) p)) atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      (show Tendsto (fun t : ℝ ↦ 1/(2*(p 0*Q (p 3+t) p))) atTop (𝓝 0) from by
        simpa only [one_div,Function.comp_def] using tendsto_inv_atTop_zero.comp ((hlimQ.const_mul_atTop ha).const_mul_atTop (by norm_num : (0:ℝ)<2)))
    · exact Eventually.of_forall fun t ↦ (besselRatio_bounds (mul_pos ha (hQ _))).1.le
    · exact Eventually.of_forall fun t ↦ (besselRatio_bounds (mul_pos ha (hQ _))).2
  have hInv := tendsto_inv_atTop_zero.comp hlimQ
  have hD := (((hInv.const_mul (p 2)).mul hlimK).const_add (1/p 2)).add_const (G p)
  simp only [mul_zero,zero_mul,add_zero,zero_add] at hD
  have hA := ((hR.sub_const 1).add (hInv.const_mul (p 2*p 0/G p))).const_mul (v 0)
  have H := hA.add ((hD.mul hInv).const_mul (v 2))
  simp only [zero_sub,mul_zero,add_zero,zero_mul] at H
  have HC := hInv.const_mul c
  have hh : Tendsto (fun t : ℝ ↦ c*(Q (p 3+t) p)⁻¹) atTop (𝓝 (v 0* -1)) := by
    apply H.congr
    intro t
    change v 0*(besselRatio (p 0*Q (p 3+t) p)-1+p 2*p 0/G p*(Q (p 3+t) p)⁻¹)+
      v 2*((1/p 2+p 2*(Q (p 3+t) p)⁻¹*coreSlope (p 3+t) p+G p)*(Q (p 3+t) p)⁻¹)=_
    rw [← heven t]
    field_simp [(hQ _).ne',hd.ne',hG.ne']
  have hv0 : v 0=0 := by
    have he := tendsto_nhds_unique hh HC
    simp at he
    linarith
  have hc' : v 2*(1/p 2+G p)=c := by
    have H := hD.const_mul (v 2)
    have H' : Tendsto (fun _ : ℝ ↦ c) atTop (𝓝 (v 2*(1/p 2+G p))) := by
      apply H.congr
      intro t
      simpa only [hv0,zero_mul,zero_add,div_eq_mul_inv,Function.comp_def,add_comm (1/p 2)] using heven t
    exact tendsto_nhds_unique H' tendsto_const_nhds
  have hcenter := heven 0
  rw [hv0,zero_mul,zero_add] at hcenter
  have hh : v 2*(p 2/Q (p 3+0) p*coreSlope (p 3+0) p)=0 := by
    linear_combination hcenter-hc'
  have hv2 := (mul_eq_zero.mp hh).resolve_right
    (mul_ne_zero (div_ne_zero hd.ne' (hQ _).ne') (coreSlope_neg hp _).ne)
  ext i
  fin_cases i <;> assumption

abbrev W := V × ℝ
local notation "inl" => ContinuousLinearMap.inl ℝ V ℝ

def jointDomain : Set W := Prod.fst ⁻¹' regularDomain
theorem jointDomain_open : IsOpen jointDomain := regularDomain_open.preimage continuous_fst

noncomputable def jointLog (w : W) := reportedLog w.2 w.1

theorem jointLog_smooth : ContDiffOn ℝ 2 jointLog jointDomain := by
  have h : AnalyticOnNhd ℝ jointLog jointDomain := by
    intro w hw
    let F : W → (Fin 4→ℝ)×ℝ := fun w ↦ (w.1.ofLp,w.2)
    have hF1 : AnalyticAt ℝ (fun w : W ↦ w.1.ofLp) w :=
      ((PiLp.continuousLinearEquiv 2 ℝ (fun _ : Fin 4↦ℝ)).toContinuousLinearMap.comp
        (ContinuousLinearMap.fst ℝ V ℝ)).analyticAt _
    have hF : AnalyticAt ℝ F w := hF1.prod analyticAt_snd
    exact (UnivariateML.NIG3Uniqueness.logKernel_analytic (F w) hw).comp hF
  exact h.contDiffOn jointDomain_open.uniqueDiffOn

noncomputable def jointGradient (w : W) : V :=
  (InnerProductSpace.toDual ℝ V).symm ((fderiv ℝ jointLog w).comp inl)

noncomputable def jointHessian (w : W) : V →L[ℝ] V :=
  (fderiv ℝ jointGradient w).comp inl

theorem jointGradient_smooth : ContDiffOn ℝ 1 jointGradient jointDomain := by
  have hd : ContDiffOn ℝ 1 (fderiv ℝ jointLog) jointDomain :=
    jointLog_smooth.fderiv_of_isOpen jointDomain_open (by norm_num)
  exact (InnerProductSpace.toDual ℝ V).symm.toContinuousLinearEquiv.contDiff.comp_contDiffOn
    (hd.clm_comp contDiffOn_const)

theorem jointHessian_continuous : ContinuousOn jointHessian jointDomain :=
  (jointGradient_smooth.continuousOn_fderiv_of_isOpen jointDomain_open (by norm_num)).clm_comp continuousOn_const

theorem jointGradient_eq {p : V} (hp : p∈regularDomain) (x : ℝ) :
    jointGradient (p,x)=reportedScore x p := by
  have hmem : (p,x)∈jointDomain := hp
  have hf : HasFDerivAt (fun q : V ↦ (q,x)) inl p :=
    (hasFDerivAt_id p).prodMk (hasFDerivAt_const x p)
  have h := ((jointLog_smooth.differentiableOn (by norm_num) _ hmem).differentiableAt
    (jointDomain_open.mem_nhds hmem)).hasFDerivAt.comp p hf
  have he := h.unique (reportedLog_deriv hp x)
  apply (InnerProductSpace.toDual ℝ V).injective
  change (InnerProductSpace.toDual ℝ V) ((InnerProductSpace.toDual ℝ V).symm
    ((fderiv ℝ jointLog (p,x)).comp inl))=_
  rw [LinearIsometryEquiv.apply_symm_apply]
  exact he

theorem reportedScore_deriv {p : V} (hp : p∈regularDomain) (x : ℝ) :
    HasFDerivAt (reportedScore x) (jointHessian (p,x)) p := by
  have hmem : (p,x)∈jointDomain := hp
  have hf : HasFDerivAt (fun q : V ↦ (q,x)) inl p :=
    (hasFDerivAt_id p).prodMk (hasFDerivAt_const x p)
  have h := ((jointGradient_smooth.differentiableOn (by norm_num) _ hmem).differentiableAt
    (jointDomain_open.mem_nhds hmem)).hasFDerivAt.comp p hf
  apply h.congr_of_eventuallyEq
  filter_upwards [regularDomain_open.mem_nhds hp] with q hq
  exact (jointGradient_eq hq x).symm

private theorem pr_norm (i : Fin 4) : ‖pr i‖ ≤ 1 := by
  apply ContinuousLinearMap.opNorm_le_bound _ (by norm_num)
  intro v
  simpa using PiLp.norm_apply_le v i

/-- A bound on both a scalar function and its first derivative at a point. -/
private def Jet (p : V) (f : V → ℝ) (M : ℝ) : Prop :=
  ∃ d : V →L[ℝ] ℝ, HasFDerivAt f d p ∧ ‖f p‖ ≤ M ∧ ‖d‖ ≤ M

private theorem Jet.nonneg {p : V} {f : V → ℝ} {M : ℝ} (h : Jet p f M) :
    0 ≤ M := by obtain ⟨d,hd,hf,hn⟩ := h; exact (norm_nonneg _).trans hf

private theorem Jet.mono {p : V} {f : V → ℝ} {M N : ℝ}
    (h : Jet p f M) (hm : M ≤ N) : Jet p f N := by
  obtain ⟨d,hd,hf,hn⟩ := h
  exact ⟨d,hd,hf.trans hm,hn.trans hm⟩

private theorem Jet.const (p : V) (c : ℝ) : Jet p (fun _ ↦ c) ‖c‖ :=
  ⟨0,hasFDerivAt_const c p,le_rfl,by simp⟩

private theorem Jet.coord (p : V) (i : Fin 4) {A : ℝ} (hA : 1 ≤ A)
    (h : |p i| ≤ A) : Jet p (fun q ↦ q i) A :=
  ⟨pr i,(pr i).hasFDerivAt,h,(pr_norm i).trans hA⟩

private theorem Jet.add {p : V} {f g : V → ℝ} {A B : ℝ}
    (hf : Jet p f A) (hg : Jet p g B) : Jet p (fun q ↦ f q+g q) (A+B) := by
  obtain ⟨d,hd,hf,hn⟩ := hf
  obtain ⟨e,he,hg,he'⟩ := hg
  exact ⟨d+e,hd.add he,(norm_add_le _ _).trans (add_le_add hf hg),
    (norm_add_le _ _).trans (add_le_add hn he')⟩

private theorem Jet.neg {p : V} {f : V → ℝ} {A : ℝ}
    (hf : Jet p f A) : Jet p (fun q ↦ -f q) A := by
  obtain ⟨d,hd,hf,hn⟩ := hf
  exact ⟨-d,hd.neg,by simpa using hf,by simpa using hn⟩

private theorem Jet.sub {p : V} {f g : V → ℝ} {A B : ℝ}
    (hf : Jet p f A) (hg : Jet p g B) : Jet p (fun q ↦ f q-g q) (A+B) := by
  simpa only [sub_eq_add_neg] using hf.add hg.neg

private theorem Jet.mul {p : V} {f g : V → ℝ} {A B : ℝ}
    (hf : Jet p f A) (hg : Jet p g B) : Jet p (fun q ↦ f q*g q) (2*A*B) := by
  have hA := hf.nonneg
  have hB := hg.nonneg
  obtain ⟨d,hd,hf,hn⟩ := hf
  obtain ⟨e,he,hg,he'⟩ := hg
  refine ⟨f p • e + g p • d, hd.mul he, ?_, ?_⟩
  · rw [norm_mul]
    have h := mul_le_mul hf hg (norm_nonneg _) hA
    nlinarith [mul_nonneg hA hB]
  · refine (norm_add_le _ _).trans ?_
    rw [norm_smul,norm_smul]
    have h₁ := mul_le_mul hf he' (norm_nonneg _) hA
    have h₂ := mul_le_mul hg hn (norm_nonneg _) hB
    linarith

private theorem Jet.comp {p : V} {f : V → ℝ} {g : ℝ → ℝ}
    {A B : ℝ} (hf : Jet p f A) (hg : HasDerivAt g (deriv g (f p)) (f p))
    (hval : ‖g (f p)‖ ≤ B) (hder : ‖deriv g (f p)‖ ≤ B) (hA : 1 ≤ A) :
    Jet p (fun q ↦ g (f q)) (A*B) := by
  obtain ⟨d,hd,hf,hn⟩ := hf
  have hB := (norm_nonneg _).trans hval
  refine ⟨deriv g (f p) • d, hg.comp_hasFDerivAt p hd, ?_, ?_⟩
  · exact hval.trans (by nlinarith)
  · rw [norm_smul,mul_comm A B]
    exact mul_le_mul hder hn (norm_nonneg _) hB


def profile (x : ℝ) := 1+|x|

private theorem profile_ge (x : ℝ) : 1≤profile x := by dsimp [profile]; linarith [abs_nonneg x]

private def JetGrowth (S : Set V) (f : ℝ→V→ℝ) : Prop :=
  ∃ C≥0,∃ n : ℕ,∀ x p, p∈S → Jet p (f x) (C*(profile x)^n)

namespace JetGrowth

variable {S : Set V} {f g : ℝ→V→ℝ}

private theorem const (c : ℝ) : JetGrowth S (fun _ _ ↦ c) :=
  ⟨‖c‖,norm_nonneg _,0,fun x p hp ↦ by simpa using Jet.const p c⟩

private theorem obs : JetGrowth S (fun x _ ↦ x) :=
  ⟨1,by norm_num,1,fun x p hp ↦ (Jet.const p x).mono (by simp [profile,Real.norm_eq_abs])⟩

private theorem add (hf : JetGrowth S f) (hg : JetGrowth S g) : JetGrowth S (fun x p ↦ f x p+g x p) := by
  obtain ⟨C,hC,n,hn⟩ := hf
  obtain ⟨D,hD,m,hm⟩ := hg
  refine ⟨C+D,add_nonneg hC hD,n+m,fun x p hp ↦ ((hn x p hp).add (hm x p hp)).mono ?_⟩
  rw [add_mul]
  exact add_le_add (mul_le_mul_of_nonneg_left (pow_le_pow_right₀ (profile_ge x) (Nat.le_add_right _ _)) hC)
    (mul_le_mul_of_nonneg_left (pow_le_pow_right₀ (profile_ge x) (Nat.le_add_left _ _)) hD)

private theorem neg (hf : JetGrowth S f) : JetGrowth S (fun x p ↦ -f x p) := by
  obtain ⟨C,hC,n,hn⟩ := hf
  exact ⟨C,hC,n,fun x p hp ↦ (hn x p hp).neg⟩

private theorem sub (hf : JetGrowth S f) (hg : JetGrowth S g) : JetGrowth S (fun x p ↦ f x p-g x p) := by
  simpa only [sub_eq_add_neg] using hf.add hg.neg

private theorem mul (hf : JetGrowth S f) (hg : JetGrowth S g) : JetGrowth S (fun x p ↦ f x p*g x p) := by
  obtain ⟨C,hC,n,hn⟩ := hf
  obtain ⟨D,hD,m,hm⟩ := hg
  refine ⟨2*C*D,by positivity,n+m,fun x p hp ↦ ((hn x p hp).mul (hm x p hp)).mono ?_⟩
  rw [pow_add]
  ring_nf
  exact le_rfl

private theorem coeff {f : V→ℝ} (hS : IsCompact S) (hf : ContDiffOn ℝ 1 f regularDomain)
    (hSD : S⊆regularDomain) : JetGrowth S (fun _ p ↦ f p) := by
  obtain ⟨C,hC⟩ := hS.bddAbove_image (hf.continuousOn.mono hSD).norm
  obtain ⟨D,hD⟩ := hS.bddAbove_image ((hf.continuousOn_fderiv_of_isOpen regularDomain_open (by norm_num)).mono hSD).norm
  refine ⟨max 0 (max C D),le_max_left _ _,0,fun x p hp ↦ ?_⟩
  simp only [pow_zero,mul_one]
  exact ⟨fderiv ℝ f p,((hf.differentiableOn (by norm_num) p (hSD hp)).differentiableAt
    (regularDomain_open.mem_nhds (hSD hp))).hasFDerivAt,
    (hC (mem_image_of_mem _ hp)).trans ((le_max_left _ _).trans (le_max_right _ _)),
    (hD (mem_image_of_mem _ hp)).trans ((le_max_right _ _).trans (le_max_right _ _))⟩

private theorem bounded_comp (hf : JetGrowth S f) {g : ℝ→ℝ} {B : ℝ}
    (hB : 0≤B)
    (hg : ∀ x p, p∈S → HasDerivAt g (deriv g (f x p)) (f x p))
    (hv : ∀ x p, p∈S → ‖g (f x p)‖≤B)
    (hd : ∀ x p, p∈S → ‖deriv g (f x p)‖≤B) :
    JetGrowth S (fun x p ↦ g (f x p)) := by
  obtain ⟨C,hC,n,hn⟩ := hf
  refine ⟨(C+1)*B,by positivity,n,fun x p hp ↦ ?_⟩
  have hpow : 1≤(profile x)^n := one_le_pow₀ (profile_ge x)
  have hA : 1≤(C+1)*(profile x)^n :=
    one_le_mul_of_one_le_of_one_le (by linarith) hpow
  have hf' : Jet p (f x) ((C+1)*(profile x)^n) := (hn x p hp).mono (mul_le_mul_of_nonneg_right (by linarith) (by positivity [le_trans zero_le_one (profile_ge x)]))
  exact ((hf'.comp (hg x p hp) (hv x p hp) (hd x p hp) hA)).mono (by ring_nf; exact le_rfl)

end JetGrowth

private theorem Q_derivative {p : V} (hp : p∈regularDomain) (x : ℝ) :
    HasFDerivAt (Q x) ((p 2/Q x p) • pr 2-(Y x p/Q x p) • pr 3) p := by
  have hd := delta_pos hp
  have hQ := Q_pos hp x
  have h2 := (pr 2).hasFDerivAt (x:=p)
  have hy := ((pr 3).hasFDerivAt (x:=p)).const_sub x
  have h := ((h2.pow 2).add (hy.pow 2)).sqrt (show (p 2)^2+(x-p 3)^2≠0 by positivity)
  apply h.congr_fderiv
  ext v
  simp [Q,q,Y]
  field_simp [show √((p 2)^2+(x-p 3)^2)≠0 from hQ.ne']; ring

theorem Q_bounds {p : V} (hp : p∈regularDomain) (x : ℝ) :
    p 2≤Q x p ∧ |Y x p|≤Q x p ∧ Q x p≤p 2+|Y x p| := by
  have hd := delta_pos hp
  have hQ := Q_pos hp x
  have hsq : (Q x p)^2=(p 2)^2+(Y x p)^2 := sq_sqrt (by positivity)
  refine ⟨?_,?_,?_⟩
  · exact (sq_le_sq₀ hd.le hQ.le).mp (by nlinarith [sq_nonneg (Y x p)])
  · exact (sq_le_sq₀ (abs_nonneg _) hQ.le).mp (by nlinarith [sq_abs (Y x p),sq_nonneg (p 2)])
  · exact (sq_le_sq₀ hQ.le (by positivity)).mp
      (by nlinarith [sq_abs (Y x p),mul_nonneg hd.le (abs_nonneg (Y x p))])

private theorem Q_growth {S : Set V} (hS : IsCompact S) (hSD : S⊆regularDomain) :
    JetGrowth S Q := by
  obtain ⟨C,hC⟩ := hS.bddAbove_image ((pr 2).continuous.add (pr 3).continuous.abs).continuousOn
  let A := max 2 (C+1)
  have hA : 2≤A := le_max_left _ _
  refine ⟨A,by linarith,1,fun x p hp ↦ ?_⟩
  have hd := delta_pos (hSD hp)
  have hb := Q_bounds (hSD hp) x
  have hQ := Q_pos (hSD hp) x
  have hcoeff : p 2+|p 3|≤C := hC (mem_image_of_mem _ hp)
  have hy : |Y x p|≤|x|+|p 3| := abs_sub _ _
  refine ⟨_,Q_derivative (hSD hp) x,?_,?_⟩
  · rw [Real.norm_of_nonneg hQ.le,pow_one]
    dsimp [profile]
    have hh : C+1≤A := le_max_right _ _
    nlinarith [mul_nonneg (show 0≤A-1 by linarith) (abs_nonneg x)]
  · calc
      _ ≤ ‖(p 2/Q x p) • pr 2‖+‖(Y x p/Q x p) • pr 3‖ := norm_sub_le _ _
      _ ≤ 2 := by
        rw [norm_smul,norm_smul,Real.norm_eq_abs,Real.norm_eq_abs,abs_div,abs_div,
          abs_of_pos hd,abs_of_pos hQ]
        have h1 := mul_le_mul ((div_le_one hQ).mpr hb.1) (pr_norm 2) (norm_nonneg _) zero_le_one
        have h2 := mul_le_mul ((div_le_one hQ).mpr hb.2.1) (pr_norm 3) (norm_nonneg _) zero_le_one
        linarith
      _ ≤ _ := by rw [pow_one]; exact hA.trans (le_mul_of_one_le_right (by linarith) (profile_ge x))

private theorem min_delta {S : Set V} (hS : IsCompact S) (hn : S.Nonempty)
    (hSD : S⊆regularDomain) : ∃ d>0,∀ p∈S,d≤p 2 := by
  obtain ⟨p,hp,hm⟩ := hS.exists_isMinOn hn (pr 2).continuous.continuousOn
  exact ⟨p 2,delta_pos (hSD hp),fun q hq ↦ hm hq⟩

private theorem invQ_growth {S : Set V} (hS : IsCompact S) (hn : S.Nonempty)
    (hSD : S⊆regularDomain) : JetGrowth S (fun x p ↦ (Q x p)⁻¹) := by
  obtain ⟨d,hd,hmin⟩ := min_delta hS hn hSD
  have hb (x : ℝ) (p : V) (hp : p∈S) : (Q x p)⁻¹≤d⁻¹ :=
    inv_anti₀ hd ((hmin p hp).trans (Q_bounds (hSD hp) x).1)
  apply (Q_growth hS hSD).bounded_comp (g:=fun t : ℝ ↦ t⁻¹)
    (B:=d⁻¹+(d⁻¹)^2) (by positivity)
  · intro x p hp
    exact (hasDerivAt_inv (Q_pos (hSD hp) x).ne').differentiableAt.hasDerivAt
  · intro x p hp
    rw [Real.norm_of_nonneg (inv_nonneg.mpr (Q_pos (hSD hp) x).le)]
    linarith [hb x p hp,sq_nonneg d⁻¹]
  · intro x p hp
    rw [(hasDerivAt_inv (Q_pos (hSD hp) x).ne').deriv,Real.norm_eq_abs,abs_neg,← inv_pow,
      abs_of_nonneg (sq_nonneg _)]
    have hh := pow_le_pow_left₀ (inv_nonneg.mpr (Q_pos (hSD hp) x).le) (hb x p hp) 2
    linarith [inv_nonneg.mpr hd.le]

private theorem alphaQ_growth {S : Set V} (hS : IsCompact S) (hSD : S⊆regularDomain) :
    JetGrowth S (fun x p ↦ p 0*Q x p) :=
  (JetGrowth.coeff hS (pr 0).contDiff.contDiffOn hSD).mul (Q_growth hS hSD)

private theorem ratio_growth {S : Set V} (hS : IsCompact S) (hn : S.Nonempty)
    (hSD : S⊆regularDomain) : JetGrowth S (fun x p ↦ besselRatio (p 0*Q x p)) := by
  obtain ⟨d,hd,hmin⟩ := min_delta hS hn hSD
  obtain ⟨a,ha,ham⟩ := hS.exists_isMinOn hn (pr 0).continuous.continuousOn
  have hap := alpha_pos (hSD ha)
  let B := 1/(2*(a 0*d))
  have hB : 0<B := by dsimp [B]; positivity
  have hz (x : ℝ) (p : V) (hp : p∈S) : 0<p 0*Q x p :=
    mul_pos (alpha_pos (hSD hp)) (Q_pos (hSD hp) x)
  have hb (x : ℝ) (p : V) (hp : p∈S) : 1/(2*(p 0*Q x p))≤B := by
    unfold B
    apply div_le_div_of_nonneg_left zero_le_one (by positivity)
    exact mul_le_mul_of_nonneg_left
      (mul_le_mul (ham hp) ((hmin p hp).trans (Q_bounds (hSD hp) x).1) hd.le
        (alpha_pos (hSD hp)).le) (by norm_num)
  apply (alphaQ_growth hS hSD).bounded_comp (g:=besselRatio) (B:=B+B^2) (by positivity)
  · exact fun x p hp ↦ (besselRatio_hasDerivAt (hz x p hp)).differentiableAt.hasDerivAt
  · intro x p hp
    rw [Real.norm_of_nonneg (besselRatio_bounds (hz x p hp)).1.le]
    linarith [(besselRatio_bounds (hz x p hp)).2.trans (hb x p hp),sq_nonneg B]
  · intro x p hp
    rw [(besselRatio_hasDerivAt (hz x p hp)).deriv,Real.norm_eq_abs]
    exact (besselRatioDerivative_bound (hz x p hp)).trans
      (add_le_add (hb x p hp) (pow_le_pow_left₀ (by exact div_nonneg zero_le_one (mul_nonneg (by norm_num) (hz x p hp).le)) (hb x p hp) 2))

private theorem G_smooth : ContDiffOn ℝ 1 G regularDomain := by
  unfold G
  have h : ContDiff ℝ 1 (fun p : V ↦ (p 0)^2-(p 1)^2) :=
    ((pr 0).contDiff.pow 2).sub ((pr 1).contDiff.pow 2)
  exact h.contDiffOn.sqrt fun p hp ↦ by
    have hh := pow_lt_pow_left₀ (show |p 1|<p 0 from hp.2) (abs_nonneg _) (by decide : 2≠0)
    rw [sq_abs] at hh
    linarith

private theorem score_coordinate_growth {S : Set V} (hS : IsCompact S) (hn : S.Nonempty)
    (hSD : S⊆regularDomain) (i : Fin 4) :
    JetGrowth S (fun x p ↦ reportedScore x p i) := by
  have hcoord (i : Fin 4) : JetGrowth S (fun _ p ↦ p i) :=
    JetGrowth.coeff hS (pr i).contDiff.contDiffOn hSD
  have hG := JetGrowth.coeff hS G_smooth hSD
  have hGi := JetGrowth.coeff hS (G_smooth.inv (fun p hp ↦ (G_pos hp).ne')) hSD
  have hδi : JetGrowth S (fun _ p ↦ (p 2)⁻¹) := JetGrowth.coeff hS ((pr 2).contDiff.contDiffOn.inv (fun p hp ↦ (delta_pos hp).ne')) hSD
  have hY : JetGrowth S Y := JetGrowth.obs.sub (hcoord 3)
  have hQ := Q_growth hS hSD
  have hQi := invQ_growth hS hn hSD
  have hR := (ratio_growth hS hn hSD).sub (JetGrowth.const 1)
  have hK : JetGrowth S coreSlope := by
    change JetGrowth S (fun x p ↦ p 0*(besselRatio (p 0*Q x p)-1)-2/Q x p)
    simpa only [coreSlope,div_eq_mul_inv] using ((hcoord 0).mul hR).sub ((JetGrowth.const 2).mul hQi)
  fin_cases i
  · change JetGrowth S (fun x p ↦ Q x p*(besselRatio (p 0*Q x p)-1)+p 2*p 0/G p)
    simpa only [div_eq_mul_inv,Pi.inv_apply] using (hQ.mul hR).add (((hcoord 2).mul (hcoord 0)).mul hGi)
  · change JetGrowth S (fun x p ↦ Y x p-p 2*p 1/G p)
    simpa only [div_eq_mul_inv,Pi.inv_apply] using hY.sub (((hcoord 2).mul (hcoord 1)).mul hGi)
  · change JetGrowth S (fun x p ↦ 1/p 2+p 2/Q x p*coreSlope x p+G p)
    simpa only [div_eq_mul_inv,one_mul,Pi.inv_apply] using (hδi.add (((hcoord 2).mul hQi).mul hK)).add hG
  · change JetGrowth S (fun x p ↦ -(Y x p/Q x p)*coreSlope x p-p 1)
    simpa only [div_eq_mul_inv] using (((hY.mul hQi).neg).mul hK).sub (hcoord 1)

private theorem norm_vector_bound (v : V) {B : ℝ} (hB : 0≤B)
    (h : ∀ i,‖v i‖≤B) : ‖v‖≤4*B := by
  apply (sq_le_sq₀ (norm_nonneg _) (by positivity)).mp
  rw [EuclideanSpace.norm_sq_eq,Fin.sum_univ_four]
  nlinarith only [pow_le_pow_left₀ (norm_nonneg _) (h 0) 2,pow_le_pow_left₀ (norm_nonneg _) (h 1) 2,
    pow_le_pow_left₀ (norm_nonneg _) (h 2) 2,pow_le_pow_left₀ (norm_nonneg _) (h 3) 2,sq_nonneg B]

theorem score_hessian_growth {S : Set V} (hS : IsCompact S) (hn : S.Nonempty)
    (hSD : S⊆regularDomain) :
    ∃ C>0, ∃ n : ℕ,∀ x p, p∈S →
      ‖reportedScore x p‖≤C*(profile x)^n ∧ ‖jointHessian (p,x)‖≤C*(profile x)^n := by
  classical
  have hg (i : Fin 4) := score_coordinate_growth hS hn hSD i
  choose C hC N hN using hg
  let K := 1+∑ i,C i
  let M := ∑ i,N i
  have hK : 0<K := by dsimp [K]; exact add_pos_of_pos_of_nonneg one_pos (Finset.sum_nonneg fun i _ ↦ hC i)
  refine ⟨4*K,by positivity,M,fun x p hp ↦ ?_⟩
  let B := K*(profile x)^M
  have hB : 0≤B := by dsimp [B]; positivity [le_trans zero_le_one (profile_ge x)]
  have hb (i : Fin 4) : Jet p (fun p ↦ reportedScore x p i) B := by
    have hci : C i≤K := by
      have hb := Finset.single_le_sum (fun i (_ : i∈Finset.univ) ↦ hC i) (Finset.mem_univ i)
      dsimp [K]; linarith
    have hni : N i≤M := Finset.single_le_sum (fun i (_ : i∈Finset.univ) ↦ Nat.zero_le (N i)) (Finset.mem_univ i)
    exact (hN i x p hp).mono (mul_le_mul hci (pow_le_pow_right₀ (profile_ge x) hni)
      (by positivity [le_trans zero_le_one (profile_ge x)]) hK.le)
  have hb' (i : Fin 4) : ‖reportedScore x p i‖≤B ∧ ‖(pr i).comp (jointHessian (p,x))‖≤B := by
    obtain ⟨d,hd,hv,hn⟩ := hb i
    have he := hd.unique ((pr i).hasFDerivAt.comp p (reportedScore_deriv (hSD hp) x))
    exact ⟨hv,he ▸ hn⟩
  have he : 4*K*(profile x)^M=4*B := by dsimp [B]; ring
  rw [he]
  refine ⟨norm_vector_bound _ hB (fun i ↦ (hb' i).1),?_⟩
  apply ContinuousLinearMap.opNorm_le_bound _ (by positivity)
  intro v
  have hrow (i : Fin 4) : ‖jointHessian (p,x) v i‖≤B*‖v‖ :=
    (((pr i).comp (jointHessian (p,x))).le_opNorm v).trans
      (mul_le_mul_of_nonneg_right (hb' i).2 (norm_nonneg _))
  exact (norm_vector_bound _ (by positivity) hrow).trans_eq (by ring)

end Asymptotics.NIGDistinctEscape
