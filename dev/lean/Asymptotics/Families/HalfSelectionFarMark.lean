module
public import Asymptotics.Families.HalfSelectionGraph
import Mathlib.Analysis.Calculus.Monotone

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.HalfSelectionFarMark
open HalfSelectionGraph
open UnivariateML.SkewLSGaussian (Φ φ cdf_pos cdf_lt_one cdf_hasDerivAt cdf_strictMono cdf_atTop phi_pos phi_formula)

noncomputable def markScore (d a x : ℝ) : ℝ :=
  if a=0 then 0 else φ ((x-d)/a)/(a*Φ ((x-d)/a))

theorem score_pos {d a x : ℝ} (ha : 0<a) : 0<markScore d a x := by
  simp only [markScore,if_neg ha.ne']
  exact div_pos (phi_pos _) (mul_pos ha (cdf_pos _))

theorem factor_mono {d a : ℝ} (ha : 0≤a) : Monotone (factor d a) := by
  intro x y hxy
  by_cases hz : a=0
  · by_cases hd : d≤x
    · simp [factor,hz,hd,hd.trans hxy]
    · by_cases hy : d≤y <;> simp [factor,hz,hd,hy]
  · simp only [factor,if_neg hz]
    exact cdf_strictMono.monotone (div_le_div_of_nonneg_right (sub_le_sub_right hxy _) ha)

theorem derivative_far {d a x : ℝ} (ha : 0≤a) (hx : d<x) :
    HasDerivAt (factor d a) (factor d a x*markScore d a x) x := by
  by_cases hz : a=0
  · have he : factor d a=ᶠ[𝓝 x] (fun y : ℝ ↦ 1) := by
      filter_upwards [Ioi_mem_nhds hx] with y hy
      simp [factor,hz,hy.le]
    have h := (hasDerivAt_const x (1:ℝ)).congr_of_eventuallyEq he
    simpa [markScore,hz] using h
  · have hd := (cdf_hasDerivAt ((x-d)/a)).comp x (((hasDerivAt_id x).sub_const d).div_const a)
    have hpos := cdf_pos ((x-d)/a)
    convert hd using 1
    · funext y
      simp [factor,hz,Function.comp_def]
    · simp [factor,markScore,hz]
      field_simp [hz,hpos.ne'] <;> ring

noncomputable def envelope (R : ℝ) (base : ℝ×ℝ→ℝ) (x : ℝ) :=
  sSup ((fun p : ℝ×ℝ ↦ base p*factor p.1 p.2 x) '' box R)

theorem envelope_bound {R B : ℝ} (hR : 0≤R) {base : ℝ×ℝ→ℝ}
    (hbase : ∀ p∈box R,0≤base p ∧ base p≤B) (x : ℝ) :
    BddAbove ((fun p : ℝ×ℝ ↦ base p*factor p.1 p.2 x) '' box R) := by
  refine ⟨B,?_⟩
  rintro y ⟨p,hp,rfl⟩
  exact (mul_le_of_le_one_right (hbase p hp).1 (factor_bounds _ _ _).2).trans (hbase p hp).2

theorem envelope_mono {R B : ℝ} (hR : 0≤R) {base : ℝ×ℝ→ℝ}
    (hbase : ∀ p∈box R,0≤base p ∧ base p≤B) : Monotone (envelope R base) := by
  intro x y hxy
  unfold envelope
  have hmem : (0:ℝ×ℝ)∈box R := ⟨⟨le_rfl,hR⟩,⟨le_rfl,hR⟩⟩
  apply csSup_le (image_nonempty.mpr ⟨0,hmem⟩)
  rintro z ⟨p,hp,rfl⟩
  apply (mul_le_mul_of_nonneg_left (factor_mono hp.2.1 hxy) (hbase p hp).1).trans
  exact le_csSup (envelope_bound hR hbase y) ⟨p,hp,rfl⟩

/-- Varying a far mark is a one-dimensional monotone maximum problem.
At a differentiability point of its maximum, all active positive-value
maximizers have exactly the same log derivative in that mark. -/
theorem ae_envelope_score {R B : ℝ} (hR : 0≤R) {base : ℝ×ℝ→ℝ}
    (hbase : ∀ p∈box R,0≤base p ∧ base p≤B) :
    ∀ᵐ x : ℝ ∂volume, R<x→∀ p q : ℝ×ℝ,q∈box R→p∈box R→
      base p*factor p.1 p.2 x=envelope R base x→
      base q*factor q.1 q.2 x=envelope R base x→
      0<envelope R base x→markScore p.1 p.2 x=markScore q.1 q.2 x := by
  filter_upwards [(envelope_mono hR hbase).ae_differentiableAt] with x hx hfar p q hq hp hpa hqa hz
  have hd := hx.hasDerivAt
  have hder (r : ℝ×ℝ) (hr : r∈box R) (hact : base r*factor r.1 r.2 x=envelope R base x) :
      deriv (envelope R base) x=(envelope R base x)*markScore r.1 r.2 x := by
    have hfr := (derivative_far hr.2.1 (hr.1.2.trans_lt hfar)).const_mul (base r)
    have hsub := hd.sub hfr
    have hmin : IsLocalMin (fun y ↦ envelope R base y-base r*factor r.1 r.2 y) x := by
      apply IsMinOn.isLocalMin (s:=univ)
      · intro y _
        have hh := le_csSup (envelope_bound hR hbase y) (show base r*factor r.1 r.2 y∈
          (fun p : ℝ×ℝ ↦ base p*factor p.1 p.2 y) '' box R from ⟨r,hr,rfl⟩)
        change base r*factor r.1 r.2 y≤envelope R base y at hh
        change envelope R base x-base r*factor r.1 r.2 x≤envelope R base y-base r*factor r.1 r.2 y
        rw [hact,sub_self]
        exact sub_nonneg.mpr hh
      · exact univ_mem
    have he := hmin.hasDerivAt_eq_zero hsub
    rw [← mul_assoc,hact] at he
    linarith
  exact mul_left_cancel₀ hz.ne' ((hder p hp hpa).symm.trans (hder q hq hqa))

theorem log_score {d a x : ℝ} (ha : 0<a) :
    log (markScore d a x) = -log (sqrt (2*π))-log a-((x-d)/a)^2/2-log (Φ ((x-d)/a)) := by
  unfold markScore
  rw [if_neg ha.ne',log_div (phi_pos _).ne' (mul_pos ha (cdf_pos _)).ne',phi_formula,
    log_mul (one_div_ne_zero (sqrt_pos.mpr (by positivity)).ne') (exp_pos _).ne',
    log_div one_ne_zero (sqrt_pos.mpr (by positivity)).ne',log_one,zero_sub,log_exp,
    log_mul ha.ne' (cdf_pos _).ne']
  ring

theorem log_cdf_tendsto {d a : ℝ} (ha : 0<a) :
    Tendsto (fun x : ℝ ↦ log (Φ ((x-d)/a))) atTop (𝓝 0) := by
  have harg : Tendsto (fun x : ℝ ↦ (x-d)/a) atTop atTop := by
    apply tendsto_atTop.2
    intro B
    filter_upwards [eventually_ge_atTop (a*B+d)] with x hx
    exact (le_div_iff₀ ha).mpr (by linarith)
  have h := (continuousAt_log (by norm_num : (1:ℝ)≠0)).tendsto.comp (cdf_atTop.comp harg)
  simpa [Function.comp_def] using h

/-- Distinct positive-width parameters cannot agree in far-mark
derivatives on an unbounded mark sequence. Together with the monotone
envelope lemma, this separates soft maximizers and the hard face. -/
theorem score_identifies {d a e b : ℝ} (ha : 0<a) (hb : 0<b)
    (x : ℕ→ℝ) (hx : Tendsto x atTop atTop)
    (he : ∀ᶠ n in atTop,markScore d a (x n)=markScore e b (x n)) : d=e ∧ a=b := by
  let L (n : ℕ) := ((x n-d)/a)^2-((x n-e)/b)^2
  let H (n : ℕ) := 2*(log b-log a+log (Φ ((x n-e)/b))-log (Φ ((x n-d)/a)))
  have hL : L=ᶠ[atTop] H := by
    filter_upwards [he] with n hn
    have h := congrArg log hn
    rw [log_score ha,log_score hb] at h
    dsimp [L,H]
    linarith
  have hH : Tendsto H atTop (𝓝 (2*(log b-log a))) := by
    have h := (((tendsto_const_nhds (x:=log b-log a)).add ((log_cdf_tendsto (d:=e) hb).comp hx)).sub
      ((log_cdf_tendsto (d:=d) ha).comp hx)).const_mul 2
    simpa [H,Function.comp_def] using h
  have hlim : Tendsto L atTop (𝓝 (2*(log b-log a))) := hH.congr' hL.symm
  have hi : Tendsto (fun n ↦ (x n)⁻¹) atTop (𝓝 0) := tendsto_inv_atTop_zero.comp hx
  have hdiv (z : ℝ) : Tendsto (fun n ↦ z/x n) atTop (𝓝 0) := by
    simpa [div_eq_mul_inv] using hi.const_mul z
  have hquad : Tendsto (fun n ↦ ((1-d/x n)/a)^2-((1-e/x n)/b)^2) atTop
      (𝓝 ((1/a)^2-(1/b)^2)) := by
    have h := (((hdiv d).const_sub 1).div_const a).pow 2
    have h' := (((hdiv e).const_sub 1).div_const b).pow 2
    simpa using h.sub h'
  have hzero : Tendsto (fun n ↦ ((1-d/x n)/a)^2-((1-e/x n)/b)^2) atTop (𝓝 0) := by
    have h := hlim.mul (hi.pow 2)
    apply (by simpa using h : Tendsto (fun n ↦ L n*((x n)⁻¹)^2) atTop (𝓝 0)).congr'
    filter_upwards [hx.eventually (eventually_gt_atTop (0:ℝ))] with n hn
    unfold L
    field_simp [ha.ne',hb.ne',hn.ne'] <;> ring
  have hcoeff := tendsto_nhds_unique hquad hzero
  have hab : a=b := by
    have h1 : (1/a)^2=(1/b)^2 := sub_eq_zero.mp hcoeff
    have hh : 1/a=1/b := by nlinarith [sq_nonneg (1/a-1/b),div_pos one_pos ha,div_pos one_pos hb]
    simpa only [one_div,inv_inj] using hh
  subst b
  have hlin : Tendsto (fun n ↦ (e-d)*(2-d/x n-e/x n)/a^2) atTop (𝓝 ((e-d)*2/a^2)) := by
    have h := (((hdiv d).const_sub 2).sub (hdiv e)).const_mul (e-d)
    simpa using h.div_const (a^2)
  have hlin0 : Tendsto (fun n ↦ (e-d)*(2-d/x n-e/x n)/a^2) atTop (𝓝 0) := by
    have h := hlim.mul hi
    apply (by simpa using h : Tendsto (fun n ↦ L n*(x n)⁻¹) atTop (𝓝 0)).congr'
    filter_upwards [hx.eventually (eventually_gt_atTop (0:ℝ))] with n hn
    unfold L
    field_simp [ha.ne',hn.ne'] <;> ring
  have hcoef := tendsto_nhds_unique hlin hlin0
  constructor
  · have hz := (div_eq_zero_iff.mp hcoef).resolve_right (pow_ne_zero _ ha.ne')
    linarith
  · rfl

#print axioms ae_envelope_score
#print axioms score_identifies
end Asymptotics.HalfSelectionFarMark
end
