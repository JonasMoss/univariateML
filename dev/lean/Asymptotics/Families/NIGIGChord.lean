module

public import Asymptotics.Families.NIGIGSetNoise
public import Asymptotics.Families.NIGIGNoiseTaylor
import Mathlib.Tactic

set_option linter.style.header false

/-! # Comparing finite IG-chart trials with the zero-noise face

On bounded root-n windows the likelihood along each noise ray is
linear up to a uniformly bounded quadratic error. Comparing two
points on the same ray cancels the random linear term. The resulting
chord inequality remains informative arbitrarily close to the face.

## Deviations

The result uses oriented distances at positive-rate IG truth. It bounds
chords from zero noise on a bounded window and requires no assertion
of global concavity.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.NIGIGExpansion
open NIGContinuationIGLaw NIGContinuationSampleWindow NIGSecondIGWindow
open NIGContinuationIGScoreMoments NIGContinuationIGQuadratic

private noncomputable def curvBound (h t : ℝ) :=
  3*h^2/4 + h^3/8 + (h*t^2)^2/(4*(sqrt (2*h*t))^3) + 3*h/8 + 3/8

private theorem second_bound {h t x : ℝ} (hh : 0 < h) (ht : 0 < t) (hx : 0 < x) :
    |second h t 0 0 0 1 x| ≤ curvBound h t * weight x ^ 7 := by
  have hw : 1 ≤ weight x := le_add_of_nonneg_right (inv_nonneg.mpr hx.le)
  have hp (k : ℕ) (hk : k ≤ 7) : (x⁻¹)^k ≤ weight x ^ 7 :=
    (pow_le_pow_left₀ (inv_nonneg.mpr hx.le) (le_add_of_nonneg_left zero_le_one) k).trans
      (pow_le_pow_right₀ hw hk)
  have he : second h t 0 0 0 1 x =
      3*h^2/4*(x⁻¹)^4 - h^3/8*(x⁻¹)^5 - (h*t^2)^2/(4*(sqrt (2*h*t))^3) -
      3*h/8*(x⁻¹)^3 - 3/8*(x⁻¹)^2 := by
    unfold second
    dsimp only
    ring
  rw [he]
  refine (abs_sub _ _).trans ?_
  have h0 : 1 ≤ weight x ^ 7 := one_le_pow₀ hw
  unfold curvBound
  rw [add_mul,add_mul,add_mul,add_mul]
  refine add_le_add ((abs_sub _ _).trans ?_) ?_
  · refine add_le_add ((abs_sub _ _).trans ?_) ?_
    · refine add_le_add ((abs_sub _ _).trans ?_) ?_
      · refine add_le_add ?_ ?_
        · rw [abs_of_nonneg (by positivity)]; gcongr; exact hp 4 (by decide)
        · rw [abs_of_nonneg (by positivity)]; gcongr; exact hp 5 (by decide)
      · rw [abs_of_nonneg (by positivity)]; exact le_mul_of_one_le_right (by positivity) h0
    · rw [abs_of_nonneg (by positivity)]; gcongr; exact hp 3 (by decide)
  · rw [abs_of_nonneg (by positivity)]; gcongr; exact hp 2 (by decide)

variable {h t R : ℝ} {Ω : Type*} [MeasurableSpace Ω]
  {P : Measure Ω} [IsProbabilityMeasure P]

private theorem linear_bound (hh : 0 < h) (ht : 0 < t) :
    ∃ δ > 0, ∃ ε > 0, ∃ C > 0, ∀ H T r x : ℝ,
      |H-h| ≤ δ → |T-t| ≤ δ → 0 ≤ r → r ≤ 1 → 0 < x → 2*r ≤ x → weight x ^ 2*r ≤ ε →
      |logModel H T 0 r x - logModel H T 0 0 x - linear H T 0 0 0 1 x*r| ≤
        C*weight x^7*r^2 := by
  obtain ⟨δ,hδ,ε,hε,A,hA,ha⟩ := noise_cubic hh ht
  have hc : ContinuousAt (fun z : ℝ × ℝ ↦ curvBound z.1 z.2) (h,t) := by
    unfold curvBound
    fun_prop (disch := dsimp; positivity)
  let B := 1 + |curvBound h t|
  have hb : 0 < B := by unfold B; positivity
  obtain ⟨u,hu,he⟩ := Metric.nhds_basis_closedBall.mem_iff.mp
    (hc.eventually (gt_mem_nhds (show curvBound h t < B by
      unfold B; linarith [le_abs_self (curvBound h t)])))
  refine ⟨min δ (min u (min (h/2) (t/2))),by positivity,ε,hε,A+B,by positivity,?_⟩
  intro H T r x hH hT hr hr' hx hxr hw
  simp only [le_min_iff] at hH hT
  have hHp : 0 < H := by linarith [(abs_le.mp hH.2.2.1).1]
  have hTp : 0 < T := by linarith [(abs_le.mp hT.2.2.2).1]
  have hB : curvBound H T ≤ B :=
    le_of_lt (he (show (H,T) ∈ Metric.closedBall (h,t) u by
      simp only [Metric.mem_closedBall,Prod.dist_eq,Real.dist_eq,max_le_iff]
      exact ⟨hH.2.1,hT.2.1⟩))
  have hw' : 0 < weight x := by unfold weight; positivity
  have hs := (second_bound hHp hTp hx).trans
    (mul_le_mul_of_nonneg_right hB (pow_nonneg hw'.le 7))
  have hlog : logModel H T 0 0 x = log (UnivariateML.NIGFaces.igDensity H T x) := by
    simp [logModel]
  have htay := ha H T r x hH.1 hT.1 hr hx hxr hw
  rw [show logModel H T 0 r x - logModel H T 0 0 x - linear H T 0 0 0 1 x*r =
      (logModel H T 0 r x - approxLog H T 0 0 0 1 r x) + second H T 0 0 0 1 x/2*r^2 by
    rw [hlog,approxLog]; ring]
  refine (abs_add_le _ _).trans ?_
  rw [add_mul,add_mul]
  refine add_le_add (htay.trans ?_) ?_
  · rw [pow_succ r 2]
    gcongr
    exact mul_le_of_le_one_right (by positivity) hr'
  · rw [abs_mul,abs_div,abs_of_nonneg (sq_nonneg r),abs_of_pos (by norm_num : (0:ℝ) < 2)]
    exact mul_le_mul_of_nonneg_right (by linarith [abs_nonneg (second H T 0 0 0 1 x)]) (sq_nonneg _)

private theorem chord_algebra {L : ℝ → ℝ} {a d K u : ℝ} (ha : 0 < a) (had : a ≤ d)
    (hK : 0 ≤ K) (h₁ : |L a - L 0 - u * a| ≤ K * a ^ 2) (h₂ : |L d - L 0 - u * d| ≤ K * d ^ 2) :
    d*(L a - L 0) ≤ a*(L d - L 0 + 2*K*d^2) := by
  have hd := ha.trans_le had
  have h₃ : d*K*a^2 ≤ a*K*d^2 := by
    nlinarith only [mul_le_mul_of_nonneg_left had (show 0 ≤ d*K*a by positivity)]
  linarith only [mul_le_mul_of_nonneg_left (abs_le.mp h₁).2 hd.le,
    mul_le_mul_of_nonneg_left (abs_le.mp h₂).1 ha.le,h₃]

private theorem one_chord (hh : 0 < h) (ht : 0 < t) :
    ∃ δ > 0, ∃ ε > 0, ∃ C > 0, ∀ H T m x w a d : ℝ,
      |H-h| ≤ δ → |T-t| ≤ δ → 0 < w → w ≤ 1 → 2*m ≤ x →
      4*w ≤ x → weight x ^ 2*w ≤ ε → 0 < a → a ≤ d → d ≤ 1 →
      let L := fun u ↦ logModel H T m (w*u) x
      d*(L a - L 0) ≤ a*(L d - L 0 + C*weight x^7*w^2*d^2) := by
  obtain ⟨δ,hδ,ε,hε,A,hA,ha⟩ := linear_bound hh ht
  refine ⟨δ,hδ,ε/4,by positivity,2*A*2^7,by positivity,?_⟩
  intro H T m x w a d hH hT hw hw' hm hx he ha' had hd
  have hx0 : 0 < x := by linarith
  have hy : 0 < x-m := by linarith
  have hwx : 0 < weight x := by unfold weight; positivity
  have hwy : 0 < weight (x-m) := by unfold weight; positivity
  have hb : weight (x-m) ≤ 2 * weight x := by
    have h₀ := one_div_le_one_div_of_le (half_pos hx0) (show x/2 ≤ x-m by linarith)
    rw [one_div,one_div,inv_div,div_eq_mul_inv] at h₀
    unfold weight
    linarith
  let K := A*2^7*weight x^7*w^2
  let S := linear H T 0 0 0 1 (x-m)*w
  let L := fun u ↦ logModel H T m (w*u) x
  have hu (u : ℝ) (hu : 0 < u) (hu' : u ≤ 1) :
      |L u - L 0 - S*u| ≤ K*u^2 := by
    have hwu := mul_le_of_le_one_right hw.le hu'
    have he' : weight (x-m)^2*(w*u) ≤ ε := by
      calc
        _ ≤ (2*weight x)^2*w := by gcongr
        _ = 4*(weight x^2*w) := by ring
        _ ≤ ε := by linarith
    have hlog (u : ℝ) : L u = logModel H T 0 (w*u) (x-m) := by simp [L,logModel]
    rw [hlog,hlog,mul_zero,show S*u = linear H T 0 0 0 1 (x-m)*(w*u) by unfold S; ring]
    refine (ha H T (w*u) _ hH hT (by positivity) (hwu.trans hw') hy (by linarith) he').trans ?_
    calc
      _ ≤ A*(2*weight x)^7*(w*u)^2 := by gcongr
      _ = K*u^2 := by unfold K; ring
  have hK : 0 ≤ K := by unfold K; positivity
  have heq : 2*A*2^7*weight x^7*w^2 = 2*K := by unfold K; ring
  dsimp only
  rw [heq]
  exact chord_algebra ha' had hK (hu a ha' (had.trans hd)) (hu d (ha'.trans_le had) hd)

/-- Uniform upper comparison with chords attached to the zero-noise face.
The error in the interpolated likelihood vanishes linearly in the
trial's distance to the face. -/
theorem chord (hh : 0 < h) (ht : 0 < t) (hR : 0 < R) (s : IIDSample P (law h t)) :
    ∃ C > 0, ∀ᵐ ω ∂P, ∀ᶠ n : ℕ in atTop, ∀ (v : V) (d : ℝ),
      ‖v‖ ≤ R → 0 < v 3 → v 3 ≤ d → d ≤ 1 →
      let L := fun u ↦ ll s n ω ((√(n:ℝ))⁻¹ • u)
      d*(L v - L (setNoise v 0)) ≤ v 3*(L (setNoise v d) - L (setNoise v 0) + C*d^2) := by
  obtain ⟨δ,hδ,ε,hε,C,hC,hu⟩ := one_chord hh ht
  let M := 1+|∫ x, weight x^7 ∂law h t|
  have hM : 0 < M := by unfold M; positivity
  refine ⟨C*M,by positivity,?_⟩
  have hm : Measurable weight := by unfold weight; fun_prop
  have hi : Integrable (fun x ↦ (weight x^2)^4) (law h t) := by
    simpa only [←pow_mul] using weight_integrable hh ht (2*4)
  have hs : Tendsto (fun n : ℕ ↦ (sqrt (n:ℝ))⁻¹) atTop (𝓝 0) :=
    (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop).inv_tendsto_atTop
  have hr := hs.const_mul R
  rw [mul_zero] at hr
  filter_upwards [maximum_rootN_small s (hm.pow_const 2) hi hε,
    safe_window hh ht (show 0 < R+2 by positivity) s,
    s.empiricalMean_tendsto_ae (hm.pow_const 7) (weight_integrable hh ht 7)]
    with ω hmax hsafe hmean
  have hsum := hmean.eventually_lt_const (show (∫ x,weight x^7 ∂law h t) < M by
    unfold M; linarith [le_abs_self (∫ x,weight x^7 ∂law h t)])
  filter_upwards [hmax,hsafe,hsum,eventually_gt_atTop (0:ℕ),
    hr.eventually (gt_mem_nhds hδ),hs.eventually (gt_mem_nhds zero_lt_one)]
    with n hmax hsafe hsum hn hδ' hw' v d hv ha had hd
  let w := (sqrt (n:ℝ))⁻¹
  have hn' : 0 < (n:ℝ) := by exact_mod_cast hn
  have hw : 0 < w := by positivity
  have hsum' : (∑ i ∈ Finset.range n,weight (s.obs i ω)^7) ≤ (n:ℝ)*M := by
    change (n:ℝ)⁻¹ • (∑ i ∈ Finset.range n,weight (s.obs i ω)^7) < M at hsum
    rw [smul_eq_mul,←div_eq_inv_mul,div_lt_iff₀ hn'] at hsum
    linarith
  have hcoord (i : Fin 4) : |w * v i| ≤ R*w := by
    rw [abs_mul,abs_of_pos hw,mul_comm]
    exact mul_le_mul_of_nonneg_right ((PiLp.norm_apply_le v i).trans hv) hw.le
  let F := fun i u ↦ logModel (h+w*v 0) (t+w*v 1) (w*v 2) (w*u) (s.obs i ω)
  have hpoint (i : ℕ) (hi' : i ∈ Finset.range n) :
      d*(F i (v 3) - F i 0) ≤ v 3*(F i d - F i 0 + C*weight (s.obs i ω)^7*w^2*d^2) := by
    have hi := Finset.mem_range.mp hi'
    have hx : 2*(R+2)*w ≤ s.obs i ω := by
      simpa only [w,div_eq_mul_inv] using hsafe i hi
    have hcap : R*w < δ := hδ'
    refine hu _ _ _ _ _ _ _ ?_ ?_ hw hw'.le ?_ ?_ ?_ ha had hd
    · rw [add_sub_cancel_left]; exact (hcoord 0).trans hcap.le
    · rw [add_sub_cancel_left]; exact (hcoord 1).trans hcap.le
    · linarith only [hx,(abs_le.mp (hcoord 2)).2,hw]
    · linarith only [hx,mul_pos hR hw]
    · unfold w
      rw [←div_eq_mul_inv]
      exact (div_le_iff₀ (by positivity)).mpr ((le_abs_self _).trans (hmax i hi))
  have hs' := Finset.sum_le_sum hpoint
  simp only [← Finset.mul_sum,Finset.sum_add_distrib,Finset.sum_sub_distrib,
    ← Finset.sum_mul] at hs'
  have hbound : C*(∑ i ∈ Finset.range n,weight (s.obs i ω)^7)*w^2 ≤ C*M := by
    calc
      _ ≤ C*((n:ℝ)*M)*w^2 := by gcongr
      _ = C*M := by unfold w; rw [inv_pow,sq_sqrt hn'.le]; field_simp
  exact hs'.trans (mul_le_mul_of_nonneg_left
    (add_le_add le_rfl (mul_le_mul_of_nonneg_right hbound (sq_nonneg d))) ha.le)

end Asymptotics.NIGIGExpansion
