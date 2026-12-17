module

public import Asymptotics.Families.NIGNormalCompact
public import Asymptotics.Families.NIGNormalStraight
import Mathlib.Analysis.Calculus.ContDiff.WithLp
import all Asymptotics.Families.NIGIGExpansionCompact
import Mathlib.Tactic

set_option linter.style.header false

/-! # Rescaled noise rays at the normal corner

Scaling the input and output of the constraint map by the same
factor gives a smooth extension even at factor zero. The packed
log likelihood along the constrained noise ray then has a uniform
quadratic error by Taylor's theorem on a compact set.

## Deviations

The expansion concerns the smooth part of the log likelihood.
-/

@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.NIGNormalFit
open NIGBoundaryNormalInformation NIGNormalDecision NIGBoundaryHeldChart

private noncomputable def lifted (m : Mask) (p : ℝ) (u : V) : V :=
  let v := 1 + p*u 1
  match m with
  | .free => u
  | .location k => WithLp.toLp 2 ![u 0,u 1,
      2*(p*u 0+k)*u 3/(√v+√(v-4*(p*u 0+k)^2*(p*u 3))),u 3]
  | .both k => WithLp.toLp 2
      ![k*(u 1-k^2*v*u 3)/(1+k^2*v*(p*u 3)),u 1,k*√v*u 3,u 3]

private theorem lift_eq (m : Mask) (p : ℝ) (u : V) (hv : 0 < 1 + p * u 1) (hb : 0 ≤ p * u 3) :
    p • lifted m p u = chart m (p • u) := by
  cases m with
  | free => rfl
  | location k =>
    ext i
    fin_cases i <;> simp [lifted,chart,smallRoot]
    ring
  | both k =>
    have hd : 0 < 1 + k^2*(1+p*u 1)*(p*u 3) := by positivity
    ext i
    fin_cases i <;> dsimp [lifted,chart]
    · rw [← mul_div_assoc,eq_sub_iff_add_eq,div_add' _ _ _ hd.ne']
      apply congrArg (fun x ↦ x / (1+k^2*(1+p*u 1)*(p*u 3)))
      ring
    ring

private theorem lift_smooth (m : Mask) (p : ℝ) :
    ContDiffAt ℝ 3 (fun z : ℝ × V ↦ lifted m z.1 z.2) (p,0) := by
  cases m with
  | free => exact contDiffAt_snd
  | location k =>
    apply contDiffAt_piLp' 2
    intro i
    fin_cases i <;> dsimp [lifted] <;>
      fun_prop (disch := norm_num)
  | both k =>
    apply contDiffAt_piLp' 2
    intro i
    fin_cases i <;> dsimp [lifted] <;>
      fun_prop (disch := norm_num)

private theorem compact_linear {E : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E]
    {K : Set E} (hK : IsCompact K) {F : E → ℝ → ℝ}
    (hs : ∀ z ∈ K, ContDiffAt ℝ 3 (Function.uncurry F) (z, 0)) :
    ∃ ε > 0, ∃ C > 0, ∀ z ∈ K, ∀ k ∈ Icc (0 : ℝ) ε,
      |F z k - F z 0 - deriv (F z) 0*k| ≤ C*k^2 := by
  let U := {p : E × ℝ | ContDiffAt ℝ 3 (Function.uncurry F) p}
  have ho : IsOpen U := isOpen_iff_mem_nhds.mpr fun _ hp ↦
    ContDiffAt.eventually hp (by norm_num)
  obtain ⟨u,v,_,hv,hku,hv0,hsub⟩ := generalized_tube_lemma hK
    (isCompact_singleton (x := (0:ℝ))) ho (by
      rintro ⟨z,k⟩ ⟨hz,hk⟩
      change k = 0 at hk
      subst k
      exact hs z hz)
  obtain ⟨ε,hε,hinc⟩ := Metric.nhds_basis_closedBall.mem_iff.mp (hv.mem_nhds (hv0 rfl))
  have hu (z) (hz : z ∈ K) (k) (hk : k ∈ Icc 0 ε) :
      ContDiffAt ℝ 3 (Function.uncurry F) (z,k) := by
    refine hsub ⟨hku hz,hinc ?_⟩
    rw [Metric.mem_closedBall,Real.dist_eq,sub_zero,abs_of_nonneg hk.1]
    exact hk.2
  have hd (p : E × ℝ) (hp : p ∈ K ×ˢ Icc 0 ε) :
      ContinuousAt (fun q : E × ℝ ↦ iteratedDeriv 2 (F q.1) q.2) p := by
    have h₁ := NIGIGExpansion.partial_diff (n := 2) (hu p.1 hp.1 p.2 hp.2)
    have h₂ := NIGIGExpansion.partial_diff (n := 1) (F := fun z ↦ deriv (F z)) h₁
    simpa only [iteratedDeriv_succ,iteratedDeriv_zero] using h₂.continuousAt
  obtain ⟨M,hM⟩ := (hK.prod isCompact_Icc).exists_bound_of_continuousOn
    (f := fun p : E × ℝ ↦ iteratedDeriv 2 (F p.1) p.2)
    (s := K ×ˢ Icc 0 ε) (fun p hp ↦ (hd p hp).continuousWithinAt)
  refine ⟨ε,hε,max 1 M,lt_of_lt_of_le one_pos (le_max_left _ _),?_⟩
  intro z hz k hk
  have hf (y) (hy : y ∈ Icc 0 ε) : ContDiffAt ℝ 3 (F z) y :=
    (hu z hz y hy).comp y (f := fun t ↦ (z,t)) (by fun_prop)
  have hw {n : ℕ} (hn : n ≤ 3) (y) (hy : y ∈ Icc 0 ε) :
      iteratedDerivWithin n (F z) (Icc 0 ε) y = iteratedDeriv n (F z) y :=
    iteratedDerivWithin_eq_iteratedDeriv (uniqueDiffOn_Icc hε)
      ((hf y hy).of_le (by exact_mod_cast hn)) hy
  have ht := taylor_mean_remainder_bound (n:=1) (f:=F z) (C:=M)
    (fun y hy ↦ ((hf y hy).of_le (by norm_num)).contDiffWithinAt) hk (fun y hy ↦ by
      rw [hw (by decide) y hy]
      exact hM (z,y) ⟨hz,hy⟩)
  rw [taylorWithinEval_succ _ 0, taylor_within_zero_eval,
      hw (n:=1) (by decide) 0 ⟨le_rfl,hε.le⟩] at ht
  norm_num [iteratedDeriv_succ,iteratedDeriv_zero,Real.norm_eq_abs] at ht
  convert ht.trans (mul_le_mul_of_nonneg_right (le_max_right 1 M) (sq_nonneg _)) using 2
  ring

private noncomputable def ray (m : Mask) (z : (ℝ × ℝ) × V) (t : ℝ) :=
  packed z.1.1 z.1.2 (lifted m (z.1.1^2) (z.2 + t • direction m))

private theorem ray_smooth (m : Mask) (z : ℝ × ℝ) :
    ContDiffAt ℝ 3 (Function.uncurry (ray m)) ((z,0),0) := by
  let f := fun p : ((ℝ × ℝ) × V) × ℝ ↦ (p.1.1.1^2,p.1.2 + p.2 • direction m)
  let g := fun p : ((ℝ × ℝ) × V) × ℝ ↦ (p.1.1.1,p.1.1.2,lifted m (f p).1 (f p).2)
  have hf : ContDiffAt ℝ 3 f ((z,0),0) := by unfold f; fun_prop
  have hl : ContDiffAt ℝ 3 (fun q : ℝ × V ↦ lifted m q.1 q.2) (f ((z,0),0)) := by
    simpa [f] using lift_smooth m (z.1^2)
  have hg : ContDiffAt ℝ 3 g ((z,0),0) :=
    ContDiffAt.prodMk (by fun_prop) <| ContDiffAt.prodMk (by fun_prop) (hl.comp _ hf)
  have hz : lifted m (z.1^2) 0 = 0 := by
    ext i
    cases m <;> fin_cases i <;> simp [lifted]
  have hp : ContDiffAt ℝ 3 (fun p : ℝ × ℝ × V ↦ packed p.1 p.2.1 p.2.2) (g ((z,0),0)) := by
    simpa [g,f,hz] using packed_smooth z.1 z.2
  exact hp.comp _ hg

private theorem ray_linear (m : Mask) :
    ∃ δ > 0, ∃ C > 0, ∀ (r x : ℝ) (v : V), |r| ≤ 1 → |x| ≤ 1 → ‖v‖ ≤ δ →
      ∃ S : ℝ, ∀ t ∈ Icc (0 : ℝ) δ,
      |ray m ((r,x),v) t - ray m ((r,x),v) 0 - S*t| ≤ C*t^2 := by
  let U := {z : (ℝ × ℝ) × V | ContDiffAt ℝ 3 (Function.uncurry (ray m)) (z,0)}
  have ho : IsOpen U := by
    apply isOpen_iff_mem_nhds.mpr
    intro z hz
    have hh : ContinuousAt (fun q : (ℝ × ℝ) × V ↦ (q,(0:ℝ))) z := by fun_prop
    exact hh.eventually (ContDiffAt.eventually hz (by norm_num))
  obtain ⟨u,v,_,hv,hku,hv0,hsub⟩ := generalized_tube_lemma
    (isCompact_closedBall (0:ℝ × ℝ) 1) (isCompact_singleton (x := (0:V))) ho (by
      rintro ⟨z,k⟩ ⟨_,hk⟩
      change k = 0 at hk
      subst k
      exact ray_smooth m z)
  obtain ⟨ε,hε,hinc⟩ := Metric.nhds_basis_closedBall.mem_iff.mp (hv.mem_nhds (hv0 rfl))
  obtain ⟨δ,hδ,C,hC,hL⟩ := compact_linear (F := ray m)
    ((isCompact_closedBall (0:ℝ × ℝ) 1).prod (isCompact_closedBall (0:V) ε))
    (fun _ h ↦ hsub ⟨hku h.1,hinc h.2⟩)
  refine ⟨min ε δ,by positivity,C,hC,?_⟩
  intro r x w hr hx hw
  refine ⟨_,fun t ht ↦ hL ((r,x),w) ?_ t ⟨ht.1,ht.2.trans (min_le_right _ _)⟩⟩
  simp only [mem_prod,Metric.mem_closedBall,dist_zero_right,Prod.norm_def,
    Real.norm_eq_abs,max_le_iff]
  exact ⟨⟨hr,hx⟩,hw.trans (min_le_left _ _)⟩

theorem proxy_linear (m : Mask) :
    ∃ δ > 0, ∃ C > 0, ∀ (x : ℝ) (v : V) (w : ℝ), 0 < w →
      w*(1+|x|)^2 ≤ δ → w*(1+|x|)^2*‖v‖ ≤ δ →
      ∃ S : ℝ, ∀ t ∈ Icc (0 : ℝ) 1,
      let u := w • (v + t • direction m)
      0 < 1 + u 1 → 0 ≤ u 3 → 0 < 1 + (w • v) 1 → 0 ≤ (w • v) 3 →
      |proxy (chart m u) x - proxy (chart m (w • v)) x - S*t| ≤ C*weight x*w^2*t^2 := by
  obtain ⟨δ,hδ,C,hC,hl⟩ := ray_linear m
  refine ⟨δ,hδ,C,hC,?_⟩
  intro x v w hw hk hv
  let r := (1+|x|)⁻¹
  let k := w*(1+|x|)^2
  have hr : 0 < r := by unfold r; positivity
  have hk0 : 0 < k := by unfold k; positivity
  have h1 : |r| ≤ 1 := by rw [abs_of_pos hr]; exact inv_le_one_of_one_le₀ (by simp)
  have hx : |r*x| ≤ 1 := by
    rw [abs_mul,abs_of_pos hr,inv_mul_le_iff₀ (by positivity : 0 < 1+|x|)]
    linarith
  have hn : ‖k • v‖ ≤ δ := by rw [norm_smul,Real.norm_of_nonneg hk0.le]; exact hv
  obtain ⟨S,hS⟩ := hl r (r*x) (k • v) h1 hx hn
  have he (t : ℝ) (h : 0 < 1 + (w • (v + t • direction m)) 1)
      (hb : 0 ≤ (w • (v + t • direction m)) 3) :
      ray m ((r,r*x),k • v) (k*t) = r^2 * proxy (chart m (w • (v + t • direction m))) x := by
    have heq : r^2 • (k • v + (k*t) • direction m) = w • (v + t • direction m) := by
      rw [← smul_smul k t,← smul_add,smul_smul,show r^2*k = w by unfold r k; field_simp]
    rw [← heq] at h hb ⊢
    exact (packed_eq r x _ hr).trans (by rw [lift_eq m _ _ h hb])
  refine ⟨S*k/r^2,?_⟩
  intro t ht u h hb h0 hb0
  have h00 := he 0 (by simpa using h0) (by simpa using hb0)
  simp only [mul_zero,zero_smul,add_zero] at h00
  have ha := hS (k*t) ⟨mul_nonneg hk0.le ht.1,
    (mul_le_of_le_one_right hk0.le ht.2).trans hk⟩
  rw [he t h hb,h00] at ha
  apply le_of_mul_le_mul_left _ (sq_pos_of_pos hr)
  rw [← abs_of_pos (sq_pos_of_pos hr),← abs_mul,abs_of_pos (sq_pos_of_pos hr)]
  have hw' : (1+|x|)^6 ≤ weight x := pow_le_pow_right₀ (by simp) (by decide : 6 ≤ 8)
  refine le_trans ?_ (mul_le_mul_of_nonneg_left
    (mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_right
      (mul_le_mul_of_nonneg_left hw' hC.le) (sq_nonneg w)) (sq_nonneg t)) (sq_nonneg r))
  convert ha using 1
  · congr 1
    unfold u
    field_simp
  · unfold r k
    field_simp

end Asymptotics.NIGNormalFit
