module

public import Asymptotics.Families.FKMLRegularInformation
import all Asymptotics.Families.FKMLGlobalUSC
import Mathlib.Analysis.Calculus.Deriv.Prod
import Mathlib.Analysis.SpecialFunctions.Complex.Analytic
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Local FKML likelihood in the four regular coordinates

The observation is held fixed while the quantile probability varies.
The inverse is analytic near each interior observation, even at zero
shape. The log-scale coordinate keeps scale positive.

## Deviations
Issue #114. The neighborhood and Taylor bounds here can depend on the
sample. They do not establish a uniform stochastic expansion as n grows.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal

namespace Asymptotics.FKMLRegular

variable {q : Chart} {p : ℝ}

def move (q : Chart) (h : ScoreSpace) : Chart :=
  ((q.1.1 + q.1.2 * h 0, q.1.2 * exp (h 1)), q.2.1 + h 2, q.2.2 + h 3)

@[simp] theorem move_zero (q : Chart) : move q 0 = q := by simp [move]

def observation (q : Chart) (z : ScoreSpace × ℝ) := physical (move q z.1) z.2

def logAt (q : Chart) (p : ℝ) (h : ScoreSpace) :=
  log (density (physical q p) (move q h))

private theorem tail_analytic {E : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E]
    {f g : E → ℝ} {x : E} (hf : AnalyticAt ℝ f x) (hg : AnalyticAt ℝ g x)
    (hx : 0 < g x) : AnalyticAt ℝ (fun y ↦ tail (f y) (g y)) x := by
  have hl := (analyticAt_log hx).comp hg
  apply (hl.neg.mul ((analyticAt_rexp.dslope 0).comp (hl.mul hf))).congr
  filter_upwards [hg.continuousAt.eventually (lt_mem_nhds hx)] with y hy
  exact (tail_eq _ hy).symm

local notation "pr" => PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 4 ↦ ℝ)

theorem observation_analytic (q : Chart) (hp : p ∈ Ioo (0 : ℝ) 1) :
    AnalyticAt ℝ (observation q) (0, p) := by
  have h (i : Fin 4) : AnalyticAt ℝ (fun z : ScoreSpace × ℝ ↦ z.1 i) (0, p) :=
    ((pr i).analyticAt _).comp (x := (0, p)) analyticAt_fst
  have hr : AnalyticAt ℝ (fun z : ScoreSpace × ℝ ↦ 1 - z.2) (0, p) :=
    analyticAt_const.sub analyticAt_snd
  unfold observation physical move
  exact (analyticAt_const.add (analyticAt_const.mul (h 0))).add
    ((analyticAt_const.mul (h 1).rexp').mul
      ((tail_analytic (analyticAt_const.add (h 3)) hr (sub_pos.mpr hp.2)).sub
        (tail_analytic (analyticAt_const.add (h 2)) analyticAt_snd hp.1)))

private theorem column (q : Chart) (hp : p ∈ Ioo (0 : ℝ) 1) :
    fderiv ℝ (observation q) (0, p) (0, 1) =
      q.1.2 * (p ^ (q.2.1 - 1) + (1 - p) ^ (q.2.2 - 1)) := by
  have hpath : HasDerivAt (fun u : ℝ ↦ ((0 : ScoreSpace), u)) (0, 1) p :=
    (hasDerivAt_const p _).prodMk (hasDerivAt_id p)
  have h := (observation_analytic q hp).differentiableAt.hasFDerivAt.comp_hasDerivAt p hpath
  have hd : HasDerivAt (physical q) (fderiv ℝ (observation q) (0, p) (0, 1)) p := by
    simpa [Function.comp_def, observation, move_zero] using h
  exact hd.unique (physical_deriv q hp)

open ContinuousLinearMap in
theorem joint_inverse (hs : 0 < q.1.2) (hp : p ∈ Ioo (0 : ℝ) 1) :
    ∃ G : ScoreSpace × ℝ → ℝ, AnalyticAt ℝ G (0, p) ∧ G (0, p) = p ∧
      ∀ᶠ z in 𝓝 ((0 : ScoreSpace), p), G z ∈ Ioo (0 : ℝ) 1 ∧
        physical (move q z.1) (G z) = physical q z.2 := by
  let a : ScoreSpace × ℝ := (0, p)
  let Q := observation q
  let F : ScoreSpace × ℝ → ScoreSpace × ℝ := fun z ↦ (z.1, Q z)
  have hQ : AnalyticAt ℝ Q a := observation_analytic q hp
  have hF : AnalyticAt ℝ F a := analyticAt_fst.prod hQ
  let A := (fst ℝ ScoreSpace ℝ).prod (fderiv ℝ Q a)
  have hFA : HasStrictFDerivAt F A a := (fst ℝ ScoreSpace ℝ).hasStrictFDerivAt.prodMk
    hQ.hasStrictFDerivAt
  have hc : 0 < fderiv ℝ Q a (0, 1) := by
    rw [show fderiv ℝ Q a (0, 1) = _ from column q hp]
    exact mul_pos hs (add_pos (rpow_pos_of_pos hp.1 _) (rpow_pos_of_pos (sub_pos.mpr hp.2) _))
  have hinj : A.ker = ⊥ := by
    apply LinearMap.ker_eq_bot'.mpr
    intro z hz
    change (z.1, fderiv ℝ Q a z) = (0, 0) at hz
    have h₁ : z.1 = 0 := congrArg Prod.fst hz
    have h₂ : fderiv ℝ Q a z = 0 := congrArg Prod.snd hz
    have hz' : z = z.2 • ((0, 1) : ScoreSpace × ℝ) := by ext <;> simp [h₁]
    rw [hz', map_smul, smul_eq_mul] at h₂
    exact Prod.ext h₁ ((mul_eq_zero.mp h₂).resolve_right hc.ne')
  have hsurj : A.range = ⊤ :=
    LinearMap.range_eq_top.mpr (LinearMap.injective_iff_surjective.mp
      (LinearMap.ker_eq_bot.mp hinj))
  let e := ContinuousLinearEquiv.ofBijective A hinj hsurj
  have he : HasStrictFDerivAt F (e : _ →L[ℝ] _) a := by
    simpa only [e, ContinuousLinearEquiv.coe_ofBijective] using hFA
  let R := he.toOpenPartialHomeomorph F
  have ha : a ∈ R.source := he.mem_toOpenPartialHomeomorph_source
  have hR : AnalyticAt ℝ R.symm (F a) := R.analyticAt_symm' ha hF he.hasFDerivAt.fderiv
  let j : ScoreSpace × ℝ → ScoreSpace × ℝ := fun z ↦ (z.1, Q (0, z.2))
  have hj₀ : AnalyticAt ℝ (fun z : ScoreSpace × ℝ ↦ ((0 : ScoreSpace), z.2)) a :=
    analyticAt_const.prod analyticAt_snd
  have hj : AnalyticAt ℝ j a := analyticAt_fst.prod
    (hQ.comp (x := a) (g := Q) (f := fun z : ScoreSpace × ℝ ↦ (0, z.2)) hj₀)
  let G := fun z ↦ (R.symm (j z)).2
  have hg : AnalyticAt ℝ G a := analyticAt_snd.comp (hR.comp (x := a) (f := j) hj)
  have hz : G a = p := congrArg Prod.snd (show R.symm (F a) = a from R.left_inv ha)
  refine ⟨G, hg, hz, ?_⟩
  have hr : j a ∈ R.target := R.mapsTo ha
  filter_upwards [hj.continuousAt.eventually (R.open_target.mem_nhds hr),
    hg.continuousAt.eventually (isOpen_Ioo.mem_nhds (hz.symm ▸ hp : G a ∈ Ioo (0 : ℝ) 1))]
    with z hh hu
  have hEq : F (R.symm (j z)) = j z := R.right_inv hh
  have h₁ : (R.symm (j z)).1 = z.1 :=
    (congrArg Prod.fst hEq : (F (R.symm (j z))).1 = (j z).1)
  have h₂ : physical (move q (R.symm (j z)).1) (G z) = physical (move q 0) z.2 :=
    congrArg Prod.snd hEq
  rw [h₁, move_zero] at h₂
  exact ⟨hu, h₂⟩

theorem local_inverse (hs : 0 < q.1.2) (hp : p ∈ Ioo (0 : ℝ) 1) :
    ∃ G : ScoreSpace → ℝ, AnalyticAt ℝ G 0 ∧ G 0 = p ∧
      ∀ᶠ h in 𝓝 0, G h ∈ Ioo (0 : ℝ) 1 ∧ physical (move q h) (G h) = physical q p := by
  obtain ⟨G, hg, hz, he⟩ := joint_inverse hs hp
  have h : AnalyticAt ℝ (fun v : ScoreSpace ↦ (v, p)) 0 := analyticAt_id.prod analyticAt_const
  exact ⟨_, hg.comp (x := 0) h, hz, h.continuousAt.eventually he⟩

private theorem density_formula (hs : 0 < q.1.2) (hp : p ∈ Ioo (0 : ℝ) 1) :
    density (physical q p) q = weight q p := by
  have hm : StrictMonoOn (physical q) (Ioo (0 : ℝ) 1) := by
    apply strictMonoOn_of_deriv_pos (convex_Ioo 0 1)
    · exact fun u hu ↦ (physical_deriv q hu).continuousAt.continuousWithinAt
    intro u hu
    have h := interior_subset hu
    rw [(physical_deriv q h).deriv]
    exact mul_pos hs (add_pos (rpow_pos_of_pos h.1 _) (rpow_pos_of_pos (sub_pos.mpr h.2) _))
  have hex : ∃ u ∈ Ioo (0 : ℝ) 1, physical q u = physical q p := ⟨p, hp, rfl⟩
  rw [density, dite_eq_left hex, hm.injOn hex.choose_spec.1 hp hex.choose_spec.2]

def slopeQ (a b u : ℝ) := u ^ (a - 1) + (1 - u) ^ (b - 1)

theorem slopeQ_pos (a b : ℝ) (hp : p ∈ Ioo (0 : ℝ) 1) : 0 < slopeQ a b p :=
  add_pos (rpow_pos_of_pos hp.1 _) (rpow_pos_of_pos (sub_pos.mpr hp.2) _)

private theorem local_formula (hs : 0 < q.1.2) (hp : p ∈ Ioo (0 : ℝ) 1) :
    ∃ G : ScoreSpace → ℝ, AnalyticAt ℝ G 0 ∧ G 0 = p ∧
      ∀ᶠ h in 𝓝 0, physical (move q h) (G h) = physical q p ∧
        0 < density (physical q p) (move q h) ∧
        logAt q p h = -(log q.1.2 + h 1) -
          log (slopeQ (q.2.1 + h 2) (q.2.2 + h 3) (G h)) := by
  obtain ⟨G, hg, hz, he⟩ := local_inverse hs hp
  refine ⟨G, hg, hz, ?_⟩
  filter_upwards [he] with h hh
  have hσ : 0 < (move q h).1.2 := mul_pos hs (exp_pos _)
  have hd := density_formula hσ hh.1
  rw [hh.2] at hd
  have hD := slopeQ_pos (q.2.1 + h 2) (q.2.2 + h 3) hh.1
  refine ⟨hh.2, ?_, ?_⟩
  · rw [hd]
    exact inv_pos.mpr (mul_pos hσ hD)
  rw [logAt, hd, weight, log_inv]
  change -log ((move q h).1.2 * slopeQ (q.2.1 + h 2) (q.2.2 + h 3) (G h)) = _
  rw [log_mul hσ.ne' hD.ne']
  simp only [move, slopeQ, log_mul hs.ne' (exp_pos (h 1)).ne', log_exp]
  ring

private theorem pow_analytic {E : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E]
    {x : E} {f g : E → ℝ}
    (hf : AnalyticAt ℝ f x) (hg : AnalyticAt ℝ g x) (hx : 0 < f x) :
    AnalyticAt ℝ (fun h ↦ f h ^ g h) x := by
  apply (((analyticAt_log hx).comp hf).mul hg).rexp'.congr
  filter_upwards [hf.continuousAt.eventually (lt_mem_nhds hx)] with h hh
  exact (rpow_def_of_pos hh _).symm

def jointLog (q : Chart) (z : ScoreSpace × ℝ) := logAt q z.2 z.1

theorem jointLog_analytic (hs : 0 < q.1.2) (hp : p ∈ Ioo (0 : ℝ) 1) :
    AnalyticAt ℝ (jointLog q) (0, p) := by
  obtain ⟨G, hg, hz, he⟩ := joint_inverse hs hp
  have hv (i : Fin 4) : AnalyticAt ℝ (fun z : ScoreSpace × ℝ ↦ z.1 i) (0, p) :=
    ((pr i).analyticAt _).comp (x := (0, p)) analyticAt_fst
  have hp' : G (0, p) ∈ Ioo (0 : ℝ) 1 := hz.symm ▸ hp
  let D := fun z : ScoreSpace × ℝ ↦ slopeQ (q.2.1 + z.1 2) (q.2.2 + z.1 3) (G z)
  have hd : AnalyticAt ℝ D (0, p) :=
    (pow_analytic hg ((analyticAt_const.add (hv 2)).sub analyticAt_const) hp'.1).add
      (pow_analytic (analyticAt_const.sub hg) ((analyticAt_const.add (hv 3)).sub analyticAt_const)
        (sub_pos.mpr hp'.2))
  have hl := (analyticAt_log (show 0 < D (0, p) from slopeQ_pos _ _ hp')).comp hd
  have ha : AnalyticAt ℝ (fun z : ScoreSpace × ℝ ↦ -(log q.1.2 + z.1 1)) (0, p) :=
    (analyticAt_const.add (hv 1)).neg
  apply (ha.sub hl).congr
  filter_upwards [he] with z hh
  have hσ : 0 < (move q z.1).1.2 := mul_pos hs (exp_pos _)
  have hD : 0 < D z := slopeQ_pos _ _ hh.1
  have hw := density_formula hσ hh.1
  rw [hh.2] at hw
  change -(log q.1.2 + z.1 1) - log (D z) = log (density (physical q z.2) (move q z.1))
  rw [hw, weight, log_inv]
  change _ = -log ((move q z.1).1.2 * D z)
  rw [log_mul hσ.ne' hD.ne']
  simp only [move, log_mul hs.ne' (exp_pos (z.1 1)).ne', log_exp]
  ring

theorem logAt_analytic (hs : 0 < q.1.2) (hp : p ∈ Ioo (0 : ℝ) 1) :
    AnalyticAt ℝ (logAt q p) 0 := by
  exact (jointLog_analytic hs hp).comp (f := fun v : ScoreSpace ↦ (v, p))
    (x := 0) (analyticAt_id.prod analyticAt_const)

def speed (a b p : ℝ) (v : ScoreSpace) :=
  v 0 + v 1 * quantile a b p + v 2 * velocity a p - v 3 * velocity b (1 - p)

private theorem fixed_prob (q : Chart) (hp : p ∈ Ioo (0 : ℝ) 1) (v : ScoreSpace) :
    fderiv ℝ (observation q) (0, p) (v, 0) = q.1.2 * speed q.2.1 q.2.2 p v := by
  have hline : HasDerivAt (fun t : ℝ ↦ t • v) v 0 := by
    simpa using (hasDerivAt_id (0 : ℝ)).smul_const v
  have hpath : HasDerivAt (fun t : ℝ ↦ (t • v, p)) (v, 0) 0 :=
    HasDerivAt.prodMk hline (hasDerivAt_const 0 p)
  have h := (observation_analytic q hp).differentiableAt.hasFDerivAt.comp_hasDerivAt_of_eq
    0 hpath (by simp)
  apply h.unique
  have hv (i : Fin 4) : HasDerivAt (fun t : ℝ ↦ t * v i) (v i) 0 := by
    simpa using (hasDerivAt_id' (0 : ℝ)).mul_const (v i)
  have hl := (shape_deriv ⟨hp.1, hp.2.le⟩ q.2.1).comp_of_eq 0
    ((hv 2).const_add q.2.1) (by simp)
  have hr := (shape_deriv ⟨sub_pos.mpr hp.2, (sub_lt_self _ hp.1).le⟩ q.2.2).comp_of_eq 0
    ((hv 3).const_add q.2.2) (by simp)
  have hd := ((hv 0).const_mul q.1.2).const_add q.1.1 |>.add
    (((hv 1).exp.const_mul q.1.2).mul (hl.sub hr))
  convert hd using 1
  · funext t
    simp [observation, physical, move, sub_eq_add_neg, add_comm]
  simp [speed, quantile]
  ring

private theorem inverse_speed (hs : 0 < q.1.2) (hp : p ∈ Ioo (0 : ℝ) 1)
    {G : ScoreSpace → ℝ} (hg : AnalyticAt ℝ G 0) (hz : G 0 = p)
    (he : ∀ᶠ h in 𝓝 0, physical (move q h) (G h) = physical q p) (v : ScoreSpace) :
    HasDerivAt (fun t : ℝ ↦ G (t • v))
      (speed q.2.1 q.2.2 p v * displacement q.2.1 q.2.2 p) 0 := by
  have hline : HasDerivAt (fun t : ℝ ↦ t • v) v 0 := by
    simpa using (hasDerivAt_id (0 : ℝ)).smul_const v
  have hG := hg.differentiableAt.hasFDerivAt.comp_hasDerivAt_of_eq 0 hline (by simp)
  let d := fderiv ℝ G 0 v
  have hpath : HasDerivAt (fun t : ℝ ↦ (t • v, G (t • v))) (v, d) 0 :=
    hline.prodMk hG
  have hQ := (observation_analytic q hp).differentiableAt.hasFDerivAt.comp_hasDerivAt_of_eq
    0 hpath (by simp [hz])
  have ht : Tendsto (fun t : ℝ ↦ t • v) (𝓝 0) (𝓝 0) := by
    simpa using hline.continuousAt.tendsto
  have h0 : HasDerivAt (fun _ : ℝ ↦ physical q p)
      (fderiv ℝ (observation q) (0, p) (v, d)) 0 :=
    hQ.congr_of_eventuallyEq ((ht.eventually he).mono fun _ h ↦ h.symm)
  have heq := h0.unique (hasDerivAt_const _ _)
  rw [show (v, d) = (v, (0 : ℝ)) + d • ((0, 1) : ScoreSpace × ℝ) by ext <;> simp,
    map_add, map_smul, smul_eq_mul, fixed_prob q hp v, column q hp] at heq
  have hD := slopeQ_pos q.2.1 q.2.2 hp
  unfold slopeQ at hD
  have hd : d = speed q.2.1 q.2.2 p v * displacement q.2.1 q.2.2 p := by
    unfold displacement
    rw [mul_neg, ← div_eq_mul_inv, ← neg_div, eq_div_iff hD.ne']
    apply mul_left_cancel₀ hs.ne'
    linarith only [heq]
  rw [← hd]
  exact hG

def slopeSpeed (a b p : ℝ) (v : ScoreSpace) (d : ℝ) :=
  d * (a - 1) * p ^ (a - 2) + v 2 * p ^ (a - 1) * log p +
  (-d * (b - 1) * (1 - p) ^ (b - 2) + v 3 * (1 - p) ^ (b - 1) * log (1 - p))

private theorem slope_deriv {g : ℝ → ℝ} {d : ℝ} (hg : HasDerivAt g d 0)
    (hz : g 0 = p) (hp : p ∈ Ioo (0 : ℝ) 1) (a b : ℝ) (v : ScoreSpace) :
    HasDerivAt (fun t : ℝ ↦ slopeQ (a + t * v 2) (b + t * v 3) (g t))
      (slopeSpeed a b p v d) 0 := by
  have hv (i : Fin 4) (x : ℝ) : HasDerivAt (fun t : ℝ ↦ x + t * v i - 1) (v i) 0 := by
    simpa using (((hasDerivAt_id' (0 : ℝ)).mul_const (v i)).const_add x).sub_const 1
  have hl := hg.rpow (hv 2 a) (by rw [hz]; exact hp.1)
  have hr := (hg.const_sub 1).rpow (hv 3 b) (by rw [hz]; exact sub_pos.mpr hp.2)
  unfold slopeQ
  simpa [Pi.add_def, hz, slopeSpeed, show a - 1 - 1 = a - 2 by ring,
    show b - 1 - 1 = b - 2 by ring] using hl.add hr

private theorem score_formula (a b : ℝ) {p : ℝ} (v : ScoreSpace) :
    -(v 1) - slopeSpeed a b p v (speed a b p v * displacement a b p) / slopeQ a b p =
      ⟪scoreVector a b p, v⟫ := by
  rw [vector_inner]
  simp only [slopeSpeed, speed, fullScore, projection, scaleScore, rightScore,
    leftScore, locationScore, contribution, displacement, slopeQ, sub_sub_cancel]
  simp only [div_eq_mul_inv, ← inv_pow]
  rw [add_comm ((1 - p) ^ (b - 1))]
  ring

/-- The derivative at a fixed physical observation includes the inverse CDF motion. -/
theorem logAt_deriv (hs : 0 < q.1.2) (hp : p ∈ Ioo (0 : ℝ) 1) (v : ScoreSpace) :
    HasDerivAt (fun t : ℝ ↦ logAt q p (t • v))
      ⟪scoreVector q.2.1 q.2.2 p, v⟫ 0 := by
  obtain ⟨G, hg, hz, he⟩ := local_formula hs hp
  have hG := inverse_speed hs hp hg hz (he.mono fun _ h ↦ h.1) v
  have hd := slope_deriv hG (by simp [hz]) hp q.2.1 q.2.2 v
  have h0 : slopeQ (q.2.1 + (0 : ℝ) * v 2) (q.2.2 + (0 : ℝ) * v 3) (G ((0 : ℝ) • v)) =
      slopeQ q.2.1 q.2.2 p := by simp [hz]
  have hlog := hd.log (by rw [h0]; exact (slopeQ_pos _ _ hp).ne')
  rw [h0] at hlog
  have hv : HasDerivAt (fun t : ℝ ↦ log q.1.2 + t * v 1) (v 1) 0 := by
    simpa using ((hasDerivAt_id' (0 : ℝ)).mul_const (v 1)).const_add (log q.1.2)
  rw [← score_formula _ _ (p := p) v]
  apply (hv.neg.sub hlog).congr_of_eventuallyEq
  have ht : Tendsto (fun t : ℝ ↦ t • v) (𝓝 0) (𝓝 0) := by
    have hc : Continuous (fun t : ℝ ↦ t • v) := by fun_prop
    simpa using hc.continuousAt (x := 0) |>.tendsto
  filter_upwards [ht.eventually he] with t hh
  exact hh.2.2

theorem logAt_fderiv (hs : 0 < q.1.2) (hp : p ∈ Ioo (0 : ℝ) 1) (v : ScoreSpace) :
    fderiv ℝ (logAt q p) 0 v = ⟪scoreVector q.2.1 q.2.2 p, v⟫ := by
  have hline : HasDerivAt (fun t : ℝ ↦ t • v) v 0 := by
    simpa using (hasDerivAt_id (0 : ℝ)).smul_const v
  exact ((logAt_analytic hs hp).differentiableAt.hasFDerivAt.comp_hasDerivAt_of_eq
    0 hline (by simp)).unique (logAt_deriv hs hp v)

variable {n : ℕ} {u : Fin n → ℝ}

def sampleLog (q : Chart) (u : Fin n → ℝ) (h : ScoreSpace) :=
  ∑ i, logAt q (u i) h

def totalScore (q : Chart) (u : Fin n → ℝ) :=
  ∑ i, scoreVector q.2.1 q.2.2 (u i)

/-- The actual extended likelihood is finite throughout a common neighborhood. -/
theorem sample_finite (hs : 0 < q.1.2) (hu : ∀ i, u i ∈ Ioo (0 : ℝ) 1) :
    ∀ᶠ h in 𝓝 0, (∀ i, 0 < density (physical q (u i)) (move q h)) ∧
      ∑ i, logE (physical q (u i)) (move q h) = (sampleLog q u h : EReal) := by
  have hi (i : Fin n) : ∀ᶠ h in 𝓝 0, 0 < density (physical q (u i)) (move q h) := by
    obtain ⟨_, _, _, he⟩ := local_formula hs (hu i)
    exact he.mono fun _ h ↦ h.2.1
  filter_upwards [eventually_all.mpr hi] with h hh
  refine ⟨hh, ?_⟩
  unfold sampleLog
  induction (Finset.univ : Finset (Fin n)) using Finset.induction_on with
  | empty => simp
  | @insert i s hi ih =>
    rw [Finset.sum_insert hi, Finset.sum_insert hi, ih, EReal.coe_add, logE,
      AffinityWindow.logL, ite_eq_right (hh i).ne']
    rfl

theorem sample_analytic (hs : 0 < q.1.2) (hu : ∀ i, u i ∈ Ioo (0 : ℝ) 1) :
    AnalyticAt ℝ (sampleLog q u) 0 :=
  Finset.analyticAt_fun_sum Finset.univ fun i _ ↦ logAt_analytic hs (hu i)

theorem sample_deriv (hs : 0 < q.1.2) (hu : ∀ i, u i ∈ Ioo (0 : ℝ) 1) (v : ScoreSpace) :
    HasDerivAt (fun t : ℝ ↦ sampleLog q u (t • v)) ⟪totalScore q u, v⟫ 0 := by
  rw [totalScore, sum_inner]
  exact HasDerivAt.fun_sum (u := Finset.univ) fun i _ ↦ logAt_deriv hs (hu i) v

abbrev Quadratic := ContinuousMultilinearMap ℝ (fun _ : Fin 2 ↦ ScoreSpace) ℝ

/-- A sample-specific quadratic term with a cubic error in the full four-dimensional norm. -/
theorem sample_taylor (hs : 0 < q.1.2) (hu : ∀ i, u i ∈ Ioo (0 : ℝ) 1) :
    ∃ B : Quadratic, ∃ C > (0 : ℝ), ∀ᶠ h in 𝓝 (0 : ScoreSpace),
      |sampleLog q u h - sampleLog q u 0 - ⟪totalScore q u, h⟫ - B (fun _ ↦ h)| ≤
        C * ‖h‖ ^ 3 := by
  obtain ⟨P, hP⟩ := sample_analytic hs hu
  have hlinear (h : ScoreSpace) : P 1 (fun _ ↦ h) = ⟪totalScore q u, h⟫ := by
    have hline : HasDerivAt (fun t : ℝ ↦ t • h) h 0 := by
      simpa using (hasDerivAt_id (0 : ℝ)).smul_const h
    exact (hP.hasFDerivAt.comp_hasDerivAt_of_eq 0 hline (by simp)).unique (sample_deriv hs hu h)
  obtain ⟨C, hC, hbound⟩ := (hP.isBigO_sub_partialSum_pow 3).exists_pos
  refine ⟨P 2, C, hC, ?_⟩
  filter_upwards [hbound.bound] with h hh
  simp only [zero_add, FormalMultilinearSeries.partialSum, Finset.sum_range_succ,
    Finset.sum_range_zero, hP.coeff_zero, hlinear, Real.norm_eq_abs,
    abs_of_nonneg (pow_nonneg (norm_nonneg h) 3)] at hh
  rw [sub_sub, sub_sub, ← add_assoc]
  exact hh

end Asymptotics.FKMLRegular
