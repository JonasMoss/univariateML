module

public import UnivariateML.Family.AE10GEV
public import UnivariateML.Family.W1GEV
public import UnivariateML.Generic.CX1Crossing
public import UnivariateML.Generic.W1Bounds
import Mathlib.Tactic

/-! Exact GEV crossings with scale or location held. -/

@[expose] public section

namespace UnivariateML.CX1GEVHeld

open Set Real Filter MeasureTheory
open scoped Topology

noncomputable section

private theorem factor_le_sinh {ξ u : ℝ} (hξ : |ξ| ≤ 1) (hu : 0 ≤ u) :
    EVGEV.distanceFactor ξ u ≤ sinh u := by
  by_cases hz : ξ = 0
  · simpa [EVGEV.distanceFactor, hz] using self_le_sinh_iff.mpr hu
  have hc : ConvexOn ℝ (Ici 0) sinh := by
    apply convexOn_of_deriv2_nonneg' (convex_Ici 0) differentiable_sinh.differentiableOn
      (by rw [Real.deriv_sinh]; exact differentiable_cosh.differentiableOn)
    intro v hv
    change 0 ≤ deriv (deriv sinh) v
    rw [Real.deriv_sinh, Real.deriv_cosh]
    exact sinh_nonneg_iff.mpr hv
  have ha := abs_pos.mpr hz
  have h := hc.2 (show u ∈ Ici (0 : ℝ) from hu)
    (show (0 : ℝ) ∈ Ici 0 from le_rfl) ha.le (sub_nonneg.mpr hξ)
    (show |ξ| + (1 - |ξ|) = 1 by ring)
  simp only [smul_eq_mul, mul_zero, add_zero, sinh_zero] at h
  rw [EVGEV.distanceFactor, if_neg hz]
  have he : sinh (ξ * u) / ξ = sinh (|ξ| * u) / |ξ| := by
    rcases le_total 0 ξ with hp | hn
    · rw [abs_of_nonneg hp]
    · rw [abs_of_nonpos hn, neg_mul, sinh_neg, neg_div_neg_eq]
  rw [he]
  exact (div_le_iff₀ ha).2 (by linarith only [h])

private theorem rate_bound {ξ u v d s w : ℝ} (hξ : ξ ∈ Icc (-1 : ℝ) 1)
    (hu : 0 ≤ u) (hd : 0 < d) (hs : 0 < s) (hw : 0 < w) (hw' : w ≤ 1/2)
    (hgap : d = 2 * s * exp (-ξ * v) * EVGEV.distanceFactor ξ u) :
    -log s + (1 + ξ) * (v + (2*w-1)*u) -
      (w * exp (v + u) + (1-w) * exp (v-u)) < -1 - log (w*d) := by
  let Z := EVGEV.distanceFactor ξ u
  have hZ : 0 < Z := by
    by_contra! h
    exact (mul_nonpos_of_nonneg_of_nonpos (by positivity)
      (show EVGEV.distanceFactor ξ u ≤ 0 from h)).not_gt (hgap ▸ hd)
  let C := w * exp u + (1-w)*exp (-u)
  have hw₁ : 0 < 1-w := by linarith
  have hC : 0 < C := by dsimp [C]; positivity
  have hcoef : (1 + ξ) * ((2*w-1)*u) ≤ 0 :=
    mul_nonpos_of_nonneg_of_nonpos (by linarith [hξ.1])
      (mul_nonpos_of_nonpos_of_nonneg (by linarith) hu)
  have hsz : 2 * Z < exp u := by
    dsimp [Z]
    have h := factor_le_sinh (abs_le.mpr hξ) hu
    rw [sinh_eq] at h
    linarith [exp_pos (-u)]
  have hdz : 2 * w * Z < C := by
    dsimp [C]
    nlinarith only [mul_lt_mul_of_pos_left hsz hw, mul_pos hw₁ (exp_pos (-u))]
  have hlog := log_lt_log (show 0 < 2 * w * Z by positivity) hdz
  rw [log_mul (by positivity) hZ.ne', log_mul two_ne_zero hw.ne'] at hlog
  have hnorm := log_le_sub_one_of_pos (mul_pos (exp_pos v) hC)
  rw [log_mul (exp_pos _).ne' hC.ne', log_exp] at hnorm
  have hl : log (w*d) = log w + log 2 + log s - ξ*v + log Z := by
    have he : d = 2 * s * exp (-ξ * v) * Z := hgap
    rw [log_mul hw.ne' hd.ne', he, log_mul (by positivity) hZ.ne',
      log_mul (by positivity) (exp_pos _).ne', log_mul two_ne_zero hs.ne', log_exp]
    ring
  have hsum : w * exp (v + u) + (1-w) * exp (v-u) = exp v * C := by
    dsimp [C]
    rw [exp_add, exp_sub, exp_neg]
    ring
  rw [hl, hsum]
  linarith only [hcoef, hlog, hnorm]

/-- At two distinct levels, if the smaller level has weight at most one half,
every strictly supported fit falls below the optimized reverse exponential.
The bound also includes the Gumbel seam and strictly supported shape minus one. -/
private theorem strict_weighted_pair {ξ x y w : ℝ} {p : ℝ × ℝ}
    (hξ : ξ ∈ Icc (-1 : ℝ) 1) (hxy : x < y) (hs : 0 < p.2)
    (hx : 0 < GEV.supportArg ξ x p) (hy : 0 < GEV.supportArg ξ y p)
    (hw : 0 < w) (hw' : w ≤ 1/2) :
    w * EVGEV.logCell ξ x p + (1-w) * EVGEV.logCell ξ y p <
      -1 - log (w*(y-x)) := by
  by_cases hz : ξ = 0
  · subst ξ
    let v := (-((x - p.1) / p.2) - (y - p.1) / p.2) / 2
    let u := (y - x) / (2 * p.2)
    have hu : 0 ≤ u := by dsimp [u]; positivity
    have hgap : y - x = 2 * p.2 * exp (-(0 : ℝ) * v) * EVGEV.distanceFactor 0 u := by
      simp [EVGEV.distanceFactor, u]
      field_simp
    have h₁ : v + u = -((x - p.1) / p.2) := by dsimp [v, u]; ring
    have h₂ : v - u = -((y - p.1) / p.2) := by dsimp [v, u]; ring
    have hlin : v + (2*w-1)*u =
        w * (-((x - p.1) / p.2)) + (1-w) * (-((y - p.1) / p.2)) := by
      rw [← h₁, ← h₂]; ring
    have hb := rate_bound hξ hu (sub_pos.mpr hxy) hs hw hw' hgap
    rw [h₁, h₂, hlin] at hb
    simp only [EVGEV.logCell, ite_true]
    convert hb using 1 <;> ring
  · let a := log (GEV.supportArg ξ x p) * (-1 / ξ)
    let b := log (GEV.supportArg ξ y p) * (-1 / ξ)
    let u := (a - b) / 2
    let v := (a + b) / 2
    have hu : 0 ≤ u := by
      have hxy' : 0 < (y - x) / p.2 := div_pos (sub_pos.mpr hxy) hs
      have hsupp : GEV.supportArg ξ y p - GEV.supportArg ξ x p =
          ξ * ((y - x) / p.2) := by unfold GEV.supportArg; ring
      rcases lt_or_gt_of_ne hz with hn | hp
      · have harg := mul_neg_of_neg_of_pos hn hxy'
        rw [← hsupp] at harg
        dsimp [u, a, b]
        exact div_nonneg (sub_nonneg.mpr (mul_le_mul_of_nonneg_right
          (log_le_log hy (by linarith)) (div_nonneg_of_nonpos (by norm_num) hn.le)))
          (by norm_num)
      · have harg := mul_pos hp hxy'
        rw [← hsupp] at harg
        dsimp [u, a, b]
        exact div_nonneg (sub_nonneg.mpr (mul_le_mul_of_nonpos_right
          (log_le_log hx (by linarith)) (div_nonpos_of_nonpos_of_nonneg (by norm_num) hp.le)))
          (by norm_num)
    have h₁ : v + u = a := by dsimp [v, u]; ring
    have h₂ : v - u = b := by dsimp [v, u]; ring
    have hax : exp (-(ξ * a)) = GEV.supportArg ξ x p := by
      rw [show -(ξ * a) = log (GEV.supportArg ξ x p) by dsimp [a]; field_simp,
        exp_log hx]
    have hby : exp (-(ξ * b)) = GEV.supportArg ξ y p := by
      rw [show -(ξ * b) = log (GEV.supportArg ξ y p) by dsimp [b]; field_simp,
        exp_log hy]
    have hgap : y - x = 2 * p.2 * exp (-ξ * v) * EVGEV.distanceFactor ξ u := by
      rw [EVGEV.distanceFactor, if_neg hz, sinh_eq]
      have ha' : -ξ * v + -(ξ * u) = -(ξ * a) := by dsimp [v, u]; ring
      have hb' : -ξ * v + ξ * u = -(ξ * b) := by dsimp [v, u]; ring
      have he : 2 * p.2 * exp (-ξ * v) *
          ((exp (ξ * u) - exp (-(ξ * u))) / 2 / ξ) =
          p.2 * (exp (-ξ * v + ξ * u) - exp (-ξ * v + -(ξ * u))) / ξ := by
        rw [exp_add, exp_add]; ring
      rw [he, ha', hb', hax, hby]
      unfold GEV.supportArg
      field_simp
      ring
    have hbnd := rate_bound hξ hu (sub_pos.mpr hxy) hs hw hw' hgap
    rw [h₁, h₂] at hbnd
    simp only [EVGEV.logCell, if_neg hz, rpow_def_of_pos hx, rpow_def_of_pos hy]
    change w * (-log p.2 + (-1 / ξ - 1) * log (GEV.supportArg ξ x p) - exp a) +
      (1-w)*(-log p.2 + (-1 / ξ - 1) * log (GEV.supportArg ξ y p) - exp b) < _
    convert hbnd using 1
    dsimp [v, u, a, b]
    field_simp
    ring

private def sample (r : ℝ) (i : Fin 4) : ℝ := if i = 0 then 0 else r

private def domain (r : ℝ) : Set (ℝ × ℝ) :=
  {q | q.1 ∈ Icc (-1 : ℝ) 1 ∧ (q.2,1) ∈ GEV.domain (sample r) q.1}

private def height (r : ℝ) (q : ℝ × ℝ) : ℝ := GEV.logLik (sample r) q.1 (q.2,1)

private theorem reverse_height (r m : ℝ) : height r (-1,m) = 3 * r - 4*m - 4 := by
  norm_num [height, GEV.logLik, GEV.supportArg, sample, Fin.sum_univ_succ]
  ring

private theorem reverse_feasible {r : ℝ} (hr : 0 ≤ r) : (-1,r-1) ∈ domain r := by
  refine ⟨by norm_num, one_pos, ?_⟩
  intro i
  simp only [ite_true, GEV.supportArg, sample, div_one]
  split <;> linarith

private theorem reverse_upper {r m : ℝ} (hm : (-1,m) ∈ domain r) :
    height r (-1,m) ≤ -r := by
  have h := hm.2.2 (1 : Fin 4)
  norm_num [sample, GEV.supportArg] at h
  rw [reverse_height]
  linarith

private theorem expand_cells (r : ℝ) (q : ℝ × ℝ) :
    height r q = EVGEV.logCell q.1 0 (q.2,1) + 3 * EVGEV.logCell q.1 r (q.2,1) := by
  change (∑ i : Fin 4, EVGEV.logCell q.1 (sample r i) (q.2,1)) = _
  norm_num [sample, Fin.sum_univ_four]
  ring

private theorem left_loses {q : ℝ × ℝ} (hq : q ∈ domain 4) (hq' : q.1 ≠ -1) :
    height 4 q < -4 := by
  have h₀ := hq.2.2 (0 : Fin 4)
  have h₁ := hq.2.2 (1 : Fin 4)
  norm_num [hq', sample] at h₀ h₁
  have h := strict_weighted_pair hq.1 (by norm_num : (0 : ℝ) < 4)
    one_pos h₀ h₁ (by norm_num : (0 : ℝ) < 1/4) (by norm_num)
  norm_num at h
  rw [expand_cells]
  linarith

private theorem left_endpoint_strict {q : ℝ × ℝ} (hq : q ∈ domain 4)
    (hne : q ≠ (-1,3)) : height 4 q < -4 := by
  by_cases hξ : q.1 = -1
  · obtain ⟨ξ,m⟩ := q
    change ξ = -1 at hξ
    subst ξ
    have hs := hq.2.2 (1 : Fin 4)
    norm_num [sample, GEV.supportArg] at hs
    have hm : m ≠ 3 := fun h ↦ hne (Prod.ext rfl h)
    have hlt : 3 < m := lt_of_le_of_ne (by linarith) hm.symm
    rw [reverse_height]
    linarith
  · exact left_loses hq hξ

private def cut : ℝ := -1 / (1 + exp (-1000) / 100)

private theorem cut_gt : -1 < cut := by
  unfold cut
  have h : 1 < 1 + exp (-(1000 : ℝ)) / 100 := by linarith [exp_pos (-(1000 : ℝ))]
  exact (lt_div_iff₀ (zero_lt_one.trans h)).2 (by linarith)

private theorem strip_loses {r : ℝ} (hr : r ∈ Icc 4 100)
    {q : ℝ × ℝ} (hq : q ∈ domain r) (hlo : -1 < q.1) (hhi : q.1 ≤ cut) :
    height r q < -r := by
  have hden : 0 < 1 + exp (-(1000 : ℝ)) / 100 := by positivity
  have hcut : cut < 0 := div_neg_of_neg_of_pos (by norm_num) hden
  have hneg := hhi.trans_lt hcut
  let a := -1 / q.1
  have ha : 1 < a := (lt_div_iff_of_neg hneg).2 (by linarith)
  have ha' : a ≤ 1 + exp (-1000) / 100 := (div_le_iff_of_neg hneg).2
    (by
      have h := (le_div_iff₀ hden).mp (show q.1 ≤ -1/(1 + exp (-1000) / 100) from hhi)
      linarith)
  have he : (-1 : ℝ) / a = q.1 := by simp [a, div_div_eq_mul_div]
  have h := hq.2.2 (1 : Fin 4)
  simp only [if_neg hlo.ne', sample, show (1 : Fin 4) ≠ 0 by decide, if_false] at h
  let δ := q.2 + a - r
  have hδ : 0 < δ := by
    have hprod := mul_pos (zero_lt_one.trans ha) h
    have haξ : a * q.1 = -1 := by dsimp [a]; field_simp [hneg.ne]
    unfold GEV.supportArg at hprod
    simp only [div_one, mul_add, mul_one, ← mul_assoc, haξ, neg_mul, one_mul] at hprod
    dsimp [δ]
    linarith
  have hm : r + δ - a = q.2 := by dsimp [δ]; ring
  have hl := W1GEV.held_sigma_losing_strip hr ha ha' hδ
  change height r (-1/a,r+δ-a) < height r (-1,r-1) at hl
  rw [he, hm, reverse_height] at hl
  rcases q with ⟨ξ,m⟩
  change height r (ξ,m) < -r
  linarith

private theorem usc_mul {X : Type*} [TopologicalSpace X] {D : Set X}
    {f g : X → ℝ} (hf : UpperSemicontinuousOn f D) (hg : UpperSemicontinuousOn g D)
    (hfn : ∀ x ∈ D, 0 ≤ f x) (hgn : ∀ x ∈ D, 0 ≤ g x) :
    UpperSemicontinuousOn (fun x ↦ f x * g x) D := by
  intro p hp b hb
  let h := fun e : ℝ ↦ (f p + e) * (g p + e)
  have hc : Continuous h := by unfold h; fun_prop
  have h0 : h 0 < b := by simpa [h] using hb
  have he := hc.continuousAt.eventually (Iio_mem_nhds h0)
  have hpos : ∀ᶠ e in 𝓝[>] (0 : ℝ), e ∈ Ioi 0 := self_mem_nhdsWithin
  obtain ⟨e, hp0, heb⟩ := (hpos.and (he.filter_mono nhdsWithin_le_nhds)).exists
  filter_upwards [hf p hp (f p + e) (lt_add_of_pos_right _ hp0),
    hg p hp (g p + e) (lt_add_of_pos_right _ hp0), self_mem_nhdsWithin]
    with q hqf hqg hq
  exact (mul_le_mul hqf.le hqg.le (hgn q hq)
    (add_nonneg (hfn p hp) hp0.le)).trans_lt heb

private theorem usc_prod {X ι : Type*} [TopologicalSpace X] {D : Set X}
    {f : ι → X → ℝ} (s : Finset ι) (hf : ∀ i ∈ s, UpperSemicontinuousOn (f i) D)
    (hn : ∀ i ∈ s, ∀ x ∈ D, 0 ≤ f i x) :
    UpperSemicontinuousOn (fun x ↦ ∏ i ∈ s, f i x) D := by
  classical
  induction s using Finset.induction_on with
  | empty =>
    simp only [Finset.prod_empty]
    exact continuous_const.continuousOn.upperSemicontinuousOn
  | @insert i s hi ih =>
    simp only [Finset.prod_insert hi]
    exact usc_mul (hf i (Finset.mem_insert_self ..))
      (ih (fun j hj ↦ hf j (Finset.mem_insert_of_mem hj))
        (fun j hj ↦ hn j (Finset.mem_insert_of_mem hj)))
      (hn i (Finset.mem_insert_self ..))
      (fun x hx ↦ Finset.prod_nonneg (fun j hj ↦ hn j (Finset.mem_insert_of_mem hj) x hx))

private def stdLik : ℝ × ℝ → ℝ :=
  JoinsGEV.heldScaleLikelihood (fun _ : Fin 1 ↦ 0) 1

private theorem stdLik_nonneg (p : ℝ × ℝ) : 0 ≤ stdLik p := by
  classical
  unfold stdLik JoinsGEV.heldScaleLikelihood
  split_ifs <;> positivity

private theorem likelihood_prod {n : ℕ} (x : Fin n → ℝ) {ξ m s : ℝ} (hs : 0 < s) :
    EVGEV.likelihood x (ξ,m,s) =
      (s⁻¹)^n * ∏ i, stdLik ((m - x i) / s, ξ) := by
  classical
  let u := fun i ↦ (m - x i) / s
  let z := fun _ : Fin 1 ↦ (0 : ℝ)
  have hu (i : Fin n) : (0 - u i) / 1 = (x i-m)/s := by unfold u; ring
  have ha (i : Fin n) : GEV.supportArg ξ 0 (u i,1) = GEV.supportArg ξ (x i) (m,s) := by
    unfold GEV.supportArg
    exact congrArg (fun d : ℝ ↦ 1 + ξ*d) (hu i)
  have hd (i : Fin n) : (u i,1) ∈ GEV.domain z ξ ↔
      (if ξ = -1 then 0 ≤ GEV.supportArg ξ (x i) (m,s)
        else 0 < GEV.supportArg ξ (x i) (m,s)) := by
    change (0 < (1 : ℝ) ∧ ∀ _ : Fin 1, (if ξ = -1 then 0 ≤ GEV.supportArg ξ 0 (u i,1)
      else 0 < GEV.supportArg ξ 0 (u i,1))) ↔ _
    simp only [zero_lt_one, true_and, ha, Fin.forall_fin_one]
  have hv (i : Fin n) :
      GEV.logLik z ξ (u i,1) = EVGEV.logCell ξ (x i) (m,s) + log s := by
    unfold GEV.logLik EVGEV.logCell
    simp only [Fin.sum_univ_one, z, log_one, neg_zero, hu, ha, Prod.snd, Prod.fst]
    split_ifs <;> ring
  change EVGEV.likelihood x (ξ,m,s) = (s⁻¹)^n * ∏ i, stdLik (u i,ξ)
  unfold EVGEV.likelihood
  dsimp only
  split_ifs with h
  · have he (i : Fin n) : stdLik (u i,ξ) = exp (EVGEV.logCell ξ (x i) (m,s)) * s := by
      change (if (u i,1) ∈ GEV.domain z ξ then exp (GEV.logLik z ξ (u i,1)) else 0) = _
      rw [if_pos ((hd i).mpr (h.2 i)), hv, exp_add, exp_log hs]
    simp only [he, Finset.prod_mul_distrib, Finset.prod_const, Finset.card_univ,
      Fintype.card_fin, ← exp_sum]
    change exp (GEV.logLik x ξ (m,s)) = (s⁻¹)^n * (exp (GEV.logLik x ξ (m,s)) * s^n)
    rw [inv_pow, mul_left_comm, inv_mul_cancel₀ (pow_ne_zero _ hs.ne'), mul_one]
  · have hbad : ∃ i, ¬ (u i,1) ∈ GEV.domain z ξ := by
      by_contra! he
      exact h ⟨hs, fun i ↦ (hd i).mp (he i)⟩
    obtain ⟨i,hi⟩ := hbad
    have hz : stdLik (u i,ξ) = 0 := if_neg hi
    rw [Finset.prod_eq_zero (Finset.mem_univ i) hz, mul_zero]

private theorem moving_usc {X : Type*} [TopologicalSpace X] {n : ℕ} {D : Set X}
    {x : X → Fin n → ℝ} {ξ m s : X → ℝ}
    (hx : ∀ i, ContinuousOn (fun p ↦ x p i) D)
    (hξ : ContinuousOn ξ D) (hm : ContinuousOn m D) (hs : ContinuousOn s D)
    (hfitted : ∀ p ∈ D, ξ p ∈ Icc (-1 : ℝ) 1)
    (hpos : ∀ p ∈ D, 0 < s p) :
    UpperSemicontinuousOn (fun p ↦ EVGEV.likelihood (x p) (ξ p,m p,s p)) D := by
  let A := fun p ↦ ((s p)⁻¹)^n
  let H := fun (i : Fin n) p ↦ stdLik ((m p - x p i) / s p, ξ p)
  let G := fun p ↦ A p * ∏ i, H i p
  have hG : UpperSemicontinuousOn G D := by
    apply usc_mul ((hs.inv₀ fun p hp ↦ (hpos p hp).ne').pow n).upperSemicontinuousOn
    · apply usc_prod
      · intro i _
        exact (JoinsGEV.held_scale_upperSemicontinuous _ one_pos).comp
          (((hm.sub (hx i)).div hs (fun p hp ↦ (hpos p hp).ne')).prodMk hξ)
          (fun p hp ↦ ⟨mem_univ _, hfitted p hp⟩)
      · intro i _ p _
        exact stdLik_nonneg _
    · intro p hp
      exact pow_nonneg (inv_nonneg.mpr (hpos p hp).le) _
    · intro p _
      exact Finset.prod_nonneg (fun _ _ ↦ stdLik_nonneg _)
  intro p hp d hd
  have he (q : X) (hq : q ∈ D) :
      EVGEV.likelihood (x q) (ξ q,m q,s q) = G q := likelihood_prod _ (hpos q hq)
  change EVGEV.likelihood (x p) (ξ p,m p,s p) < d at hd
  rw [he p hp] at hd
  filter_upwards [hG p hp d hd, self_mem_nhdsWithin] with q hq hqD
  change EVGEV.likelihood (x q) (ξ q,m q,s q) < d
  rwa [he q hqD]

private def likelihood (r : ℝ) (q : ℝ × ℝ) : ℝ := EVGEV.likelihood (sample r) (q.1,q.2,1)

private theorem path_usc :
    UpperSemicontinuousOn (fun p : ℝ × ℝ × ℝ ↦ likelihood p.1 p.2)
      ((univ : Set ℝ) ×ˢ (Icc (-1 : ℝ) 1 ×ˢ (univ : Set ℝ))) := by
  have hx (i : Fin 4) : Continuous (fun p : ℝ × ℝ × ℝ ↦ sample p.1 i) := by
    unfold sample
    split_ifs <;> fun_prop
  exact moving_usc (fun i ↦ (hx i).continuousOn)
    (continuous_fst.comp continuous_snd).continuousOn
    (continuous_snd.comp continuous_snd).continuousOn continuousOn_const
    (fun _ hp ↦ hp.2.1) (fun _ _ ↦ one_pos)

private theorem bounded_location {r : ℝ} (hr : r ∈ Icc 4 100)
    {q : ℝ × ℝ} (hq : q ∈ domain r) (h : -r ≤ height r q) :
    q.2 ∈ Icc (-exp 100) (exp 100) := by
  have h₀ := EVGEV.fitted_logDensity_envelopes hq.1 one_pos (hq.2.2 (0 : Fin 4))
  have h₁ := EVGEV.fitted_logDensity_envelopes hq.1 one_pos (hq.2.2 (1 : Fin 4))
  simp only [sample, if_pos rfl, show (1 : Fin 4) ≠ 0 by decide, if_false,
    Prod.snd, log_one, neg_zero, zero_add, Prod.fst, ite_true] at h₀ h₁
  have hh := h₁.1
  by_contra hn
  have he : exp 100 < |q.2| := by
    rw [mem_Icc, not_and_or] at hn
    rcases hn with hl | hu
    · exact (lt_neg.mp (lt_of_not_ge hl)).trans_le (neg_le_abs _)
    · exact (lt_of_not_ge hu).trans_le (le_abs_self _)
  have hh₀ := h₀.2.1 (by
    intro he'
    simp [← he'] at he
    exact (exp_pos _).not_gt he)
  rw [zero_sub, abs_neg] at hh₀
  have hlog := log_lt_log (exp_pos _) he
  rw [log_exp] at hlog
  have hl2 := log_le_sub_one_of_pos (by norm_num : 0 < (2 : ℝ))
  rw [expand_cells] at h
  linarith [hr.2]

private def weak : Set (ℝ × ℝ × ℝ) :=
  {p | p.1 ∈ Icc 4 100 ∧ cut ≤ p.2.1 ∧ p.2 ∈ domain p.1 ∧ -p.1 ≤ height p.1 p.2}

private theorem compact_weak : IsCompact weak := by
  let B : Set (ℝ × ℝ × ℝ) := Icc 4 100 ×ˢ (Icc cut 1 ×ˢ Icc (-exp 100) (exp 100))
  have hB : IsCompact B := isCompact_Icc.prod (isCompact_Icc.prod isCompact_Icc)
  have hsub : B ⊆ (univ : Set ℝ) ×ˢ (Icc (-1 : ℝ) 1 ×ˢ (univ : Set ℝ)) :=
    fun _ hp ↦ ⟨mem_univ _, ⟨cut_gt.le.trans hp.2.1.1,hp.2.1.2⟩, mem_univ _⟩
  let f := fun p : ℝ × ℝ × ℝ ↦ likelihood p.1 p.2 + -exp (-p.1)
  have hC : Continuous (fun p : ℝ × ℝ × ℝ ↦ -exp (-p.1)) := by fun_prop
  have hF : UpperSemicontinuousOn f B := (path_usc.mono hsub).add hC.continuousOn.upperSemicontinuousOn
  suffices he : weak = B ∩ f ⁻¹' Ici 0 by
    rw [he]
    exact hF.isCompact_inter_preimage_Ici hB 0
  ext p
  obtain ⟨r,ξ,m⟩ := p
  constructor
  · rintro ⟨hr,hcut,hd,hval⟩
    refine ⟨⟨hr,⟨hcut,hd.1.2⟩,bounded_location hr hd hval⟩,?_⟩
    change 0 ≤ likelihood r (ξ,m) + -exp (-r)
    have hh := exp_le_exp.mpr hval
    have hs := hd.2
    change (m,1) ∈ GEV.domain (sample r) ξ at hs
    rw [likelihood, EVGEV.likelihood, if_pos hs]
    change 0 ≤ exp (height r (ξ,m)) + -exp (-r)
    change exp (-r) ≤ exp (height r (ξ,m)) at hh
    linarith
  · rintro ⟨hp,hval⟩
    change 0 ≤ likelihood r (ξ,m) + -exp (-r) at hval
    have hpos : exp (-r) ≤ likelihood r (ξ,m) := by linarith
    have hs : (m,1) ∈ GEV.domain (sample r) ξ := by
      by_contra hn
      rw [likelihood, EVGEV.likelihood, if_neg hn] at hpos
      exact (exp_pos _).not_ge hpos
    rw [likelihood, EVGEV.likelihood, if_pos hs, exp_le_exp] at hpos
    exact ⟨hp.1,hp.2.1.1,⟨(hsub hp).2.1,hs⟩,hpos⟩

private def better : Set ℝ :=
  {r ∈ Icc 4 100 | ∃ q ∈ domain r, -r < height r q}

private theorem better_subset : better ⊆ Prod.fst '' weak := by
  rintro r ⟨hr,q,hq,hl⟩
  have hξ : -1 < q.1 := lt_of_le_of_ne hq.1.1 (by
    intro he
    rcases q with ⟨ξ,m⟩
    dsimp only at he
    subst ξ
    exact (reverse_upper hq).not_gt hl)
  have hc : cut ≤ q.1 := le_of_not_ge (fun h ↦ (strip_loses hr hq hξ h).not_gt hl)
  exact ⟨(r,q),⟨hr,hc,hq,hl.le⟩,rfl⟩

private theorem better_left {r : ℝ} (hr : r ∈ better) (h₄ : 4 < r) :
    ∃ t ∈ better, t < r := by
  obtain ⟨hr,q,hq,hl⟩ := hr
  have hξ : q.1 ≠ -1 := by
    intro he
    rcases q with ⟨ξ,m⟩
    dsimp only at he
    subst ξ
    exact (reverse_upper hq).not_gt hl
  have ht : 0 < GEV.supportArg q.1 r (q.2,1) := by
    simpa [hξ, sample] using hq.2.2 (1 : Fin 4)
  have h₀ := hq.2.2 (0 : Fin 4)
  simp only [hξ, if_false, sample, if_pos rfl] at h₀
  have hA : Continuous (fun t : ℝ ↦ GEV.supportArg q.1 t (q.2,1)) := by
    unfold GEV.supportArg
    fun_prop
  have hB : ContinuousAt (fun t : ℝ ↦ height t q) r := by
    simp_rw [expand_cells]
    let g := fun t : ℝ ↦ (q.1,q.2,(1 : ℝ),t)
    have hg : Continuous g := by unfold g; fun_prop
    have hcell : ContinuousAt (fun t : ℝ ↦ EVGEV.logCell q.1 t (q.2,1)) r :=
      ContinuousAt.comp (f := g) (x := r)
        (AE10GEV.logCell_analytic one_pos ht).continuousAt hg.continuousAt
    exact continuousAt_const.add (continuousAt_const.mul hcell)
  have he := (continuousAt_id.add hB).eventually
    (Ioi_mem_nhds (show 0 < (fun t : ℝ ↦ t + height t q) r by dsimp; linarith))
  have hf := hA.continuousAt.eventually (Ioi_mem_nhds ht)
  have hI : ∀ᶠ t in 𝓝[<] r, t ∈ Ioc 4 r := Ioc_mem_nhdsLT h₄
  have hLt : ∀ᶠ t in 𝓝[<] r, t ∈ Iio r := self_mem_nhdsWithin
  obtain ⟨t,htb,hts,hgain,hsupp⟩ := (hI.and
    (hLt.and ((he.and hf).filter_mono nhdsWithin_le_nhds))).exists
  have hdom : q ∈ domain t := by
    refine ⟨hq.1,one_pos,fun i ↦ ?_⟩
    simp only [hξ,if_false,sample]
    split <;> assumption
  exact ⟨t,⟨⟨htb.1.le,htb.2.trans hr.2⟩,q,hdom,by
    change 0 < t + height t q at hgain
    linarith⟩,hts⟩

/-- At scale one, the infimum of outliers in the bracket admitting a strict
improvement over the reverse exponential is interior. At that sample the
reverse exponential and a shape strictly above minus one both maximize. -/
theorem held_scale_crossing :
    let x := fun (r : ℝ) (i : Fin 4) ↦ if i = 0 then 0 else r
    let D := fun r ↦ {q : ℝ × ℝ | q.1 ∈ Icc (-1 : ℝ) 1 ∧ (q.2,1) ∈ GEV.domain (x r) q.1}
    let L := fun r (q : ℝ × ℝ) ↦ GEV.logLik (x r) q.1 (q.2,1)
    let rS := sInf {r ∈ Icc (4 : ℝ) 100 | ∃ q ∈ D r, -r < L r q}
    rS ∈ Ioo (4 : ℝ) 100 ∧ (-1,rS-1) ∈ D rS ∧
      IsMaxOn (L rS) (D rS) (-1,rS-1) ∧
      ∃ q ∈ D rS, -1 < q.1 ∧ IsMaxOn (L rS) (D rS) q := by
  dsimp only
  change sInf better ∈ Ioo (4 : ℝ) 100 ∧ (-1,sInf better-1) ∈ domain (sInf better) ∧ _
  have h₄ : (4 : ℝ) ∉ Prod.fst '' weak := by
    rintro ⟨⟨r,q⟩,h,rfl⟩
    exact (left_endpoint_strict h.2.2.1 (fun e ↦
      (cut_gt.trans_le h.2.1).ne' (congrArg Prod.fst e))).not_ge h.2.2.2
  have h₁₀₀ : (100 : ℝ) ∈ better := by
    obtain ⟨hs,hwin⟩ := W1GEV.held_sigma_upper_endpoint
    have hrev := (reverse_feasible (by norm_num : (0 : ℝ) ≤ 100)).2
    simp only [Prod.fst,Prod.snd,show (100 : ℝ)-1 = 99 by norm_num,sample] at hrev
    have hh := hwin 99 hrev
    change height 100 (-1,99) < height 100 (1,0) at hh
    rw [reverse_height] at hh
    exact ⟨by norm_num [mem_Icc],(1,0),⟨by norm_num,hs⟩,by linarith⟩
  have hproj : Prod.fst '' weak ⊆ Icc (4 : ℝ) 100 := by
    rintro r ⟨p,hp,h⟩
    rw [← h]
    exact hp.1
  obtain ⟨hr,hn,q,hq⟩ := CX1Crossing.first_improvement compact_weak better_subset hproj h₄ h₁₀₀ (fun _ ↦ better_left)
  have hface := reverse_feasible (by linarith [hr.1] : 0 ≤ sInf better)
  have hall (p : ℝ × ℝ) (hp : p ∈ domain (sInf better)) : height (sInf better) p ≤ -sInf better :=
    le_of_not_gt (fun h ↦ hn ⟨⟨hr.1.le,hr.2.le⟩,p,hp,h⟩)
  have hmax : IsMaxOn (height (sInf better)) (domain (sInf better)) (-1,sInf better-1) := by
    intro p hp
    change height (sInf better) p ≤ height (sInf better) (-1,sInf better-1)
    rw [reverse_height]
    linarith [hall p hp]
  exact ⟨hr,hface,hmax,q,hq.2.2.1,cut_gt.trans_le hq.2.1,
    fun p hp ↦ (hall p hp).trans hq.2.2.2⟩

/-- At any positive held scale, five occupied ordered levels give an a.e.
singleton. Every nonempty sample attains, including constants, and the
specified exceptional sample at held scale one has separated global winners. -/
theorem held_scale {n : ℕ} (hn : 0 < n) (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    {s : ℝ} (hs : 0 < s) :
    (5 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i j, i < j → x i < x j) →
      let y := AE5Lomax.expanded w x
      let S := EVGEV.domain y ∩ {p | p.2.2 = s}
      let L := fun q : EVGEV.Parameters ↦ GEV.logLik y q.1 q.2
      ∃! p, p ∈ S ∧ IsMaxOn L S p) ∧
    (∀ x : Fin n → ℝ,
      let y := AE5Lomax.expanded w x
      let S := EVGEV.domain y ∩ {p | p.2.2 = s}
      ∃ p ∈ S, IsMaxOn (fun q : EVGEV.Parameters ↦ GEV.logLik y q.1 q.2) S p) ∧
    (∀ m : ℝ,
      let y : Fin (Fintype.card (Σ i, Fin (w i))) → ℝ := fun _ ↦ m
      let S := EVGEV.domain y ∩ {p | p.2.2 = s}
      let L := fun q : EVGEV.Parameters ↦ GEV.logLik y q.1 q.2
      ∀ p, p ∈ S ∧ IsMaxOn L S p ↔ p = (-1,m-s,s)) ∧
    (let x := fun (r : ℝ) (i : Fin 4) ↦ if i = 0 then 0 else r
     let D := fun r ↦ {q : ℝ × ℝ | q.1 ∈ Icc (-1 : ℝ) 1 ∧ (q.2,1) ∈ GEV.domain (x r) q.1}
     let L := fun r (q : ℝ × ℝ) ↦ GEV.logLik (x r) q.1 (q.2,1)
     let rS := sInf {r ∈ Icc (4 : ℝ) 100 | ∃ q ∈ D r, -r < L r q}
     rS ∈ Ioo (4 : ℝ) 100 ∧ (-1,rS-1) ∈ D rS ∧
       IsMaxOn (L rS) (D rS) (-1,rS-1) ∧
       ∃ q ∈ D rS, -1 < q.1 ∧ IsMaxOn (L rS) (D rS) q) := by
  obtain ⟨ha,he,hc⟩ := AE10GEV.held_scale hn w hw hs
  exact ⟨ha,he,hc,held_scale_crossing⟩

private def locLo : ℝ := 1/10000
private def locSample (t : ℝ) : Fin 4 → ℝ := ![0,t,1,2-t]
private def loc (t : ℝ) : ℝ := 3*t/4
private def contact (t : ℝ) : ℝ := 2-t-loc t
private def locDomain (t : ℝ) : Set (ℝ × ℝ) :=
  {q | q.1 ∈ Icc (-1 : ℝ) 1 ∧ (loc t,q.2) ∈ GEV.domain (locSample t) q.1}
private def locHeight (t : ℝ) (q : ℝ × ℝ) : ℝ := GEV.logLik (locSample t) q.1 (loc t,q.2)
private def locFace (t : ℝ) : ℝ := -4 * log (contact t) - 4 + (3-3*t)/contact t

private theorem loc_contact_bounds {t : ℝ} (ht : t ∈ Icc locLo 1) :
    (1/4 : ℝ) ≤ contact t ∧ contact t ≤ 2 := by
  have h := ht.1
  norm_num [locLo] at h
  unfold contact loc
  constructor <;> linarith [ht.2]

private theorem loc_max {t : ℝ} (ht : t ∈ Icc locLo 1) (i : Fin 4) :
    locSample t i ≤ 2-t := by
  have h := ht.1
  norm_num [locLo] at h
  fin_cases i <;> norm_num [locSample] <;> linarith [ht.2]

private theorem loc_reverse_formula (t s : ℝ) :
    locHeight t (-1,s) = -4 * log s - 4 + (3-3*t)/s := by
  norm_num [locHeight, loc, locSample, GEV.logLik, GEV.supportArg, Fin.sum_univ_four]
  ring

private theorem loc_reverse_feasible {t : ℝ} (ht : t ∈ Icc locLo 1) :
    (-1,contact t) ∈ locDomain t := by
  have hc : 0 < contact t := (by norm_num : (0 : ℝ) < 1/4).trans_le (loc_contact_bounds ht).1
  refine ⟨by norm_num, hc, fun i ↦ ?_⟩
  simp only [Prod.fst,Prod.snd,ite_true]
  change 0 ≤ 1 + (-1 : ℝ) * ((locSample t i-loc t)/contact t)
  have hm : (locSample t i - loc t) / contact t ≤ 1 :=
    (div_le_iff₀ hc).2 (by simpa only [one_mul, contact] using sub_le_sub_right (loc_max ht i) (loc t))
  linarith

private theorem loc_reverse_upper {t S : ℝ} (ht : t ∈ Icc locLo 1)
    (hS : contact t ≤ S) :
    locHeight t (-1,S) ≤ locFace t - 4 * log (S/contact t) := by
  have hc : 0 < contact t := (by norm_num : (0 : ℝ) < 1/4).trans_le (loc_contact_bounds ht).1
  have hs := hc.trans_le hS
  have hfrac := div_le_div_of_nonneg_left (show 0 ≤ 3-3*t by linarith [ht.2]) hc hS
  rw [loc_reverse_formula, log_div hs.ne' hc.ne']
  unfold locFace
  linarith

private theorem loc_reverse_domination {t s : ℝ} (ht : t ∈ Icc locLo 1)
    (hq : (-1,s) ∈ locDomain t) : locHeight t (-1,s) ≤ locFace t := by
  have h := hq.2.2 (3 : Fin 4)
  norm_num [locSample, GEV.supportArg] at h
  have hqpos : 0 < s := hq.2.1
  have hdiv : (2-t-loc t)/s ≤ 1 := by linarith
  have hcs : contact t ≤ s := by simpa only [contact, one_mul] using (div_le_iff₀ hqpos).mp hdiv
  have hc : 0 < contact t := (by norm_num : (0 : ℝ) < 1/4).trans_le (loc_contact_bounds ht).1
  have hl := log_nonneg ((one_le_div hc).2 hcs)
  linarith [loc_reverse_upper ht hcs]

private theorem loc_left_wins :
    (1,1/100) ∈ locDomain locLo ∧ locFace locLo < locHeight locLo (1,1/100) := by
  have harg : ∀ i : Fin 4, 0 < GEV.supportArg 1 (locSample locLo i) (loc locLo,1/100) := by
    intro i
    fin_cases i <;> norm_num [GEV.supportArg, locSample, loc, locLo]
  refine ⟨⟨by norm_num, by norm_num, by simpa only [show (1 : ℝ) ≠ -1 by norm_num, if_false]
    using harg⟩, ?_⟩
  let u : ℝ := ((397/400)*(401/400)*(40397/400)*(80393/400))*(1/100)^2
  have hu : 0 < u := by norm_num [u]
  have hU : log u < 3/4 := by
    apply (log_lt_iff_lt_exp hu).2
    apply lt_of_lt_of_le _ (sum_le_exp_of_nonneg (by norm_num : (0 : ℝ) ≤ 3/4) 5)
    norm_num [u, Finset.sum_range_succ, Nat.factorial]
  have hlog : log u = log (397/400) + log (401/400) + log (40397/400) +
      log (80393/400) + 2*log (1/100) := by
    unfold u
    rw [log_mul (by norm_num) (by norm_num), log_mul (by norm_num) (by norm_num),
      log_mul (by norm_num) (by norm_num), log_mul (by norm_num) (by norm_num), log_pow]
    norm_num
  have hpoint : -4 < locHeight locLo (1,1/100) := by
    norm_num [locHeight, GEV.logLik, locSample, loc, locLo, GEV.supportArg,
      Fin.sum_univ_four, rpow_neg_one]
    linarith [hlog, hU]
  have hcontact : contact locLo = 79993/40000 := by norm_num [contact, loc, locLo]
  have hlow : (1/2 : ℝ) < log (contact locLo) := by
    rw [hcontact]
    have h := (W1Bounds.log_mem_Icc (show (1 : ℝ) ≤ 79993/40000 by norm_num) 1).1
    norm_num [Finset.sum_range_succ] at h
    linarith
  have hface : locFace locLo < -4 := by
    unfold locFace
    rw [hcontact] at hlow ⊢
    norm_num [locLo]
    linarith
  exact hface.trans hpoint

private theorem loc_right_loses {q : ℝ × ℝ} (hq : q ∈ locDomain 1) (hξ : q.1 ≠ -1) :
    locHeight 1 q < locFace 1 := by
  have h₀ := hq.2.2 (0 : Fin 4)
  have h₁ := hq.2.2 (1 : Fin 4)
  norm_num [locSample, hξ] at h₀ h₁
  have h := strict_weighted_pair hq.1 (by norm_num : (0 : ℝ) < 1)
    hq.2.1 h₀ h₁ (by norm_num : (0 : ℝ) < 1/4) (by norm_num)
  norm_num [loc] at h
  have he : locHeight 1 q = EVGEV.logCell q.1 0 (loc 1,q.2) +
      3*EVGEV.logCell q.1 1 (loc 1,q.2) := by
    change (∑ i : Fin 4, EVGEV.logCell q.1 (locSample 1 i) (loc 1,q.2)) = _
    norm_num [locSample, Fin.sum_univ_four]
    ring
  rw [he]
  norm_num [locFace, contact, loc]
  linarith

private theorem loc_small_scale_bound {t : ℝ} (ht : t ∈ Icc locLo 1)
    {q : ℝ × ℝ} (hq : q ∈ locDomain t) :
    EVGEV.logCell q.1 (locSample t 0) (loc t,q.2) ≤ 4*log q.2 + 112 := by
  have h₀ : (1/10000 : ℝ) ≤ t := ht.1
  have hloc : 0 < loc t := by unfold loc; linarith
  have hs : 0 < q.2 := hq.2.1
  have hleft : locSample t 0 < loc t := by simpa only [locSample, Matrix.cons_val_zero] using hloc
  have h := (EVGEV.fitted_logDensity_envelopes (p := (loc t,q.2)) (x := locSample t 0)
    hq.1 hs (hq.2.2 0)).2.2 5 hleft
  have h' : EVGEV.logCell q.1 (locSample t 0) (loc t,q.2) ≤
      -log q.2 + 7*log 7 - 5*log (loc t/q.2) := by
    simpa only [locSample, Matrix.cons_val_zero, Prod.fst, Prod.snd, sub_zero,
      Nat.cast_ofNat, show (5 : ℝ)+2=7 by norm_num] using h
  rw [log_div hloc.ne' hs.ne'] at h'
  have hm : (1 : ℝ) / 2^14 ≤ loc t := by unfold loc; norm_num; linarith only [h₀]
  have hlo := log_le_log (show (0 : ℝ) < 1/2^14 by positivity) hm
  rw [log_div one_ne_zero (by positivity), log_one, log_pow] at hlo
  norm_num at hlo
  linarith only [h', hlo, log_le_sub_one_of_pos (by norm_num : (0 : ℝ) < 7),
    log_le_sub_one_of_pos (by norm_num : (0 : ℝ) < 2)]

private theorem loc_bounded_scale {t : ℝ} (ht : t ∈ Icc locLo 1)
    {q : ℝ × ℝ} (hq : q ∈ locDomain t) (hval : locFace t ≤ locHeight t q) :
    q.2 ∈ Icc (exp (-130)) (exp 5) := by
  have hs : 0 < q.2 := hq.2.1
  have hc := loc_contact_bounds ht
  have hcpos : 0 < contact t := (by norm_num : (0 : ℝ) < 1/4).trans_le hc.1
  have hlog₂ := log_le_sub_one_of_pos (by norm_num : (0 : ℝ) < 2)
  have hface : -8 ≤ locFace t := by
    have h := div_nonneg (show 0 ≤ 3-3*t by linarith [ht.2]) hcpos.le
    unfold locFace
    linarith [log_le_log hcpos hc.2]
  let f := fun i : Fin 4 ↦ EVGEV.logCell q.1 (locSample t i) (loc t,q.2)
  have hcell (i : Fin 4) : f i ≤ -log q.2 + 2*log 2 :=
    (EVGEV.fitted_logDensity_envelopes (p := (loc t,q.2)) (x := locSample t i)
      hq.1 hs (hq.2.2 i)).1
  have hSum : -8 ≤ f 0+f 1+f 2+f 3 := by
    have h : -8 ≤ ∑ i, f i := hface.trans hval
    rwa [Fin.sum_univ_four] at h
  refine ⟨?_,?_⟩
  · by_contra! hsmall
    have hls := log_lt_log hs hsmall
    rw [log_exp] at hls
    have hlo : f 0 ≤ 4*log q.2 + 112 := loc_small_scale_bound ht hq
    linarith only [hSum,hls,hlo,hlog₂,hcell 1,hcell 2,hcell 3]
  · by_contra! hlarge
    have hl := log_lt_log (exp_pos _) hlarge
    rw [log_exp] at hl
    linarith only [hSum,hl,hlog₂,hcell 0,hcell 1,hcell 2,hcell 3]

private def collar : ℝ := exp (-10)/4
private def locCap : ℝ := 1 + log (1+collar/2)/2
private def locCut : ℝ := -1/locCap

private theorem collar_pos : 0 < collar := div_pos (exp_pos _) (by norm_num)
private theorem log_collar_pos : 0 < log (1+collar/2) := log_pos (by linarith [collar_pos])
private theorem loc_cap_gt : 1 < locCap := by unfold locCap; linarith [log_collar_pos]
private theorem loc_cut_gt : -1 < locCut :=
  (lt_div_iff₀ (zero_lt_one.trans loc_cap_gt)).2 (by linarith [loc_cap_gt])

private theorem loc_cell_bracket {a z : ℝ} (ha : 1 < a) (hz : 0 < z) :
    log a + (a-1)*log z - z^a + z ≤ (a-1)*(1+(1-z)*log z) := by
  have hexp := mul_le_mul_of_nonneg_left (add_one_le_exp ((a-1)*log z)) hz.le
  have he : z^a = z*exp ((a-1)*log z) := by
    rw [rpow_def_of_pos hz, show log z * a = log z + (a - 1) * log z by ring,
      exp_add, exp_log hz]
  rw [he]
  linarith [log_le_sub_one_of_pos (zero_lt_one.trans ha),
    show (a-1)*(1+(1-z)*log z) = (a-1)+(a-1)*log z-z*((a-1)*log z) by ring,
    show (z*(1+(a-1)*log z)) = z+z*((a-1)*log z) by ring]

private theorem loc_bracket_le_one {z : ℝ} (hz : 0 < z) : 1 + (1-z)*log z ≤ 1 := by
  have h : (1-z)*log z ≤ 0 := by
    rcases le_total z 1 with h | h
    · exact mul_nonpos_of_nonneg_of_nonpos (sub_nonneg.mpr h) (log_nonpos hz.le h)
    · exact mul_nonpos_of_nonpos_of_nonneg (sub_nonpos.mpr h) (log_nonneg h)
  linarith

private theorem loc_bracket_near {z : ℝ} (hz : 0 < z) (hz' : z ≤ exp (-10)) :
    1+(1-z)*log z ≤ -4 := by
  have hl := log_le_log hz hz'
  rw [log_exp] at hl
  have hhalf : z ≤ 1/2 := hz'.trans (by
    rw [exp_neg]
    have h := add_one_le_exp (10 : ℝ)
    exact (inv_le_iff_one_le_mul₀ (exp_pos (10 : ℝ))).2 (by linarith))
  have h := mul_le_mul_of_nonneg_left hl (show 0 ≤ 1-z by linarith)
  linarith

private theorem loc_strip_loses {t : ℝ} (ht : t ∈ Icc locLo 1)
    {q : ℝ × ℝ} (hq : q ∈ locDomain t) (hlo : -1 < q.1) (hhi : q.1 ≤ locCut) :
    locHeight t q < locFace t := by
  have hden : 0 < locCap := zero_lt_one.trans loc_cap_gt
  have hneg := hhi.trans_lt (div_neg_of_neg_of_pos (by norm_num) hden)
  let a := -1/q.1
  have ha : 1 < a := (lt_div_iff_of_neg hneg).2 (by linarith)
  have ha' : a ≤ locCap := (div_le_iff_of_neg hneg).2 (by simpa only [mul_comm] using (le_div_iff₀ hden).mp hhi)
  have hap := zero_lt_one.trans ha
  have hξ : (-1 : ℝ)/a = q.1 := by simp [a, div_div_eq_mul_div]
  have hinv : (-1 : ℝ)/q.1 = a := rfl
  have hs : 0 < q.2 := hq.2.1
  let S := a*q.2
  have hS : 0 < S := mul_pos hap hs
  let z := fun i : Fin 4 ↦ GEV.supportArg (-1) (locSample t i) (loc t,S)
  have harg (i : Fin 4) : GEV.supportArg q.1 (locSample t i) (loc t,q.2) = z i := by
    dsimp [z, S]
    rw [← hξ]
    unfold GEV.supportArg
    dsimp only
    ring
  have hz i : 0 < z i := by
    have h := hq.2.2 i
    rw [if_neg hlo.ne', harg] at h
    exact h
  have htop : z 3 = (S-contact t)/S := by
    norm_num [z, GEV.supportArg, locSample, contact]
    field_simp
    ring
  let δ := S-contact t
  have hδ : 0 < δ := by
    have h := hz 3
    rw [htop] at h
    simpa [δ] using (lt_div_iff₀ hS).mp h
  have hcs : contact t < S := by dsimp [δ] at hδ; linarith
  have hc := loc_contact_bounds ht
  have hcpos : 0 < contact t := (by norm_num : (0 : ℝ) < 1/4).trans_le hc.1
  have hlogS : log S = log a + log q.2 := log_mul hap.ne' hs.ne'
  let f (i : Fin 4) := EVGEV.logCell q.1 (locSample t i) (loc t,q.2)
  let g (i : Fin 4) := EVGEV.logCell (-1) (locSample t i) (loc t,S)
  have hL : locHeight t q = ∑ i, f i := rfl
  have hR : locHeight t (-1,S) = ∑ i, g i := rfl
  have hcell i : f i - g i ≤ (a-1)*(1+(1-z i)*log (z i)) := by
    have hg : g i = -log S - z i := by simp [g, EVGEV.logCell, z]
    have hf : f i = -log q.2 + (a-1)*log (z i) - (z i)^a := by
      simp only [f, EVGEV.logCell, if_neg hneg.ne, harg, hinv]
    rw [hf,hg,hlogS]
    linarith [loc_cell_bracket ha (hz i)]
  have hbasic i : f i - g i ≤ a-1 := by
    have h := mul_le_mul_of_nonneg_left (loc_bracket_le_one (hz i)) (sub_nonneg.mpr ha.le)
    exact (hcell i).trans (by simpa using h)
  have hbase := loc_reverse_upper ht hcs.le
  rw [hL, Fin.sum_univ_four] at ⊢
  rw [hR, Fin.sum_univ_four] at hbase
  by_cases hsmall : δ ≤ collar
  · have hfrac : z 3 ≤ exp (-10) := by
      rw [htop]
      change δ / S ≤ exp (-10)
      apply (div_le_iff₀ hS).2
      have hS' : (1/4 : ℝ) ≤ S := hc.1.trans hcs.le
      exact hsmall.trans (by
        unfold collar
        linarith [mul_le_mul_of_nonneg_left hS' (exp_pos (-10)).le])
    have h := mul_le_mul_of_nonneg_left (loc_bracket_near (hz 3) hfrac) (sub_nonneg.mpr ha.le)
    have hb := hcell 3
    have hn := log_nonneg ((one_le_div hcpos).2 hcs.le)
    linarith [hbasic 0, hbasic 1, hbasic 2]
  · have hrel : 1+collar/2 ≤ S/contact t := by
      apply (le_div_iff₀ hcpos).2
      have hB := mul_le_mul_of_nonneg_left hc.2 (show 0 ≤ collar/2 by linarith [collar_pos])
      dsimp [δ] at hsmall
      nlinarith
    have hl := log_le_log (show 0 < 1+collar/2 by linarith [collar_pos]) hrel
    unfold locCap at ha'
    linarith [hbasic 0, hbasic 1, hbasic 2, hbasic 3, log_collar_pos]

private theorem loc_sample_cont (i : Fin 4) :
    Continuous (fun t ↦ locSample t i) := by
  fin_cases i <;> simp only [locSample, Matrix.cons_val_zero, Matrix.cons_val_succ,
    Matrix.head_cons, Matrix.tail_cons] <;> fun_prop

private theorem loc_face_cont {t : ℝ} (ht : t ∈ Icc locLo 1) :
    ContinuousAt locFace t := by
  have hc : Continuous contact := by unfold contact loc; fun_prop
  have hd : contact t ≠ 0 := ((by norm_num : (0 : ℝ) < 1/4).trans_le
    (loc_contact_bounds ht).1).ne'
  unfold locFace
  exact ((continuousAt_const.mul (hc.continuousAt.log hd)).sub continuousAt_const).add
    ((by fun_prop : ContinuousAt (fun r : ℝ ↦ 3-3*r) t).div hc.continuousAt hd)

private def locWeak : Set (ℝ × ℝ × ℝ) :=
  {p | p.1 ∈ Icc locLo 1 ∧ locCut ≤ p.2.1 ∧ p.2 ∈ locDomain p.1 ∧
    locFace p.1 ≤ locHeight p.1 p.2}

private theorem loc_compact_weak : IsCompact locWeak := by
  let B : Set (ℝ × ℝ × ℝ) := Icc locLo 1 ×ˢ
    (Icc locCut 1 ×ˢ Icc (exp (-130)) (exp 5))
  have hB : IsCompact B := isCompact_Icc.prod (isCompact_Icc.prod isCompact_Icc)
  have hs (p : ℝ × ℝ × ℝ) (hp : p ∈ B) : 0 < p.2.2 := (exp_pos _).trans_le hp.2.2.1
  have hξ (p : ℝ × ℝ × ℝ) (hp : p ∈ B) : p.2.1 ∈ Icc (-1 : ℝ) 1 :=
    ⟨loc_cut_gt.le.trans hp.2.1.1,hp.2.1.2⟩
  let f (p : ℝ × ℝ × ℝ) := EVGEV.likelihood (locSample p.1) (p.2.1,loc p.1,p.2.2)
  have hm : Continuous loc := by unfold loc; fun_prop
  have hf : UpperSemicontinuousOn f B :=
    moving_usc (fun i ↦ ((loc_sample_cont i).comp continuous_fst).continuousOn)
      (continuous_fst.comp continuous_snd).continuousOn (hm.comp continuous_fst).continuousOn
      (continuous_snd.comp continuous_snd).continuousOn hξ hs
  let g (p : ℝ × ℝ × ℝ) := f p + -exp (locFace p.1)
  have hC : ContinuousOn (fun p : ℝ × ℝ × ℝ ↦ -exp (locFace p.1)) B := by
    intro p hp
    have ht : ContinuousAt (fun p : ℝ × ℝ × ℝ ↦ locFace p.1) p :=
      (loc_face_cont hp.1).comp continuous_fst.continuousAt
    exact (Real.continuous_exp.continuousAt.comp ht).neg.continuousWithinAt
  have hg : UpperSemicontinuousOn g B := hf.add hC.upperSemicontinuousOn
  suffices he : locWeak = B ∩ g ⁻¹' Ici 0 by
    rw [he]
    exact hg.isCompact_inter_preimage_Ici hB 0
  ext p
  obtain ⟨t,ξ,s⟩ := p
  constructor
  · rintro ⟨ht,hξc,hd,hval⟩
    refine ⟨⟨ht,⟨hξc,hd.1.2⟩,loc_bounded_scale ht hd hval⟩,?_⟩
    have hh := exp_le_exp.mpr hval
    have hsup := hd.2
    change (loc t,s) ∈ GEV.domain (locSample t) ξ at hsup
    change 0 ≤ EVGEV.likelihood (locSample t) (ξ,loc t,s) + -exp (locFace t)
    rw [EVGEV.likelihood, if_pos hsup]
    exact sub_nonneg.mpr hh
  · rintro ⟨hp,hval⟩
    change 0 ≤ EVGEV.likelihood (locSample t) (ξ,loc t,s) + -exp (locFace t) at hval
    have hv := sub_nonneg.mp hval
    have he : (loc t,s) ∈ GEV.domain (locSample t) ξ := by
      by_contra hn
      rw [EVGEV.likelihood, if_neg hn] at hv
      exact (exp_pos _).not_ge hv
    rw [EVGEV.likelihood, if_pos he, exp_le_exp] at hv
    exact ⟨hp.1,hp.2.1.1,⟨hξ _ hp,he⟩,hv⟩

private def locBetter : Set ℝ :=
  {t ∈ Icc locLo 1 | ∃ q ∈ locDomain t, locFace t < locHeight t q}

private theorem loc_better_shape {t : ℝ} (ht : t ∈ Icc locLo 1)
    {q : ℝ × ℝ} (hq : q ∈ locDomain t) (hl : locFace t < locHeight t q) :
    -1 < q.1 := by
  apply lt_of_le_of_ne hq.1.1
  intro h
  rcases q with ⟨ξ,s⟩
  change (-1 : ℝ) = ξ at h
  subst ξ
  exact (loc_reverse_domination ht hq).not_gt hl

private theorem loc_better_subset : locBetter ⊆ Prod.fst '' locWeak := by
  rintro t ⟨ht,q,hq,hgain⟩
  have hshape := loc_better_shape ht hq hgain
  have hc : locCut ≤ q.1 := le_of_not_ge (fun h ↦ (loc_strip_loses ht hq hshape h).not_gt hgain)
  exact ⟨(t,q),⟨ht,hc,hq,hgain.le⟩,rfl⟩

private theorem loc_better_right (t : ℝ) (ht : t ∈ locBetter) (ht₁ : t < 1) :
    ∃ u ∈ locBetter, t < u := by
  obtain ⟨ht,q,hq,hgain⟩ := ht
  have hshape := loc_better_shape ht hq hgain
  let G (i : Fin 4) (u : ℝ) := GEV.supportArg q.1 (locSample u i) (loc u,q.2)
  have hA i : Continuous (G i) := by
    unfold G GEV.supportArg loc
    simp only [Prod.snd, Prod.fst]
    have := loc_sample_cont i
    have hq' := hq.2.1.ne'
    fun_prop
  have hP i : 0 < G i t := by
    simpa only [if_neg hshape.ne'] using hq.2.2 i
  have hL : ContinuousAt (fun u ↦ locHeight u q) t := by
    have hcell (i : Fin 4) :
        ContinuousAt (fun u ↦ EVGEV.logCell q.1 (locSample u i) (loc u,q.2)) t := by
      let a (u : ℝ) := (q.1,loc u,q.2,locSample u i)
      have ha : Continuous a := by
        unfold a loc
        have := loc_sample_cont i
        fun_prop
      exact ContinuousAt.comp (f := a) (x := t)
        (AE10GEV.logCell_analytic hq.2.1 (hP i)).continuousAt ha.continuousAt
    change ContinuousAt (fun u ↦ ∑ i, EVGEV.logCell q.1 (locSample u i) (loc u,q.2)) t
    simp_rw [Fin.sum_univ_four]
    exact (((hcell 0).add (hcell 1)).add (hcell 2)).add (hcell 3)
  have hcont := hL.sub (loc_face_cont ht)
  have hg := hcont.eventually (Ioi_mem_nhds (show 0 < locHeight t q-locFace t from sub_pos.mpr hgain))
  have ha : ∀ᶠ u in 𝓝 t, ∀ i, 0 < G i u :=
    Filter.eventually_all.mpr (fun i ↦ (hA i).continuousAt.eventually (Ioi_mem_nhds (hP i)))
  have hI : ∀ᶠ u in 𝓝[>] t, u ∈ Ico t 1 := Ico_mem_nhdsGT ht₁
  have hGt : ∀ᶠ u in 𝓝[>] t, u ∈ Ioi t := self_mem_nhdsWithin
  obtain ⟨u,hu,hlt,hd,hs⟩ := (hI.and
    (hGt.and ((hg.and ha).filter_mono nhdsWithin_le_nhds))).exists
  refine ⟨u,⟨⟨ht.1.trans hu.1,hu.2.le⟩,q,⟨hq.1,hq.2.1,?_⟩,?_⟩,hlt⟩
  · intro i
    exact ite_eq_right hshape.ne' ▸ hs i
  · exact sub_pos.mp hd

/-- At the last strict improvement over the held-location contact branch,
the exact moving sample has a contact global winner and a separated
global winner with shape above minus one. -/
theorem held_location_crossing :
    let x := fun t : ℝ ↦ (![0,t,1,2-t] : Fin 4 → ℝ)
    let m := fun t : ℝ ↦ 3*t/4
    let S := fun t : ℝ ↦ 2-t-m t
    let R := fun t : ℝ ↦ -4 * log (S t) - 4 + (3-3*t)/S t
    let D := fun t ↦ {q : ℝ × ℝ | q.1 ∈ Icc (-1 : ℝ) 1 ∧ (m t,q.2) ∈ GEV.domain (x t) q.1}
    let L := fun t (q : ℝ × ℝ) ↦ GEV.logLik (x t) q.1 (m t,q.2)
    let tL := sSup {t ∈ Icc (1/10000 : ℝ) 1 | ∃ q ∈ D t, R t < L t q}
    tL ∈ Ioo (1/10000 : ℝ) 1 ∧ (-1,S tL) ∈ D tL ∧
      IsMaxOn (L tL) (D tL) (-1,S tL) ∧
      ∃ q ∈ D tL, -1 < q.1 ∧ IsMaxOn (L tL) (D tL) q := by
  dsimp only
  change sSup locBetter ∈ Ioo locLo 1 ∧ (-1,contact (sSup locBetter)) ∈ locDomain (sSup locBetter) ∧ _
  have hlo : locLo ∈ locBetter := by
    exact ⟨⟨le_rfl, by norm_num [locLo]⟩, (1,1/100), loc_left_wins.1, loc_left_wins.2⟩
  have hhi : (1 : ℝ) ∉ Prod.fst '' locWeak := by
    rintro ⟨⟨t,q⟩,h,rfl⟩
    exact (loc_right_loses h.2.2.1 ((loc_cut_gt.trans_le h.2.1).ne')).not_ge h.2.2.2
  have hproj : Prod.fst '' locWeak ⊆ Icc locLo 1 := by
    rintro t ⟨p,hp,h⟩
    rw [← h]
    exact hp.1
  obtain ⟨ht,hn,q,hq⟩ := CX1Crossing.last_improvement loc_compact_weak loc_better_subset hproj hlo hhi loc_better_right
  have ht' : sSup locBetter ∈ Icc locLo 1 := ⟨ht.1.le,ht.2.le⟩
  have hface := loc_reverse_feasible ht'
  have hall (p : ℝ × ℝ) (hp : p ∈ locDomain (sSup locBetter)) :
      locHeight (sSup locBetter) p ≤ locFace (sSup locBetter) :=
    le_of_not_gt (fun h ↦ hn ⟨ht',p,hp,h⟩)
  have hmax : IsMaxOn (locHeight (sSup locBetter)) (locDomain (sSup locBetter))
      (-1,contact (sSup locBetter)) := by
    intro p hp
    change locHeight (sSup locBetter) p ≤ locHeight (sSup locBetter) (-1, contact (sSup locBetter))
    rw [loc_reverse_formula]
    exact hall p hp
  exact ⟨ht,hface,hmax,q,hq.2.2.1,loc_cut_gt.trans_le hq.2.1,
    fun p hp ↦ (hall p hp).trans hq.2.2.2⟩

/-- At fixed location, five occupied ordered levels give an a.e. singleton
whenever attained. This includes slack and contact on the reverse branch,
and the exact moving-location transition gives distinct global winners. -/
theorem held_location {n : ℕ} (hn : 0 < n) (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    (m : ℝ) :
    (5 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i j, i < j → x i < x j) →
      let y := AE5Lomax.expanded w x
      let S := EVGEV.domain y ∩ {p | p.2.1 = m}
      let L := fun q : EVGEV.Parameters ↦ GEV.logLik y q.1 q.2
      (∃ p ∈ S, IsMaxOn L S p) → ∃! p, p ∈ S ∧ IsMaxOn L S p) ∧
    (∀ x : Fin n → ℝ,
      let y := AE5Lomax.expanded w x
      let k := Frechet.minimumCount (GEV.lowerGaps y m)
      let S : Set (ℝ × ℝ) := {p | p.1 ∈ Icc (-1 : ℝ) 1 ∧ (m,p.2) ∈ GEV.domain y p.1}
      let L := fun p : ℝ × ℝ ↦ GEV.logLik y p.1 (m,p.2)
      (∃ p ∈ S, IsMaxOn L S p) ↔
        (∃ i, y i < m) ∨ 2*k < Fintype.card (Σ i, Fin (w i)) ∨
          ((∀ i, m ≤ y i) ∧ Fintype.card (Σ i, Fin (w i)) = 2*k ∧
            ∃ d > 0, ∀ i, m < y i → y i-m=d)) ∧
    (let x := fun t : ℝ ↦ (![0,t,1,2-t] : Fin 4 → ℝ)
     let m := fun t : ℝ ↦ 3*t/4
     let S := fun t : ℝ ↦ 2-t-m t
     let R := fun t : ℝ ↦ -4 * log (S t) - 4 + (3-3*t)/S t
     let D := fun t ↦ {q : ℝ × ℝ | q.1 ∈ Icc (-1 : ℝ) 1 ∧ (m t,q.2) ∈ GEV.domain (x t) q.1}
     let L := fun t (q : ℝ × ℝ) ↦ GEV.logLik (x t) q.1 (m t,q.2)
     let tL := sSup {t ∈ Icc (1/10000 : ℝ) 1 | ∃ q ∈ D t, R t < L t q}
     tL ∈ Ioo (1/10000 : ℝ) 1 ∧ (-1,S tL) ∈ D tL ∧
       IsMaxOn (L tL) (D tL) (-1,S tL) ∧
       ∃ q ∈ D tL, -1 < q.1 ∧ IsMaxOn (L tL) (D tL) q) :=
  ⟨(AE10GEV.held_location hn w hw m).1,(AE10GEV.held_location hn w hw m).2,
    held_location_crossing⟩

end

end UnivariateML.CX1GEVHeld

end
