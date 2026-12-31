module

public import UnivariateML.Generic.ArbReplay
public import UnivariateML.Family.ShapeFacesShiftedGompertz
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Shifted Gompertz held and boundary joint certificates

## Deviations

The input rationals represent the original data and held parameters. Strict signs
are required at the positive cuts. Invalid inputs and deferrals are external.
-/

@[expose] public section
namespace UnivariateML.ShiftedGompertzCheck

open Set Real Generic.RationalExp Generic.ArbReplay ShapeFacesShiftedGompertz

variable {n : ℕ} {x : Fin n → ℚ} {b : ℚ} {e : Fin n → ExpBall} {out : Option ℕ}

def data (x : Fin n → ℚ) (i : Fin n) : ℝ := x i

def term (t v : ℚ) := (1-v) / (1+t*(1-v)) - v

def score (e : Fin n → ExpBall) (q : ℚ) : Box :=
  ⟨∑ i, term q (min 1 (e i).value.hi), ∑ i, term q (e i).value.lo⟩

def Accept (x : Fin n → ℚ) (b : ℚ) (e : Fin n → ExpBall) (out : Option ℕ) :=
  0 < n ∧ 0 < b ∧ (∀ i, 0 ≤ x i ∧ (e i).Valid (-b * x i)) ∧ Cuts (score e) out

instance (x : Fin n → ℚ) (b : ℚ) (e : Fin n → ExpBall) (out : Option ℕ) :
    Decidable (Accept x b e out) := by unfold Accept; infer_instance

private noncomputable def f (t v : ℝ) := (1-v) / (1+t*(1-v)) - v

private theorem mono {t v w : ℝ} (ht : 0 ≤ t) (le : v ≤ w) (hw : w ≤ 1) :
    f t w ≤ f t v := by
  have pos (u : ℝ) (hu : u ≤ 1) : 0 < 1+t*(1-u) :=
    add_pos_of_pos_of_nonneg zero_lt_one (mul_nonneg ht (sub_nonneg.mpr hu))
  exact sub_le_sub ((div_le_div_iff₀ (pos w hw) (pos v (le.trans hw))).mpr
    (by linarith)) le

private theorem enclosure (hx : ∀ i, 0 ≤ data x i) (hb : (0 : ℝ) < b)
    (he : ∀ i, (e i).Valid (-b * x i)) (q : ℚ) (hq : 0 < q) :
    (score e q).Has (shapeScore (data x) b q) := by
  have eq : shapeScore (data x) b q = ∑ i, f q (exp (-(b : ℝ) * data x i)) := by
    simp only [f,shapeScore,survivalSum,Finset.sum_sub_distrib]
  have bound (i) := ExpBall.sound (he i)
  simp only [Box.Has,mem_Icc,Rat.cast_mul,Rat.cast_neg] at bound
  have hq' := (Rat.cast_pos (K := ℝ)).mpr hq
  have one (i) : exp (-(b : ℝ) * data x i) ≤ 1 :=
    exp_le_one_iff.mpr (mul_nonpos_of_nonpos_of_nonneg (neg_nonpos.mpr hb.le) (hx i))
  rw [eq]
  unfold Box.Has score
  simp only [mem_Icc, Rat.cast_sum]
  constructor <;> apply Finset.sum_le_sum <;> intro i _
  · have h := mono hq'.le (le_min (one i) (bound i).2) (min_le_left _ _)
    simpa [term,f,data] using h
  · simpa [term,f,data] using mono hq'.le (bound i).1 (one i)

theorem Accept.correct (ok : Accept x b e out) :
    ∃ t ∈ Ici (0 : ℝ), IsMaxOn (logLik (data x) b) (Ici 0) t ∧
      (∀ u ∈ Ici (0 : ℝ), IsMaxOn (logLik (data x) b) (Ici 0) u → u = t) ∧ Result out t := by
  obtain ⟨hn,hb,h,cut⟩ := ok
  have hp : (0 : ℝ) < b := Rat.cast_pos.mpr hb
  have hx (i) : 0 ≤ data x i := Rat.cast_nonneg.mpr (h i).1
  obtain ⟨t,ht,best,uniq,zero,root⟩ := held_rate_score hn hx hp
  have anti : AntitoneOn (shapeScore (data x) b) (Ici 0) := by
    intro r hr s _ le
    unfold shapeScore
    refine sub_le_sub ?_ le_rfl
    apply Finset.sum_le_sum
    intro i _
    have u : 0 ≤ 1 - exp (-(b : ℝ) * data x i) :=
      sub_nonneg.mpr (exp_le_one_iff.mpr (mul_nonpos_of_nonpos_of_nonneg (by linarith) (hx i)))
    exact div_le_div_of_nonneg_left u
      (add_pos_of_pos_of_nonneg zero_lt_one (mul_nonneg hr u))
      (add_le_add_right (mul_le_mul_of_nonneg_right le u) _)
  have atMax : shapeScore (data x) b t ≤ 0 := by
    rcases (show 0 ≤ t from ht).eq_or_lt with eq|pos
    · have hz := zero.mp eq.symm
      rw [← eq]
      simp [shapeScore,Finset.sum_sub_distrib,survivalSum]
      simp only [survivalSum,neg_mul] at hz
      linarith
    exact (root pos).le
  refine ⟨t,ht,best,uniq,cut.sound ht (enclosure hx hp (fun i ↦ (h i).2)) ?_⟩
  intro z hz
  constructor
  · intro pos
    exact lt_of_not_ge fun le ↦ pos.not_ge ((anti ht hz.le le).trans atMax)
  · intro neg
    exact lt_of_not_ge fun le ↦ neg.not_ge
      ((root (hz.trans_le le)).ge.trans (anti hz.le ht le))

open Generic.Binary64

abbrev Probes (n : ℕ) := Option ((Fin n → ExpBall) × (Fin n → ExpBall))

/-- The elementary bounds retain accuracy for tiny z even if the proposal
rounds across one. Missing or invalid proposals contribute no information. -/
def survival (z : ℚ) (p : Option ExpBall) : Box :=
  let a : Box := match p with
    | none => ⟨0,1⟩
    | some e => if e.Valid (-z) then e.value else ⟨0,1⟩
  ⟨max (max 0 (1-z)) a.lo, min (z+1)⁻¹ a.hi⟩

private theorem survival_bounds (z : ℚ) (hz : 0 ≤ z) (p : Option ExpBall) :
    let v := survival z p
    0 ≤ (v.lo : ℝ) ∧ v.Has (exp (-↑z)) ∧ (v.hi : ℝ) ≤ 1 := by
  have h : (0 : ℝ) ≤ z := by exact_mod_cast hz
  have basic : (⟨0,1⟩ : Box).Has (exp (-↑z)) := by
    simpa [Box.Has] using And.intro (exp_pos (-(z : ℝ))).le
      (exp_le_one_iff.mpr (neg_nonpos.mpr h))
  suffices ∀ a : Box, a.Has (exp (-↑z)) →
      0 ≤ ((max (max 0 (1-z)) a.lo : ℚ) : ℝ) ∧
      (⟨max (max 0 (1-z)) a.lo, min (z+1)⁻¹ a.hi⟩ : Box).Has (exp (-↑z)) ∧
      ((min (z+1)⁻¹ a.hi : ℚ) : ℝ) ≤ 1 by
    cases p with
    | none => exact this _ basic
    | some e =>
      by_cases he : e.Valid (-z)
      · simpa [survival,he] using this _ (show e.value.Has (exp (-↑z)) by
          simpa using ExpBall.sound he)
      · simpa [survival,he] using this _ basic
  intro a ha
  simp only [Box.Has,mem_Icc,Rat.cast_max,Rat.cast_min,Rat.cast_zero,Rat.cast_one,
    Rat.cast_add,Rat.cast_sub,Rat.cast_inv]
  have hp : (0 : ℝ) < z+1 := by positivity
  refine ⟨le_max_of_le_left (le_max_left _ _),⟨max_le (max_le (exp_pos _).le
    (by linarith [add_one_le_exp (-(z : ℝ))])) ha.1,le_min ?_ ha.2⟩,
    min_le_of_left_le (inv_le_one_of_one_le₀ (by linarith))⟩
  rw [exp_neg]
  exact inv_anti₀ hp (add_one_le_exp _)

def correction (x a u : ℚ) := x*u*(1+(1+a*(1-u))⁻¹)

private noncomputable def g (x a u : ℝ) := x*u*(1+(1+a*(1-u))⁻¹)

private theorem increasing {x a u v : ℝ} (hx : 0 ≤ x) (ha : 0 ≤ a)
    (hu : 0 ≤ u) (le : u ≤ v) (hv : v ≤ 1) : g x a u ≤ g x a v := by
  have h : 0 < 1+a*(1-v) := by have := sub_nonneg.mpr hv; positivity
  have d : 1+a*(1-v) ≤ 1+a*(1-u) := by gcongr
  have := h.trans_le d
  exact mul_le_mul (mul_le_mul_of_nonneg_left le hx)
    (add_le_add_right (inv_anti₀ h d) _) (by positivity) (mul_nonneg hx (hu.trans le))

def probe (p : Probes n) (out : Option ℕ) (q : ℚ) (i : Fin n) :=
  p.map fun pair ↦ if q = edge (out.getD stop - 1) then pair.1 i else pair.2 i

def rateBox (x : Fin n → ℚ) (a : ℚ) (p : Probes n) (out : Option ℕ) (q : ℚ) : Box :=
  let v i := survival (q*x i) (probe p out q i)
  let base := n/q - ∑ i, x i
  ⟨base + a * ∑ i, correction (x i) a (v i).lo,
   base + a * ∑ i, correction (x i) a (v i).hi⟩

variable {a : ℚ} {p : Probes n}

private theorem rate_bounds (hx : ∀ i, 0 ≤ x i) (ha : (0 : ℝ) ≤ a)
    (q : ℚ) (hq : 0 < q) :
    (rateBox x a p out q).Has (rateScore (data x) a q) := by
  have h (i) := survival_bounds (q*x i) (mul_nonneg hq.le (hx i)) (probe p out q i)
  simp only [Box.Has,mem_Icc,Rat.cast_mul,← neg_mul] at h
  simp only [rateBox,Box.Has,mem_Icc,rateScore,rateCorrection,data,correction,
    Rat.cast_add,Rat.cast_mul,Rat.cast_sum,Rat.cast_sub,Rat.cast_inv,Rat.cast_one,
    Rat.cast_div,Rat.cast_natCast]
  constructor <;> apply add_le_add le_rfl <;> apply mul_le_mul_of_nonneg_left _ ha <;>
    apply Finset.sum_le_sum <;> intro i _
  · exact increasing (Rat.cast_nonneg.mpr (hx i)) ha (h i).1 (h i).2.1.1
      ((h i).2.1.2.trans (h i).2.2)
  · exact increasing (Rat.cast_nonneg.mpr (hx i)) ha (exp_pos _).le (h i).2.1.2 (h i).2.2

def Rate (x : Fin n → ℚ) (a : ℚ) (p : Probes n) (out : Option ℕ) :=
  0 < n ∧ 0 ≤ a ∧ (∀ i, 0 ≤ x i) ∧ 0 < ∑ i, x i ∧ Cuts (rateBox x a p out) out

instance : Decidable (Rate x a p out) := by unfold Rate; infer_instance

theorem Rate.correct (ok : Rate x a p out) :
    ∃ t > (0 : ℝ), Result out t ∧
      ∀ u > 0, u ≠ t → logLik (data x) u a < logLik (data x) t a := by
  obtain ⟨hn,ha,hx,hs,cut⟩ := ok
  have ha' : (0 : ℝ) ≤ a := Rat.cast_nonneg.mpr ha
  have hs' : 0 < ∑ i, data x i := by simpa [data] using (Rat.cast_pos (K := ℝ)).mpr hs
  obtain ⟨anti,⟨t,⟨ht,hzero⟩,hu⟩,hm⟩ :=
    held_shape_rate_score hn (fun i ↦ Rat.cast_nonneg.mpr (hx i)) ha' hs'
  have best := (hm t ht).mpr hzero
  refine ⟨t,ht,cut.sound (le_of_lt ht) (rate_bounds hx ha') ?_,?_⟩
  · intro z hz
    exact ⟨fun h ↦ lt_of_not_ge fun le ↦ h.not_ge ((anti.antitoneOn ht hz le).trans hzero.le),
      fun h ↦ lt_of_not_ge fun le ↦ h.not_ge (hzero.ge.trans (anti.antitoneOn hz ht le))⟩
  · intro u h ne
    exact lt_of_le_of_ne (best h) fun eq ↦ ne (hu u ⟨h,(hm u h).mp
      (fun v hv ↦ (best hv).trans eq.ge)⟩)

def Joint (x : Fin n → ℚ) (out : Option ℕ) (w : ℕ) :=
  Rate x 0 none out ∧ w = 0 ∧ n ≤ 2 * (Finset.univ.filter fun i ↦ x i = 0).card

instance {w : ℕ} : Decidable (Joint x out w) := by unfold Joint; infer_instance

theorem Joint.correct {w : ℕ} (ok : Joint x out w) :
    ∃ t > (0 : ℝ), Result out t ∧ rounds 0 w ∧
      ∀ u > 0, ∀ v ≥ 0, (u,v) ≠ (t,(0 : ℝ)) →
        logLik (data x) u v < logLik (data x) t 0 := by
  obtain ⟨r,rfl,hc⟩ := ok
  obtain ⟨t,ht,res,best⟩ := Rate.correct r
  rw [Rat.cast_zero] at best
  refine ⟨t,ht,res,?_,?_⟩
  · refine ⟨by unfold finite mag; decide,by simp,cell_nearest unit_pos ?_⟩
    constructor
    · right
      simp [mag,lower]
    · left
      rw [abs_zero]
      exact mul_pos (Nat.cast_pos.mpr (by decide)) unit_pos
  intro u hu v hv ne
  rcases hv.eq_or_lt with eq|pos
  · subst v
    exact best u hu (by rintro rfl; exact ne rfl)
  have count : (n : ℝ) ≤ 2 * survivalSum (data x) u := by
    have bound : (∑ i, if x i = 0 then (1 : ℝ) else 0) ≤ survivalSum (data x) u := by
      apply Finset.sum_le_sum
      intro i _
      split
      · rename_i h
        simp [data,h]
      · exact (exp_pos _).le
    rw [← Finset.sum_filter,Finset.sum_const,nsmul_eq_mul,mul_one] at bound
    exact le_trans (by exact_mod_cast hc)
      (mul_le_mul_of_nonneg_left bound (by norm_num : (0:ℝ) ≤ 2))
  apply lt_of_lt_of_le (held_rate_zero_strict
    (fun i ↦ Rat.cast_nonneg.mpr (r.2.2.1 i)) hu count pos r.1)
  rcases eq_or_ne u t with rfl|h
  · exact le_rfl
  · exact (best u hu h).le

open Filter

def Escape (x : Fin n → ℚ) (c : ℚ) := 0 < n ∧ 0 ≤ c ∧ ∀ i, x i = c
instance : Decidable (Escape x a) := by unfold Escape; infer_instance

theorem Escape.rate (ok : Escape x 0) (η : ℝ) :
    Tendsto (fun b ↦ logLik (data x) b η) atTop atTop := by
  simpa [show data x = fun _ ↦ 0 by funext i; simp [data,ok.2.2 i]]
    using all_zero_rate_unbounded ok.1 η

theorem Escape.joint (ok : Escape x a) :
    Tendsto (fun b ↦ logLik (data x) b (exp (b * a))) atTop atTop := by
  simpa [show data x = fun _ ↦ (a : ℝ) by funext i; simp [data,ok.2.2 i]]
    using joint_constant_unbounded ok.1 a (Rat.cast_nonneg.mpr ok.2.1)

end UnivariateML.ShiftedGompertzCheck
