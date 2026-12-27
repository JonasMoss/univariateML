module

public import UnivariateML.Family.TukeyHalf
public import UnivariateML.Family.AE10TukeyLambda
public import UnivariateML.Family.LogisticCheck
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Tukey lambda word checks

Use exact rational inputs, with witnesses in location or reciprocal scale.
A reflection permutation certifies the reduction to the exact midrange.

## Deviations

These tests cover finite outputs. Validation, resource limits, overflow and
post-rounding support are external. All-free fits beyond balanced two-level data
are outside this checker.
-/

@[expose] public section
namespace UnivariateML.TukeyCheck
open Set Generic.Binary64 Generic.RationalExp Logistic.Check TukeyHalf
variable {n : ℕ} {x a b : Fin n → ℚ} {l h m s : ℚ} {w v : ℕ}

def data (x : Fin n → ℚ) (i : Fin n) : ℝ := x i

def Word (z : ℚ) (w : ℕ) := finite w ∧ Fits (pointBox z) w
instance (z : ℚ) (w : ℕ) : Decidable (Word z w) := by unfold Word finite; infer_instance

private theorem Word.sound {z : ℚ} (ok : Word z w) : rounds z w :=
  fits_correct ok.1 ok.2 ⟨le_rfl,le_rfl⟩

def test (r : Bool) (a b : Fin n → ℚ) (u : ℚ) : ℚ :=
  ∑ i, let t := a i*u+b i;
       -a i*(2*t/(1-t^2) - t/(2-t^2)) + if r then 1/u else 0

def inside (r : Bool) (a b : Fin n → ℚ) (u : ℚ) :=
  (r = true → 0 < u) ∧ ∀ i, -1 < a i*u+b i ∧ a i*u+b i < 1
instance (r : Bool) (a b : Fin n → ℚ) (u : ℚ) : Decidable (inside r a b u) := by
  unfold inside
  infer_instance

def Bracket (r : Bool) (a b : Fin n → ℚ) (l h : ℚ) (w : ℕ) :=
  (∃ i, a i ≠ 0) ∧ l ≤ h ∧ inside r a b l ∧ inside r a b h ∧
    0 ≤ test r a b l ∧ test r a b h ≤ 0 ∧ finite w ∧
    Fits (if r then ⟨h⁻¹,l⁻¹⟩ else ⟨l,h⟩) w
instance (r : Bool) (a b : Fin n → ℚ) (l h : ℚ) (w : ℕ) :
    Decidable (Bracket r a b l h w) := by unfold Bracket finite; infer_instance

private theorem Bracket.sound {r : Bool} (ok : Bracket r a b l h w) :
    ∃ t ∈ dom r (data a) (data b), rounds (if r then t⁻¹ else t) w ∧
      ∀ z ∈ dom r (data a) (data b), z ≠ t →
        obj r (data a) (data b) z < obj r (data a) (data b) t := by
  obtain ⟨active,le,lo,hi,hl,hh,hw,fit⟩ := ok
  have cast (z : ℚ) : (test r a b z : ℝ) = score r (data a) (data b) z := by
    cases r <;> simp [test,score,g,data]
  have mem (z : ℚ) (hz : inside r a b z) : (z : ℝ) ∈ dom r (data a) (data b) := by
    unfold inside at hz
    simp only [dom,data,mem_ofPred_eq,mem_Ioo,← Rat.cast_mul,← Rat.cast_add]
    exact_mod_cast hz
  have hl' := (Rat.cast_nonneg (K := ℝ)).mpr hl
  have hh' : (test r a b h : ℝ) ≤ 0 := by exact_mod_cast hh
  rw [cast] at hl' hh'
  obtain ⟨t,ht,hd,hz⟩ := root (mem l lo) (mem h hi) (Rat.cast_le.mpr le) hl' hh'
  have act : ∃ i, data a i ≠ 0 := by simpa [data] using active
  refine ⟨t,hd,fits_correct hw fit ?_,fun _ hy ne ↦ best act hd hz hy ne⟩
  cases r
  · exact ht
  change ((h⁻¹ : ℚ) : ℝ) ≤ t⁻¹ ∧ t⁻¹ ≤ ((l⁻¹ : ℚ) : ℝ)
  rw [Rat.cast_inv,Rat.cast_inv]
  exact ⟨by simpa using one_div_le_one_div_of_le (hd.1 rfl) ht.2,
    by simpa using one_div_le_one_div_of_le ((mem l lo).1 rfl) ht.1⟩

def Location (x : Fin n → ℚ) (s l h : ℚ) (w : ℕ) :=
  0 < s ∧ Bracket false (fun _ ↦ -(2*s)⁻¹) (fun i ↦ x i/(2*s)) l h w
instance (x : Fin n → ℚ) (s l h : ℚ) (w : ℕ) : Decidable (Location x s l h w) := by
  unfold Location
  infer_instance

theorem Location.correct (ok : Location x s l h w) :
    ∃ t, supported (data x) t s ∧ rounds t w ∧
      ∀ z, supported (data x) z s → z ≠ t → ll (data x) z s < ll (data x) t s := by
  have hs : (0 : ℝ) < s := Rat.cast_pos.mpr ok.1
  have res := ok.2.sound
  simp only [show data (fun _ : Fin n ↦ -(2*s)⁻¹) = locA (s : ℝ) by ext; simp [data,locA],
    show data (fun i ↦ x i/(2*s)) = locB (data x) s by ext; simp [data,locB]] at res
  obtain ⟨t,ht,hw,win⟩ := res
  refine ⟨t,(loc_dom _ _ _ hs).mpr ht,hw,fun z hz ne ↦ ?_⟩
  rw [loc_obj,loc_obj]
  exact sub_lt_sub_right (win z ((loc_dom _ _ _ hs).mp hz) ne) _

def Scale (x : Fin n → ℚ) (m l h : ℚ) (v : ℕ) :=
  Bracket true (fun i ↦ (x i-m)/2) 0 l h v
instance (x : Fin n → ℚ) (m l h : ℚ) (v : ℕ) : Decidable (Scale x m l h v) := by
  unfold Scale
  infer_instance

theorem Scale.correct (ok : Scale x m l h v) :
    ∃ t, supported (data x) m t ∧ rounds t v ∧
      ∀ z, supported (data x) m z → z ≠ t → ll (data x) m z < ll (data x) m t := by
  have res := Bracket.sound ok
  rw [show data (fun i ↦ (x i-m)/2) = scA (data x) m by ext; simp [data,scA],
    show data (0 : Fin n → ℚ) = 0 by ext; simp [data]] at res
  obtain ⟨t,ht,hv,win⟩ := res
  refine ⟨t⁻¹,(sc_dom _ _ _).mpr (by simpa using ht),hv,fun z hz ne ↦ ?_⟩
  rw [sc_obj,sc_obj,inv_inv]
  exact win _ ((sc_dom _ _ _).mp hz) (fun e ↦ ne (by rw [← e,inv_inv]))

def Joint (x : Fin n → ℚ) (p : Fin n → Fin n) (m l h : ℚ) (w v : ℕ) :=
  (∀ i, p (p i) = i ∧ x (p i) = 2*m-x i) ∧ Word m w ∧ Scale x m l h v
instance (x : Fin n → ℚ) (p : Fin n → Fin n) (m l h : ℚ) (w v : ℕ) :
    Decidable (Joint x p m l h w v) := by unfold Joint; infer_instance

theorem Joint.correct {p : Fin n → Fin n} (ok : Joint x p m l h w v) :
    ∃ t, supported (data x) m t ∧ rounds m w ∧ rounds t v ∧
      ∀ z s, supported (data x) z s → (z,s) ≠ ((m : ℝ),t) →
        ll (data x) z s < ll (data x) m t := by
  obtain ⟨symm,hw,sc⟩ := ok
  have hn : 0 < n := by obtain ⟨i,_⟩ := sc.1; exact Nat.zero_lt_of_lt i.isLt
  obtain ⟨t,ht,hv,win⟩ := sc.correct
  let e : Equiv.Perm (Fin n) := ⟨p,p,fun i ↦ (symm i).1,fun i ↦ (symm i).1⟩
  refine ⟨t,ht,hw.sound,hv,fun z s hz ne ↦ ?_⟩
  obtain ⟨hm,cmp⟩ := center (data x) m s e (fun i ↦ by
    change (x (p i) : ℝ) = _
    simp [data,(symm i).2]) hn hz
  by_cases he : z = (m : ℝ)
  · subst z
    exact win s hm (fun h ↦ ne (by rw [h]))
  by_cases eq : s = t
  · subst s; exact cmp he
  exact (cmp he).trans (win s hm eq)

open LocScaleTukeyLambda AE1TukeyLambda AE10TukeyLambda TLHeldScale

variable {k : ℚ} {u : Option ℕ}

def Ends (l h : ℚ) (w : ℕ) (u : Option ℕ) :=
  Word l w ∧ match u with
  | none => l = h
  | some v => l < h ∧ Word h v
instance (l h : ℚ) (w : ℕ) (u : Option ℕ) : Decidable (Ends l h w u) := by
  cases u <;> unfold Ends <;> dsimp <;> infer_instance

def EndWords (l h : ℝ) (w : ℕ) (u : Option ℕ) :=
  rounds l w ∧ match u with
  | none => l = h
  | some v => l < h ∧ rounds h v

private theorem Ends.sound (ok : Ends l h w u) : EndWords l h w u := by
  refine ⟨ok.1.sound,?_⟩
  cases u with
  | none => exact congrArg Rat.cast (show l = h from ok.2)
  | some v => exact ⟨Rat.cast_lt.mpr ok.2.1,ok.2.2.sound⟩

def Bounds (x : Fin n → ℚ) (l h : ℚ) :=
  (∀ i, l ≤ x i ∧ x i ≤ h) ∧ (∃ i, x i = l) ∧ ∃ i, x i = h
instance (x : Fin n → ℚ) (l h : ℚ) : Decidable (Bounds x l h) := by
  unfold Bounds
  infer_instance

private theorem Bounds.covers (hb : Bounds x l h) (z d : ℝ) :
    (∀ i, |data x i-z| ≤ d) ↔ z ∈ Icc (h-d) (l+d) := by
  obtain ⟨bd,⟨i,hi⟩,⟨j,hj⟩⟩ := hb
  have cl : data x i = l := by simp [data,hi]
  have ch : data x j = h := by simp [data,hj]
  constructor
  · intro H
    exact ⟨by linarith [(abs_le.mp (H j)).2],by linarith [(abs_le.mp (H i)).1]⟩
  intro hz i
  have hi : (l : ℝ) ≤ data x i := Rat.cast_le.mpr (bd i).1
  have hj : data x i ≤ h := Rat.cast_le.mpr (bd i).2
  exact abs_le.mpr ⟨by linarith [hz.2],by linarith [hz.1]⟩

def Interval (x : Fin n → ℚ) (l h s k : ℚ) (w : ℕ) (u : Option ℕ) :=
  Bounds x l h ∧ 0 < s ∧ (k = 1 ∨ k = 2) ∧ Ends (h-s/k) (l+s/k) w u
instance (x : Fin n → ℚ) (l h s k : ℚ) (w : ℕ) (u : Option ℕ) :
    Decidable (Interval x l h s k w u) := by unfold Interval; infer_instance

theorem Interval.correct (ok : Interval x l h s k w u) :
    EndWords (h-(s : ℝ)/k) (l+(s : ℝ)/k) w u ∧
    ∀ z, (∃ p, (z,p) ∈ heldScaleGraph (data x) k s ∧
      IsMaxOn (graphLikelihood k s) (heldScaleGraph (data x) k s) (z,p)) ↔
      z ∈ Icc (h-(s : ℝ)/k) (l+(s : ℝ)/k) := by
  obtain ⟨bd,hs,hk,e⟩ := ok
  refine ⟨by simpa using e.sound,fun z ↦ ?_⟩
  have shape : (k : ℝ) = 1 ∨ (k : ℝ) = 2 := by exact_mod_cast hk
  rw [held_uniform_shape_scale_locations _ shape (Rat.cast_pos.mpr hs),← bd.covers]
  apply forall_congr'
  intro i
  rw [mem_Icc,abs_le]
  constructor <;> rintro ⟨ha,hb⟩ <;> constructor <;> linarith

def Cover (x : Fin n → ℚ) (l h s : ℚ) (w : ℕ) (u : Option ℕ) (v : ℕ) :=
  Bounds x l h ∧ 0 < s ∧ h-s ≤ l+s ∧ Ends (h-s) (l+s) w u ∧ Word 1 v
instance (x : Fin n → ℚ) (l h s : ℚ) (w : ℕ) (u : Option ℕ) (v : ℕ) :
    Decidable (Cover x l h s w u v) := by unfold Cover; infer_instance

theorem Cover.correct (ok : Cover x l h s w u v) :
    EndWords (h-(s : ℝ)) (l+(s : ℝ)) w u ∧ rounds 1 v ∧
    ∀ k z, (∃ p, (k,z,p) ∈ fittedGraph (data x) s ∧
      IsMaxOn (fittedLikelihood s) (fittedGraph (data x) s) (k,z,p)) ↔
      k = 1 ∧ z ∈ Icc (h-(s : ℝ)) (l+(s : ℝ)) := by
  obtain ⟨bd,hs,le,e,hv⟩ := ok
  have hn : 0 < n := by obtain ⟨i,_⟩ := bd.2.1; exact Nat.zero_lt_of_lt i.isLt
  have feas : ∃ z, ∀ i, |data x i-z| ≤ s :=
    ⟨_,(bd.covers _ _).mpr ⟨le_rfl,by exact_mod_cast le⟩⟩
  refine ⟨by simpa using e.sound,by simpa using hv.sound,fun k z ↦ ?_⟩
  rw [held_scale_uniform hn _ (Rat.cast_pos.mpr hs) feas,bd.covers]

def Smallest (x : Fin n → ℚ) (k m d : ℚ) (u : Option ℕ) (v : ℕ) :=
  (k = 1 ∨ k = 2) ∧ 0 < d ∧ (∀ i, |x i-m| ≤ d) ∧ Word (k*d) v ∧
    match u with
    | none => ∃ i, |x i-m| = d
    | some w => Word m w ∧ (∃ i, x i = m-d) ∧ ∃ i, x i = m+d
instance (x : Fin n → ℚ) (k m d : ℚ) (u : Option ℕ) (v : ℕ) :
    Decidable (Smallest x k m d u v) := by
  cases u <;> unfold Smallest <;> dsimp <;> infer_instance

private theorem uniform_value {k : ℝ} (hk : k = 1 ∨ k = 2) (s : ℝ)
    (q : ℝ × (Fin n → ℝ)) : graphLikelihood k s q = (k/2/s)^n := by
  simp [graphLikelihood,fun p ↦ uniform_weight p hk,div_pow]

theorem Smallest.correct {d : ℚ} (ok : Smallest x k m d u v) :
    rounds ((k : ℝ)*d) v ∧ (∀ w ∈ u, rounds m w) ∧
    ∃ p, ((m : ℝ),p) ∈ heldScaleGraph (data x) k (k*d) ∧
      ∀ (z t : ℝ) q, (u = none → z = m) → 0 < t →
        (z,q) ∈ heldScaleGraph (data x) k t → (z,t) ≠ ((m : ℝ),(k : ℝ)*d) →
        graphLikelihood k t (z,q) < graphLikelihood k (k*d) (m,p) := by
  obtain ⟨hk,hd,hx,hv,mode⟩ := ok
  have shape : (k : ℝ) = 1 ∨ (k : ℝ) = 2 := by exact_mod_cast hk
  have hp : (0 : ℝ) < k := by rcases shape with e|e <;> linarith
  have hs := mul_pos hp (Rat.cast_pos.mpr hd)
  have bd (i) : |data x i - (m : ℝ)| ≤ d := by unfold data; exact_mod_cast hx i
  obtain ⟨p,fit,_⟩ := (held_positive_shape_scale_location_graph (data x) hp hs m).mpr
    (by rw [mul_div_cancel_left₀ _ hp.ne']; exact bd)
  refine ⟨by simpa using hv.sound,?_,p,fit,?_⟩
  · rintro w rfl
    exact mode.1.sound
  intro z t q hold ht hq ne
  have cover (i) : |data x i-z| ≤ t/(k : ℝ) := by
    have hu := (held_uniform_shape_scale_locations (data x) shape ht z).mp
      ⟨q,hq,fun r _ ↦ by
        change graphLikelihood _ _ _ ≤ _
        rw [uniform_value shape,uniform_value shape]⟩ i
    exact abs_le.mpr ⟨by linarith [hu.2],by linarith [hu.1]⟩
  have main : 0 < n ∧ (d : ℝ) < t/k := by
    have conflict (hz : z = (m : ℝ)) (eq : (d : ℝ) = t/k) : False :=
      ne (Prod.ext hz (show t = (k : ℝ)*d by linarith [(eq_div_iff hp.ne').mp eq]))
    cases u with
    | none =>
      obtain ⟨i,hi⟩ := mode
      have eq : |data x i - (m : ℝ)| = d := by unfold data; exact_mod_cast hi
      have hz := hold rfl
      refine ⟨Nat.zero_lt_of_lt i.isLt,lt_of_le_of_ne ?_ (conflict hz)⟩
      rw [← eq,← hz]
      exact cover i
    | some w =>
      obtain ⟨_,⟨i,hi⟩,⟨j,hj⟩⟩ := mode
      have h1 : data x i = (m : ℝ)-d := by simp [data,hi]
      have h2 : data x j = (m : ℝ)+d := by simp [data,hj]
      have h3 := (abs_le.mp (cover i)).1
      have h4 := (abs_le.mp (cover j)).2
      exact ⟨Nat.zero_lt_of_lt i.isLt,lt_of_le_of_ne (by linarith)
        (fun e ↦ conflict (by linarith) e)⟩
  rw [uniform_value shape,uniform_value shape]
  have lt : (k : ℝ)*d < t := by linarith [(lt_div_iff₀ hp).mp main.2]
  exact pow_lt_pow_left₀ (div_lt_div_of_pos_left (by positivity) hs lt)
    (by positivity) main.1.ne'

def Shape (x : Fin n → ℚ) (m s : ℚ) (v : ℕ) :=
  0 < n ∧ 0 < s ∧ (∀ i, |x i-m| ≤ s) ∧ Word 1 v
instance (x : Fin n → ℚ) (m s : ℚ) (v : ℕ) : Decidable (Shape x m s v) := by
  unfold Shape
  infer_instance

theorem Shape.correct (ok : Shape x m s v) :
    rounds 1 v ∧ ∃ p, ((m : ℝ),p) ∈ graph (data x) 1 s ∧
      ∀ k < (1 : ℝ), ∀ q, ((m : ℝ),q) ∈ graph (data x) k s →
        graphLikelihood k s (m,q) < graphLikelihood 1 s (m,p) := by
  obtain ⟨hn,hs,hx,hv⟩ := ok
  have hp : (0 : ℝ) < s := Rat.cast_pos.mpr hs
  have h (i) : |data x i - (m : ℝ)| ≤ s := by unfold data; exact_mod_cast hx i
  obtain ⟨p,hp'⟩ := (uniform_compatible hp).mpr h
  refine ⟨by simpa using hv.sound,p,hp',fun k hk q hq ↦ ?_⟩
  have eq : graphLikelihood 1 (s : ℝ) ((m : ℝ),p) = ∏ _ : Fin n, (1/2 : ℝ)/s := by
    simp [graphLikelihood,weight]
  rw [eq]
  exact subuniform_lt hn hp hq hk

def Collapse (x : Fin n → ℚ) (m k : ℚ) := 0 < n ∧ 0 < k ∧ ∀ i, x i = m
instance (x : Fin n → ℚ) (m k : ℚ) : Decidable (Collapse x m k) := by
  unfold Collapse
  infer_instance

theorem Collapse.correct (ok : Collapse x m k) (B : ℝ) :
    ∃ s > (0 : ℝ), ∃ p, ((m : ℝ),p) ∈ heldScaleGraph (data x) k s ∧
      B < graphLikelihood k s (m,p) := by
  obtain ⟨hn,hk,hx⟩ := ok
  obtain ⟨dom,path⟩ := constant_positive_shape_collapse hn m k (Rat.cast_pos.mpr hk)
  obtain ⟨t,ht,high⟩ := ((eventually_mem_nhdsWithin (s := Ioi (0 : ℝ))).and
    (path.eventually_gt_atTop B)).exists
  rw [show data x = fun _ ↦ (m : ℝ) by ext; simp [data,hx]]
  exact ⟨t,ht,_,dom t ht,high⟩

/-- Both scale and shape are free. The sample may lie on just one side. -/
def Radius (x : Fin n → ℚ) (m d : ℚ) (w v : ℕ) :=
  0 < n ∧ 0 < d ∧ (∀ i, |x i-m| = d) ∧ Word d w ∧ Word 1 v
instance (x : Fin n → ℚ) (m d : ℚ) (w v : ℕ) : Decidable (Radius x m d w v) := by
  unfold Radius
  infer_instance

theorem Radius.correct {d : ℚ} (ok : Radius x m d w v) :
    rounds d w ∧ rounds 1 v ∧ ∃ p, ((m : ℝ),p) ∈ graph (data x) 1 d ∧
      ∀ l ≤ (1 : ℝ), ∀ t > (0 : ℝ), ∀ q, ((m : ℝ),q) ∈ graph (data x) l t →
        (l,t) ≠ (1,(d : ℝ)) →
        graphLikelihood l t (m,q) < graphLikelihood 1 d (m,p) := by
  obtain ⟨hn,hd,hx,hw,hv⟩ := ok
  have pos : (0 : ℝ) < d := Rat.cast_pos.mpr hd
  have eq (i) : |data x i - (m : ℝ)| = d := by unfold data; exact_mod_cast hx i
  obtain ⟨p,hp⟩ := (uniform_compatible pos).mpr (fun i ↦ (eq i).le)
  refine ⟨hw.sound,by simpa using hv.sound,p,hp,fun l hl t ht q hq ne ↦ ?_⟩
  rcases hl.eq_or_lt with rfl|hlt
  · have h := (uniform_compatible ht).mp ⟨q,hq⟩ ⟨0,hn⟩
    rw [eq] at h
    have lt := lt_of_le_of_ne h (fun e ↦ ne (Prod.ext rfl e.symm))
    rw [uniform_value (Or.inl rfl),uniform_value (Or.inl rfl)]
    exact pow_lt_pow_left₀ (div_lt_div_of_pos_left (by norm_num) pos lt)
      (by positivity) hn.ne'
  have bound (i : Fin n) : 0 ≤ weight l (q i)/t ∧ weight l (q i)/t < (1/2)/(d : ℝ) := by
    rw [← eq i]
    exact radius_lt hlt ht hq i (by rw [eq]; exact pos)
  simp only [graphLikelihood,fun y ↦ uniform_weight y (Or.inl (rfl : (1:ℝ) = 1))]
  by_cases zero : ∃ i, weight l (q i)/t = 0
  · obtain ⟨i,hi⟩ := zero
    rw [Finset.prod_eq_zero (Finset.mem_univ i) hi]
    exact Finset.prod_pos (fun _ _ ↦ by positivity)
  exact Finset.prod_lt_prod_of_nonempty₀
    (fun i _ ↦ lt_of_le_of_ne (bound i).1 (fun h ↦ zero ⟨i,h.symm⟩))
    (fun i _ ↦ (bound i).2) ⟨⟨0,hn⟩,Finset.mem_univ _⟩

/-- Each index must be paired with the opposite endpoint. -/
def Balanced (x : Fin n → ℚ) (p : Fin n → Fin n) (m d : ℚ) (w v u : ℕ) :=
  0 < n ∧ 0 < d ∧ (∀ i, p (p i) = i ∧
    ((x i = m-d ∧ x (p i) = m+d) ∨ (x i = m+d ∧ x (p i) = m-d))) ∧
  Word m w ∧ Word d v ∧ Word 1 u

instance (x : Fin n → ℚ) (p : Fin n → Fin n) (m d : ℚ) (w v u : ℕ) :
    Decidable (Balanced x p m d w v u) := by unfold Balanced; infer_instance

theorem Balanced.correct {p : Fin n → Fin n} {d : ℚ} {u : ℕ}
    (ok : Balanced x p m d w v u) :
    rounds m w ∧ rounds d v ∧ rounds 1 u ∧
    ∃ r, ((m : ℝ),r) ∈ graph (data x) 1 d ∧
      ∀ l ∈ Icc (-1 : ℝ) 1, ∀ t > (0 : ℝ), ∀ z q, (z,q) ∈ graph (data x) l t →
        (z,t,l) ≠ ((m : ℝ),(d : ℝ),1) →
        graphLikelihood l t (z,q) < graphLikelihood 1 d (m,r) := by
  obtain ⟨hn,hd,pairs,hw,hv,hu⟩ := ok
  have pos : (0 : ℝ) < d := Rat.cast_pos.mpr hd
  have ends (i) : (data x i = (m : ℝ)-d ∧ data x (p i) = (m : ℝ)+d) ∨
      (data x i = (m : ℝ)+d ∧ data x (p i) = (m : ℝ)-d) := by
    unfold data
    exact_mod_cast (pairs i).2
  have cover (i) : |data x i - (m : ℝ)| ≤ d := by
    rw [abs_le]
    rcases ends i with h|h <;> constructor <;> linarith [h.1]
  obtain ⟨r,hr⟩ := (uniform_compatible pos).mpr cover
  refine ⟨hw.sound,hv.sound,by simpa using hu.sound,r,hr,fun l hl t ht z q hq ne ↦ ?_⟩
  rw [uniform_value (Or.inl rfl)]
  rcases hl.2.eq_or_lt with rfl|hlt
  · have support := (uniform_compatible ht).mp ⟨q,hq⟩
    let i : Fin n := ⟨0,hn⟩
    have a := abs_le.mp (support i)
    have b := abs_le.mp (support (p i))
    have lt : (d : ℝ) < t := by
      by_contra! bad
      apply ne
      rcases ends i with h|h <;> ext <;> linarith [h.1,h.2]
    rw [uniform_value (Or.inl rfl)]
    exact pow_lt_pow_left₀ (div_lt_div_of_pos_left (by norm_num) pos lt)
      (by positivity) hn.ne'
  let f (i : Fin n) := weight l (q i) / t
  let c : ℝ := 1/2/d
  have cp : 0 < c := by unfold c; positivity
  have ordered (i j : Fin n) (a : data x i = (m : ℝ)-d) (b : data x j = (m : ℝ)+d) :
      0 ≤ f i ∧ 0 ≤ f j ∧ f i * f j < c^2 := by
    have h := pair_lt hl.1 hlt ht hq (i := i) (j := j) (by linarith)
    rw [show 1 / (data x j - data x i) = c by
      rw [a,b,show (m : ℝ)+d-(m-d) = 2*d by ring]; unfold c; rw [div_div]] at h
    exact h
  have bound (i) : 0 ≤ f i ∧ f i * f (p i) < c^2 := by
    rcases ends i with h|h
    · have a := ordered i (p i) h.1 h.2
      exact ⟨a.1,a.2.2⟩
    have a := ordered (p i) i h.2 h.1
    exact ⟨a.2.1,by rw [mul_comm]; exact a.2.2⟩
  change (∏ i, f i) < c^n
  by_cases zero : ∃ i, f i = 0
  · obtain ⟨i,hi⟩ := zero
    rw [Finset.prod_eq_zero (Finset.mem_univ i) hi]
    exact pow_pos cp _
  have fp (i) := lt_of_le_of_ne (bound i).1 (fun e ↦ zero ⟨i,e.symm⟩)
  let e : Equiv.Perm (Fin n) := ⟨p,p,fun i ↦ (pairs i).1,fun i ↦ (pairs i).1⟩
  have cmp : (∏ i, f i * f (e i)) < ∏ _ : Fin n, c^2 :=
    Finset.prod_lt_prod_of_nonempty₀ (fun i _ ↦ mul_pos (fp i) (fp (e i)))
      (fun i _ ↦ (bound i).2) ⟨⟨0,hn⟩,Finset.mem_univ _⟩
  rw [Finset.prod_mul_distrib,Equiv.prod_comp e f,← sq,Finset.prod_const,Finset.card_univ,
    Fintype.card_fin,← pow_mul,mul_comm, pow_mul] at cmp
  exact (sq_lt_sq₀ (Finset.prod_nonneg (fun i _ ↦ (bound i).1)) (pow_pos cp n).le).mp cmp

end UnivariateML.TukeyCheck
