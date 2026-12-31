module

public import UnivariateML.Family.LocScaleTriangular
public import UnivariateML.Family.WeibullCheck
import UnivariateML.Family.HalfNormalFit
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Triangular certificates with two coefficients held

Compare mode heights at all knots. For an endpoint, compare signed cuts
with the unique maximizing endpoint via the scaled log derivative.

## Deviations

Inputs are exact rationals. Parsing, resource limits and the support
flag after rounding are external.
-/

@[expose] public section

namespace UnivariateML.TriangularCheck
open Triangular LocScaleTriangular Generic.Binary64 Set
open Weibull.Check (lowerCut upperCut rational cast_rational)
variable {n : ℕ} {x : Fin n → ℚ} {a b c : ℚ}

def data (x : Fin n → ℚ) (i : Fin n) : ℝ := x i

def height (x : Fin n → ℚ) (a b c : ℚ) : ℚ :=
  (2 / (b-a))^n * ∏ i, if x i < c then (x i-a)/(c-a)
    else if c < x i then (b-x i)/(b-c) else 1

private theorem cast_height (x : Fin n → ℚ) (a b c : ℚ) :
    (height x a b c : ℝ) = likelihood a b (data x) c := by
  simp only [height,likelihood,factor,data,Rat.cast_mul,Rat.cast_pow,Rat.cast_div,
    Rat.cast_ofNat,Rat.cast_sub,Rat.cast_prod,Rat.cast_lt]
  congr 1
  apply Finset.prod_congr rfl
  intro i _
  split_ifs <;> simp

/-- The witness h is the common height of the submitted modes. -/
def Modes (x : Fin n → ℚ) (a b h : ℚ) (ws : List ℕ) :=
  0 < n ∧ a < b ∧ (∀ i, a ≤ x i ∧ x i ≤ b) ∧
  ¬ ((∃ i, x i = a) ∧ ∃ i, x i = b) ∧
  ws ≠ [] ∧ (ws.map rational).Pairwise (· < ·) ∧
  (∀ w ∈ ws, finite w ∧ (mag w = 0 → w = 0) ∧
    (∃ i, x i = rational w) ∧ height x a b (rational w) = h) ∧
  ∀ i, height x a b (x i) ≤ h ∧ (height x a b (x i) = h → x i ∈ ws.map rational)

instance (x : Fin n → ℚ) (a b h : ℚ) (ws : List ℕ) : Decidable (Modes x a b h ws) := by
  unfold Modes finite
  infer_instance

theorem Modes.correct {h : ℚ} {ws : List ℕ} (ok : Modes x a b h ws) :
    (∀ w ∈ ws, rounds (decode w) w) ∧
    (ws.map rational).Pairwise (· < ·) ∧
    ∀ z : ℝ, z ∈ ws.map decode ↔ z ∈ Icc (a : ℝ) b ∧
      IsMaxOn (likelihood a b (data x)) (Icc (a : ℝ) b) z := by
  obtain ⟨hn,hab,hx,hc,ne,order,good,all⟩ := ok
  have bounds : ∀ i, data x i ∈ Icc (a : ℝ) b := by simpa [data,mem_Icc] using hx
  have compat : ¬ ((∃ i, data x i = a) ∧ ∃ i, data x i = b) := by simpa [data] using hc
  have iff := @isMaxOn_iff_observation n (a : ℝ) b (data x) (Rat.cast_lt.mpr hab) hn bounds compat
  refine ⟨?_,order,fun z ↦ ?_⟩
  · intro w hw
    have eq : HalfNormal.WordFit.canonical w = w := by
      unfold HalfNormal.WordFit.canonical
      split
      · exact ((good w hw).2.1 (by assumption)).symm
      · rfl
    have hround := (HalfNormal.WordFit.canonical_spec (good w hw).1).2
    rwa [eq] at hround
  constructor
  · intro hz
    obtain ⟨w,hw,rfl⟩ := List.mem_map.mp hz
    obtain ⟨_,_,⟨i,hi⟩,eq⟩ := good w hw
    have e : data x i = decode w := by rw [← cast_rational]; simp [data,hi]
    have inDom := e ▸ bounds i
    refine ⟨inDom,(iff inDom).mpr ⟨⟨i,e⟩,fun j ↦ ?_⟩⟩
    rw [← cast_rational,← cast_height]
    change likelihood a b (data x) (x j) ≤ _
    rw [← cast_height,eq]
    exact Rat.cast_le.mpr (all j).1
  · rintro ⟨dom,best⟩
    obtain ⟨⟨i,rfl⟩,_⟩ := (iff dom).mp best
    obtain ⟨w,hw⟩ := List.exists_mem_of_ne_nil ws ne
    obtain ⟨_,_,⟨j,hj⟩,eq⟩ := good w hw
    have le : likelihood a b (data x) (x j) ≤ likelihood a b (data x) (x i) := best (bounds j)
    rw [← cast_height,← cast_height,hj,eq,Rat.cast_le] at le
    obtain ⟨v,hv,ev⟩ := List.mem_map.mp ((all i).2 (le_antisymm (all i).1 le))
    exact List.mem_map.mpr ⟨v,hv,by rw [← cast_rational,ev]; rfl⟩

def score (x : Fin n → ℚ) (a c t : ℚ) : ℚ :=
  if ∀ i, x i ≤ c then c-t
  else if ∀ i, x i < t then
    (∑ i, if c < x i then (x i-c)/((t-c)-(x i-c)) else 0) -
      n*(t-c)/((c-a)+(t-c))
  else 1

def Signs (q : ℚ) (t s : ℝ) :=
  (0 < q ↔ t < s) ∧ (q = 0 ↔ t = s) ∧ (q < 0 ↔ s < t)

private theorem signs_of_real {q : ℚ} {s t : ℝ}
    (lt : t < s → 0 < (q : ℝ)) (eq : t = s → (q : ℝ) = 0)
    (gt : s < t → (q : ℝ) < 0) : Signs q t s := by
  unfold Signs
  rw [← Rat.cast_pos (K := ℝ), ← Rat.cast_eq_zero (α := ℝ), ← Rat.cast_lt (K := ℝ),
    Rat.cast_zero]
  rcases lt_trichotomy t s with h|h|h <;> constructor <;> grind

def Winner (x : Fin n → ℚ) (a c : ℚ) (p : ℝ × ℝ) :=
  p ∈ heldLowerModeDomain (data x) a c ∧ 0 < widthLikelihood (data x) c p ∧
    IsMaxOn (widthLikelihood (data x) c) (heldLowerModeDomain (data x) a c) p

private theorem score_signs (hn : 0 < n) {p : ℝ × ℝ} (win : Winner x a c p) (t : ℚ) :
    Signs (score x a c t) t ((c : ℝ)+p.2) := by
  obtain ⟨hp,hL,hm⟩ := win
  unfold score
  split
  next h =>
    have le : ∀ j, data x j ≤ c := by simpa [data] using h
    rw [unused_right_zero hn hp hL hm le,add_zero]
    apply signs_of_real <;> intro e <;> rw [Rat.cast_sub] <;> linarith
  next h =>
    push Not at h
    obtain ⟨i,hi⟩ := h
    have hi' : (c : ℝ) < data x i := Rat.cast_lt.mpr hi
    have slack : ∀ j, (c : ℝ) < data x j → data x j - c < p.2 :=
      fun _ hj ↦ positive_right_slack hp.1 hL hj
    have hv : 0 < p.2 := (sub_pos.mpr hi').trans (slack i hi')
    have he := right_score_at_winner hp hL hm hv
    split
    next ht =>
      have ht' : ∀ j, data x j < t := by simpa [data] using ht
      let w : ℝ := (t : ℝ) - c
      have hw : 0 < w := sub_pos.mpr (hi'.trans (ht' i))
      have hw' : ∀ j, (c : ℝ) < data x j → data x j - c < w :=
        fun j _ ↦ sub_lt_sub_right (ht' j) _
      have mono : MonotoneOn (fun u : ℝ ↦ (n : ℝ)*u/(p.1+u)) (Ioi 0) := by
        intro u hu v hv huv
        apply (div_le_div_iff₀ (add_pos_of_nonneg_of_pos hp.1.1 hu)
          (add_pos_of_nonneg_of_pos hp.1.1 hv)).mpr
        nlinarith only [mul_nonneg (mul_nonneg (Nat.cast_nonneg (α := ℝ) n) hp.1.1)
          (sub_nonneg.mpr huv)]
      have cast : ((∑ j, if c < x j then (x j-c)/((t-c)-(x j-c)) else 0 : ℚ) : ℝ) =
          rightTerms (data x) c w := by
        rw [Rat.cast_sum]
        apply Finset.sum_congr rfl
        intro j _
        simp only [data,w,Rat.cast_lt]
        split <;> simp
      apply signs_of_real <;> intro e <;>
        rw [Rat.cast_sub,cast,Rat.cast_div,Rat.cast_mul,Rat.cast_natCast,
          Rat.cast_add,Rat.cast_sub,Rat.cast_sub,← hp.2]
      · have lt : w < p.2 := by dsimp [w]; linarith
        have dec := rightTerms_decrease lt hw' ⟨i,hi'⟩
        rw [he] at dec
        exact sub_pos.mpr ((mono hw hv lt.le).trans_lt dec)
      · have eq : w = p.2 := by dsimp [w]; linarith
        change rightTerms (data x) c w - n*w/(p.1+w) = 0
        rw [eq,he,sub_self]
      · have lt : p.2 < w := by dsimp [w]; linarith
        have dec := rightTerms_decrease lt slack ⟨i,hi'⟩
        rw [he] at dec
        exact sub_neg.mpr (dec.trans_le (mono hv hw lt.le))
    next ht =>
      push Not at ht
      obtain ⟨j,hj⟩ := ht
      have le : (t : ℝ) ≤ data x j := Rat.cast_le.mpr hj
      have lt : (t : ℝ) < c + p.2 := by
        by_cases hj' : (c : ℝ) < data x j
        · linarith [slack j hj']
        linarith
      simp [Signs,lt,lt.ne,lt.not_gt]

/-- None denotes overflow at the virtual successor midpoint. -/
def Cell (f : ℚ → ℚ) : Option ℕ → Prop
  | none => 0 ≤ f (upperCut (stop - 1)) ∨ f (-upperCut (stop - 1)) ≤ 0
  | some w => finite w ∧
    (0 < f (lowerCut w) ∨ f (lowerCut w) = 0 ∧ mag w % 2 = 0) ∧
    (f (upperCut w) < 0 ∨ f (upperCut w) = 0 ∧ ownsRight w)

instance (f : ℚ → ℚ) (o : Option ℕ) : Decidable (Cell f o) := by
  cases o <;> unfold Cell <;> simp only [finite,ownsRight] <;> infer_instance

def Rounded (s : ℝ) : Option ℕ → Prop
  | none => (cut (stop-1) : ℝ) * unit ≤ |s|
  | some w => rounds s w

private theorem upper_cast (w : ℕ) : (upperCut w : ℝ) = right w * unit := by
  simp [upperCut,unit]

private theorem Cell.correct {f : ℚ → ℚ} {o : Option ℕ} {s : ℝ}
    (ok : Cell f o) (h : ∀ t, Signs (f t) t s) : Rounded s o := by
  cases o with
  | none =>
    have eq : (upperCut (stop-1) : ℝ) = cut (stop-1) * unit := by
      rw [upper_cast,right,ite_eq_left (by unfold stop; decide),mag,
        Nat.mod_eq_of_lt (by unfold stop; decide),Int.cast_natCast]
    unfold Rounded
    rw [← eq,le_abs]
    rcases ok with lo | hi
    · exact Or.inl (le_of_not_gt (fun bad ↦ lo.not_gt ((h _).2.2.mpr bad)))
    · right
      have le : s ≤ ((-upperCut (stop-1) : ℚ) : ℝ) :=
        le_of_not_gt (fun bad ↦ hi.not_gt ((h _).1.mpr bad))
      rw [Rat.cast_neg] at le
      linarith
  | some w =>
    obtain ⟨hw,lo,hi⟩ := ok
    rw [(h _).1,(h _).2.1] at lo
    rw [(h _).2.2,(h _).2.1] at hi
    apply signed_cell hw
    have hl : (lowerCut w : ℝ) = left w * unit := by simp [lowerCut,unit]
    rw [← hl,← upper_cast]
    exact ⟨lo,hi.imp_right (And.imp_left Eq.symm)⟩

def Valid (x : Fin n → ℚ) (a c : ℚ) :=
  0 < n ∧ a ≤ c ∧ (∀ i, a ≤ x i) ∧ (∀ i, x i = a → c = a) ∧
    (c ≠ a ∨ ∃ i, x i ≠ a)
instance (x : Fin n → ℚ) (a c : ℚ) : Decidable (Valid x a c) := by
  unfold Valid
  infer_instance

def Upper (x : Fin n → ℚ) (a c : ℚ) (o : Option ℕ) :=
  Valid x a c ∧ Cell (score x a c) o

def Lower (x : Fin n → ℚ) (b c : ℚ) (o : Option ℕ) :=
  Valid (fun i ↦ -x i) (-b) (-c) ∧ Cell (fun t ↦ -score (fun i ↦ -x i) (-b) (-c) (-t)) o

instance (x : Fin n → ℚ) (a c : ℚ) (o : Option ℕ) : Decidable (Upper x a c o) := by
  unfold Upper
  infer_instance
instance (x : Fin n → ℚ) (b c : ℚ) (o : Option ℕ) : Decidable (Lower x b c o) := by
  unfold Lower
  infer_instance

variable {o : Option ℕ}

theorem Upper.correct (ok : Upper x a c o) :
    ∃ p, Winner x a c p ∧ Rounded (c + p.2) o ∧ ∀ q, Winner x a c q → q = p := by
  obtain ⟨⟨hn,h⟩,cell⟩ := ok
  obtain ⟨p,hp,hl,hm⟩ := (held_lower_mode_criterion hn (data x) a c).mpr (by simpa [data] using h)
  exact ⟨p,⟨hp,hl,hm⟩,cell.correct (score_signs hn ⟨hp,hl,hm⟩),
    fun _ hq ↦ held_lower_mode_unique hn _ hq.1 hp hq.2.1 hl hq.2.2 hm⟩

def LeftWinner (x : Fin n → ℚ) (b c : ℚ) (p : ℝ × ℝ) :=
  p ∈ heldUpperModeDomain (data x) b c ∧ 0 < widthLikelihood (data x) c p ∧
    IsMaxOn (widthLikelihood (data x) c) (heldUpperModeDomain (data x) b c) p

theorem Lower.correct (ok : Lower x b c o) :
    ∃ p, LeftWinner x b c p ∧ Rounded (c - p.1) o ∧ ∀ q, LeftWinner x b c q → q = p := by
  obtain ⟨⟨hn,h⟩,cell⟩ := ok
  obtain ⟨p,hp,hl,hm⟩ := (held_upper_mode_criterion hn (data x) b c).mpr (by simpa [data] using h)
  refine ⟨p,⟨hp,hl,hm⟩,cell.correct ?_,
    fun _ hq ↦ held_upper_mode_unique hn _ hq.1 hp hq.2.1 hl hq.2.2 hm⟩
  have bij := reflect_upper_lower (data x) b c
  have win : Winner (fun i ↦ -x i) (-b) (-c) p.swap := by
    unfold Winner
    rw [Rat.cast_neg,Rat.cast_neg,show data (fun i ↦ -x i) = fun i ↦ -data x i by
      ext; simp [data]]
    exact ⟨bij.mapsTo hp,by rwa [reflect_width_value],
      (LocScaleCommon.isMaxOn_iff_of_bijOn bij
        (fun s _ ↦ (reflect_width_value (data x) c s).symm) hp).mp hm⟩
  intro t
  have r := score_signs hn win (-t)
  rw [Rat.cast_neg,Rat.cast_neg,Prod.snd_swap,show -(c : ℝ) + p.1 = -(c - p.1) by ring] at r
  simp only [Signs,neg_lt_neg_iff,neg_inj] at r
  simpa only [Signs,neg_pos,neg_eq_zero,neg_neg_iff_pos] using And.intro r.2.2 (And.intro r.2.1 r.1)

def Collapse (x : Fin n → ℚ) (a c : ℚ) := 0 < n ∧ a = c ∧ ∀ i, x i = c
instance (x : Fin n → ℚ) (a c : ℚ) : Decidable (Collapse x a c) := by
  unfold Collapse
  infer_instance

theorem Collapse.correct (ok : Collapse x a c) :
    ¬ BddAbove (widthLikelihood (data x) c '' heldLowerModeDomain (data x) a c) ∧
    ¬ BddAbove (widthLikelihood (data x) c '' heldUpperModeDomain (data x) a c) := by
  obtain ⟨hn,rfl,eq⟩ := ok
  rw [show data x = fun _ ↦ (a : ℝ) by ext; simp [data,eq]]
  exact ⟨held_lower_mode_collapse hn a,held_upper_mode_collapse hn a⟩

end UnivariateML.TriangularCheck
