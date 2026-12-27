module

public import UnivariateML.Family.LocScaleTukeyLambda
public import Mathlib.Analysis.SpecialFunctions.Log.Deriv
public import Mathlib.Analysis.Calculus.Deriv.MeanValue
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Tukey lambda at one half

Use location or reciprocal scale as the free variable. In either chart
the standardized half-residual is affine and the score decreases strictly.

## Deviations

Only positive likelihood is considered. The joint reduction assumes a
reflection pairing. No comparison between shapes is made.
-/

@[expose] public section
noncomputable section
namespace UnivariateML.TukeyHalf
open Real Set LocScaleTukeyLambda
variable {n : ℕ}

def g (t : ℝ) := 2*t/(1-t^2) - t/(2-t^2)
def kernel (t : ℝ) := log (1-t^2) - log (2-t^2)/2

private theorem sq {t : ℝ} (h : t ∈ Ioo (-1 : ℝ) 1) : t^2 < 1 := by
  nlinarith [mul_pos (sub_pos.mpr h.1) (sub_pos.mpr h.2)]

private theorem inc : StrictMonoOn g (Ioo (-1 : ℝ) 1) := by
  have aux {u v : ℝ} (hu : u ∈ Ioo (-1 : ℝ) 1) (hv : v ∈ Ioo (-1 : ℝ) 1)
      (hp : 0 ≤ u) (lt : u < v) : g u < g v := by
    have f (t : ℝ) (ht : t^2 < 1) : g t = t/(1-t^2) + t/(1-t^2)/(2-t^2) := by
      have h1 : 0 < 1-t^2 := by linarith
      have h2 : 0 < 2-t^2 := by linarith
      unfold g
      field_simp
      ring
    rw [f u (sq hu),f v (sq hv)]
    have hu' := sq hu
    have hv' := sq hv
    have le : u^2 ≤ v^2 := by nlinarith
    have h : u/(1-u^2) < v/(1-v^2) := by
      exact lt_of_le_of_lt (div_le_div_of_nonneg_left hp (by linarith) (by linarith))
        ((div_lt_div_iff_of_pos_right (by linarith : 0 < 1-v^2)).mpr lt)
    have hv0 := div_nonneg (hp.trans lt.le) (by linarith : 0 ≤ 1-v^2)
    exact add_lt_add_of_lt_of_le h ((div_le_div_of_nonneg_right h.le (by linarith)).trans
      (div_le_div_of_nonneg_left hv0 (by linarith) (by linarith)))
  have odd (t : ℝ) : g (-t) = -g t := by simp [g]; ring
  intro u hu v hv lt
  by_cases h : 0 ≤ u
  · exact aux hu hv h lt
  have neg {z : ℝ} (hz : z ∈ Ioo (-1 : ℝ) 1) : -z ∈ Ioo (-1 : ℝ) 1 :=
    ⟨by linarith [hz.2],by linarith [hz.1]⟩
  by_cases k : v ≤ 0
  · have hh := aux (neg hv) (neg hu) (by linarith) (by linarith)
    rwa [odd,odd,neg_lt_neg_iff] at hh
  have zero : (0 : ℝ) ∈ Ioo (-1 : ℝ) 1 := by constructor <;> norm_num
  have l := aux zero (neg hu) le_rfl (by linarith)
  have r := aux zero hv le_rfl (by linarith)
  rw [odd] at l
  linarith [show g 0 = 0 by norm_num [g]]

private theorem dk {t : ℝ} (h : t ∈ Ioo (-1 : ℝ) 1) :
    HasDerivAt kernel (-g t) t := by
  have d := (hasDerivAt_id' t).pow 2
  have h1 : 0 < 1-t^2 := by linarith [sq h]
  have h2 : 0 < 2-t^2 := by linarith
  convert ((d.const_sub 1).log h1.ne').sub (((d.const_sub 2).log h2.ne').div_const 2) using 1
  · rfl
  simp [g]
  ring

def dom (r : Bool) (a b : Fin n → ℝ) :=
  {u : ℝ | (r = true → 0 < u) ∧ ∀ i, a i*u+b i ∈ Ioo (-1 : ℝ) 1}

def obj (r : Bool) (a b : Fin n → ℝ) (u : ℝ) :=
  ∑ i, (kernel (a i*u+b i) + if r then log u else 0)

def score (r : Bool) (a b : Fin n → ℝ) (u : ℝ) :=
  ∑ i, (-a i*g (a i*u+b i) + if r then 1/u else 0)

variable {r : Bool} {a b : Fin n → ℝ} {u v : ℝ}

private theorem segment (hu : u ∈ dom r a b) (hv : v ∈ dom r a b) :
    Icc u v ⊆ dom r a b := by
  rintro t ⟨lo,hi⟩
  refine ⟨fun h ↦ (hu.1 h).trans_le lo,fun i ↦ ?_⟩
  rcases le_total 0 (a i) with h|h
  · exact ⟨(hu.2 i).1.trans_le (by gcongr),lt_of_le_of_lt (by gcongr) (hv.2 i).2⟩
  exact ⟨(hv.2 i).1.trans_le (add_le_add_left (mul_le_mul_of_nonpos_left hi h) _),
    lt_of_le_of_lt (add_le_add_left (mul_le_mul_of_nonpos_left lo h) _) (hu.2 i).2⟩

private theorem derivAt (hu : u ∈ dom r a b) : HasDerivAt (obj r a b) (score r a b u) u := by
  have extra : HasDerivAt (fun z ↦ if r then log z else 0) (if r then 1/u else 0) u := by
    cases r
    · simpa using hasDerivAt_const u (0 : ℝ)
    · simpa using hasDerivAt_log (hu.1 rfl).ne'
  unfold obj score
  apply HasDerivAt.fun_sum
  intro i _
  convert ((dk (hu.2 i)).comp u (((hasDerivAt_id' u).const_mul (a i)).add_const (b i))).add
    extra using 1
  · rfl
  simp
  ring

private theorem anti (active : ∃ i, a i ≠ 0) : StrictAntiOn (score r a b) (dom r a b) := by
  intro u hu v hv lt
  have extra : (if r then 1/v else 0) ≤ (if r then 1/u else 0) := by
    split
    next h => exact one_div_le_one_div_of_le (hu.1 h) lt.le
    exact le_rfl
  have strict (i : Fin n) (hi : a i ≠ 0) :
      -a i*g (a i*v+b i) < -a i*g (a i*u+b i) := by
    rcases hi.lt_or_gt with h|h
    · exact mul_lt_mul_of_pos_left (inc (hv.2 i) (hu.2 i)
        (add_lt_add_left (mul_lt_mul_of_neg_left lt h) _)) (neg_pos.mpr h)
    exact mul_lt_mul_of_neg_left (inc (hu.2 i) (hv.2 i)
      (add_lt_add_left (mul_lt_mul_of_pos_left lt h) _)) (neg_neg_of_pos h)
  obtain ⟨i,hi⟩ := active
  refine Finset.sum_lt_sum (fun j _ ↦ add_le_add ?_ extra)
    ⟨i,Finset.mem_univ _,add_lt_add_of_lt_of_le (strict i hi) extra⟩
  by_cases e : a j = 0
  · simp [e]
  exact (strict j e).le

theorem best (active : ∃ i, a i ≠ 0) (hu : u ∈ dom r a b) (hz : score r a b u = 0)
    (hv : v ∈ dom r a b) (ne : v ≠ u) : obj r a b v < obj r a b u := by
  rcases ne.lt_or_gt with h|h
  · have sub := segment hv hu
    have mon : StrictMonoOn (obj r a b) (Icc v u) := by
      apply strictMonoOn_of_deriv_pos (convex_Icc _ _)
      · exact fun t ht ↦ (derivAt (sub ht)).continuousAt.continuousWithinAt
      intro t ht
      rw [interior_Icc] at ht
      have ht' := sub ⟨ht.1.le,ht.2.le⟩
      rw [(derivAt ht').deriv,← hz]
      exact anti active ht' hu ht.2
    exact mon ⟨le_rfl,h.le⟩ ⟨h.le,le_rfl⟩ h
  have sub := segment hu hv
  have mon : StrictAntiOn (obj r a b) (Icc u v) := by
    apply strictAntiOn_of_deriv_neg (convex_Icc _ _)
    · exact fun t ht ↦ (derivAt (sub ht)).continuousAt.continuousWithinAt
    intro t ht
    rw [interior_Icc] at ht
    have ht' := sub ⟨ht.1.le,ht.2.le⟩
    rw [(derivAt ht').deriv,← hz]
    exact anti active hu ht' ht.1
  exact mon ⟨le_rfl,h.le⟩ ⟨h.le,le_rfl⟩ h

theorem root (hu : u ∈ dom r a b) (hv : v ∈ dom r a b) (le : u ≤ v)
    (lo : 0 ≤ score r a b u) (hi : score r a b v ≤ 0) :
    ∃ t ∈ Icc u v, t ∈ dom r a b ∧ score r a b t = 0 := by
  have sub := segment hu hv
  have cont : ContinuousOn (score r a b) (Icc u v) := by
    unfold score
    apply continuousOn_finsetSum
    intro i _ t ht
    apply ContinuousAt.continuousWithinAt
    have h := sq ((sub ht).2 i)
    have h1 : 1-(a i*t+b i)^2 ≠ 0 := by linarith
    have h2 : 2-(a i*t+b i)^2 ≠ 0 := by linarith
    apply ContinuousAt.add
    · unfold g
      fun_prop (disch := assumption)
    split
    next e => exact continuousAt_const.div continuousAt_id ((sub ht).1 e).ne'
    exact continuousAt_const
  obtain ⟨t,ht,h⟩ := intermediate_value_Icc' le cont (show 0 ∈ Icc _ _ from ⟨hi,lo⟩)
  exact ⟨t,ht,sub ht,h⟩

def locA (s : ℝ) (_ : Fin n) := -(2*s)⁻¹
def locB (x : Fin n → ℝ) (s : ℝ) (i : Fin n) := x i / (2*s)
def scA (x : Fin n → ℝ) (m : ℝ) (i : Fin n) := (x i-m)/2

def supported (x : Fin n → ℝ) (m s : ℝ) :=
  0 < s ∧ ∀ i, (x i-m)/(2*s) ∈ Ioo (-1 : ℝ) 1

/-- Log likelihood with the common additive constant n log 2 omitted. -/
def ll (x : Fin n → ℝ) (m s : ℝ) :=
  ∑ i, (kernel ((x i-m)/(2*s)) - log s)

private theorem loc_eq (x : Fin n → ℝ) (m s : ℝ) (i : Fin n) :
    locA s i*m + locB x s i = (x i-m)/(2*s) := by unfold locA locB; ring

private theorem sc_eq (x : Fin n → ℝ) (m s : ℝ) (i : Fin n) :
    scA x m i*s⁻¹ = (x i-m)/(2*s) := by unfold scA; ring

theorem loc_dom (x : Fin n → ℝ) (m s : ℝ) (hs : 0 < s) :
    supported x m s ↔ m ∈ dom false (locA s) (locB x s) := by
  simp [supported,dom,loc_eq,hs]

theorem loc_obj (x : Fin n → ℝ) (m s : ℝ) :
    ll x m s = obj false (locA s) (locB x s) m - n * log s := by
  simp [ll,obj,loc_eq,Finset.sum_sub_distrib,nsmul_eq_mul]

theorem sc_dom (x : Fin n → ℝ) (m s : ℝ) :
    supported x m s ↔ s⁻¹ ∈ dom true (scA x m) 0 := by
  simp [supported,dom,sc_eq]

theorem sc_obj (x : Fin n → ℝ) (m s : ℝ) :
    ll x m s = obj true (scA x m) 0 s⁻¹ := by
  simp [ll,obj,sc_eq,sub_eq_add_neg]

theorem center (x : Fin n → ℝ) (m s : ℝ) (p : Equiv.Perm (Fin n))
    (symm : ∀ i, x (p i) = 2 * m - x i) (hn : 0 < n) {z : ℝ} (hz : supported x z s) :
    supported x m s ∧ (z ≠ m → ll x z s < ll x m s) := by
  have hs := hz.1
  have hm : supported x m s := by
    refine ⟨hs,fun i ↦ ?_⟩
    have d := show 0 < 2*s by positivity
    have h (j) := hz.2 j
    simp only [mem_Ioo,lt_div_iff₀ d,div_lt_iff₀ d] at h ⊢
    have h' := h (p i)
    rw [symm] at h'
    constructor <;> linarith [h i]
  refine ⟨hm,fun ne ↦ ?_⟩
  have zero : score false (locA s) (locB x s) m = 0 := by
    let f := fun i ↦ -locA s i * g (locA s i*m + locB x s i)
    have eq (i) : f (p i) = -f i := by
      have e : locA s (p i)*m + locB x s (p i) = -(locA s i*m + locB x s i) := by
        unfold locA locB
        rw [symm]
        ring
      have odd (y : ℝ) : g (-y) = -g y := by simp [g]; ring
      unfold f
      rw [e,odd]
      simp [locA]
    have h := Equiv.sum_comp p f
    simp only [eq,Finset.sum_neg_distrib] at h
    simp only [score,Bool.false_eq_true,ite_false,add_zero]
    change ∑ i, f i = 0
    linarith
  rw [loc_obj,loc_obj]
  exact sub_lt_sub_right (best ⟨⟨0,hn⟩,by simp [locA,hs.ne']⟩
    ((loc_dom _ _ _ hs).mp hm) zero ((loc_dom _ _ _ hs).mp hz) ne) _

/-- Eliminate the latent probability from a half-shape quantile. -/
theorem weight_formula {p : ℝ} (hp : p ∈ Icc (0 : ℝ) 1) :
    let t := quantile (1/2) p / 2
    weight (1/2) p = (1-t^2)/(2*√(2-t^2)) := by
  simp only [quantile,weight,ite_eq_left (by norm_num : (1:ℝ)/2 < 1),
    show (1:ℝ)-1/2 = 1/2 by norm_num,← sqrt_eq_rpow]
  let a := √p
  let b := √(1-p)
  have eq : a^2+b^2 = 1 := by
    unfold a b
    rw [sq_sqrt hp.1,sq_sqrt (sub_nonneg.mpr hp.2)]
    ring
  change a*b/(a+b) = (1-((a-b)/(1/2)/2)^2)/(2*√(2-((a-b)/(1/2)/2)^2))
  rw [show (a-b)/(1/2)/2 = a-b by ring,show 2-(a-b)^2 = (a+b)^2 by nlinarith,
    sqrt_sq (show 0 ≤ a+b by unfold a b; positivity),show 1-(a-b)^2 = 2*(a*b) by nlinarith]
  rw [mul_div_mul_left _ _ (by norm_num : (2:ℝ) ≠ 0)]

theorem graph_log {x : Fin n → ℝ} {m s : ℝ} {p : Fin n → ℝ}
    (h : supported x m s) (hg : (m, p) ∈ heldScaleGraph x (1 / 2) s) :
    0 < graphLikelihood (1/2) s (m,p) ∧
    log (graphLikelihood (1/2) s (m,p)) = ll x m s - n*log 2 := by
  have hs := h.1
  have point (i : Fin n) :
      0 < weight (1/2) (p i)/s ∧ log (weight (1/2) (p i)/s) =
        kernel ((x i-m)/(2*s)) - log s - log 2 := by
    have e : quantile (1/2) (p i)/2 = (x i-m)/(2*s) := by
      have he : m + s*quantile (1/2) (p i) = x i := (hg i).2
      rw [← he]
      field_simp
      ring
    have w := weight_formula (show p i ∈ Icc (0:ℝ) 1 from (hg i).1)
    dsimp only at w
    rw [e] at w
    have ht := sq (h.2 i)
    have h1 : 0 < 1-((x i-m)/(2*s))^2 := by linarith
    have h2 : 0 < 2-((x i-m)/(2*s))^2 := by linarith
    rw [w]
    refine ⟨by positivity,?_⟩
    rw [log_div (by positivity) hs.ne',log_div h1.ne' (by positivity),
      log_mul (by norm_num) (by positivity),log_sqrt h2.le]
    unfold kernel
    ring
  unfold graphLikelihood
  refine ⟨Finset.prod_pos (fun i _ ↦ (point i).1),?_⟩
  rw [Real.log_prod (fun i _ ↦ (point i).1.ne')]
  simp only [(fun i ↦ (point i).2),ll,Finset.sum_sub_distrib,Finset.sum_const,
    Finset.card_univ,Fintype.card_fin,nsmul_eq_mul]

/-- Strict log comparisons on the open support suffice on the closed
quantile graph. Outside the open support every graph point has zero height. -/
theorem graph_best {x : Fin n → ℝ} {m s : ℝ} (h : supported x m s) :
    ∃ p, (m, p) ∈ heldScaleGraph x (1 / 2) s ∧
      ∀ z t q, 0 < t → (z, q) ∈ heldScaleGraph x (1 / 2) t →
        (supported x z t → ll x z t < ll x m s) →
        graphLikelihood (1/2) t (z,q) < graphLikelihood (1/2) s (m,p) := by
  have d := show 0 < 2*s from mul_pos (by norm_num) h.1
  obtain ⟨p,hp,_⟩ := (held_positive_shape_scale_location_graph x
    (by norm_num : (0:ℝ) < 1/2) h.1 m).mpr (fun i ↦ by
      have hi := h.2 i
      simp only [mem_Ioo,lt_div_iff₀ d,div_lt_iff₀ d] at hi
      exact abs_le.mpr ⟨by linarith [hi.1],by linarith [hi.2]⟩)
  refine ⟨p,hp,fun z t q ht hq lt ↦ ?_⟩
  obtain ⟨pos,eq⟩ := graph_log h hp
  by_cases hz : supported x z t
  · obtain ⟨pos',eq'⟩ := graph_log hz hq
    exact (log_lt_log_iff pos' pos).mp (by rw [eq,eq']; linarith [lt hz])
  have bad : ¬ ∀ i, (x i-z)/(2*t) ∈ Ioo (-1 : ℝ) 1 := fun hb ↦ hz ⟨ht,hb⟩
  obtain ⟨i,hi⟩ := not_forall.mp bad
  have e : quantile (1/2) (q i)/2 = (x i-z)/(2*t) := by
    have he : z + t*quantile (1/2) (q i) = x i := (hq i).2
    rw [← he]
    field_simp
    ring
  rw [← e] at hi
  have hqi : q i ∈ Icc (0:ℝ) 1 := (hq i).1
  have bd : quantile (1/2) (q i)/2 ∈ Icc (-1:ℝ) 1 := by
    rw [quantile,← sqrt_eq_rpow,← sqrt_eq_rpow]
    have a := sqrt_nonneg (q i)
    have b := sqrt_nonneg (1-q i)
    have ha := sq_sqrt hqi.1
    have hb := sq_sqrt (sub_nonneg.mpr hqi.2)
    constructor <;> nlinarith [hqi.1,hqi.2]
  have edge : quantile (1/2) (q i)/2 = -1 ∨ quantile (1/2) (q i)/2 = 1 := by
    simp only [mem_Ioo] at hi
    rcases bd with ⟨l,u⟩
    grind
  have zero : weight (1/2) (q i) = 0 := by
    have hh := weight_formula hqi
    dsimp only at hh
    rcases edge with e|e <;> rw [e] at hh <;> norm_num at hh <;> exact hh
  have hzero : graphLikelihood (1/2) t (z,q) = 0 :=
    Finset.prod_eq_zero (Finset.mem_univ i) (by simp only [zero,zero_div])
  rwa [hzero]
end UnivariateML.TukeyHalf
