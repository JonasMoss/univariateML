module

public import UnivariateML.Family.ZipfMandelbrotShape
public import UnivariateML.Family.ZipfMandelbrotExponent
import Mathlib.Tactic

set_option linter.style.header false

/-!
# The two-rank Zipf–Mandelbrot maximizing curve

The parameter s times the first log spacing is the log odds.
Every real log odds is attained for every shift. Thus a fit with a
fixed reference shift gives the entire joint maximizing set.

## Deviations

The curve is parametrized by its unique exponent at any chosen shift.
The result does not prescribe a numerical selector on this curve.
-/

@[expose] public section

open Real Set

namespace UnivariateML.ZipfMandelbrot

noncomputable section

variable {n : ℕ} {s t v w : ℝ}

theorem two_equal (hv : -1 < v) (hw : -1 < w) (h : s * spacing v = t * spacing w) :
    mass s v 2 1 = mass t w 2 1 ∧ mass s v 2 2 = mass t w 2 2 := by
  have e := ((first_odds (N := 2) le_rfl hv s).trans h).trans
    (first_odds (N := 2) le_rfl hw t).symm
  have h1 (a b : ℝ) : 0 < mass a b 2 1 := mass_pos a b (0 : Fin (1 + 1))
  have h2 (a b : ℝ) : 0 < mass a b 2 2 := mass_pos a b (1 : Fin (1 + 1))
  have hn (a b : ℝ) : mass a b 2 1 + mass a b 2 2 = 1 := by
    simpa [Finset.sum_range_succ] using normalized a b (m := 2) (by decide)
  have he := congrArg Real.exp e
  rw [exp_sub, exp_sub, exp_log (h1 _ _), exp_log (h1 _ _), exp_log (h2 _ _),
    exp_log (h2 _ _), div_eq_div_iff (h2 _ _).ne' (h2 _ _).ne'] at he
  constructor <;> nlinarith [hn s v, hn t w, congrArg (fun x ↦ mass s v 2 1 * x) (hn t w),
    congrArg (fun x ↦ mass t w 2 1 * x) (hn s v)]

theorem two_likelihood (x : Fin n → Fin 2) (hv : -1 < v) (hw : -1 < w)
    (h : s * spacing v = t * spacing w) :
    likelihood s v (ranks x) 2 = likelihood t w (ranks x) 2 := by
  have he := two_equal hv hw h
  refine Finset.prod_congr rfl fun i _ ↦ ?_
  unfold ranks
  generalize x i = j
  fin_cases j
  · exact he.1
  · exact he.2

theorem two_profile (x : Fin n → Fin 2) (hv : -1 < v) (hw : -1 < w) (s : ℝ) :
    FixedEndpointFit {q | -1 < q.2} (ranks x) 2 (s, v) ↔
      exponentFit w x (s * spacing v / spacing w) := by
  have hp := (spacing_pos hw).ne'
  have eq (a b : ℝ) (hb : -1 < b) :=
    two_likelihood x hb hw (s := a) (t := a * spacing b / spacing w)
      (div_mul_cancel₀ _ hp).symm
  constructor
  · intro h u _
    exact (h.2 (u, w) hw).trans_eq (eq s v hv)
  · intro h
    refine ⟨hv, fun q hq ↦ ?_⟩
    exact (eq q.1 q.2 hq).trans_le
      ((show likelihood _ w (ranks x) 2 ≤ likelihood _ w (ranks x) 2 from
        h (mem_univ (q.1 * spacing q.2 / spacing w))).trans_eq (eq s v hv).symm)

theorem two_exists_iff (x : Fin n → Fin 2) (hn : 0 < n) :
    (∃ q, FixedEndpointFit {u | -1 < u.2} (ranks x) 2 q) ↔ mixed x := by
  have h := exponent_exists_iff (r := 1) (by decide) hn (v := 0) (by norm_num) x
  constructor
  · rintro ⟨⟨s, v⟩, hf⟩
    exact h.mp ⟨_, (two_profile x hf.1 (w := 0) (by norm_num) s).mp hf⟩
  · intro hm
    obtain ⟨s, hs⟩ := h.mpr hm
    refine ⟨(s, 0), (two_profile x (by norm_num) (w := 0) (by norm_num) s).mpr ?_⟩
    rwa [mul_div_cancel_right₀ _ (spacing_pos (v := 0) (by norm_num)).ne']

theorem two_curve (x : Fin n → Fin 2) (hn : 0 < n) (hm : mixed x)
    (hw : -1 < w) :
    ∃ t, ∀ s v : ℝ, -1 < v →
      (FixedEndpointFit {q | -1 < q.2} (ranks x) 2 (s, v) ↔ s * spacing v = t * spacing w) := by
  obtain ⟨t, ht, hu⟩ :=
    (exponent_existsUnique_iff (r := 1) (by decide) hn hw x).mpr hm
  refine ⟨t, fun s v hv ↦ ?_⟩
  rw [two_profile x hv hw, ← div_eq_iff (spacing_pos hw).ne']
  exact ⟨fun h ↦ hu _ h, fun h ↦ h.symm ▸ ht⟩

end

end UnivariateML.ZipfMandelbrot
