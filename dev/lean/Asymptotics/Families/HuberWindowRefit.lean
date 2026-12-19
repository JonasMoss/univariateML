module

public import Asymptotics.Families.HuberWindowBarrier
public import Asymptotics.Families.HuberNuisanceArgmax

set_option linter.style.header false

/-! # Unrestricted refits and profile values at every cutoff

A competitor realizing the score update is feasible inside the same
box. Comparing every maximizer with this one trial gives both the
linear representation of the nuisance estimates and the optimal value.

## Deviations

Standardized truth and a fixed cutoff window. The assertions are
simultaneous over the entire window, including the true face.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
namespace Asymptotics.HuberWindow
noncomputable section

open HuberProfile HuberFaceScore Face
open GB2Cubic (Window Paths lo width)
local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "Mat" => Matrix (Fin 2) (Fin 2) ℝ
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {ν : Measure ℝ}

variable {n : ℕ} {J : Mat} {z : V} {ε : ℝ}

def tol (ε : ℝ) := min (1 / 2) (min (ε/3) (ε^2/8))

theorem tol_pos (he : 0 < ε) : 0 < tol ε := by unfold tol; positivity

def Captured (f : ℝ × ℝ → ℝ) (M : ℝ) :=
  (∃ p ∈ fixed.region, Fits f p ∧ M = f p) ∧
    ∀ p, Fits f p → p ∈ fixed.region ∧ M = f p

def Accurate (n : ℕ) (J : Mat) (z : V) (ε : ℝ) (f : ℝ × ℝ → ℝ) (M c : ℝ) :=
  Captured f M ∧
    |M - c - quadratic J z (step J z)| < ε/2 ∧
    ∀ p, Fits f p → ‖localParam n p.1 p.2 - step J z‖ < ε

theorem single (s : IIDSample P ν) (hn : 0 < n) (ω : Ω) (hJ : Suitable J)
    {K : ℝ} (hk : 0 < K) (hz : ‖z‖ ≤ K) (hr : (2 * K + 2) / sqrt n < 1 / 2)
    {f : ℝ × ℝ → ℝ} {M c : ℝ} (he : 0 < ε)
    (ha : Approx n J z ((2 * K + 2) / sqrt n) (tol ε) f c)
    {g : ℝ → ℝ} (hg : ConvexOn ℝ univ g)
    (hf : ∀ m σ : ℝ, 0 < σ → f (m,σ) - f (0,1) = sharpGain g s n ω m σ)
    (hm : ∃ p ∈ fixed.region, M = f p ∧ ∀ q ∈ fixed.region, f q ≤ f p) :
    Accurate n J z ε f M c := by
  have hd : Dominates J := hJ.elim (fun h ↦ h.symm ▸ laplace_dominates)
    (fun h ↦ h.symm ▸ normal_dominates)
  obtain ⟨⟨q,hq,eq⟩,all⟩ := cover hr
    (confine s hn ω hd hk hz hr (min_le_left _ _) ha hg hf) hm
  have hc : Captured f M := ⟨⟨q,inside_fixed hr (all q hq).1,hq,eq⟩,
    fun p hp ↦ ⟨inside_fixed hr (all p hp).1,(all p hp).2⟩⟩
  obtain ⟨m,σ,hσ,hm',hs,hv⟩ := realize hn hr (step J z)
    ((step_bound hJ z).trans (hz.trans (by linarith)))
  have hl := ha _ _ hm' hs
  rw [hv] at hl
  have ht := hq.2 (m,σ) hσ
  have lower : quadratic J z (step J z) - tol ε < M - c := by
    linarith only [eq,ht,(abs_lt.mp hl).1]
  have upper (p) (hp : Fits f p) :
      M - c < quadratic J z (localParam n p.1 p.2) + tol ε := by
    obtain ⟨⟨a,b⟩,e⟩ := all p hp
    rw [e]
    linarith only [(abs_lt.mp (ha _ _ a b)).2]
  obtain ⟨ha',hb'⟩ := le_min_iff.mp (show tol ε ≤ min (ε/3) (ε^2/8) from min_le_right _ _)
  refine ⟨hc,abs_lt.mpr ⟨by linarith only [lower,ha',he],?_⟩,?_⟩
  · have h := step_gap hJ z (localParam n q.1 q.2)
    linarith only [upper q hq,ha',he,h, sq_nonneg ‖localParam n q.1 q.2 - step J z‖]
  intro p hp
  have h := step_gap hJ z (localParam n p.1 p.2)
  by_contra! hbad
  have hsq := pow_le_pow_left₀ he.le hbad 2
  linarith only [lower,upper p hp,h,hb',hsq,sq_pos_of_pos he]

abbrev Log := (ℕ → ℝ) → Window → ℝ × ℝ → ℝ

def Slices (s : IIDSample P ν) (L : ℕ → Log) :=
  ∀ᶠ n in atTop, ∀ t, ∃ g : ℝ → ℝ, ConvexOn ℝ univ g ∧
    ∀ (ω : Ω) (m σ : ℝ), 0 < σ →
      L n (fun i ↦ s.obs i ω) t (m,σ) - L n (fun i ↦ s.obs i ω) t (0,1) =
        sharpGain g s n ω m σ

def Uniform (s : IIDSample P ν) (J : Mat) (Z : ℕ → Ω → V) (L : ℕ → Log)
    (G : ℕ → Ω → Paths) :=
  ∀ R : ℝ, 0 ≤ R → ∀ δ : ℝ, 0 < δ → ∀ᶠ i in highProbability P, ∀ t,
    Approx i.1 J (Z i.1 i.2) (R / sqrt i.1) δ (L i.1 (fun j ↦ s.obs j i.2) t)
      (L i.1 (fun j ↦ s.obs j i.2) lo (0,1) + G i.1 i.2 t)

variable {s : IIDSample P ν} {L : ℕ → Log} {G : ℕ → Ω → Paths} {Z : ℕ → Ω → V}

theorem uniform_of_expansion {D : ℕ → Ω → ℝ → ℝ → Window → ℝ}
    (hd : ∀ n ω m σ t, L n (fun i ↦ s.obs i ω) t (m, σ) -
      L n (fun i ↦ s.obs i ω) lo (0, 1) = D n ω m σ t)
    (hu : ∀ R : ℝ, 0 ≤ R → ∀ δ : ℝ, 0 < δ →
      Tendsto (fun n : ℕ ↦ P {ω | ∃ m σ : ℝ, |m| ≤ R/sqrt n ∧ |σ-1| ≤ R/sqrt n ∧
        ∃ t, δ ≤ |D n ω m σ t - (quadratic J (Z n ω) (localParam n m σ) + G n ω t)|})
        atTop (𝓝 0)) :
    Uniform s J Z L G := by
  intro R hr δ hd'
  rw [highProbability_iff]
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds (hu R hr δ hd')
    (fun _ ↦ bot_le) (fun n ↦ measure_mono ?_)
  intro ω h
  by_contra h'
  apply h
  intro t m σ hm hs
  apply lt_of_not_ge
  intro hbad
  apply h'
  refine ⟨m,σ,hm,hs,t,?_⟩
  rw [← hd]
  convert hbad using 2
  ring

def Controlled (s : IIDSample P ν) (J : Mat) (Z : ℕ → Ω → V) (L : ℕ → Log)
    (G : ℕ → Ω → Paths) :=
  ∀ ε : ℝ, 0 < ε → ∀ᶠ i in highProbability P, ∀ t,
    Accurate i.1 J (Z i.1 i.2) ε (L i.1 (fun j ↦ s.obs j i.2) t)
      (maximum fixed (L i.1) (fun j ↦ s.obs j i.2) t)
      (L i.1 (fun j ↦ s.obs j i.2) lo (0,1) + G i.1 i.2 t)

def JointContinuous (L : ℕ → Log) :=
  ∀ n, Continuous (fun z : (ℕ → ℝ) × Window × fixed.region ↦ L n z.1 z.2.1 z.2.2)

theorem control (hJ : Suitable J) (hz : BoundedInProbability P Z) (hc : JointContinuous L)
    (hg : Slices s L) (hu : Uniform s J Z L G) : Controlled s J Z L G := by
  intro ε he
  refine highProbability_of_bounded hz ?_
  intro K hk
  have ht : Tendsto (fun n : ℕ ↦ (2 * K + 2) / sqrt n) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
  filter_upwards [highProbability_atTop P hg,hu (2 * K + 2) (by positivity) _ (tol_pos he),
    highProbability_atTop P (eventually_gt_atTop (0:ℕ)),
    highProbability_atTop P (ht.eventually (gt_mem_nhds (by norm_num : (0:ℝ)<1 / 2)))]
    with i hi ha hn hr hb t
  obtain ⟨g,hg',hf⟩ := hi t
  exact single s hn i.2 hJ hk hb hr he (ha t) hg' (hf i.2)
    (attained fixed _ (hc i.1) (fun j ↦ s.obs j i.2) t)

end
end Asymptotics.HuberWindow
end
