module

public import Asymptotics.Families.NIGLevySelector
public import Asymptotics.Families.NIGIGDecision
import all Asymptotics.Families.NIGSideReport
import Mathlib.Tactic

set_option linter.style.header false

/-! # Measurable finite and inverse Gaussian choices at a fixed location

An ordinary winner is reported in the positive IG chart, with inverse
shape as its last coordinate. An IG winner has last coordinate zero.
On a positive sample the supported IG orientation is forced. Reflection
and translation give the corresponding choice for raw data.

## Deviations

The sample must be nonempty for the branch interpretation. The rule
prefers the ordinary fit if both branches win. Its value when neither
branch wins is a measurable fallback.
-/

@[expose] public section
open Set Filter Topology Real MeasureTheory ProbabilityTheory
open UnivariateML.NIG2Escape UnivariateML.NIGFaces
namespace Asymptotics.NIGIGHeld
open NIGLevySelect (RawFinite RawIG Finite IGWin Rule measurable_finite)
open NIGSecondIGTrace (chart)
open NIGIGExpansion (logModel)
open NIGIGOrientation (orient)
open NIGIGSelect (data)
open NIGDistinctEscape (nigLog)

variable {n : ℕ} {μ σ : ℝ}

def Win (y : Fin n → ℝ) (c : Param) : Prop :=
  (∃ p, RawFinite true 0 y p ∧ c = chart p) ∨
    ∃ H T u, RawIG true 0 y 1 H T u ∧ c = (H, T, u, 0)

open Classical in
noncomputable def choose (m : Rule true 0) (y : Fin n → ℝ) : Param :=
  if Finite true 0 y then chart (m.ordinary n y)
  else ((m.face n y).2.1, (m.face n y).2.2.1, (m.face n y).2.2.2, 0)

theorem chart_measurable : Measurable chart := by unfold chart; fun_prop

theorem choose_measurable (m : Rule true 0) (n : ℕ) :
    Measurable (choose (n := n) m) := by
  have hm := m.measurable_face n
  unfold choose
  exact Measurable.ite (measurable_finite true 0 n)
    (chart_measurable.comp (m.measurable_ordinary n))
    (hm.snd.fst.prodMk (hm.snd.snd.fst.prodMk (hm.snd.snd.snd.prodMk measurable_const)))

private theorem forced {y : Fin n → ℝ} (hn : 0 < n) (hy : ∀ i, 0 < y i)
    {H T u : ℝ} (hσ : σ = 1 ∨ σ = -1) (h : RawIG true 0 y σ H T u) : σ = 1 := by
  rcases hσ with hσ | hσ
  · exact hσ
  have hx := h.2.2.2.1 ⟨0,hn⟩
  rw [h.2.2.1 rfl,sub_zero,hσ,neg_one_mul] at hx
  exact False.elim ((neg_nonpos.mpr (hy _).le).not_gt hx)

theorem choose_win (m : Rule true 0) (y : Fin n → ℝ) (hn : 0 < n) (hy : ∀ i, 0 < y i)
    (h : Finite true 0 y ∨ IGWin true 0 y) : Win y (choose m y) := by
  unfold choose
  split
  · next hf => exact Or.inl ⟨_, m.ordinary_spec n y hf, rfl⟩
  · next hf =>
    obtain ⟨hσ,hi⟩ := m.face_spec n y (h.resolve_left hf)
    rw [forced hn hy hσ hi] at hi
    exact Or.inr ⟨_, _, _, hi, rfl⟩

theorem chart_pos {p : Param} (hp : p ∈ feasible) : 0 < (chart p).2.2.2 :=
  inv_pos.mpr ((abs_nonneg _).trans_lt hp.2)

theorem win_coordinate (y : Fin n → ℝ) (hn : 0 < n) (hy : ∀ i, 0 < y i)
    (_h : Finite true 0 y ∨ IGWin true 0 y) :
    (Finite true 0 y ↔ ∃ c, Win y c ∧ 0 < c.2.2.2) ∧
    (IGWin true 0 y ↔ ∃ c, Win y c ∧ c.2.2.2 = 0) := by
  refine ⟨⟨?_,?_⟩,⟨?_,?_⟩⟩
  · rintro ⟨p,hp⟩
    exact ⟨_, Or.inl ⟨p,hp,rfl⟩, chart_pos hp.1.1⟩
  · rintro ⟨c,(⟨p,hp,rfl⟩|⟨H,T,u,hi,rfl⟩),hc⟩
    · exact ⟨p,hp⟩
    · exact False.elim ((lt_irrefl (0:ℝ)) hc)
  · rintro ⟨σ,H,T,u,hσ,hi⟩
    rw [forced hn hy hσ hi] at hi
    exact ⟨_, Or.inr ⟨_,_,_,hi,rfl⟩,rfl⟩
  · rintro ⟨c,(⟨p,hp,rfl⟩|⟨H,T,u,hi,rfl⟩),hc⟩
    · exact False.elim ((chart_pos hp.1.1).ne' hc)
    · exact ⟨1,H,T,u,Or.inl rfl,hi⟩

open Classical in
noncomputable def rawChoose (m : Rule true μ) (σ : ℝ) (y : Fin n → ℝ) : Param :=
  if Finite true μ y then chart (orient σ μ (m.ordinary n y))
  else ((m.face n y).2.1, (m.face n y).2.2.1, σ * ((m.face n y).2.2.2 - μ), 0)

theorem rawChoose_measurable (m : Rule true μ) (σ : ℝ) (n : ℕ) :
    Measurable (rawChoose (n := n) m σ) := by
  have hm := m.measurable_face n
  unfold rawChoose
  apply Measurable.ite (measurable_finite true μ n)
  · exact chart_measurable.comp ((show Measurable (orient σ μ) by unfold orient; fun_prop).comp
      (m.measurable_ordinary n))
  · fun_prop

theorem rawChoose_win (m : Rule true μ) (hσ : σ = 1 ∨ σ = -1)
    (y : Fin n → ℝ) (hn : 0 < n) (hy : ∀ i, 0 < σ * (y i - μ))
    (h : Finite true μ y ∨ IGWin true μ y) :
    Win (fun i ↦ σ * (y i - μ)) (rawChoose m σ y) := by
  unfold rawChoose
  split
  · next hf =>
    exact Or.inl ⟨_, (NIGLevySelect.rawFinite_iff hσ true μ y _).mpr
      (m.ordinary_spec n y hf), rfl⟩
  · next hf =>
    obtain ⟨hs,hi⟩ := m.face_spec n y (h.resolve_left hf)
    have hi' := (NIGLevySelect.rawIG_iff hσ true μ y _ _ _ _).mpr hi
    have hs' : σ * (m.face n y).1 = 1 ∨ σ * (m.face n y).1 = -1 := by
      rcases hs with hs | hs <;> rcases hσ with rfl | rfl <;> norm_num [hs]
    rw [forced hn hy hs' hi'] at hi'
    exact Or.inr ⟨_, _, _, hi', rfl⟩

open NIGIGExpansion (ll base)
open NIGIGApprox (shift)
open NIGContinuationIGLaw (law)

noncomputable def logLik (y : Fin n → ℝ) (c : Param) :=
  ∑ i, logModel c.1 c.2.1 c.2.2.1 c.2.2.2 (y i)

noncomputable def gain (h t : ℝ) (y : Fin n → ℝ) (c : Param) :=
  logLik y c - logLik y (h,t,0,0)

theorem logLik_chart (y : Fin n → ℝ) {p : Param} (hp : p ∈ feasible) (hb : 0 ≤ p.2.1) :
    logLik y (chart p) = finLogLikelihood nigLog y p :=
  Finset.sum_congr rfl fun i _ ↦ NIGIGCompetitor.logModel_chart hp hb (y i)

theorem logLik_face (y : Fin n → ℝ) (H T : ℝ) :
    logLik y (H,T,0,0) = ∑ i, log (igDensity H T (y i)) := by
  simp [logLik, logModel]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {h t : ℝ}

theorem logLik_eq (s : IIDSample P (law h t)) (n : ℕ) (ω : Ω) (c : Param) :
    logLik (data s n ω) c = ll s n ω (shift h t c) := by
  have he : logLik (data s n ω) c =
      ∑ i ∈ Finset.range n, logModel c.1 c.2.1 c.2.2.1 c.2.2.2 (s.obs i ω) :=
    Fin.sum_univ_eq_sum_range (fun i ↦ logModel c.1 c.2.1 c.2.2.1 c.2.2.2 (s.obs i ω)) n
  rw [he]
  simp [ll,shift]

theorem logLik_truth (s : IIDSample P (law h t)) (n : ℕ) (ω : Ω) :
    logLik (data s n ω) (h,t,0,0) = base s n ω := by
  rw [logLik_face]
  exact Fin.sum_univ_eq_sum_range (fun i ↦ log (igDensity h t (s.obs i ω))) n

theorem logModel_measurable :
    Measurable (fun z : ℝ × Param ↦ logModel z.2.1 z.2.2.1 z.2.2.2.1 z.2.2.2.2 z.1) := by
  unfold logModel
  refine Measurable.ite (measurableSet_eq_fun (by fun_prop) measurable_const) ?_ ?_
  · apply Measurable.log
    unfold igDensity
    exact Measurable.ite (measurableSet_lt measurable_const (by fun_prop)) (by fun_prop)
      measurable_const
  · exact NIGSide.log_measurable.comp (f := fun z : ℝ × Param ↦
      (z.1,1/z.2.2.2.2,1/z.2.2.2.2-z.2.2.1,√(z.2.1*z.2.2.2.2),z.2.2.2.1)) (by fun_prop)

theorem logLik_measurable (n : ℕ) : Measurable (Function.uncurry (logLik (n := n))) := by
  unfold Function.uncurry logLik
  exact Finset.measurable_fun_sum _ fun i _ ↦ logModel_measurable.comp
    (f := fun z : (Fin n → ℝ) × Param ↦ (z.1 i,z.2)) (by fun_prop)

theorem gain_measurable (h t : ℝ) (n : ℕ) :
    Measurable (Function.uncurry (gain (n := n) h t)) :=
  (logLik_measurable n).sub ((logLik_measurable n).comp
    (f := fun z : (Fin n → ℝ) × Param ↦ (z.1,h,t,0,0)) (by fun_prop))

theorem gain_aemeasurable (h t : ℝ) {ν : Measure ℝ} (s : IIDSample P ν)
    {f : ℕ → Ω → Param} (hf : ∀ n, AEMeasurable (f n) P) (n : ℕ) :
    AEMeasurable (fun ω ↦ gain h t (data s n ω) (f n ω)) P :=
  (gain_measurable h t n).comp_aemeasurable
    ((NIGIGSelect.data_measurable s n).prodMk (hf n))

end Asymptotics.NIGIGHeld
