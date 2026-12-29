module

public import Asymptotics.Families.FKMLSupport
public import Mathlib.Analysis.Analytic.Linear
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Parameter dimensions for held FKML and Tukey models

Each free scalar uses one coordinate. The Tukey diagonal uses the same
shape coordinate twice. The analytic maps cover the admissible sets,
so their ranges may also contain inadmissible parameter values.

## Deviations
None.
-/

@[expose] public section
open Set Asymptotics.FKMLFractional Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLUnique

def freeDim : Option ℝ → ℕ
  | none => 1
  | some _ => 0

def fkmlDim (m s a b : Option ℝ) := (freeDim m + freeDim s) + (freeDim a + freeDim b)

def tukeyDim (m s a : Option ℝ) := (freeDim m + freeDim s) + freeDim a

def fkmlSet (m s a b : Option ℝ) : Set Chart := domain ∩ holds m s a b

def tukeySet (m s a : Option ℝ) : Set Chart :=
  {q | 0 < q.1.2 ∧ q.2.1 = q.2.2 ∧ q.1.1 ∈ allowed m ∧ q.1.2 ∈ allowed s ∧
    q.2.1 ∈ allowed a ∧ (a = none → q.2.1 ≤ 1 ∧ (m = none → -1 ≤ q.2.1))}

variable {m s a b : Option ℝ} {q : Chart}

theorem mem_fkmlSet : q ∈ fkmlSet m s a b ↔
    0 < q.1.2 ∧ q.2.1 ∈ Icc (-1 : ℝ) 1 ∧ q.2.2 ∈ Icc (-1 : ℝ) 1 ∧
    q.1.1 ∈ allowed m ∧ q.1.2 ∈ allowed s ∧ q.2.1 ∈ allowed a ∧ q.2.2 ∈ allowed b := by
  simp only [fkmlSet, domain, holds, mem_inter_iff, mem_prod, mem_ofPred_eq, and_assoc]

theorem mem_tukeySet : q ∈ tukeySet m s a ↔
    0 < q.1.2 ∧ q.2.1 = q.2.2 ∧ q.1.1 ∈ allowed m ∧ q.1.2 ∈ allowed s ∧
    q.2.1 ∈ allowed a ∧ (a = none → q.2.1 ≤ 1 ∧ (m = none → -1 ≤ q.2.1)) := Iff.rfl

theorem tukeySet_held_shape {r : ℝ} (hq : q ∈ tukeySet m s (some r)) :
    q.2.1 = r ∧ q.2.2 = r := by
  have hr : q.2.1 = r := hq.2.2.2.2.1
  exact ⟨hr, hq.2.1.symm.trans hr⟩

theorem tukeySet_free_shape (hq : q ∈ tukeySet m s none) :
    q.2.1 ≤ 1 ∧ (m = none → -1 ≤ q.2.1) := hq.2.2.2.2.2 rfl

theorem fkmlSet_locallyClosed (m s a b : Option ℝ) : IsLocallyClosed (fkmlSet m s a b) :=
  domain_locallyClosed.inter (holds_closed m s a b).isLocallyClosed

theorem tukeySet_locallyClosed (m s a : Option ℝ) : IsLocallyClosed (tukeySet m s a) := by
  have hσ : IsOpen {q : Chart | 0 < q.1.2} := isOpen_lt continuous_const (by fun_prop)
  have hd : IsClosed {q : Chart | q.2.1 = q.2.2} := isClosed_eq (by fun_prop) (by fun_prop)
  have hm := (allowed_closed m).preimage (show Continuous (fun q : Chart ↦ q.1.1) by fun_prop)
  have hs := (allowed_closed s).preimage (show Continuous (fun q : Chart ↦ q.1.2) by fun_prop)
  have ha := (allowed_closed a).preimage (show Continuous (fun q : Chart ↦ q.2.1) by fun_prop)
  have hu : IsClosed {q : Chart | q.2.1 ≤ 1} := isClosed_le (by fun_prop) continuous_const
  have hl : IsClosed {q : Chart | -1 ≤ q.2.1} := isClosed_le continuous_const (by fun_prop)
  have hb : IsClosed {q : Chart | a = none → q.2.1 ≤ 1 ∧ (m = none → -1 ≤ q.2.1)} := by
    cases a with
    | some r => simp
    | none =>
      cases m with
      | some r => simpa using hu
      | none => simp only [forall_const]; exact hu.inter hl
  exact hσ.isLocallyClosed.inter (hd.inter (hm.inter (hs.inter (ha.inter hb)))).isLocallyClosed

private def Cover {E : Type} [NormedAddCommGroup E] [NormedSpace ℝ E] (d : ℕ) (S : Set E) :=
  ∃ Φ : (Fin d → ℝ) → E, AnalyticOnNhd ℝ Φ univ ∧ S ⊆ range Φ

private theorem scalar (m : Option ℝ) : Cover (freeDim m) (allowed m) := by
  cases m with
  | none =>
    let f : (Fin 1 → ℝ) →L[ℝ] ℝ := ContinuousLinearMap.proj 0
    exact ⟨f, fun _ _ ↦ f.analyticAt _, fun x _ ↦ ⟨fun _ ↦ x, rfl⟩⟩
  | some r =>
    exact ⟨fun _ ↦ r, fun _ _ ↦ analyticAt_const, fun x hx ↦ ⟨0, Eq.symm hx⟩⟩

private theorem Cover.prod {E F : Type} [NormedAddCommGroup E] [NormedSpace ℝ E]
    [NormedAddCommGroup F] [NormedSpace ℝ F] {d k : ℕ} {S : Set E} {T : Set F}
    (hs : Cover d S) (ht : Cover k T) : Cover (d + k) (S ×ˢ T) := by
  obtain ⟨f, hf, hS⟩ := hs
  obtain ⟨g, hg, hT⟩ := ht
  let left : (Fin (d+k) → ℝ) →L[ℝ] (Fin d → ℝ) :=
    ContinuousLinearMap.pi (fun i ↦ ContinuousLinearMap.proj (Fin.castAdd k i))
  let right : (Fin (d+k) → ℝ) →L[ℝ] (Fin k → ℝ) :=
    ContinuousLinearMap.pi (fun i ↦ ContinuousLinearMap.proj (Fin.natAdd d i))
  refine ⟨fun z ↦ (f (left z), g (right z)), fun z _ ↦ ?_, ?_⟩
  · exact ((hf _ (mem_univ _)).comp (left.analyticAt z)).prod
      ((hg _ (mem_univ _)).comp (right.analyticAt z))
  · rintro ⟨x, y⟩ ⟨hx, hy⟩
    obtain ⟨p, hp⟩ := hS hx
    obtain ⟨q, hq⟩ := hT hy
    refine ⟨Fin.append p q, ?_⟩
    have hl : left (Fin.append p q) = p := funext (Fin.append_left p q)
    have hr : right (Fin.append p q) = q := funext (Fin.append_right p q)
    exact Prod.ext ((congrArg f hl).trans hp) ((congrArg g hr).trans hq)

theorem fkmlSet_chart (m s a b : Option ℝ) :
    ∃ Φ : (Fin (fkmlDim m s a b) → ℝ) → Chart, AnalyticOnNhd ℝ Φ univ ∧
      fkmlSet m s a b ⊆ range Φ := by
  obtain ⟨Φ, hΦ, h⟩ := ((scalar m).prod (scalar s)).prod ((scalar a).prod (scalar b))
  exact ⟨Φ, hΦ, fun _ hq ↦ h hq.2⟩

theorem tukeySet_chart (m s a : Option ℝ) :
    ∃ Φ : (Fin (tukeyDim m s a) → ℝ) → Chart, AnalyticOnNhd ℝ Φ univ ∧
      tukeySet m s a ⊆ range Φ := by
  obtain ⟨Φ, hΦ, h⟩ := ((scalar m).prod (scalar s)).prod (scalar a)
  refine ⟨fun z ↦ ((Φ z).1, (Φ z).2, (Φ z).2), fun z hz ↦ ?_, ?_⟩
  · have hl := AnalyticAt.comp analyticAt_fst (hΦ z hz)
    have hr := AnalyticAt.comp analyticAt_snd (hΦ z hz)
    exact hl.prod (hr.prod hr)
  · intro q hq
    obtain ⟨x, hx⟩ := h (show (q.1, q.2.1) ∈ _ from
      ⟨⟨hq.2.2.1, hq.2.2.2.1⟩, hq.2.2.2.2.1⟩)
    refine ⟨x, ?_⟩
    simp only [hx]
    exact Prod.ext rfl (Prod.ext rfl hq.2.1)

end Asymptotics.FKMLUnique
