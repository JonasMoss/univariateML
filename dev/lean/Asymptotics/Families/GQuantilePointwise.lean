module

public import Asymptotics.Families.GKBounds
public import Asymptotics.Families.GandhBounds
public import Asymptotics.Families.GQuantileAttainment

/-!
# Pointwise results for both nonnormal location-scale sections

With both shape parameters fixed there are measurable global maximizers with
probability tending to one. Every such sequence is consistent and has
the efficient pointwise Gaussian limit in the original median and scale.

## Deviations

For Tukey g-and-h only the full-support h > 0 case is covered here.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real UnivariateML
open Asymptotics.GQuantileWald Asymptotics.GQuantileTransport
open Asymptotics.GQuantileDerivatives Asymptotics.GQuantileAttainment

namespace Asymptotics.GQuantilePointwise

noncomputable section

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem smooth_gk (g : ℝ) {k : ℝ} (hk : 0 ≤ k) : ContDiff ℝ 2 (base (GK.shape g) k) := by
  apply smooth (GKConsistency.transport g hk) <;> dsimp [GK.shape] <;>
    fun_prop (disch := intros; positivity)

theorem smooth_gandh (g : ℝ) {h : ℝ} (hh : 0 < h) :
    ContDiff ℝ 2 (base (Gandh.shape g) h) := by
  apply smooth (GandhConsistency.transport g hh)
  · change ContDiff ℝ 2 (fun z ↦ Gandh.base g z)
    by_cases hg : g = 0 <;> simp only [Gandh.base, hg, ↓reduceIte] <;> fun_prop
  · dsimp [Gandh.shape]; fun_prop
  · dsimp [Gandh.shape]; fun_prop
  · dsimp [Gandh.shape]; fun_prop

private theorem degree {h : ℝ} (hh : 0 < h) :
    1 < 1 + 1 / (2 * h) ∧ (1 + 1 / (2 * h)) * h < 1 + h := by
  exact ⟨lt_add_of_pos_right _ (by positivity), by field_simp; linarith⟩

theorem exists_gk (g : ℝ) {k : ℝ} (hk : 0 ≤ k) {p : V} (hp : p ∈ D)
    (sample : IIDSample P (law (GK.shape g) k p)) :
    ∃ m : EstimatorSequence Ω V,
      MaximizesInProbability sample (L (base (GK.shape g) k)) D m ∧
      Consistent P m.estimate p := by
  obtain ⟨_,ht⟩ := GKConsistency.tail g hk (by norm_num : (1 : ℝ) < 2)
  exact exists_consistent hp sample ht
    ((GKConsistency.transport g hk).calibrated hp (fun z ↦ GKConsistency.entropy_bound g z hk) ht)

theorem exists_gandh (g : ℝ) {h : ℝ} (hh : 0 < h) {p : V} (hp : p ∈ D)
    (sample : IIDSample P (law (Gandh.shape g) h p)) :
    ∃ m : EstimatorSequence Ω V,
      MaximizesInProbability sample (L (base (Gandh.shape g) h)) D m ∧
      Consistent P m.estimate p := by
  obtain ⟨_,ht⟩ := GandhConsistency.tail g hh (degree hh).1 (degree hh).2
  exact exists_consistent hp sample ht ((GandhConsistency.transport g hh).calibrated hp
    (fun z ↦ GandhConsistency.entropy_bound g z hh) ht)

theorem dominated_gk (g : ℝ) {k : ℝ} (hk : 0 ≤ k) {p : V} (hp : p ∈ D) :
    Dominated (law (GK.shape g) k p) (base (GK.shape g) k) p := by
  obtain ⟨_,ht⟩ := GKConsistency.tail g hk (by norm_num : (1 : ℝ) < 10)
  obtain ⟨_,hw⟩ := GKBounds.weight g hk (smooth_gk g hk)
  exact GQuantileWeighted.dominated hp ht hw (by norm_num)
    (GQuantileBounds.density_integrable (GKConsistency.transport g hk) hp)

theorem dominated_gandh (g : ℝ) {h : ℝ} (hh : 0 < h) {p : V} (hp : p ∈ D) :
    Dominated (law (Gandh.shape g) h p) (base (Gandh.shape g) h) p := by
  obtain ⟨_,ht⟩ := GandhConsistency.tail g hh (degree hh).1 (degree hh).2
  obtain ⟨_,hw⟩ := GandhBounds.weight g hh (smooth_gandh g hh)
  exact GQuantileWeighted.dominated hp ht hw (by simpa using (degree hh).1)
    (GQuantileBounds.density_integrable (GandhConsistency.transport g hh) hp)

theorem gk_limit (g : ℝ) {k : ℝ} (hk : 0 ≤ k) {p : V} (hp : p ∈ D)
    (sample : IIDSample P (law (GK.shape g) k p)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample (L (base (GK.shape g) k)) D m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p
      (information (base (GK.shape g) k) (law (GK.shape g) k p) p) := by
  obtain ⟨_,ht⟩ := GKConsistency.tail g hk (by norm_num : (1 : ℝ) < 2)
  exact efficient (GKConsistency.transport g hk) (fun z ↦ GKConsistency.entropy_bound g z hk)
    rfl (smooth_gk g hk) ht hp (dominated_gk g hk hp) sample m hm

theorem gandh_limit (g : ℝ) {h : ℝ} (hh : 0 < h) {p : V} (hp : p ∈ D)
    (sample : IIDSample P (law (Gandh.shape g) h p)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample (L (base (Gandh.shape g) h)) D m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p
      (information (base (Gandh.shape g) h) (law (Gandh.shape g) h p) p) := by
  obtain ⟨_,ht⟩ := GandhConsistency.tail g hh (degree hh).1 (degree hh).2
  exact efficient (GandhConsistency.transport g hh)
    (fun z ↦ GandhConsistency.entropy_bound g z hh)
    rfl (smooth_gandh g hh) ht hp (dominated_gandh g hh hp) sample m hm

/-- Equality with the exact feasible log likelihood set in the finite-sample
modules. The dropped Gaussian constant is the same in both representations. -/
theorem graph_values (S : ℝ → GQuantile.Shape) (g k : ℝ)
    (ht : Transport (S g) k) {n : ℕ} (x : Fin n → ℝ) :
    GQuantile.values S x (fun _ _ a b ↦ a = g ∧ b = k) =
      finLogLikelihood (L (base (S g) k)) x '' D := by
  ext v
  constructor
  · rintro ⟨μ,σ,a,b,z,⟨ha,hb⟩,hs,_,hx,_,rfl⟩
    subst a
    subst b
    let p : V := !₂[μ,σ]
    have hp : p ∈ D := hs
    refine ⟨p,hp,Finset.sum_congr rfl ?_⟩
    intro i _
    rw [← hx i]
    exact ht.score_eq hp (z i)
  · rintro ⟨p,hp,rfl⟩
    choose z hz using fun i ↦ ht.surj hp (x i)
    refine ⟨p 0,p 1,g,k,z,⟨rfl,rfl⟩,hp,ht.nonneg,hz,
      fun i ↦ ht.reg.positive hp ht.nonneg (z i), Finset.sum_congr rfl ?_⟩
    intro i _
    rw [← hz i]
    exact (ht.score_eq hp (z i)).symm

/-- A two-parameter maximum for sorted or unsorted samples with ties. -/
theorem gandh_attained {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (g : ℝ) {h : ℝ}
    (hh : 0 < h) (hx : ∀ j, mult x j * h < n - mult x j) :
    ∃ q ∈ D, IsMaxOn (finLogLikelihood (L (base (Gandh.shape g) h)) x) D q := by
  let a := 1 + 1 / h
  have ha : 1 < a := lt_add_of_pos_right _ (by positivity)
  have hd (j : Fin n) : a * mult x j < n * (a - 1) := by
    unfold a
    field_simp
    linarith [hx j]
  have he : ∀ᶠ r : ℝ in 𝓝[<] a, ∀ j, r * mult x j < n * (r - 1) := by
    apply Filter.eventually_all.mpr
    intro j
    have ho : IsOpen {r : ℝ | r * mult x j < n * (r - 1)} :=
      isOpen_lt (by fun_prop) (by fun_prop)
    exact nhdsWithin_le_nhds (ho.mem_nhds (hd j))
  have hb : ∀ᶠ r : ℝ in 𝓝[<] a, r ∈ Ioo 1 a := Ioo_mem_nhdsLT ha
  obtain ⟨r,hr,hr'⟩ := (he.and hb).exists
  have hs : r * h < 1 + h := by
    have hi := hr'.2
    unfold a at hi
    field_simp at hi
    linarith
  obtain ⟨_,ht⟩ := GandhConsistency.tail g hh hr'.1 hs
  exact exists_global ht hn x hr

end
end Asymptotics.GQuantilePointwise
end
