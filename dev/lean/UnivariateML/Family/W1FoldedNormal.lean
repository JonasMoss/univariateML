module

public import UnivariateML.Family.AE9FoldedNormal
import Mathlib.Tactic.Positivity

/-!
# Folded-normal crossing in physical location and scale

The exact variance-chart crossing and the other uniqueness branches
transport through the bijection between positive standard deviations
and positive variances.
-/

@[expose] public section

namespace UnivariateML.W1FoldedNormal

open Set Real MeasureTheory

private def D : Set (ℝ × ℝ) := Ici 0 ×ˢ Ioi 0

private def toVariance (p : ℝ × ℝ) : ℝ × ℝ := (p.1, p.2 ^ 2)

private noncomputable def toScale (p : ℝ × ℝ) : ℝ × ℝ := (p.1, sqrt p.2)

private theorem variance_mem {p : ℝ × ℝ} (hp : p ∈ D) : toVariance p ∈ D :=
  ⟨hp.1, pow_pos hp.2 _⟩

private theorem scale_mem {p : ℝ × ℝ} (hp : p ∈ D) : toScale p ∈ D :=
  ⟨hp.1, sqrt_pos.mpr hp.2⟩

private theorem variance_scale {p : ℝ × ℝ} (hp : p ∈ D) : toVariance (toScale p) = p :=
  Prod.ext rfl (sq_sqrt hp.2.le)

private theorem scale_variance {p : ℝ × ℝ} (hp : p ∈ D) : toScale (toVariance p) = p :=
  Prod.ext rfl (sqrt_sq hp.2.le)

private theorem isMaxOn_scale {F : ℝ × ℝ → ℝ} {p : ℝ × ℝ} (_hp : p ∈ D) :
    IsMaxOn (F ∘ toVariance) D p ↔ IsMaxOn F D (toVariance p) := by
  constructor
  · intro h q hq
    have hle := h (scale_mem hq)
    change F (toVariance (toScale q)) ≤ F (toVariance p) at hle
    change F q ≤ F (toVariance p)
    simpa only [variance_scale hq] using hle
  · exact fun h _ hq ↦ h (variance_mem hq)

private theorem unique_scale {F : ℝ × ℝ → ℝ}
    (h : ∃! t, t ∈ D ∧ IsMaxOn F D t) :
    ∃! p, p ∈ D ∧ IsMaxOn (F ∘ toVariance) D p := by
  obtain ⟨q, ⟨hq, hm⟩, hu⟩ := h
  refine ⟨toScale q, ⟨scale_mem hq, (isMaxOn_scale (scale_mem hq)).2 ?_⟩, ?_⟩
  · rwa [variance_scale hq]
  · intro p hp
    rw [← hu (toVariance p) ⟨variance_mem hp.1, (isMaxOn_scale hp.1).1 hp.2⟩,
      scale_variance hp.1]

/-- The fixed-count almost-everywhere singleton, the exact singleton on
zeros plus one positive level, and the unique outlier crossover, all
in physical location and scale. -/
theorem all_free {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    (hn : 0 < n) (k : ℕ) :
    let S : Set (ℝ × ℝ) := Ici 0 ×ˢ Ioi 0
    let L := fun {N : ℕ} (x : Fin N → ℝ) (p : ℝ × ℝ) ↦ FoldedNormal.logLik x p.1 (p.2 ^ 2)
    (∀ {N : ℕ}, 0 < N → ∀ x : Fin N → ℝ, (∀ i, 0 ≤ x i) →
      ((∃ p ∈ S, IsMaxOn (L x) S p) ↔ ∃ i j, x i ≠ x j) ∧
      ((∀ i j, x i = x j) → ¬ BddAbove ((L x) '' S))) ∧
    (let W := Fin.append (fun _ : Fin 1 ↦ k) w
     let z := fun x ↦ AE5Lomax.expanded W (Fin.append (fun _ : Fin 1 ↦ (0 : ℝ)) x)
     ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) → (∃ i j, x i < x j) →
       ∃! p, p ∈ S ∧ IsMaxOn (L (z x)) S p) ∧
    (∀ {N : ℕ}, 0 < N → ∀ (x : Fin N → ℝ) (v : ℝ), 0 < v →
      (∀ i, x i = 0 ∨ x i = v) → (∃ i, x i = 0) → (∃ i, x i = v) →
      let f := FoldedNormal.avg (fun i ↦ x i / v)
      (∃! p, p ∈ S ∧ IsMaxOn (L x) S p) ∧
      (IsMaxOn (L x) S (0, sqrt (v ^ 2 * f)) ↔ f ≤ 1 / 3) ∧
      (1 / 3 < f → ∃ u ∈ Ioo (0 : ℝ) 1, (1 - u / artanh u) / u ^ 2 = f ∧
        {p ∈ S | IsMaxOn (L x) S p} = {(v * (f * u), sqrt (v ^ 2 * (f - (f * u) ^ 2)))})) ∧
    (∃! c, c ∈ Ioi (5 : ℝ) ∧
      let x : Fin 100 → ℝ := fun i ↦ if i = 0 then c else 1
      (0, sqrt (FoldedNormal.m₂ x)) ∈ S ∧
        IsMaxOn (L x) S (0, sqrt (FoldedNormal.m₂ x)) ∧
        ∃ μ > 0, ∃ σ > 0, IsMaxOn (L x) S (μ, σ)) := by
  intro S L
  obtain ⟨hPoint, hAE, hOne, hCross⟩ := AE9FoldedNormal.all_free w hw hn k
  refine ⟨?_, ?_, ?_, ?_⟩
  · intro N hN x hx
    let F := fun p : ℝ × ℝ ↦ FoldedNormal.logLik x p.1 p.2
    obtain ⟨hAtt, hU⟩ := hPoint hN x hx
    refine ⟨?_, ?_⟩
    · rw [← hAtt]
      constructor
      · rintro ⟨p, hp, hm⟩
        exact ⟨toVariance p, variance_mem hp, (isMaxOn_scale hp).1 hm⟩
      · rintro ⟨q, hq, hm⟩
        refine ⟨toScale q, scale_mem hq, (isMaxOn_scale (F := F) (scale_mem hq)).2 ?_⟩
        rwa [variance_scale hq]
    · intro hx' hB
      apply hU hx'
      rcases hB with ⟨B, hB⟩
      refine ⟨B, ?_⟩
      rintro _ ⟨q, hq, rfl⟩
      apply hB
      exact ⟨toScale q, scale_mem hq, congrArg F (variance_scale hq)⟩
  · filter_upwards [hAE] with x h hx hx'
    exact unique_scale (h hx hx')
  · intro N hN x v hv hx hz hp f
    obtain ⟨hSing, hThreshold, hAbove⟩ := hOne hN x v hv hx hz hp
    have hpos : 0 < v ^ 2 * f := by
      obtain ⟨i, hi⟩ := hp
      have hsum : 0 < ∑ j, x j / v := by
        have hx0 (j : Fin N) : 0 ≤ x j := by
          rcases hx j with hj | hj
          · exact hj.symm ▸ le_rfl
          · exact hj.symm ▸ hv.le
        apply Finset.sum_pos' (fun j _ ↦ div_nonneg (hx0 j) hv.le)
        exact ⟨i, Finset.mem_univ i, by rw [hi]; positivity⟩
      exact mul_pos (pow_pos hv _) (div_pos hsum (Nat.cast_pos.mpr hN))
    have hp0 : (0, v ^ 2 * f) ∈ D := ⟨le_rfl, hpos⟩
    refine ⟨unique_scale hSing, ?_, ?_⟩
    · have h := isMaxOn_scale (F := fun p ↦ FoldedNormal.logLik x p.1 p.2) (scale_mem hp0)
      rw [variance_scale hp0] at h
      exact h.trans hThreshold
    · intro hf
      obtain ⟨u, hu, he, hset⟩ := hAbove hf
      let q : ℝ × ℝ := (v * (f * u), v ^ 2 * (f - (f * u) ^ 2))
      have hqwin : q ∈ D ∧ IsMaxOn (fun p ↦ FoldedNormal.logLik x p.1 p.2) D q := by
        have hq : q ∈ ({q} : Set (ℝ × ℝ)) := mem_singleton q
        rw [← hset] at hq
        exact hq
      refine ⟨u, hu, he, ?_⟩
      ext p
      constructor
      · rintro ⟨hp, hm⟩
        have hq' : toVariance p ∈ ({q} : Set (ℝ × ℝ)) := by
          rw [← hset]
          exact ⟨variance_mem hp, (isMaxOn_scale hp).1 hm⟩
        change p = toScale q
        rw [← mem_singleton_iff.mp hq', scale_variance hp]
      · intro hp
        change p = toScale q at hp
        subst p
        refine ⟨scale_mem hqwin.1,
          (isMaxOn_scale (F := fun p ↦ FoldedNormal.logLik x p.1 p.2) (scale_mem hqwin.1)).2 ?_⟩
        simpa only [variance_scale hqwin.1] using hqwin.2
  · have transfer (c : ℝ) :
        let x : Fin 100 → ℝ := fun i ↦ if i = 0 then c else 1
        let F := fun p : ℝ × ℝ ↦ FoldedNormal.logLik x p.1 p.2
        (c ∈ Ioi (5 : ℝ) ∧ (0,FoldedNormal.m₂ x) ∈ D ∧
          IsMaxOn F D (0,FoldedNormal.m₂ x) ∧
          ∃ μ > 0, ∃ t > 0, IsMaxOn F D (μ,t)) ↔
        (c ∈ Ioi (5 : ℝ) ∧ toScale (0,FoldedNormal.m₂ x) ∈ D ∧
          IsMaxOn (F ∘ toVariance) D (toScale (0,FoldedNormal.m₂ x)) ∧
          ∃ μ > 0, ∃ σ > 0, IsMaxOn (F ∘ toVariance) D (μ,σ)) := by
      intro x F
      constructor
      · rintro ⟨hc, hz, hm, μ, hμ, t, ht, hmt⟩
        have hp : (μ,t) ∈ D := ⟨hμ.le, ht⟩
        refine ⟨hc, scale_mem hz, (isMaxOn_scale (scale_mem hz)).2 ?_,
          μ, hμ, sqrt t, sqrt_pos.mpr ht, (isMaxOn_scale (scale_mem hp)).2 ?_⟩
        · rwa [variance_scale hz]
        · rwa [variance_scale hp]
      · rintro ⟨hc, hz, hm, μ, hμ, σ, hσ, hms⟩
        have hp : (μ,σ) ∈ D := ⟨hμ.le, hσ⟩
        have ht : 0 < FoldedNormal.m₂ x := sqrt_pos.mp hz.2
        have hz' : (0, FoldedNormal.m₂ x) ∈ D := ⟨le_rfl, ht⟩
        refine ⟨hc, hz', ?_, μ, hμ, σ ^ 2, pow_pos hσ _, (isMaxOn_scale hp).1 hms⟩
        simpa only [variance_scale hz'] using (isMaxOn_scale hz).1 hm
    exact existsUnique_congr transfer |>.mp hCross

end UnivariateML.W1FoldedNormal

end
