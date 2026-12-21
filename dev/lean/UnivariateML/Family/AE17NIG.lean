module

public import UnivariateML.Family.AE5Lomax
public import UnivariateML.Family.NIG3Uniqueness
public import UnivariateML.Family.NIGHeldCriterion

import Mathlib.Tactic

set_option linter.style.header false

/-! Fixed-count almost-everywhere uniqueness for the normal inverse Gaussian
fits with held location, and with held location and tilt. The held values are
arbitrary reals fixed before the sample, including tilt zero.

The likelihood `joint` and the parameter domains `NIGHeldCriterion.domain z none`
and `NIGHeldCriterion.domain z (some b)` are those of the held existence
criteria. With `m` free coefficients the null set is taken over `2 * m + 1`
or more free levels with fixed positive counts.

A sample may also contain any fixed observations `y`. Taking every `y j` equal
to the held location gives the strata with observations exactly at that
location. These fixed observations do not count towards the level cutoff. -/

@[expose] public section

namespace UnivariateML.AE17NIG

open Set MeasureTheory Finset Real
open UnivariateML.NIG2Escape UnivariateML.NIGCollapse UnivariateML.NIG3UniqueAE
open UnivariateML.NIGHeldCriterion UnivariateML.AE5Lomax

noncomputable section

variable {n k : ℕ}

/-- Free levels repeated with their counts, followed by fixed observations. -/
def sample (w : Fin n → ℕ) (x : Fin n → ℝ) (y : Fin k → ℝ) :
    Fin (Fintype.card (Σ i, Fin (w i)) + k) → ℝ :=
  Fin.append (expanded w x) y

private theorem sum_expanded (w : Fin n → ℕ) (x : Fin n → ℝ) (f : ℝ → ℝ) :
    ∑ j, f (expanded w x j) = ∑ i, (w i : ℝ) * f (x i) := by
  classical
  calc
    _ = ∑ j : Σ i, Fin (w i), f (x j.1) :=
      (Fintype.sum_equiv (Fintype.equivFin _) _ _ (fun j ↦ by simp [expanded])).symm
    _ = _ := by rw [Fintype.sum_sigma]; simp

private theorem sum_sample (w : Fin n → ℕ) (x : Fin n → ℝ) (y : Fin k → ℝ) (f : ℝ → ℝ) :
    ∑ j, f (sample w x y j) = ∑ i, (w i : ℝ) * f (x i) + ∑ j, f (y j) := by
  rw [Fin.sum_univ_add]
  simp only [sample, Fin.append_left, Fin.append_right, sum_expanded]

private theorem density_pos {p : Param} (hp : p ∈ feasible) (t : ℝ) :
    0 < density p.1 p.2.1 p.2.2.1 (t-p.2.2.2) := by
  have ha : 0 < p.1 := (abs_nonneg _).trans_lt hp.2
  have hd : 0 < p.2.2.1 := hp.1
  let Q := NIGExponent.q p.2.2.1 (t-p.2.2.2)
  have hQ : 0 < Q := by unfold Q NIGExponent.q; positivity
  have hs := zero_lt_one.trans_le
    (NIGBessel.scaled_small_bounds (show 0 ≤ p.1*Q by positivity)).1
  unfold density NIGBessel.prefactor
  change 0 < (p.2.2.1*NIGBessel.scaled (p.1*Q)/(π*Q^2))*exp _
  positivity

private theorem isOpen_chart : IsOpen chart := by
  have h1 : Continuous (fun v : (Fin 4 → ℝ) × ℝ ↦ v.1 2) :=
    (continuous_apply 2).comp continuous_fst
  have h2 : Continuous (fun v : (Fin 4 → ℝ) × ℝ ↦ |v.1 1|) :=
    ((continuous_apply 1).comp continuous_fst).abs
  have h3 : Continuous (fun v : (Fin 4 → ℝ) × ℝ ↦ v.1 0) :=
    (continuous_apply 0).comp continuous_fst
  exact (isOpen_lt (continuous_const (y := (0:ℝ))) h1).inter (isOpen_lt h2 h3)

private theorem hasScore {P : Type*} [NormedAddCommGroup P] [NormedSpace ℝ P]
    {f : P × ℝ → ℝ} {p : P} {t : ℝ} (h : AnalyticAt ℝ f (p, t)) :
    HasDerivAt (fun s ↦ f (p, s)) (AE5Weighted.score f p t) t :=
  h.differentiableAt.hasFDerivAt.comp_hasDerivAt t
    ((hasDerivAt_const t p).prodMk (hasDerivAt_id t))

/-- Uniqueness on the image of an analytic injective parameter slice. The
sample map only has to add up scalar terms as weighted levels plus fixed ones. -/
private theorem slice_unique {m N : ℕ} (hn : m + m < n)
    (e : (Fin m → ℝ) → Fin 4 → ℝ) (he : AnalyticOnNhd ℝ e univ)
    (hinj : Function.Injective e) {D : Set Param}
    (hD : ∀ p, p ∈ D ↔ p ∈ feasible ∧ ∃ v, coords (e v) = p)
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (y : Fin k → ℝ)
    (s : (Fin n → ℝ) → Fin N → ℝ)
    (hs : ∀ x (f : ℝ → ℝ), ∑ j, f (s x j) = ∑ i, (w i : ℝ) * f (x i) + ∑ j, f (y j)) :
    ∀ᵐ x : Fin n → ℝ ∂volume, ∀ p q : Param,
      p ∈ D → IsMaxOn (joint (s x)) D p → q ∈ D → IsMaxOn (joint (s x)) D q → p = q := by
  let g (z : (Fin m → ℝ) × ℝ) : ℝ := logKernel (e z.1, z.2)
  let U : Set ((Fin m → ℝ) × ℝ) := {z | coords (e z.1) ∈ feasible}
  let W : ℝ := ∑ i, (w i : ℝ)
  let c (v : Fin m → ℝ) : ℝ := (∑ j, g (v, y j)) / W
  have hW : 0 < W := by
    have : Nonempty (Fin n) := ⟨⟨0, by omega⟩⟩
    exact sum_pos (fun i _ ↦ Nat.cast_pos.mpr (hw i)) univ_nonempty
  have hec : Continuous e := continuousOn_univ.mp he.continuousOn
  have hU : IsOpen U :=
    isOpen_chart.preimage ((hec.comp continuous_fst).prodMk continuous_snd)
  have hg : AnalyticOnNhd ℝ g U := by
    intro z hz
    have hE : AnalyticAt ℝ (fun z : (Fin m → ℝ) × ℝ ↦ (e z.1, z.2)) z :=
      ((he z.1 (mem_univ _)).fun_comp (x := z) analyticAt_fst).prod analyticAt_snd
    exact (NIG3Uniqueness.logKernel_analytic (e z.1, z.2) hz).fun_comp (x := z) hE
  have hc : ContinuousOn (fun z : (Fin m → ℝ) × ℝ ↦ c z.1) U := by
    apply ContinuousOn.div_const
    apply continuousOn_finsetSum
    intro j _
    exact hg.continuousOn.comp (continuous_fst.prodMk continuous_const).continuousOn
      (fun _ hz ↦ hz)
  have hconn (a b : Fin m → ℝ) : IsPreconnected {t | (a,t) ∈ U ∧ (b,t) ∈ U} := by
    by_cases hab : coords (e a) ∈ feasible ∧ coords (e b) ∈ feasible
    · convert isPreconnected_univ (α := ℝ) using 1
      ext t
      simp [U,hab]
    · convert isPreconnected_empty (α := ℝ) using 1
      ext t
      simp [U,hab]
  have hscore {v : Fin m → ℝ} (hv : coords (e v) ∈ feasible) (t : ℝ) :
      AE5Weighted.score g v t = AE5Weighted.score logKernel (e v) t :=
    (hasScore (hg (v,t) hv)).unique (hasScore (NIG3Uniqueness.logKernel_analytic (e v,t) hv))
  have h := AE5Weighted.ae_unique_of_identifiable_germs hn hU hg hc hconn
    (fun a b hne ⟨_,ha,hb⟩ ↦ by
      obtain ⟨t,ht⟩ := NIG3Uniqueness.sample_score_identifies ha hb (hinj.ne hne)
      exact ⟨t,ha,hb,by rwa [hscore ha, hscore hb]⟩) w hw
  have hjpos (x : Fin n → ℝ) {p : Param} (hp : p ∈ feasible) : 0 < joint (s x) p := by
    unfold joint NIGCollapse.likelihood
    exact prod_pos fun j _ ↦ density_pos hp (s x j)
  have hlog (x : Fin n → ℝ) {v : Fin m → ℝ} (hv : coords (e v) ∈ feasible) :
      AE3WeightedChart.likelihood g c w v x = log (joint (s x) (coords (e v))) := by
    have h1 : log (joint (s x) (coords (e v))) = ∑ j, g (v, s x j) := by
      unfold joint NIGCollapse.likelihood
      exact Real.log_prod (fun j _ ↦ (density_pos hv (s x j)).ne')
    rw [h1, hs x (fun t ↦ g (v,t))]
    simp only [AE3WeightedChart.likelihood, mul_add, sum_add_distrib, ← sum_mul]
    have h2 : W * c v = ∑ j, g (v, y j) := mul_div_cancel₀ _ hW.ne'
    change W * c v + _ = _
    rw [h2, add_comm]
  filter_upwards [h] with x hx p q hp hpm hq hqm
  have hwin (v : Fin m → ℝ) (hv : coords (e v) ∈ feasible)
      (hm : IsMaxOn (joint (s x)) D (coords (e v))) :
      UniqueAE.Winner (AE3WeightedChart.domain U)
        (AE3WeightedChart.likelihood g c w) x v := by
    refine ⟨fun _ ↦ hv, fun a ha ↦ ?_⟩
    have hf : coords (e a) ∈ feasible := ha ⟨0,by omega⟩
    rw [hlog x hf, hlog x hv]
    exact log_le_log (hjpos x hf) (hm ((hD _).2 ⟨hf,a,rfl⟩))
  obtain ⟨hpf,v,rfl⟩ := (hD p).1 hp
  obtain ⟨hqf,u,rfl⟩ := (hD q).1 hq
  rw [hx v u (hwin v hpf hpm) (hwin u hqf hqm)]

private def muSlice (z : ℝ) (v : Fin 3 → ℝ) : Fin 4 → ℝ := ![v 0, v 1, v 2, z]

private def betaMuSlice (z b : ℝ) (v : Fin 2 → ℝ) : Fin 4 → ℝ := ![v 0, b, v 1, z]

private theorem coord_analytic {m : ℕ} (i : Fin m) (v : Fin m → ℝ) :
    AnalyticAt ℝ (fun a : Fin m → ℝ ↦ a i) v :=
  (ContinuousLinearMap.proj (R := ℝ) (φ := fun _ : Fin m ↦ ℝ) i).analyticAt v

private theorem muSlice_analytic (z : ℝ) : AnalyticOnNhd ℝ (muSlice z) univ := by
  intro v _
  apply AnalyticAt.pi
  intro i
  fin_cases i
  · exact coord_analytic 0 v
  · exact coord_analytic 1 v
  · exact coord_analytic 2 v
  · exact analyticAt_const

private theorem betaMuSlice_analytic (z b : ℝ) :
    AnalyticOnNhd ℝ (betaMuSlice z b) univ := by
  intro v _
  apply AnalyticAt.pi
  intro i
  fin_cases i
  · exact coord_analytic 0 v
  · exact analyticAt_const
  · exact coord_analytic 1 v
  · exact analyticAt_const

private theorem muSlice_injective (z : ℝ) : Function.Injective (muSlice z) := by
  intro v u h
  funext i
  fin_cases i
  · exact congrFun h 0
  · exact congrFun h 1
  · exact congrFun h 2

private theorem betaMuSlice_injective (z b : ℝ) :
    Function.Injective (betaMuSlice z b) := by
  intro v u h
  funext i
  fin_cases i
  · exact congrFun h 0
  · exact congrFun h 2

private theorem mem_mu (z : ℝ) (p : Param) :
    p ∈ domain z none ↔ p ∈ feasible ∧ ∃ v, coords (muSlice z v) = p := by
  constructor
  · rintro ⟨hp,rfl,_⟩
    exact ⟨hp,![p.1,p.2.1,p.2.2.1],rfl⟩
  · rintro ⟨hp,v,rfl⟩
    exact ⟨hp,rfl,Or.inl rfl⟩

private theorem mem_betaMu (z b : ℝ) (p : Param) :
    p ∈ domain z (some b) ↔ p ∈ feasible ∧ ∃ v, coords (betaMuSlice z b v) = p := by
  constructor
  · rintro ⟨hp,rfl,hb⟩
    have hb' : b = p.2.1 := by simpa [allowed] using hb
    subst hb'
    exact ⟨hp,![p.1,p.2.2.1],rfl⟩
  · rintro ⟨hp,v,rfl⟩
    exact ⟨hp,rfl,Or.inr rfl⟩

private theorem existsUnique_iff {D : Set Param} {L : Param → ℝ}
    (h : ∀ p q : Param, p ∈ D → IsMaxOn L D p → q ∈ D → IsMaxOn L D q → p = q) :
    (∃ p ∈ D, IsMaxOn L D p) ↔ ∃! p, p ∈ D ∧ IsMaxOn L D p :=
  ⟨fun ⟨p,hp,hm⟩ ↦ ⟨p,⟨hp,hm⟩,fun q hq ↦ h q p hq.1 hq.2 hp hm⟩,
    fun ⟨p,hp,_⟩ ↦ ⟨p,hp.1,hp.2⟩⟩

private theorem card_pos (hn : 0 < n) (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) :
    0 < Fintype.card (Σ i, Fin (w i)) :=
  Fintype.card_pos_iff.mpr ⟨⟨⟨0,hn⟩,⟨0,hw _⟩⟩⟩

/-- Location held at any real `z`: on each fixed positive-count stratum with at
least seven free levels, and any fixed extra observations, two global
maximizers over the whole held domain coincide for almost every sample. -/
theorem mu_ae_unique (z : ℝ) (hn : 7 ≤ n) (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    (y : Fin k → ℝ) :
    ∀ᵐ x : Fin n → ℝ ∂volume, ∀ p q : Param,
      p ∈ domain z none → IsMaxOn (joint (sample w x y)) (domain z none) p →
      q ∈ domain z none → IsMaxOn (joint (sample w x y)) (domain z none) q → p = q :=
  slice_unique (by omega) (muSlice z) (muSlice_analytic z) (muSlice_injective z)
    (mem_mu z) w hw y (fun x ↦ sample w x y) (fun x f ↦ sum_sample w x y f)

/-- Location held at `z` and tilt at `b`, any reals: on each fixed positive-count
stratum with at least five free levels, and any fixed extra observations, two
global maximizers over the whole held domain coincide for almost every sample. -/
theorem beta_mu_ae_unique (z b : ℝ) (hn : 5 ≤ n) (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    (y : Fin k → ℝ) :
    ∀ᵐ x : Fin n → ℝ ∂volume, ∀ p q : Param,
      p ∈ domain z (some b) → IsMaxOn (joint (sample w x y)) (domain z (some b)) p →
      q ∈ domain z (some b) → IsMaxOn (joint (sample w x y)) (domain z (some b)) q →
      p = q :=
  slice_unique (by omega) (betaMuSlice z b) (betaMuSlice_analytic z b)
    (betaMuSlice_injective z b) (mem_betaMu z b) w hw y
    (fun x ↦ sample w x y) (fun x f ↦ sum_sample w x y f)

/-- Held location, no fixed extra observations: the two-winner form on the
replicated sample with at least seven distinct levels. -/
theorem mu_ae_unique_expanded (z : ℝ) (hn : 7 ≤ n) (w : Fin n → ℕ)
    (hw : ∀ i, 0 < w i) :
    ∀ᵐ x : Fin n → ℝ ∂volume, ∀ p q : Param,
      p ∈ domain z none → IsMaxOn (joint (expanded w x)) (domain z none) p →
      q ∈ domain z none → IsMaxOn (joint (expanded w x)) (domain z none) q → p = q :=
  slice_unique (by omega) (muSlice z) (muSlice_analytic z) (muSlice_injective z)
    (mem_mu z) w hw Fin.elim0 (expanded w) (fun x f ↦ by simp [sum_expanded])

/-- Held location and tilt, no fixed extra observations: the two-winner form on
the replicated sample with at least five distinct levels. -/
theorem beta_mu_ae_unique_expanded (z b : ℝ) (hn : 5 ≤ n) (w : Fin n → ℕ)
    (hw : ∀ i, 0 < w i) :
    ∀ᵐ x : Fin n → ℝ ∂volume, ∀ p q : Param,
      p ∈ domain z (some b) → IsMaxOn (joint (expanded w x)) (domain z (some b)) p →
      q ∈ domain z (some b) → IsMaxOn (joint (expanded w x)) (domain z (some b)) q →
      p = q :=
  slice_unique (by omega) (betaMuSlice z b) (betaMuSlice_analytic z b)
    (betaMuSlice_injective z b) (mem_betaMu z b) w hw Fin.elim0 (expanded w)
    (fun x f ↦ by simp [sum_expanded])

/-- Held location: for almost every sample the maximum is attained iff there is
exactly one maximizer, and this is the existence criterion `mu_criterion`. -/
theorem mu_ae_existsUnique (z : ℝ) (hn : 7 ≤ n) (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    (y : Fin k → ℝ) :
    ∀ᵐ x : Fin n → ℝ ∂volume,
      let s := sample w x y
      let D := domain z none
      ((∃ p ∈ D, IsMaxOn (joint s) D p) ↔ ∃! p, p ∈ D ∧ IsMaxOn (joint s) D p) ∧
      ((∃! p, p ∈ D ∧ IsMaxOn (joint s) D p) ↔
        (∃ i j, s i < s j) ∧
        (2 * multiplicity s z ≤ Fintype.card (Σ i, Fin (w i)) + k ∧
          (extreme s z → 3 * multiplicity s z ≤ Fintype.card (Σ i, Fin (w i)) + k)) ∧
        ∃ p ∈ D, sSup {v | Face s z none v} ≤ joint s p) := by
  filter_upwards [mu_ae_unique z hn w hw y] with x hx
  have h := existsUnique_iff hx
  exact ⟨h, h.symm.trans (mu_criterion _ z
    (Nat.add_pos_left (card_pos (by omega) w hw) k))⟩

/-- Held location and tilt: for almost every sample the maximum is attained iff
there is exactly one maximizer, and this is the criterion `beta_mu_criterion`. -/
theorem beta_mu_ae_existsUnique (z b : ℝ) (hn : 5 ≤ n) (w : Fin n → ℕ)
    (hw : ∀ i, 0 < w i) (y : Fin k → ℝ) :
    ∀ᵐ x : Fin n → ℝ ∂volume,
      let s := sample w x y
      let D := domain z (some b)
      ((∃ p ∈ D, IsMaxOn (joint s) D p) ↔ ∃! p, p ∈ D ∧ IsMaxOn (joint s) D p) ∧
      ((∃! p, p ∈ D ∧ IsMaxOn (joint s) D p) ↔
        (∃ i j, s i < s j) ∧
        2 * multiplicity s z ≤ Fintype.card (Σ i, Fin (w i)) + k ∧
        ∃ p ∈ D, sSup {v | Face s z (some b) v} ≤ joint s p) := by
  filter_upwards [beta_mu_ae_unique z b hn w hw y] with x hx
  have h := existsUnique_iff hx
  exact ⟨h, h.symm.trans (beta_mu_criterion _ z b
    (Nat.add_pos_left (card_pos (by omega) w hw) k))⟩

/-- Held location, no fixed extra observations: attained iff exactly one maximizer. -/
theorem mu_ae_existsUnique_expanded (z : ℝ) (hn : 7 ≤ n) (w : Fin n → ℕ)
    (hw : ∀ i, 0 < w i) :
    ∀ᵐ x : Fin n → ℝ ∂volume,
      (∃ p ∈ domain z none, IsMaxOn (joint (expanded w x)) (domain z none) p) ↔
        ∃! p, p ∈ domain z none ∧ IsMaxOn (joint (expanded w x)) (domain z none) p := by
  filter_upwards [mu_ae_unique_expanded z hn w hw] with x hx
  exact existsUnique_iff hx

/-- Held location and tilt, no fixed extra observations: attained iff exactly one
maximizer. -/
theorem beta_mu_ae_existsUnique_expanded (z b : ℝ) (hn : 5 ≤ n) (w : Fin n → ℕ)
    (hw : ∀ i, 0 < w i) :
    ∀ᵐ x : Fin n → ℝ ∂volume,
      (∃ p ∈ domain z (some b),
        IsMaxOn (joint (expanded w x)) (domain z (some b)) p) ↔
      ∃! p, p ∈ domain z (some b) ∧
        IsMaxOn (joint (expanded w x)) (domain z (some b)) p := by
  filter_upwards [beta_mu_ae_unique_expanded z b hn w hw] with x hx
  exact existsUnique_iff hx

end
end UnivariateML.AE17NIG
end
