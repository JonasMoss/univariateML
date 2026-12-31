module

public import Asymptotics.Families.GandhTies

/-!
# Location only and scale only for the g-and-h family

For fixed h > 0 and fixed skew the median alone always admits a maximizer.
When only scale is free the multiplicity threshold involves only observations
at the held median. In particular the maximum exists if none is there.

## Deviations

The scale-only equality case m h = n - m is not classified.
-/

@[expose] public section

open Filter Topology Set Real UnivariateML UnivariateML.GQuantile
open Asymptotics.GQuantileTransport Asymptotics.GQuantileWald
open Asymptotics.GQuantileAttainment

namespace Asymptotics.GandhSections

noncomputable section

variable {n : ℕ} {h g C r : ℝ}

private theorem section_max (x : Fin n → ℝ) (hh : 0 < h)
    (ht : Tail (base (Gandh.shape g) h) C r) (Q : ℝ → V) (hc : Continuous Q)
    (S : ℝ → ℝ → Prop) (hq : ∀ t, Q t ∈ D ∧ S (Q t 0) (Q t 1))
    (hr : ∀ μ σ : ℝ, 0 < σ → S μ σ → ∃ t, Q t 0 = μ ∧ Q t 1 = σ)
    (hb : ∀ b : ℝ, ∃ l u, ∀ t, b ≤ finLogLikelihood (L (base (Gandh.shape g) h)) x (Q t) →
      t ∈ Icc l u) :
    ∃ v, IsGreatest (values Gandh.shape x fun μ σ a c ↦ a = g ∧ c = h ∧ S μ σ) v := by
  let F := finLogLikelihood (L (base (Gandh.shape g) h)) x ∘ Q
  have hf : Continuous F := by
    apply continuousOn_univ.mp
    exact continuousOn_finsetSum Finset.univ fun i _ ↦
      (ht.continuous (x i)).comp hc.continuousOn (fun t _ ↦ (hq t).1)
  obtain ⟨l,u,hu⟩ := hb (F 0)
  have hi := hu 0 le_rfl
  obtain ⟨t,_,hm⟩ := isCompact_Icc.exists_isMaxOn ⟨0,hi⟩ hf.continuousOn
  have hmax (a : ℝ) : F a ≤ F t := by
    rcases le_total (F 0) (F a) with ha|ha
    · exact hm (hu a ha)
    · exact ha.trans (hm hi)
  have tr := GandhConsistency.transport g hh
  choose z hz using fun i ↦ tr.surj (hq t).1 (x i)
  refine ⟨F t,⟨Q t 0,Q t 1,g,h,z,⟨rfl,rfl,(hq t).2⟩,(hq t).1,hh.le,hz,
    fun _ ↦ tr.reg.positive (hq t).1 hh.le _,Finset.sum_congr rfl ?_⟩,?_⟩
  · intro i _
    rw [← hz i]
    exact (tr.score_eq (hq t).1 (z i)).symm
  rintro _ ⟨μ,σ,a,c,y,⟨rfl,rfl,hs⟩,hσ,_,hy,_,rfl⟩
  obtain ⟨s,rfl,rfl⟩ := hr μ σ hσ hs
  refine le_trans (le_of_eq (Finset.sum_congr rfl ?_)) (hmax s)
  intro i _
  rw [← hy i]
  exact (tr.score_eq (hq s).1 (y i)).symm

private theorem continuous_pair (a b : ℝ → ℝ) (ha : Continuous a) (hb : Continuous b) :
    Continuous (fun t ↦ (!₂[a t,b t] : V)) := by
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).comp
  apply continuous_pi
  intro i
  fin_cases i
  · exact ha
  · exact hb

theorem median_only (hn : 0 < n) (x : Fin n → ℝ) (g : ℝ) {σ : ℝ} (hs : 0 < σ)
    (hh : 0 < h) :
    ∃ v, IsGreatest (values Gandh.shape x fun _ s a c ↦ a = g ∧ c = h ∧ s = σ) v := by
  let r := 1 + 1 / (2*h)
  have hr : 1 < r := lt_add_of_pos_right _ (by positivity)
  have hr' : r*h < 1 + h := by unfold r; field_simp; linarith
  obtain ⟨C,ht⟩ := GandhConsistency.tail g hh hr hr'
  refine section_max x hh ht _ (continuous_pair id (fun _ ↦ σ) continuous_id continuous_const)
    (fun _ s ↦ s = σ) (fun _ ↦ ⟨hs,rfl⟩) (fun m _ _ he ↦ ⟨m,rfl,he.symm⟩) ?_
  intro b
  let B := (C + (r-1)*log σ - b/n + 1)/r
  obtain ⟨m,_,hm⟩ := Finset.exists_max_image Finset.univ (fun i ↦ |x i|)
    ⟨⟨0,hn⟩,Finset.mem_univ _⟩
  let R := |x m| + exp B
  refine ⟨-R,R,fun μ hb ↦ abs_le.mp ?_⟩
  by_contra! he
  let p : V := !₂[μ,σ]
  have hp : p ∈ D := hs
  have hi : finLogLikelihood (L (base (Gandh.shape g) h)) x p ≤
      ∑ _ : Fin n, (b / n - 1) := by
    refine Finset.sum_le_sum fun i _ ↦ ?_
    have hd : exp B ≤ |x i - μ| := by
      have hi := abs_sub (x i) (x i - μ)
      rw [sub_sub_cancel] at hi
      unfold R at he
      linarith [hm i (Finset.mem_univ _)]
    have hu := ht.distance hp (exp_pos _) hd
    rw [log_exp,show p 1 = σ from rfl] at hu
    unfold B at hu
    rw [mul_div_cancel₀ _ (zero_lt_one.trans hr).ne'] at hu
    linarith
  have hn' : 0 < (n:ℝ) := by exact_mod_cast hn
  rw [Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,mul_sub,
    mul_div_cancel₀ _ hn'.ne',mul_one] at hi
  exact (not_le_of_gt (sub_lt_self b hn')) (le_trans hb hi)

def atMedian (x : Fin n → ℝ) (μ : ℝ) : ℝ := ∑ i, if x i = μ then (1:ℝ) else 0

theorem scale_only (hn : 0 < n) (x : Fin n → ℝ) (μ g : ℝ) (hh : 0 < h)
    (hm : atMedian x μ * h < n - atMedian x μ) :
    ∃ v, IsGreatest (values Gandh.shape x fun m _ a c ↦ a = g ∧ c = h ∧ m = μ) v := by
  let a := 1 + 1 / h
  have ha : 1 < a := lt_add_of_pos_right _ (by positivity)
  have hd : a * atMedian x μ < n * (a - 1) := by
    unfold a
    field_simp
    linarith
  have he : ∀ᶠ r : ℝ in 𝓝[<] a, r * atMedian x μ < n * (r - 1) := by
    have ho : IsOpen {r : ℝ | r * atMedian x μ < n * (r - 1)} :=
      isOpen_lt (by fun_prop) (by fun_prop)
    exact nhdsWithin_le_nhds (ho.mem_nhds hd)
  have hb : ∀ᶠ r : ℝ in 𝓝[<] a, r ∈ Ioo 1 a := Ioo_mem_nhdsLT ha
  obtain ⟨r,hr,hr'⟩ := (he.and hb).exists
  have hs : r * h < 1 + h := by
    have hi := hr'.2
    unfold a at hi
    field_simp at hi
    linarith
  obtain ⟨C,ht⟩ := GandhConsistency.tail g hh hr'.1 hs
  refine section_max x hh ht _ (continuous_pair (fun _ ↦ μ) exp continuous_const
    continuous_exp) (fun m _ ↦ m = μ) (fun t ↦ ⟨exp_pos t,rfl⟩)
    (fun _ σ hσ h' ↦ ⟨log σ,h'.symm,exp_log hσ⟩) ?_
  intro b
  let offset := ∑ i, if x i = μ then C else C - r * log |x i - μ|
  refine ⟨(b - offset)/(n*(r-1)-r * atMedian x μ),C - b/n,fun t hbt ↦ ?_⟩
  let p : V := !₂[μ,exp t]
  have hp : p ∈ D := exp_pos _
  have hl : log (p 1) = t := log_exp t
  let f := base (Gandh.shape g) h
  change b ≤ finLogLikelihood (L f) x p at hbt
  constructor
  · have hi (i : Fin n) : L f (x i) p ≤
        (if x i = μ then C else C - r * log |x i - μ|) +
        ((r-1) - r * (if x i = μ then (1:ℝ) else 0)) * t := by
      by_cases e : x i = μ
      · rw [ite_eq_left e,ite_eq_left e,L,hl]
        exact (sub_le_sub (ht.bound _) le_rfl).trans (le_of_eq (by ring))
      · rw [ite_eq_right e,ite_eq_right e]
        have hd' : 0 < |x i - μ| := abs_pos.mpr (sub_ne_zero.mpr e)
        have hu := ht.distance hp hd' le_rfl
        rw [hl] at hu
        exact hu.trans (le_of_eq (by ring))
    have he' : finLogLikelihood (L f) x p ≤
        offset + (n*(r-1) - r * atMedian x μ) * t := by
      rw [mul_sub (n:ℝ) r]
      simpa only [Finset.sum_add_distrib,← Finset.sum_mul,Finset.sum_sub_distrib,
        ← Finset.mul_sum,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,
        offset,atMedian,finLogLikelihood] using
          Finset.sum_le_sum (s := Finset.univ) (fun i _ ↦ hi i)
    apply (div_le_iff₀ (sub_pos.mpr hr)).mpr
    linarith
  · have hi : finLogLikelihood (L f) x p ≤ ∑ _ : Fin n, (C - t) :=
      Finset.sum_le_sum fun i _ ↦ sub_le_sub (ht.bound _) hl.ge
    rw [Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul] at hi
    rw [le_sub_comm, div_le_iff₀ (by positivity)]
    linarith

theorem scale_only_iff (hn : 0 < n) (x : Fin n → ℝ) (μ g : ℝ) (hh : 0 < h)
    (hnc : atMedian x μ * h ≠ n - atMedian x μ) :
    (∃ v, IsGreatest (values Gandh.shape x fun m _ a c ↦ a = g ∧ c = h ∧ m = μ) v) ↔
      atMedian x μ * h < n - atMedian x μ := by
  refine ⟨?_,scale_only hn x μ g hh⟩
  rintro ⟨v,hv⟩
  by_cases he : ∃ j, x j = μ
  · obtain ⟨j,rfl⟩ := he
    exact lt_of_le_of_ne (le_of_not_gt (fun hb ↦
      GandhTies.unbounded_at x j g hh hb ⟨v,hv.2⟩)) hnc
  · push Not at he
    simp [atMedian,he,hn]

end
end Asymptotics.GandhSections
end
