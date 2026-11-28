module

public import UnivariateML.Family.Base8CMBHeldProbability

import Mathlib.Tactic

@[expose] public section

open Set Real Filter Topology
open UnivariateML.Discrete3CMB

namespace UnivariateML.J2CMB

private theorem mass_trace {N : ℕ} (η m d : ℝ) {F : Finset (Fin (N+1))}
    (hne : F.Nonempty) (hzero : ∀ k ∈ F, d * (height N k - m) = 0)
    (hneg : ∀ k ∉ F, d * (height N k - m) < 0) (k : Fin (N+1)) :
    Tendsto (fun t ↦ weight N η (d*t) k / ∑ j, weight N η (d*t) j) atTop
      (𝓝 (if k ∈ F then exp (η*k.val) / ∑ j ∈ F, exp (η*j.val) else 0)) := by
  classical
  let a (j : Fin (N+1)) := η*j.val
  let s (j : Fin (N+1)) := d*(height N j-m)
  have he (t : ℝ) (j : Fin (N+1)) : exp (a j + t*s j) =
      exp (-(t*d*m))*weight N η (d*t) j := by
    rw [weight, ← exp_add]
    congr 1
    dsimp [a,s]
    ring
  have ht (j : Fin (N+1)) : Tendsto (fun t : ℝ ↦ exp (a j + t*s j)) atTop
      (𝓝 (if j ∈ F then exp (a j) else 0)) := by
    by_cases hj : j ∈ F
    · simp [hj,show s j = 0 from hzero j hj]
    · have hh : Tendsto (fun t : ℝ ↦ a j + t*s j) atTop atBot :=
        tendsto_atBot_add_const_left atTop _ (tendsto_id.atTop_mul_const_of_neg (hneg j hj))
      simpa only [ite_eq_right hj, Function.comp_def] using tendsto_exp_atBot.comp hh
  have hs := tendsto_finsetSum Finset.univ (fun j _ ↦ ht j)
  simp only [← Finset.sum_filter, Finset.filter_mem_eq_inter, Finset.univ_inter] at hs
  have hF : 0 < ∑ j ∈ F, exp (a j) := Finset.sum_pos (fun _ _ ↦ exp_pos _) hne
  have hlim := (ht k).div hs hF.ne'
  have hval : (if k ∈ F then exp (a k) else 0) / (∑ j ∈ F, exp (a j)) =
      (if k ∈ F then exp (a k) / (∑ j ∈ F, exp (a j)) else 0) := by split_ifs <;> simp
  rw [hval] at hlim
  exact hlim.congr (fun t ↦ by
    simp only [Pi.div_apply, he, ← Finset.mul_sum, mul_div_mul_left _ _ (exp_pos _).ne'])

/-- Atlas: cmb, prob held, failure. A strictly winning excluded capped
fiber realizes its height and its pointwise conditional endpoint or
center mass law, including singleton centers and all flat-fiber exceptions. -/
theorem held_probability_failure_joined {n B : ℕ} (hn : 0 < n)
    (x : Fin n → ℕ) {p : ℝ} (hp : p ∈ Icc 0 1) :
    let D : Set ℕ := {N | N ≤ B ∧ Discrete4CMB.Compatible x N p}
    let L := fun q : ℕ × ℝ ↦ Discrete4CMB.sizeLikelihood x q.1 p q.2
    let Att := fun N : ℕ ↦ ∃ t, IsMaxOn (fun u ↦ L (N,u)) univ t
    D.Nonempty →
    ∃ H : ℕ → ℝ, ∃ V : ℝ,
      (∀ N ∈ D, IsLUB (range (fun t ↦ L (N,t))) (H N)) ∧
      IsLUB (L '' (D ×ˢ univ)) V ∧
      (∀ q ∈ D ×ˢ univ, IsMaxOn L (D ×ˢ univ) q ↔ L q = H q.1 ∧ H q.1 = V) ∧
      ((∀ N ∈ D, Att N → H N < V) → ∃ N ∈ D, H N = V ∧ ¬ Att N) ∧
      (∀ N ∈ D, H N = V → ¬ Att N → p ∈ Ioo 0 1 ∧ 2 ≤ N ∧
          ∃ F : Finset (Fin (N+1)), F.Nonempty ∧
          let η := log (p/(1-p))
          let M := fun (t : ℝ) (k : Fin (N+1)) ↦
            weight N η t k / ∑ j, weight N η t j
          let G := fun k ↦ if k ∈ F then exp (η*k.val) / ∑ j ∈ F, exp (η*j.val) else 0
          ((∀ k, k ∈ F ↔ k.val = N/2 ∨ k.val = N-N/2) ∧
            Tendsto (fun t ↦ L (N,t)) atTop (𝓝 V) ∧
            ∀ k, Tendsto (fun t ↦ M t k) atTop (𝓝 (G k))) ∨
          ((∀ k, k ∈ F ↔ k.val = 0 ∨ k.val = N) ∧
            Tendsto (fun t ↦ L (N,-t)) atTop (𝓝 V) ∧
            ∀ k, Tendsto (fun t ↦ M (-t) k) atTop (𝓝 (G k)))) := by
  classical
  intro D L Att hD
  obtain ⟨H,V,hH,hV,hW,_,hexc⟩ := Base8CMBHeldProbability.held_probability_capped
    (B := B) hn x hp hD
  refine ⟨H,V,hH,hV,hW,?_,?_⟩
  · intro hstrict
    obtain ⟨N,hND,hNV,hno,_⟩ := hexc hstrict
    exact ⟨N,hND,hNV,hno⟩
  intro N hND hNV hno
  let y (i : Fin n) : Fin (N+1) := ⟨x i, Nat.lt_succ_of_le (hND.2.1 i)⟩
  let f := closedLikelihood y p
  have heq : (fun t ↦ L (N,t)) = f := by
    funext t
    simp [L, Discrete4CMB.sizeLikelihood, hND.2.1, y, f]
  have hno' : ¬ ∃ t, IsMaxOn f univ t := by
    simpa only [Att, heq] using hno
  have hHV : IsLUB (range f) V := by
    rw [← heq, ← hNV]
    exact hH N hND
  let m := (∑ i, height N (y i))/(n : ℝ)
  let F := Finset.univ.filter (fun k : Fin (N+1) ↦ height N k = m)
  have h := Base8CMBHeldProbability.held_probability_size_classification hn y hp
  have hflat : ¬ (p = 0 ∨ p = 1 ∨ N ≤ 1) := fun h' ↦ hno' ⟨0, h.1 h' 0⟩
  have hp' : p ∈ Ioo 0 1 := ⟨lt_of_le_of_ne hp.1 (fun h ↦ hflat (Or.inl h.symm)),
    lt_of_le_of_ne hp.2 (fun h ↦ hflat (Or.inr (Or.inl h)))⟩
  have hN : 2 ≤ N := by omega
  have hinner : ¬ ((∃ k, height N k < m) ∧ (∃ k, m < height N k)) :=
    fun h' ↦ hno' ((h.2 ⟨hp', hN⟩).1.mpr h')
  have Hface := Base8CMBHeldProbability.held_probability_size_failure hn hN y hp'
  refine ⟨hp',hN,F,?_⟩
  by_cases hlow : ∃ k, height N k < m
  · have hhigh : ∀ k, height N k ≤ m := fun k ↦ le_of_not_gt
      (fun h' ↦ hinner ⟨hlow, ⟨k,h'⟩⟩)
    obtain ⟨hF,hT,hS,_⟩ := Hface.1 hhigh
    have hne : F.Nonempty := ⟨⟨N/2,by omega⟩, (hF _).mpr (Or.inl rfl)⟩
    refine ⟨hne, Or.inl ⟨hF, (hS.unique hHV) ▸ hT.congr (fun t ↦ (congrFun heq t).symm), ?_⟩⟩
    intro k
    simpa only [one_mul] using mass_trace (log (p/(1-p))) m 1 hne
      (fun j hj ↦ by
        have he : height N j = m := (Finset.mem_filter.mp hj).2
        rw [he, sub_self, mul_zero])
      (fun j hj ↦ by
        have hne' : height N j ≠ m := fun he ↦ hj (Finset.mem_filter.mpr ⟨Finset.mem_univ _,he⟩)
        simpa only [one_mul, sub_neg] using lt_of_le_of_ne (hhigh j) hne') k
  · have hlow' : ∀ k, m ≤ height N k := fun k ↦ le_of_not_gt (fun h' ↦ hlow ⟨k,h'⟩)
    obtain ⟨hF,hT,hS,_⟩ := Hface.2 hlow'
    have hne : F.Nonempty := ⟨0, (hF _).mpr (Or.inl rfl)⟩
    refine ⟨hne, Or.inr ⟨hF, (hS.unique hHV) ▸ hT.congr (fun t ↦ (congrFun heq (-t)).symm), ?_⟩⟩
    intro k
    simpa only [neg_one_mul] using mass_trace (log (p/(1-p))) m (-1) hne
      (fun j hj ↦ by rw [(Finset.mem_filter.mp hj).2, sub_self, mul_zero])
      (fun j hj ↦ by
        have hne' : m ≠ height N j :=
          fun he ↦ hj (Finset.mem_filter.mpr ⟨Finset.mem_univ _,he.symm⟩)
        simpa only [neg_one_mul, neg_sub, sub_neg] using lt_of_le_of_ne (hlow' j) hne') k

end UnivariateML.J2CMB

end
