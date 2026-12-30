module

public import UnivariateML.Family.GandhSkewBounds
import Mathlib.Tactic

set_option linter.style.header false

/-!
# A free Tukey skew at fixed median and scale

An observation different from the median bounds both shapes on each
upper level set. The Gaussian penalty then bounds every latent normal
coordinate. The likelihood is continuous on the resulting compact graph,
including at skew zero and on the one-sided branch h = 0.

## Deviations

Scale is held strictly positive and median is held at an arbitrary
real number. No uniqueness or algorithmic decision is asserted.
-/

@[expose] public section

namespace UnivariateML.GandhSkew

open Real GQuantile Gandh GandhTail Set Filter Topology

noncomputable section

variable {μ σ g h z x d c b : ℝ}

variable {n : ℕ} {C : Set ℝ}

abbrev Pt (n : ℕ) := (ℝ × ℝ) × (Fin n → ℝ)

def graph (x : Fin n → ℝ) (μ σ : ℝ) (C : Set ℝ) : Set (Pt n) :=
  {p | p.1.2 ∈ C ∧ ∀ i, forward (shape p.1.1) μ σ p.1.2 (p.2 i) = x i}

def total (σ : ℝ) (p : Pt n) := ∑ i, score (shape p.1.1) σ p.1.2 (p.2 i)

theorem joint_base {E : Type*} [TopologicalSpace E] {g z : E → ℝ}
    (hg : Continuous g) (hz : Continuous z) : Continuous (fun u ↦ base (g u) (z u)) :=
  base_cont.comp (hg.prodMk hz)

theorem closed_graph (x : Fin n → ℝ) (μ σ : ℝ) (hc : IsClosed C) :
    IsClosed (graph x μ σ C) := by
  unfold graph
  rw [ofPred_and,ofPred_forall]
  refine (hc.preimage (continuous_snd.comp continuous_fst)).inter
    (isClosed_iInter fun i ↦ isClosed_eq ?_ continuous_const)
  have hb : Continuous (fun p : Pt n ↦ base p.1.1 (p.2 i)) :=
    joint_base (by fun_prop) (by fun_prop)
  simp only [forward,shape]
  fun_prop

theorem continuous_total {x : Fin n → ℝ} (hs : 0 < σ) (hc : C ⊆ Ici 0) :
    ContinuousOn (total σ) (graph x μ σ C) := by
  apply continuousOn_finsetSum
  intro i _
  have hj : Continuous (fun p : Pt n ↦ jac (shape p.1.1) σ p.1.2 (p.2 i)) := by
    have hb : Continuous (fun p : Pt n ↦ base p.1.1 (p.2 i)) :=
      joint_base (by fun_prop) (by fun_prop)
    simp only [jac,shape]
    fun_prop
  exact ContinuousOn.sub (by fun_prop) (hj.continuousOn.log
    fun p hp ↦ ((regular p.1.1).positive hs (hc hp.1) _).ne')

def cap (μ σ y : ℝ) :=
  if y = μ then -log σ else max 0 (-log σ + (G σ |y - μ| 0 + 1)^2/2)

theorem capped (hs : 0 < σ) (hh : 0 ≤ h) (hx : forward (shape g) μ σ h z = x) :
    score (shape g) σ h z ≤ cap μ σ x := by
  by_cases he : x = μ
  · rw [cap,ite_eq_left he]
    exact (median_score μ g hs hh (hx.trans he)).le
  rw [cap,ite_eq_right he]
  exact score_ceiling hs hh hx (abs_pos.mpr (sub_ne_zero.mpr he)) le_rfl

theorem bounded_level {x : Fin n → ℝ} (hs : 0 < σ) (hc : C ⊆ Ici 0)
    {j : Fin n} (hx : x j ≠ μ) (b : ℝ) :
    ∃ K : Set (Pt n), IsCompact K ∧
      ∀ p ∈ graph x μ σ C, b ≤ total σ p → p ∈ K := by
  let d := |x j - μ|
  have hd : 0 < d := abs_pos.mpr (sub_ne_zero.mpr hx)
  let a i := cap μ σ (x i) + b - ∑ k, cap μ σ (x k)
  let M := G σ d (a j)
  let N := H σ d (a j)
  let R i := -log σ + (M + 1)^2/2 - a i
  refine ⟨(Icc (-M) M ×ˢ Icc 0 N) ×ˢ Icc (-R) R,
    (isCompact_Icc.prod isCompact_Icc).prod isCompact_Icc,?_⟩
  intro p hp hb
  have ht : 0 ≤ p.1.2 := hc hp.1
  have ha (i) : a i ≤ score (shape p.1.1) σ p.1.2 (p.2 i) := by
    have he (k : Fin n) : 0 ≤ cap μ σ (x k) - score (shape p.1.1) σ p.1.2 (p.2 k) :=
      sub_nonneg.mpr (capped hs ht (hp.2 k))
    have hu := Finset.single_le_sum (s := Finset.univ) (f := fun k ↦
      cap μ σ (x k) - score (shape p.1.1) σ p.1.2 (p.2 k))
      (fun k _ ↦ he k) (Finset.mem_univ i)
    rw [Finset.sum_sub_distrib] at hu
    unfold total at hb
    unfold a
    linarith
  obtain ⟨hg,hh⟩ := pair_bound hs ht (hp.2 j) hd le_rfl (ha j)
  have hz (i) : |p.2 i| ≤ R i := by
    have hp' : (|p.1.1|+1)^2 ≤ (M+1)^2 := by unfold M; gcongr
    unfold R
    linarith [ha i,score_scale hs ht hs le_rfl p.1.1 (p.2 i)]
  exact ⟨⟨abs_le.mp hg,ht,hh⟩,fun i ↦ (abs_le.mp (hz i)).1,
    fun i ↦ (abs_le.mp (hz i)).2⟩

theorem max_graph (x : Fin n → ℝ) (μ : ℝ) (hs : 0 < σ)
    (hc : C ⊆ Ici 0) (hC : IsClosed C) (hn : C.Nonempty) :
    ∃ p ∈ graph x μ σ C, IsMaxOn (total σ) (graph x μ σ C) p := by
  obtain ⟨h,hh⟩ := hn
  have hh' : 0 ≤ h := hc hh
  have hf (i : Fin n) : ∃ z, forward (shape 0) μ σ h z = x i := by
    rcases hh'.eq_or_lt with hu|hu
    · rw [← hu]
      exact ⟨(x i - μ)/σ,by simp [forward,shape,base,mul_div_cancel₀ _ hs.ne']⟩
    exact inverse_exists (x i) μ 0 hs hu
  choose z hz using hf
  let p : Pt n := ((0,h),z)
  have hp : p ∈ graph x μ σ C := ⟨hh,hz⟩
  by_cases he : ∀ i, x i = μ
  · refine ⟨p,hp,?_⟩
    intro q hq
    exact le_of_eq (Finset.sum_congr rfl fun i _ ↦
      (median_score μ _ hs (hc hq.1) ((hq.2 i).trans (he i))).trans
        (median_score μ _ hs hh' ((hz i).trans (he i))).symm)
  push Not at he
  obtain ⟨j,hj⟩ := he
  obtain ⟨K,hK,hb⟩ := bounded_level hs hc hj (total σ p)
  have hp' : p ∈ K ∩ graph x μ σ C := ⟨hb p hp le_rfl,hp⟩
  obtain ⟨q,hq,hmax⟩ := (hK.inter_right (closed_graph x μ σ hC)).exists_isMaxOn
    ⟨p,hp'⟩ ((continuous_total hs hc).mono inter_subset_right)
  refine ⟨q,hq.2,?_⟩
  intro w hw
  rcases le_total (total σ p) (total σ w) with h|h
  · exact hmax (show w ∈ K ∩ graph x μ σ C from ⟨hb w hw h,hw⟩)
  exact h.trans (hmax hp')

theorem fit (x : Fin n → ℝ) (μ : ℝ) (hs : 0 < σ)
    (hc : C ⊆ Ici 0) (hC : IsClosed C) (hn : C.Nonempty) :
    ∃ v, IsGreatest (values shape x (fun m s _ k ↦ m = μ ∧ s = σ ∧ k ∈ C)) v := by
  obtain ⟨p,hp,hm⟩ := max_graph x μ hs hc hC hn
  have hh : 0 ≤ p.1.2 := hc hp.1
  refine ⟨total σ p,⟨μ,σ,p.1.1,p.1.2,p.2,⟨rfl,rfl,hp.1⟩,hs,hh,hp.2,
    fun _ ↦ (regular p.1.1).positive hs hh _,rfl⟩,?_⟩
  rintro _ ⟨m,s,a,k,y,⟨hm',hs',hk⟩,_,_,hy,_,rfl⟩
  subst m s
  exact hm (show ((a,k),y) ∈ graph x μ σ C from ⟨hk,hy⟩)

theorem skew_only (x : Fin n → ℝ) (μ : ℝ) (hs : 0 < σ) (hh : 0 ≤ h) :
    ∃ v, IsGreatest (values shape x (fun m s _ k ↦ m = μ ∧ s = σ ∧ k = h)) v :=
  fit x μ hs (singleton_subset_iff.mpr hh) isClosed_singleton (singleton_nonempty h)

theorem shapes (x : Fin n → ℝ) (μ : ℝ) (hs : 0 < σ) :
    ∃ v, IsGreatest (values shape x (fun m s _ _ ↦ m = μ ∧ s = σ)) v := by
  obtain ⟨v,hv⟩ := fit x μ hs (subset_refl (Ici 0)) isClosed_Ici nonempty_Ici
  refine ⟨v,values_mono shape x (fun _ _ _ _ hp ↦ ⟨hp.1,hp.2.1⟩) hv.1,?_⟩
  rintro _ ⟨m,s,g,h,z,hh,hs',hk,hz,hj,rfl⟩
  exact hv.2 ⟨m,s,g,h,z,⟨hh.1,hh.2,hk⟩,hs',hk,hz,hj,rfl⟩

end
end UnivariateML.GandhSkew
end
