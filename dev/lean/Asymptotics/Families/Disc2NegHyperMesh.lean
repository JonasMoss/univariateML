module

public import Asymptotics.Families.RateupHyperMesh
public import Asymptotics.Families.Disc2NegHyperChart
import all Asymptotics.Families.RateupHyperMesh
import Mathlib.Tactic

set_option linter.style.header false
public section
open Set Filter Topology Metric Real
namespace Asymptotics.Disc2NegHyperMesh

/-- Feasible inverse-total-population chart, with a fixed stopping count
and a lower cutoff on the failure margin. The closure component is
the shifted negative-binomial family. -/
def feasible (r L : ℕ) (p s : ℝ) : Set (ℝ×ℝ) :=
  {z | (z.2=0 ∧ ∃ a∈Icc (0:ℝ) 1,z.1=s*(a-p)) ∨
    ∃ N K : ℕ, r≤K ∧ K+L≤N ∧ 0<N ∧
      z=(s*((K:ℝ)/N-p),s/N)}

theorem subset_hyper (r L : ℕ) (p s : ℝ) :
    feasible r L p s ⊆ RateupHyperMesh.feasible 0 p s := by
  intro z hz
  rcases hz with h|⟨N,K,hr,hL,hN,he⟩
  · exact Or.inl h
  · exact Or.inr ⟨N,K,Nat.zero_le _,hN,by omega,he⟩

/-- On bounded chart windows every finite urn has both margins diverging.
Thus the fixed stopping-count and any fixed observed-failure constraint
eventually impose no additional mesh restriction. -/
theorem window_subset (r L : ℕ) {p B : ℝ} (hp : 0<p) (hp1 : p<1) (hB : 0<B) :
    ∀ᶠ s : ℝ in atTop, ∀ z∈RateupHyperMesh.feasible 0 p s,
      |z.1|≤B → |z.2|≤B → z∈feasible r L p s := by
  let δ := min (p/2) ((1-p)/2)
  have hδ : 0<δ := lt_min (by positivity) (by linarith)
  filter_upwards [eventually_gt_atTop (max (B/δ) (B*((r:ℝ)+L+1)/δ))] with s hs
  have hs0 : 0<s := lt_of_le_of_lt (by positivity : 0≤B/δ)
    ((le_max_left _ _).trans_lt hs)
  intro z hz h1 h2
  rcases hz with h|⟨N,K,_,hN,hK,rfl⟩
  · exact Or.inl h
  have hN0 : 0<(N:ℝ) := by exact_mod_cast hN
  change |s*((K:ℝ)/N-p)|≤B at h1
  change |s/(N:ℝ)|≤B at h2
  rw [abs_mul,abs_of_pos hs0] at h1
  rw [abs_of_pos (div_pos hs0 hN0)] at h2
  have hKp : |(K:ℝ)/N-p|<δ := by
    have h' := (le_div_iff₀ hs0).mpr (by simpa [mul_comm] using h1)
    refine h'.trans_lt ((div_lt_iff₀ hs0).mpr ?_)
    have h := (div_lt_iff₀ hδ).mp ((le_max_left _ _).trans_lt hs)
    nlinarith
  have hNlarge : ((r:ℝ)+L+1)/δ < N := by
    have H := (div_le_iff₀ hN0).mp h2
    have H' := (le_max_right _ _).trans_lt hs
    have H'' : B*(((r:ℝ)+L+1)/δ)<s := by simpa [mul_div_assoc] using H'
    exact lt_of_mul_lt_mul_left (H''.trans_le (by simpa [mul_comm] using H)) hB.le
  have hNδ := (div_lt_iff₀ hδ).mp hNlarge
  have hKm : δ ≤ (K:ℝ)/N := by
    have H := (abs_lt.mp hKp).1
    linarith [min_le_left (p/2) ((1-p)/2)]
  have hLm : δ≤1-(K:ℝ)/N := by
    have H := (abs_lt.mp hKp).2
    linarith [min_le_right (p/2) ((1-p)/2)]
  have hKδ := (le_div_iff₀ hN0).mp hKm
  have hLδ : δ*N≤(N:ℝ)-K := by
    have H := mul_le_mul_of_nonneg_right hLm hN0.le
    have he : (1-(K:ℝ)/N)*N=(N:ℝ)-K := by field_simp
    rwa [he] at H
  have hrK : (r:ℝ)≤K := by linarith [Nat.cast_nonneg (α:=ℝ) L]
  have hKL : (K:ℝ)+L≤N := by linarith [Nat.cast_nonneg (α:=ℝ) r]
  exact Or.inr ⟨N,K,by exact_mod_cast hrK,by exact_mod_cast hKL,hN,rfl⟩

theorem recovery_transfer (r L : ℕ) {p : ℝ} (hp : 0<p) (hp1 : p<1) (z : ℝ×ℝ)
    (h : ∀ ε>0,∀ᶠ s : ℝ in atTop,∃ y∈RateupHyperMesh.feasible 0 p s,dist y z<ε) :
    ∀ ε>0,∀ᶠ s : ℝ in atTop,∃ y∈feasible r L p s,dist y z<ε := by
  intro ε hε
  let B := |z.1|+|z.2|+ε+1
  have hB : 0<B := by positivity
  filter_upwards [h ε hε,window_subset r L hp hp1 hB] with s hs hwin
  obtain ⟨y,hy,hd⟩ := hs
  have hd' := hd
  rw [Prod.dist_eq,max_lt_iff,Real.dist_eq,Real.dist_eq] at hd'
  have h1 : |y.1|≤B := by
    have H := abs_add_le (y.1-z.1) z.1
    rw [sub_add_cancel] at H
    unfold B
    linarith [abs_nonneg z.2,hd'.1]
  have h2 : |y.2|≤B := by
    have H := abs_add_le (y.2-z.2) z.2
    rw [sub_add_cancel] at H
    unfold B
    linarith [abs_nonneg z.1,hd'.2]
  exact ⟨y,hwin y hy h1 h2,hd⟩

theorem irrational_mesh (r L : ℕ) {p : ℝ} (hp : 0<p) (hp1 : p<1) (hirr : Irrational p) :
    IsClosed RateupHyperMesh.halfPlane ∧
    (∀ s>0,feasible r L p s⊆RateupHyperMesh.halfPlane) ∧
    (∀ z∈RateupHyperMesh.halfPlane,∀ ε>0,∀ᶠ s : ℝ in atTop,
      ∃ y∈feasible r L p s,dist y z<ε) := by
  obtain ⟨hc,hs,hr⟩ := RateupHyperMesh.irrational_mesh 0 hp hp1 hirr
  exact ⟨hc,fun s h ↦ (subset_hyper r L p s).trans (hs s h),
    fun z hz ↦ recovery_transfer r L hp hp1 z (hr z hz)⟩

theorem rational_mesh (r L a q : ℕ) (ha : 0<a) (haq : a<q) (hc : Nat.Coprime a q) :
    IsClosed (HyperRationalMesh.raySet q) ∧
    (∀ s>0,feasible r L ((a:ℝ)/q) s⊆HyperRationalMesh.raySet q) ∧
    (∀ z∈HyperRationalMesh.raySet q,∀ ε>0,∀ᶠ s : ℝ in atTop,
      ∃ y∈feasible r L ((a:ℝ)/q) s,dist y z<ε) := by
  obtain ⟨hclosed,hs,hr⟩ := RateupHyperMesh.rational_mesh 0 a q ha haq hc
  have hq : 0<(q:ℝ) := by exact_mod_cast (show 0<q by omega)
  have hp : 0<(a:ℝ)/q := div_pos (by exact_mod_cast ha) hq
  have hp1 : (a:ℝ)/q<1 := (div_lt_one hq).mpr (by exact_mod_cast haq)
  exact ⟨hclosed,fun s h ↦ (subset_hyper r L ((a:ℝ)/q) s).trans (hs s h),
    fun z hz ↦ recovery_transfer r L hp hp1 z (hr z hz)⟩

#print axioms irrational_mesh
#print axioms rational_mesh
end Asymptotics.Disc2NegHyperMesh
end
