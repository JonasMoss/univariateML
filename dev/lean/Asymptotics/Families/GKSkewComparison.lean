module

public import Asymptotics.Families.GKSkewMedian
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Comparison with all infinite-skew likelihoods

Allow arbitrary changes of the median or hold it fixed. At a limiting
median all coincident observations share one skew-times-latent
coordinate. A single such coordinate therefore suffices even for ties.

## Deviations

Compactness of the other three parameters above a likelihood threshold
is a hypothesis of the comparison. Scale and tail restrictions may be
arbitrary provided the compactness and median hypotheses hold.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real UnivariateML GQuantile
open scoped Matrix ENNReal

namespace Asymptotics.GKSkew

noncomputable section

open GKTail

variable {p q : Param} {g z x a : ℝ} {n : ℕ}


variable {H : Set Param} {X : Fin n → ℝ}

def MedianRule (H : Set Param) := ∀ p ∈ H, ∀ q ∈ H,
  q.1.1 ≠ p.1.1 → ∀ y, offset p y ∈ H

def Beats (X : Fin n → ℝ) (H : Set Param) (b : ℝ) :=
  ∀ p ∈ H, ∀ a : ℝ, a ≠ 0 → ∀ t, (t = 0 ∨ ∀ y, offset p y ∈ H) → limitSum a t X p ≤ b

theorem necessary (hd : H ⊆ D) {b : ℝ} (hb : ∀ q ∈ H, ∀ g, total g X q ≤ b) :
    Beats X H b := by
  intro p hp a ha t ht
  apply le_of_tendsto (realized (hd hp) ha t X)
  refine Eventually.of_forall fun y ↦ hb _ ?_ _
  rcases ht with rfl|ht
  · rwa [slide_zero,offset_zero]
  · exact ht _

variable {ι : Type*} {F : Filter ι} {u : ι → Param} {s : ι → ℝ}

theorem excludes (hd : H ⊆ D) (hr : MedianRule H) {b c : ℝ} (hb : Beats X H b)
    (hbc : b < c) (hp : p ∈ H) (hu : ∀ᶠ i in F, u i ∈ H) (ht : Tendsto u F (𝓝 p))
    (ha : a ≠ 0) (hs : Tendsto s F atTop) :
    ∀ᶠ i in F, total (a * s i) X (u i) < c := by
  let delta (i : ι) (x : ℝ) :=
    if x = p.1.1 then log p.1.2 - log (u i).1.2 else
      L (a * s i) x (u i) - endScore a x p
  have ht0 (x : ℝ) : Tendsto (fun i ↦ delta i x) F (𝓝 0) := by
    by_cases h : x = p.1.1
    · simpa [delta,h] using (ht.fst_nhds.snd_nhds.log (hd hp).1.ne').const_sub (log p.1.2)
    · simpa [delta,h] using (off_center (hd hp) (hu.mono fun _ hj ↦ hd hj)
        ht ha hs h).sub_const (endScore a x p)
  have hsum : Tendsto (fun i ↦ ∑ j, delta i (X j)) F (𝓝 0) := by
    simpa using tendsto_finsetSum (s := Finset.univ) (fun j _ ↦ ht0 (X j))
  filter_upwards [hu,hsum.eventually (gt_mem_nhds (sub_pos.mpr hbc))] with i hi hsmall
  let t := a * s i * inv (a * s i) p.1.1 (u i)
  have he : t = 0 ∨ ∀ y, offset p y ∈ H := by
    by_cases h : (u i).1.1 = p.1.1
    · left
      have hz : inv (a * s i) p.1.1 (u i) = 0 := by
        apply (mono (hd hi) (a * s i)).injective
        rw [eval_inv (hd hi)]
        simp [Q,forward,GK.shape,h]
      exact mul_eq_zero_of_right _ hz
    exact Or.inr (hr _ hp _ hi h)
  refine lt_of_le_of_lt ?_ ((add_lt_add_of_le_of_lt (hb _ hp _ ha t he) hsmall).trans_eq
    (show b + (c - b) = c by ring))
  unfold Asymptotics.GKTail.total limitSum
  rw [← Finset.sum_add_distrib]
  refine Finset.sum_le_sum fun j _ ↦ ?_
  by_cases hx : X j = p.1.1
  · simp only [delta,endValue,hx,ite_true,t]
    linarith [bound_center (hd hi) (a * s i) p.1.1]
  · simp [delta,endValue,hx]

def Levels (X : Fin n → ℝ) (H : Set Param) :=
  ∀ b : ℝ, ∃ K : Set Param, IsCompact K ∧ K ⊆ H ∧
    ∀ q ∈ H, ∀ g, b ≤ total g X q → q ∈ K

theorem uniform (hd : H ⊆ D) (hr : MedianRule H) (hl : Levels X H)
    {b c : ℝ} (hb : Beats X H b) (hbc : b < c) (ha : a ≠ 0) :
    ∃ N : ℝ, ∀ q ∈ H, ∀ v ≥ N, total (a * v) X q < c := by
  obtain ⟨K,hK,hsub,hlevel⟩ := hl c
  by_contra! h
  choose q hq y hy hy' using fun i : ℕ ↦ h (i : ℝ)
  have hk (i : ℕ) : q i ∈ K := hlevel _ (hq i) _ (hy' i)
  obtain ⟨p,hp,φ,hφ,ht⟩ := hK.tendsto_subseq hk
  have hs : Tendsto y atTop atTop := tendsto_atTop_mono hy tendsto_natCast_atTop_atTop
  obtain ⟨n,hn⟩ := (excludes hd hr hb hbc (hsub hp)
    (.of_forall fun i ↦ hq (φ i)) ht ha (hs.comp hφ.tendsto_atTop)).exists
  exact hn.not_ge (hy' (φ n))

set_option maxHeartbeats 480000 in
-- The finite sum and product coordinates are reduced at both maximizing points.
theorem exists_iff (hd : H ⊆ D) (hr : MedianRule H) (hl : Levels X H) :
    (∃ p ∈ H, ∃ g, ∀ q ∈ H, ∀ t, total t X q ≤ total g X p) ↔
    ∃ p ∈ H, ∃ g, Beats X H (total g X p) := by
  refine ⟨fun ⟨p,hp,g,hm⟩ ↦ ⟨p,hp,g,necessary hd hm⟩,?_⟩
  rintro ⟨p,hp,g,hb⟩
  by_cases h : ∀ q ∈ H, ∀ t, total t X q ≤ total g X p
  · exact ⟨p,hp,g,h⟩
  push Not at h
  obtain ⟨q,hq,t,ht⟩ := h
  obtain ⟨M,hM⟩ := uniform hd hr hl hb ht one_ne_zero
  obtain ⟨N,hN⟩ := uniform hd hr hl hb ht (neg_ne_zero.mpr one_ne_zero)
  obtain ⟨K,hK,hsub,hlevel⟩ := hl (total t X q)
  let R := max |t| (max M N)
  let T := K ×ˢ Icc (-R) R
  have ht' : (q,t) ∈ T := ⟨hlevel _ hq _ le_rfl,abs_le.mp (le_max_left _ _)⟩
  have hT : T ⊆ domain := fun _ hz ↦ hd (hsub hz.1)
  have hc : ContinuousOn (fun r : Fit ↦ total r.2 X r.1) T := by
    unfold Asymptotics.GKTail.total
    apply continuousOn_finsetSum
    exact fun j _ ↦ (continuous_logLike (X j)).mono hT
  obtain ⟨⟨w,y⟩,hw,hm⟩ := (show IsCompact T from hK.prod isCompact_Icc).exists_isMaxOn
    (f := fun r : Fit ↦ total r.2 X r.1) ⟨(q,t),ht'⟩ hc
  have hupp (r : Param) (z : ℝ) (hr : (r,z) ∈ T) : total z X r ≤ total y X w :=
    @hm (r,z) hr
  refine ⟨w,hsub hw.1,y,fun r hr' z ↦ ?_⟩
  by_cases hz : total t X q ≤ total z X r
  · have hu : z ≤ M := le_of_not_gt fun h ↦ hz.not_gt (by simpa using hM r hr' z h.le)
    have hv : -z ≤ N := le_of_not_gt fun h ↦ hz.not_gt (by simpa using hN r hr' (-z) h.le)
    have hlu : M ≤ R := le_trans (le_max_left M N) (le_max_right _ _)
    have hlv : N ≤ R := le_trans (le_max_right M N) (le_max_right _ _)
    exact hupp r z ⟨hlevel _ hr' _ hz,neg_le.mp (hv.trans hlv),hu.trans hlu⟩
  · exact le_trans (le_of_not_ge hz) (hupp q t ht')

end
end Asymptotics.GKSkew
end
