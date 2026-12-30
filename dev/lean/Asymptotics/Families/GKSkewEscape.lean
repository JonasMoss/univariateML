module

public import Asymptotics.Families.GKSkewControl
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Separation for g-and-k with unbounded skew

A compactification records the three other coordinates, skew and the
contrast divisor separately. With bounded divisor the alternatives are
vanishing density, a genuine finite fit, or a jump at the limiting median.

## Deviations

Separation requires the integrable upper bound and high-divisor
exclusion packaged by Control.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real UnivariateML GQuantile
open scoped Matrix ENNReal

namespace Asymptotics.GKSkew

noncomputable section

open GKTail

variable {p q : Param} {g z x a : ℝ} {n : ℕ}


abbrev Cube := Box × EReal × EReal

def attach (b : Fit → ℝ) (r : Fit) : Cube := (embed r.1,r.2,b r)

variable {b : Fit → ℝ} {F : Filter Fit} {S : Set Fit} {y : Box}

theorem escapes (hd : domain ∈ F) (ht : Tendsto (fun r ↦ embed r.1) F (𝓝 y))
    (hy : y ∉ embed '' D) (hx : y.1.1 ≠ x) (c : ℝ) :
    ∀ᶠ r in F, logLike x r ≤ c := by
  obtain ⟨d,hd',U,hU,he⟩ := distance hx
  let H := {p : Param | d ≤ |x - p.1.1|}
  have hH : IsClosed H := isClosed_le continuous_const (by fun_prop)
  let X : Fin 1 → ℝ := fun _ ↦ x
  have hl : Levels X (D ∩ H) := levels hH hd' one_pos
    (fun _ h ↦ ⟨0,h.2⟩) (k := 0) (fun _ h ↦ Or.inr (Or.inr fun _ ↦ h.2))
  obtain ⟨K,hK,hsub,hk⟩ := hl c
  have hcl : IsClosed (embed '' K) := (hK.image embedding.continuous).isClosed
  have hn : y ∈ (embed '' K)ᶜ := by
    rintro ⟨p,hp,rfl⟩
    exact hy ⟨p,(hsub hp).1,rfl⟩
  filter_upwards [hd,ht.eventually hU,ht.eventually (hcl.isOpen_compl.mem_nhds hn)]
    with r hr hr' hne
  by_contra! h
  refine hne ⟨r.1,hk _ ⟨hr,he _ hr'⟩ r.2 ?_,rfl⟩
  simpa only [Asymptotics.GKTail.total,X,Fin.sum_univ_one,logLike] using h.le

theorem vanishes (hp : p ∈ D) (g : ℝ) (hd : domain ∈ F)
    (ht : Tendsto (fun r ↦ embed r.1) F (𝓝 y)) (hy : y ∉ embed '' D)
    {k : ℝ} (hb : Tendsto b F (𝓝 k)) (hpos : ∀ᶠ r in F, 1 ≤ b r) : Floor p g b F := by
  let _ := prob hp g
  refine ⟨fun _ ↦ -1,measurable_const,integrable_const _,?_,by simp⟩
  have hx : ∀ᵐ x ∂μ g p, x ≠ y.1.1.toReal := by simpa [ae_iff] using atomless hp g y.1.1.toReal
  filter_upwards [hx] with x h ε hε
  have hn : y.1.1 ≠ x := fun he ↦ h (by rw [he,EReal.toReal_coe])
  filter_upwards [escapes hd ht hy hn (L g x p - (k+1)),hpos,
    hb.eventually (gt_mem_nhds (lt_add_one k))] with r hr hpos' hlt
  apply le_trans _ (le_add_of_nonneg_right hε.le)
  rw [contrast,div_le_iff₀ (zero_lt_one.trans_le hpos')]
  linarith

theorem infinite_floor (hp : p ∈ D) (g : ℝ) (hd : domain ∈ F) (hq : q ∈ D)
    (ht : Tendsto Prod.fst F (𝓝 q)) {k : ℝ} (hk : 0 < k) (hb : Tendsto b F (𝓝 k))
    (ha : a ≠ 0) {s : Fit → ℝ} (hs : Tendsto s F atTop) (he : ∀ r, a * s r = r.2) :
    Floor p g b F := by
  refine Different.floor (v := fun x ↦ endScore a x q) (infinite_diff hp hq g ha) hp hk hb ?_
  have hx : ∀ᵐ x ∂μ g p, x ≠ q.1.1 := by simpa [ae_iff] using atomless hp g q.1.1
  filter_upwards [hx] with x h
  have heq : logLike x = (fun r : Fit ↦ L (a * s r) x r.1) := by
    funext r
    rw [he,logLike]
  rw [heq]
  exact off_center (u := Prod.fst) (s := s) (x := x) (F := F) (a := a)
    hq hd ht ha hs h

set_option maxHeartbeats 490000 in
-- Separate finite and infinite limits in all four product coordinates.
theorem profile [F.NeBot] (hp : p ∈ D) (g : ℝ)
    (hs : S ⊆ domain) (h : Control p g S b) (hd : S ∈ F)
    (hn : ¬ Tendsto id F (𝓝 (p,g))) {w : Cube} (he : Tendsto (attach b) F (𝓝 w)) :
    Floor p g b F := by
  have hD : domain ∈ F := mem_of_superset hd hs
  have hb : Tendsto (fun r ↦ (b r : EReal)) F (𝓝 w.2.2) := he.snd_nhds.snd_nhds
  have hm : Tendsto (fun r ↦ embed r.1) F (𝓝 w.1) := he.fst_nhds
  have hpos : ∀ᶠ r in F, 1 ≤ b r := (show ∀ᶠ r in F, r ∈ S from hd).mono (fun _ hr ↦ h.pos _ hr)
  by_cases htop : w.2.2 = ⊤
  · apply h.high F w.1.1.1 hd hm.fst_nhds.fst_nhds
    rw [htop] at hb
    refine tendsto_atTop.mpr fun k ↦ ?_
    filter_upwards [hb.eventually (lt_mem_nhds (EReal.coe_lt_top k))] with r hr
    exact (EReal.coe_lt_coe_iff.mp hr).le
  have hlow : (1 : EReal) ≤ w.2.2 := by
    apply ge_of_tendsto hb
    filter_upwards [hpos] with r hr
    exact_mod_cast hr
  have hpos' := zero_lt_one.trans_le hlow
  have hk := EReal.toReal_pos hpos' htop
  have ht : Tendsto b F (𝓝 w.2.2.toReal) := by
    simpa only [Function.comp_def,EReal.toReal_coe] using
      (EReal.tendsto_toReal htop (ne_bot_of_gt hpos')).comp hb
  by_cases hy : w.1 ∈ embed '' D
  · obtain ⟨q,hq,hq'⟩ := hy
    rw [← hq'] at hm
    have hq'' : Tendsto Prod.fst F (𝓝 q) :=
      embedding.isEmbedding.isInducing.tendsto_nhds_iff.mpr hm
    have hv : Tendsto (fun r ↦ (r.2 : EReal)) F (𝓝 w.2.1) := he.snd_nhds.fst_nhds
    by_cases ht' : w.2.1 = ⊤
    · rw [ht'] at hv
      apply infinite_floor hp g hD hq hq'' hk ht one_ne_zero (s := Prod.snd) _ (fun r ↦ one_mul _)
      refine tendsto_atTop.mpr fun k ↦ ?_
      filter_upwards [hv.eventually (lt_mem_nhds (EReal.coe_lt_top k))] with r hr
      exact (EReal.coe_lt_coe_iff.mp hr).le
    by_cases hl' : w.2.1 = ⊥
    · rw [hl'] at hv
      refine infinite_floor hp g hD hq hq'' hk ht (neg_ne_zero.mpr one_ne_zero)
        (s := fun r ↦ -r.2) ?_ (by simp)
      refine tendsto_atTop.mpr fun k ↦ ?_
      filter_upwards [hv.eventually (gt_mem_nhds (EReal.bot_lt_coe (-k)))] with r hr
      exact le_neg.mpr (EReal.coe_lt_coe_iff.mp hr).le
    have hu : Tendsto Prod.snd F (𝓝 w.2.1.toReal) := by
      simpa only [Function.comp_def,EReal.toReal_coe] using (EReal.tendsto_toReal ht' hl').comp hv
    have hi : Tendsto id F (𝓝 (q,w.2.1.toReal)) := hq''.prodMk_nhds hu
    have hne : (q,w.2.1.toReal) ≠ (p,g) := fun h ↦ hn (h ▸ hi)
    apply (finite_diff hp hq hne).floor hp hk ht
    have hw : Tendsto id F (𝓝[domain] (q,w.2.1.toReal)) :=
      tendsto_nhdsWithin_iff.mpr ⟨hi,hD⟩
    exact ae_of_all _ fun x ↦
      ((continuous_logLike x) (q,w.2.1.toReal) hq).tendsto.comp hw
  exact vanishes hp g hD hm hy ht hpos

end
end Asymptotics.GKSkew
end
