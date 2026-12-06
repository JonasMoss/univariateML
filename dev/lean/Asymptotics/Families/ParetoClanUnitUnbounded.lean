module

public import Asymptotics.Families.ParetoClanUnitEndpointProfile
public import Asymptotics.Held.CoordinateGeneral

set_option linter.style.header false
@[expose] public section
open Set Filter Topology
namespace Asymptotics.ParetoClanUnitUnbounded
local notation "V" => GB2.Parameter

/-- The free slice is unbounded in every neighborhood of the unit nuisance
truth, even if the threshold is restricted to any left contact neighborhood.
In particular the deleted estimator cannot be a global original MLE. -/
theorem spike_every_neighborhood {p : V} (hp : p∈GB2.domain) (ha : p 0*p 1=1)
    {k : ℕ} (e : Fin k ↪ Fin 4) (hfree : (0:Fin 4)∈range e ∨ (1:Fin 4)∈range e)
    {n : ℕ} (x : Fin n→ℝ) (j : Fin n) {m : ℝ} (hm : ∀ i,m≤x i) (hj : x j=m)
    {r ε : ℝ} (hr : 0<r) (hε : 0<ε) (B : ℝ) :
    ∃ v : EuclideanSpace ℝ (Fin k), ‖v‖<r ∧
      ∃ d∈Ioo (0:ℝ) ε, let q := p+Held.includeCoordinates e v
        q∈GB2.domain ∧
        B < ∏ i, ParetoClanMoving.density (m-d) (q 3) (q 0) (q 1) (q 2) (x i) := by
  obtain ⟨i,hi⟩ : ∃ i : Fin k, e i=0 ∨ e i=1 := by
    rcases hfree with ⟨i,hi⟩ | ⟨i,hi⟩
    · exact ⟨i,Or.inl hi⟩
    · exact ⟨i,Or.inr hi⟩
  let t := min (r/2) (p (e i)/2)
  have hpi : 0<p (e i) := by
    rcases hi with h|h
    · rw [h]; exact hp.1
    · rw [h]; exact hp.2.1
  have ht : 0<t := lt_min (half_pos hr) (half_pos hpi)
  have htr : t<r := (min_le_left _ _).trans_lt (by linarith)
  have htp : t<p (e i) := (min_le_right _ _).trans_lt (by linarith)
  let v := EuclideanSpace.single i (-t)
  let q := p+Held.includeCoordinates e v
  have he (l : Fin 4) : q l=p l+(if e i=l then -t else 0) := by
    have hv : v = (-t) • EuclideanSpace.single i (1:ℝ) := by
      ext j
      simp [v,EuclideanSpace.single,PiLp.single_apply,PiLp.smul_apply]
      split <;> simp_all
    rw [show q l=p l+(Held.includeCoordinates e v) l by rfl, hv,map_smul,Held.includeCoordinates_single]
    simp [EuclideanSpace.single,PiLp.single_apply,PiLp.smul_apply]
    by_cases h : l=e i <;> simp [h,eq_comm]
  have hq : q∈GB2.domain := by
    have hpos (l : Fin 4) (hl : 0<p l) : 0<q l := by
      rw [he]
      split
      · rename_i hh
        rw [hh] at htp
        linarith
      · linarith
    exact ⟨hpos 0 hp.1,hpos 1 hp.2.1,hpos 2 hp.2.2.1,hpos 3 hp.2.2.2⟩
  have hsub : q 1*q 0<1 := by
    rcases hi with h|h
    · rw [he 0,he 1,h]
      norm_num
      nlinarith [mul_pos hp.2.1 ht]
    · rw [he 0,he 1,h]
      norm_num
      nlinarith [mul_pos hp.1 ht]
  have H := ParetoClanEdge.likelihood_spike hq.2.2.2 hq.1 hq.2.1 hq.2.2.1 hsub x j hm hj
  have hT := H.eventually (eventually_gt_atTop B)
  have hD : ∀ᶠ d : ℝ in 𝓝[>] 0,d∈Ioo 0 ε :=
    (show ∀ᶠ d : ℝ in 𝓝[>] 0, d∈Ioi 0 from self_mem_nhdsWithin).and
      (mem_nhdsWithin_of_mem_nhds (Iio_mem_nhds hε))
  obtain ⟨d,hd,hB⟩ := (hD.and hT).exists
  refine ⟨v,?_,d,hd,hq,hB⟩
  simpa [v,PiLp.norm_single,Real.norm_eq_abs,abs_of_pos ht] using htr

end Asymptotics.ParetoClanUnitUnbounded
