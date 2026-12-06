module

public import Asymptotics.Families.BetaUnitRoot
public import Asymptotics.Held.CoordinateGeneral

set_option linter.style.header false
@[expose] public section
open Set Filter Topology Real
namespace Asymptotics.BetaUnitUnbounded

/-- Even arbitrarily small positive perturbations below the unit upper
shape yield an unbounded original GenBeta likelihood near sample contact. -/
theorem genBeta_spike_every_neighborhood {p : GenBetaPowerLocal.V}
    (hp : p∈GenBetaPowerLocal.positiveDomain) (ha : p 2=1)
    {n : ℕ} (x : Fin n→ℝ) (j : Fin n) {m : ℝ} (hm : ∀ i,m≤x i) (hj : x j=m)
    {r ε : ℝ} (hr : 0<r) (hε : 0<ε) (B : ℝ) :
    ∃ q : GenBetaPowerLocal.V,q∈GenBetaPowerLocal.positiveDomain ∧
      q 0=p 0 ∧ q 1=p 1 ∧ ‖q-p‖<r ∧
      ∃ d∈Ioo (0:ℝ) ε,B<∏ i,GenBetaMoving.density (m-d) q (x i) := by
  let t := min (r/2) (1/2)
  have ht : 0<t := lt_min (half_pos hr) (by norm_num)
  have htr : t<r := (min_le_left _ _).trans_lt (by linarith)
  have ht1 : t<1 := (min_le_right _ _).trans_lt (by norm_num)
  let q := p+EuclideanSpace.single (2:Fin 3) (-t)
  have he (i : Fin 3) : q i=p i+(if i=2 then -t else 0) := by
    simp [q,EuclideanSpace.single,PiLp.single_apply,PiLp.add_apply]
  have hq0 : q 0=p 0 := by rw [he]; norm_num
  have hq1 : q 1=p 1 := by rw [he]; norm_num
  have hq2 : q 2=1-t := by rw [he,ha]; simp [sub_eq_add_neg]
  have hq : q∈GenBetaPowerLocal.positiveDomain := by
    exact ⟨hq0.symm ▸ hp.1,hq1.symm ▸ hp.2.1,by rw [hq2]; linarith⟩
  have H := GenBetaEdge.likelihood_spike hq (show q 2<1 by rw [hq2]; linarith) x j hm hj
  have hT := H.eventually (eventually_gt_atTop B)
  have hD : ∀ᶠ d : ℝ in 𝓝[>] 0,d∈Ioo 0 ε :=
    (show ∀ᶠ d : ℝ in 𝓝[>] 0,d∈Ioi 0 from self_mem_nhdsWithin).and
      (mem_nhdsWithin_of_mem_nhds (Iio_mem_nhds hε))
  obtain ⟨d,hd,hB⟩ := (hD.and hT).exists
  refine ⟨q,hq,hq0,hq1,?_,d,hd,hB⟩
  simpa [q,PiLp.norm_single,Real.norm_eq_abs,abs_of_pos ht] using htr

/-- NSBeta: the same spike occurs with only the lower shape and lower
endpoint moving. Reflection gives the upper-edge result. -/
theorem nsBeta_spike_every_neighborhood {n : ℕ} {b U m : ℝ} (hb : 0<b)
    (x : Fin n→ℝ) (j : Fin n) (hm : ∀ i,m≤x i) (hU : ∀ i,x i<U) (hj : x j=m)
    {r ε : ℝ} (hr : 0<r) (hε : 0<ε) (B : ℝ) :
    ∃ a∈Ioo (0:ℝ) 1,|a-1|<r ∧
      ∃ d∈Ioo (0:ℝ) ε,B<∏ i,NSBetaEdge.leftDensity a b U (x i) (m-d) := by
  let t := min (r/2) (1/2)
  have ht : 0<t := lt_min (half_pos hr) (by norm_num)
  have htr : t<r := (min_le_left _ _).trans_lt (by linarith)
  have ht1 : t<1 := (min_le_right _ _).trans_lt (by norm_num)
  let a := 1-t
  have ha : 0<a ∧ a<1 := by dsimp [a]; constructor <;> linarith
  have H := NSBetaEdge.leftLikelihood_spike ha.2 hb x j hm hU hj
  have hT := H.eventually (eventually_gt_atTop B)
  have hD : ∀ᶠ d : ℝ in 𝓝[>] 0,d∈Ioo 0 ε :=
    (show ∀ᶠ d : ℝ in 𝓝[>] 0,d∈Ioi 0 from self_mem_nhdsWithin).and
      (mem_nhdsWithin_of_mem_nhds (Iio_mem_nhds hε))
  obtain ⟨d,hd,hB⟩ := (hD.and hT).exists
  refine ⟨a,ha,?_,d,hd,hB⟩
  rw [show a-1 = -t by dsimp [a]; ring,abs_neg,abs_of_pos ht]
  exact htr

end Asymptotics.BetaUnitUnbounded
