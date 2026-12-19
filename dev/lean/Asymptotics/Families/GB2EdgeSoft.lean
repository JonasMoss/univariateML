module

public import Asymptotics.Families.GB2EdgeLaw

set_option linter.style.header false

/-! # A continuous parametrization of the nonhard GB2 competitors

Log width, a clipped direction and displacement range over all nonhard
trials. Every finite truncation of the score is continuous jointly in
the path and these three real coordinates.

## Deviations

The hard trial is handled separately. The parametrization is surjective
and can represent a trial on either axis by several coordinate triples.
-/

@[expose] public section
open Real Filter Topology
namespace Asymptotics.GB2Edge
noncomputable section

abbrev Point := ℝ × ℝ × ℝ

def soft (p : Point) : Trial where
  w := exp p.1
  u := min 1 (max 0 p.2.1)
  k := 1 - min 1 (max 0 p.2.1)
  b := p.2.2
  pos := exp_pos _
  left := le_min zero_le_one (le_max_left _ _)
  right := sub_nonneg.mpr (min_le_left _ _)
  unit := add_sub_cancel _ _

theorem soft_surjective : Function.Surjective soft := by
  rintro ⟨w,u,k,b,hw,hu,hk,h⟩
  have hu' : u ≤ 1 := (le_add_of_nonneg_right hk).trans h.le
  have hk' : 1 - u = k := sub_eq_iff_eq_add.mpr ((add_comm _ _).trans h).symm
  refine ⟨(log w,u,b), ?_⟩
  simp only [soft, exp_log hw, max_eq_right hu, min_eq_right hu', hk']

def partialScore (n : ℕ) (x : Path) (p : Point) :=
  (soft p).w * ((soft p).b + area (penalty (soft p).u (soft p).k)) -
    ∑ i ∈ Finset.range n, penalty (soft p).u (soft p).k
      ((marks x i - marks x 0)/(soft p).w - (soft p).b)

theorem partialScore_continuous (n : ℕ) : Continuous (Function.uncurry (partialScore n)) := by
  apply SeqContinuous.continuous
  intro x p hx
  let q (i : ℕ) := soft (x i).2
  let Q := soft p.2
  have tw : Tendsto (fun i ↦ (q i).w) atTop (𝓝 Q.w) := hx.snd_nhds.fst_nhds.rexp
  have tu : Tendsto (fun i ↦ (q i).u) atTop (𝓝 Q.u) :=
    tendsto_const_nhds.min (tendsto_const_nhds.max hx.snd_nhds.snd_nhds.fst_nhds)
  have tk : Tendsto (fun i ↦ (q i).k) atTop (𝓝 Q.k) := tu.const_sub 1
  have tb : Tendsto (fun i ↦ (q i).b) atTop (𝓝 Q.b) := hx.snd_nhds.snd_nhds.snd_nhds
  have hu (i : ℕ) := (q i).left
  have hk (i : ℕ) := (q i).right
  have hd : Tendsto (fun i ↦ area (penalty (q i).u (q i).k)) atTop
      (𝓝 (area (penalty Q.u Q.k))) := by
    simpa only [drift, lt_self_iff_false, ite_false] using
      drift_limit (R := fun _ ↦ 0) (fun _ ↦ le_rfl) hu hk (fun i ↦ (q i).unit)
        tendsto_const_nhds tu tk
  have hm (j : ℕ) : Tendsto (fun i ↦ marks (x i).1 j) atTop (𝓝 (marks p.1 j)) := by
    unfold marks OrderedArrivals.times
    exact tendsto_finsetSum _ (fun k _ ↦ tendsto_pi_nhds.mp hx.fst_nhds k)
  simp only [Function.comp_def, Function.uncurry, partialScore]
  apply (tw.mul (tb.add hd)).sub
  apply tendsto_finsetSum
  intro j _
  exact penalty_limit hu hk (by rw [Q.unit]; exact zero_lt_one) tu tk
    ((((hm j).sub (hm 0)).div tw Q.pos.ne').sub tb)

end
end Asymptotics.GB2Edge
end
