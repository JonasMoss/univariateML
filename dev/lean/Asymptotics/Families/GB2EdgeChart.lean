module

public import Asymptotics.Families.GB2EdgeKernel
public import Asymptotics.Families.GB2EdgeGlobal

set_option linter.style.header false

/-! # Joint continuity for the finite one-sided GB2 likelihood

Use the same log width and clipped direction as for the limiting
experiment, together with log rate. A discrete coordinate gives the
profiled hard trial its own component.

## Deviations

The data are centered at the minimum before fitting. The chart is
surjective and redundant on the axes and hard component.
-/

@[expose] public section
open Real Filter Topology
namespace Asymptotics.GB2Edge
noncomputable section

abbrev Coordinates := ℝ × Point
abbrev Code := ℕ × Coordinates

def packed (r : ℝ) (q : Trial) : Coordinates := (log r,log q.w,q.u,q.b)

theorem unpack (q : Trial) : soft (log q.w,q.u,q.b) = q := by
  rcases q with ⟨w,u,k,b,hw,hu,hk,h⟩
  have hu' : u ≤ 1 := by linarith
  have hk' : 1 - u = k := by linarith
  simp [soft,exp_log hw,max_eq_right hu,min_eq_right hu',hk']

def Code.rate (a : Code) := exp a.2.1

def Code.trial (a : Code) := if a.1 = 0 then none else some (soft a.2.2)

theorem code_surjective {r : ℝ} (hr : 0 < r) (q : Option Trial) :
    ∃ a : Code, a.rate = r ∧ a.trial = q := by
  cases q with
  | none => exact ⟨(0,log r,0),exp_log hr,rfl⟩
  | some q => exact ⟨(1,packed r q),exp_log hr,congrArg some (unpack q)⟩

variable {n : ℕ}

def softScore (z : Fin n → ℝ) (a : Coordinates) :=
  chartScore z (exp a.1) (some (soft a.2))

def codedScore (z : Fin n → ℝ) (a : Code) := chartScore z a.rate a.trial

theorem softScore_continuous (hn : 0 < n) :
    Continuous (Function.uncurry (softScore (n := n))) := by
  apply SeqContinuous.continuous
  intro x p hx
  let q (i : ℕ) := soft (x i).2.2
  let Q := soft p.2.2
  let r i := exp (x i).2.1
  let R := exp p.2.1
  let d i := (q i).w / (n * r i)
  let D := Q.w / (n * R)
  have hr (i) : 0 < r i := exp_pos _
  have hR : 0 < R := exp_pos _
  have hd (i) : 0 < d i := div_pos (q i).pos (mul_pos (Nat.cast_pos.mpr hn) (hr i))
  have hD : 0 < D := div_pos Q.pos (mul_pos (Nat.cast_pos.mpr hn) hR)
  have tr : Tendsto r atTop (𝓝 R) := hx.snd_nhds.fst_nhds.rexp
  have hx' := hx.snd_nhds.snd_nhds
  have tw : Tendsto (fun i ↦ (q i).w) atTop (𝓝 Q.w) := hx'.fst_nhds.rexp
  have tu : Tendsto (fun i ↦ (q i).u) atTop (𝓝 Q.u) :=
    tendsto_const_nhds.min (tendsto_const_nhds.max hx'.snd_nhds.fst_nhds)
  have tk : Tendsto (fun i ↦ (q i).k) atTop (𝓝 Q.k) := tu.const_sub 1
  have tb : Tendsto (fun i ↦ (q i).b) atTop (𝓝 Q.b) := hx'.snd_nhds.snd_nhds
  have td : Tendsto d atTop (𝓝 D) :=
    tw.div (tr.const_mul (n:ℝ)) (mul_pos (Nat.cast_pos.mpr hn) hR).ne'
  have hu i := mul_nonneg (hd i).le (q i).left
  have hk i := mul_nonneg (hd i).le (q i).right
  have hw (i) : 0 < d i * (q i).u + d i * (q i).k := by
    rw [← mul_add,(q i).unit,mul_one]; exact hd i
  have hW : 0 < D * Q.u + D * Q.k := by rw [← mul_add,Q.unit,mul_one]; exact hD
  have hc := correction_limit hr hu hk hw hR hW tr (td.mul tu) (td.mul tk)
  simp only [Function.comp_def,Function.uncurry,softScore,chartScore,trialLog,
    mul_div_right_comm]
  apply tendsto_finsetSum
  intro j _
  have tz := (tendsto_pi_nhds.mp hx.fst_nhds j).sub (td.mul tb)
  exact (((tr.log hR.ne').add hc).sub (tr.mul tz)).sub
    (((tr.mul (td.mul tk)).const_add 1).mul (penalty_limit hu hk hW (td.mul tu) (td.mul tk) tz))

theorem codedScore_continuous (hn : 0 < n) :
    Continuous (Function.uncurry (codedScore (n := n))) := by
  apply SeqContinuous.continuous
  intro x p hx
  have he : ∀ᶠ i in atTop, (x i).2.1 = p.2.1 :=
    hx.snd_nhds.fst_nhds.eventually (p := fun t ↦ t = p.2.1) (by rw [nhds_discrete]; exact rfl)
  by_cases h : p.2.1 = 0
  · have hc : Continuous (fun v : (Fin n → ℝ) × Code ↦
        chartScore v.1 (exp v.2.2.1) none) := by
      simp only [chartScore,log_exp]
      fun_prop
    simp only [Function.uncurry,codedScore,Code.trial,ite_eq_left h]
    apply ((hc.tendsto _).comp hx).congr'
    filter_upwards [he] with i hi
    simp [Function.uncurry,codedScore,Code.trial,Code.rate,hi,h]
  · have ht := (softScore_continuous hn).continuousAt.tendsto.comp
      (hx.fst_nhds.prodMk_nhds hx.snd_nhds.snd_nhds)
    simp only [Function.uncurry,codedScore,Code.trial,ite_eq_right h]
    apply ht.congr'
    filter_upwards [he] with i hi
    simp [Function.uncurry,codedScore,Code.trial,softScore,Code.rate,hi,h]

end
end Asymptotics.GB2Edge
end
