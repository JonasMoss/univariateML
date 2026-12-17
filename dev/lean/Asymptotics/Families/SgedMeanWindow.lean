module

public import Asymptotics.Families.SgedMeanSelectorEnvelope
import all Asymptotics.Families.GedWinnerWindow

set_option linter.style.header false

/-! # Attainment for the SGED limit with mean held

Two supporting lines for the exponential sum confine every competitive
trial to a bounded box. At zero temperature feasibility can fail in the
limit of feasible points. The cost at the first arrival supplies a
closed linear constraint on the competitive part of the box.

## Deviations

The compact window depends on the path. No joint measurability of the
window is needed for this deterministic existence proof.
-/

@[expose] public section
open Real Set
namespace Asymptotics.SgedMean
open BhattRace BhattExperiment BhattDepth BhattSigns

variable {w : Path}

private theorem side_bound (hw : Good w) (b : Bool) {C z t : ℝ}
    (hc : base false w b ≤ C)
    (hu : ∀ i, arrival w.2 (idx w.1 b i) ≤ C + 6 / 5 * i)
    (ht : 0 ≤ t) (hh : t = 0 → 0 ≤ base false w b + z) :
    let s := SgedFree.penalty w b (z + eulerMascheroniConstant*t) t
    0 ≤ s ∧ -z-C+t/10 ≤ s ∧ 2*(-z-C)-3*t ≤ s ∧ -(base false w b + z) ≤ s*t := by
  dsimp only [SgedFree.penalty]
  rcases ht.eq_or_lt with h | h
  · rw [ite_eq_left h.symm]
    specialize hh h.symm
    exact ⟨le_rfl, by linarith, by linarith, by linarith⟩
  rw [ite_eq_right h.ne']
  let f := GedMoving.term w b (z + eulerMascheroniConstant*t) t
  have hs : Summable f := GedMoving.summable hw b _ h
  have hn (i) : 0 ≤ f i := by
    unfold f GedMoving.term
    split <;> positivity
  have hg := GedWinner.geometric h C (-z) f hs hn (idx_strictMono hw.1 b).injective
    (fun i ↦ by
      rw [GedWinner.loss, show f _ = _ from (ite_eq_left (idx_sign hw.1 b i) :
        GedMoving.term w b (z + eulerMascheroniConstant*t) t (idx w.1 b i) = _)]
      apply exp_le_exp.mpr
      field_simp
      linarith only [hu i])
  refine ⟨tsum_nonneg hn,hg.1,hg.2,?_⟩
  have hl := hs.le_tsum (first w.1 b) (fun i _ ↦ hn i)
  change GedMoving.term .. ≤ _ at hl
  rw [GedMoving.term,ite_eq_left (first_sign hw.1 b)] at hl
  have he := mul_le_mul_of_nonneg_right ((add_one_le_exp _).trans hl) h.le
  rw [add_mul, div_mul_cancel₀ _ h.ne'] at he
  change -(arrival w.2 (first w.1 b) + z) ≤ (∑' i, f i)*t
  linarith only [he, h, mul_lt_mul_of_pos_right eulerMascheroniConstant_lt_two_thirds h]

theorem exists_max (hw : Good w) : ∃ x ∈ space w, IsMaxOn (criterion w) (space w) x := by
  obtain ⟨A,hA,hg⟩ := GedWinner.arrivals hw false
  have hb (b : Bool) : 0 < base false w b := arrival_pos hw.2 _
  let C := A + base false w true + base false w false
  have hc (b : Bool) : base false w b ≤ C := by
    unfold C
    cases b <;> linarith [hb true,hb false]
  have hu (b : Bool) (i : ℕ) : arrival w.2 (idx w.1 b i) ≤ C + 6 / 5 * i := by
    have hi := hg b i
    rw [gap,idx_sign hw.1 b i] at hi
    unfold C
    cases b <;> linarith [hb true,hb false]
  let K := (Icc (-32*C) 0 ×ˢ Icc 0 (20*C) ×ˢ Icc 0 (20*C)) ∩
    ({a : Pt | -(base false w true + a.1) ≤ 64*C*a.2.1} ∩
      {a : Pt | -(base false w false + a.1) ≤ 64*C*a.2.2})
  have hK : IsCompact K :=
    (isCompact_Icc.prod (isCompact_Icc.prod isCompact_Icc)).inter_right
      (by
        apply IsClosed.inter <;> apply isClosed_le <;> fun_prop)
  have hs : K ⊆ space w := by
    rintro x ⟨⟨_,hl,hr⟩,h1,h2⟩
    refine ⟨hl.1,hr.1,fun h ↦ ?_,fun h ↦ ?_⟩
    · rw [mem_ofPred_eq,h,mul_zero] at h1
      linarith
    · rw [mem_ofPred_eq,h,mul_zero] at h2
      linarith
  have hk (x : Pt) (hx : x ∈ space w) (hv : 0 ≤ criterion w x) : x ∈ K := by
    obtain ⟨hp,hq,hl,hr⟩ := hx
    obtain ⟨hl0,hl1,hl2,hl3⟩ := side_bound hw true (hc _) (hu _) hp hl
    obtain ⟨hr0,hr1,hr2,hr3⟩ := side_bound hw false (hc _) (hu _) hq hr
    unfold criterion at hv
    have ht : x.2.1 + x.2.2 ≤ 20*C := by linarith only [hv,hl1,hr1]
    have hz : -32*C ≤ x.1 := by linarith only [hv,hl2,hr2,ht]
    exact ⟨⟨⟨hz,by linarith only [hv,hl0,hr0]⟩,⟨hp,by linarith only [ht,hq]⟩,
      hq,by linarith only [ht,hp]⟩,hl3.trans (mul_le_mul_of_nonneg_right
        (by linarith only [hv,hz,hr0]) hp),hr3.trans (mul_le_mul_of_nonneg_right
        (by linarith only [hv,hz,hl0]) hq)⟩
  have h0 : (0 : Pt) ∈ space w := by
    simp [space,(hb true).le,(hb false).le]
  have hv0 : 0 ≤ criterion w 0 := by simp [criterion,SgedFree.penalty]
  obtain ⟨x,hx,hm⟩ := UpperSemicontinuousOn.exists_isMaxOn ⟨0,hk 0 h0 hv0⟩ hK ((usc hw).mono hs)
  refine ⟨x,hs hx,fun y hy ↦ ?_⟩
  rcases le_total 0 (criterion w y) with h | h
  · exact hm (hk y hy h)
  · exact h.trans (hv0.trans (hm (hk 0 h0 hv0)))

end Asymptotics.SgedMean
