module

public import Asymptotics.Families.GandhConsistency
public import Asymptotics.Families.GKConsistency
public import Asymptotics.Basic.ExtendedArgmax
import Mathlib.LinearAlgebra.Matrix.Notation

/-!
# Global attainment for fixed-shape quantile families

At a small scale the nearest observation to the proposed median and all its
ties can contribute at most −log σ plus a constant. Every other observation
has distance bounded below by half its distance from that nearest observation.
A density tail of degree r therefore gives compact upper level sets if all
sample multiplicities are strictly smaller than n(1 − 1/r).

## Deviations

The multiplicity condition is sufficient only. The argument makes no
uniqueness or algorithmic convergence claim.
-/

@[expose] public section

open Set Filter Topology Real MeasureTheory ProbabilityTheory UnivariateML
open Asymptotics.GQuantileTransport Asymptotics.GQuantileWald

namespace Asymptotics.GQuantileAttainment

noncomputable section

variable {n : ℕ} {f : ℝ → ℝ} {r C : ℝ}

def mult (x : Fin n → ℝ) (j : Fin n) : ℝ := ∑ i, if x i = x j then (1 : ℝ) else 0

private def offset (x : Fin n → ℝ) (r C : ℝ) (j : Fin n) :=
  ∑ i, if x i = x j then C else C - r * log (|x i - x j| / 2)

private theorem nearest (h : Tail f C r) (x : Fin n → ℝ) {q : V} (hq : q ∈ D)
    (j : Fin n) (hj : ∀ i, |x j - q 0| ≤ |x i - q 0|) :
    finLogLikelihood (L f) x q ≤
      offset x r C j + (n * (r - 1) - r * mult x j) * log (q 1) := by
  have hh (i : Fin n) : L f (x i) q ≤
      (if x i = x j then C else C - r * log (|x i - x j| / 2)) +
      ((r - 1) - r * (if x i = x j then (1 : ℝ) else 0)) * log (q 1) := by
    by_cases e : x i = x j
    · rw [ite_eq_left e, ite_eq_left e]
      unfold L
      linarith [h.bound ((x i - q 0) / q 1)]
    · rw [ite_eq_right e, ite_eq_right e]
      have hp : 0 < |x i - x j| := abs_pos.mpr (sub_ne_zero.mpr e)
      have hd : |x i - x j| / 2 ≤ |x i - q 0| := by
        have he := abs_sub (x i - q 0) (x j - q 0)
        rw [sub_sub_sub_cancel_right] at he
        linarith [hj i]
      linarith [h.distance hq (half_pos hp) hd]
  have hs := Finset.sum_le_sum (s := Finset.univ) (fun i _ ↦ hh i)
  rw [mul_sub (n : ℝ) r]
  simpa only [Finset.sum_add_distrib, ← Finset.sum_mul, Finset.sum_sub_distrib,
    ← Finset.mul_sum, Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul,
    offset, mult, finLogLikelihood] using hs

private theorem scale_bounds (h : Tail f C r) (hn : 0 < n) (x : Fin n → ℝ)
    (hm : ∀ j, r * mult x j < n * (r - 1)) (b : ℝ) :
    ∃ a c : ℝ, ∀ q ∈ D, b ≤ finLogLikelihood (L f) x q →
      log (q 1) ∈ Icc a c := by
  let l (j : Fin n) := (b - offset x r C j) / (n * (r - 1) - r * mult x j)
  have hne : (Finset.univ : Finset (Fin n)).Nonempty := ⟨⟨0,hn⟩,Finset.mem_univ _⟩
  obtain ⟨i,_,hi⟩ := Finset.exists_min_image Finset.univ l hne
  refine ⟨l i, C - b/n, ?_⟩
  intro q hq hb
  obtain ⟨j,_,hj⟩ := Finset.exists_min_image Finset.univ (fun i ↦ |x i - q 0|) hne
  constructor
  · refine (hi j (Finset.mem_univ _)).trans ?_
    exact (div_le_iff₀ (sub_pos.mpr (hm j))).mpr (by
      linarith [nearest h x hq j (fun i ↦ hj i (Finset.mem_univ _))])
  · have hs : finLogLikelihood (L f) x q ≤ ∑ _i : Fin n, (C - log (q 1)) :=
      Finset.sum_le_sum fun i _ ↦ sub_le_sub (h.bound _) le_rfl
    rw [Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul] at hs
    rw [le_sub_comm, div_le_iff₀ (by positivity)]
    linarith

theorem exists_global_on {S : Set V} (hS : IsClosed S) {p : V} (hp : p ∈ D) (ht : p ∈ S)
    (h : Tail f C r) (hn : 0 < n) (x : Fin n → ℝ)
    (hm : ∀ j, r * mult x j < n * (r - 1)) :
    ∃ q ∈ D ∩ S, IsMaxOn (finLogLikelihood (L f) x) (D ∩ S) q := by
  let b := finLogLikelihood (L f) x p
  obtain ⟨a,c,hac⟩ := scale_bounds h hn x hm b
  let B := (C + (r - 1) * c - b / n + 1) / r
  have hn' : 0 < (n : ℝ) := by exact_mod_cast hn
  have hr := zero_lt_one.trans h.order
  obtain ⟨m,_,hmed⟩ := Finset.exists_max_image Finset.univ (fun i ↦ |x i|)
    ⟨⟨0,hn⟩,Finset.mem_univ _⟩
  let R := |x m| + exp B
  let K := Icc (-R) R ×ˢ Icc (exp a) (exp c)
  let pair := fun u : ℝ × ℝ ↦ (!₂[u.1,u.2] : V)
  have hc : Continuous pair := by
    apply (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).comp
    apply continuous_pi
    intro i
    fin_cases i
    · exact continuous_fst
    · exact continuous_snd
  have hKD : pair '' K ⊆ D := by
    rintro _ ⟨u,hu,rfl⟩
    exact (exp_pos _).trans_le hu.2.1
  have hlevel (q : V) (hq : q ∈ D) (hb : b ≤ finLogLikelihood (L f) x q) :
      q ∈ pair '' K := by
    obtain ⟨hl,hu⟩ := hac q hq hb
    refine ⟨(q 0,q 1),⟨?_,(le_log_iff_exp_le (show 0 < q 1 from hq)).mp hl,
      (log_le_iff_le_exp (show 0 < q 1 from hq)).mp hu⟩,?_⟩
    · apply abs_le.mp
      by_contra! hh
      have hi (i : Fin n) : exp B ≤ |x i - q 0| := by
        have he := abs_sub (x i) (x i - q 0)
        rw [sub_sub_cancel] at he
        change |x m| + exp B < |q 0| at hh
        linarith [hmed i (Finset.mem_univ _)]
      have hs : finLogLikelihood (L f) x q ≤ ∑ _i : Fin n, (b/n - 1) := by
        refine Finset.sum_le_sum fun i _ ↦ ?_
        have hh := h.distance hq (exp_pos _) (hi i)
        rw [log_exp] at hh
        unfold B at hh
        rw [mul_div_cancel₀ _ hr.ne'] at hh
        linarith [mul_le_mul_of_nonneg_left hu (sub_nonneg.mpr h.order.le)]
      rw [Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul,
        mul_sub, mul_div_cancel₀ _ hn'.ne', mul_one] at hs
      linarith
    · ext i
      fin_cases i <;> rfl
  have hcomp : IsCompact (pair '' K) := (isCompact_Icc.prod isCompact_Icc).image hc
  have hf : ContinuousOn (finLogLikelihood (L f) x) (pair '' K) :=
    continuousOn_finsetSum _ fun i _ ↦ (h.continuous (x i)).mono hKD
  have hi : p ∈ pair '' K ∩ S := ⟨hlevel p hp (le_refl b),ht⟩
  obtain ⟨q,hq,hmax⟩ := (hcomp.inter_right hS).exists_isMaxOn ⟨p,hi⟩ (hf.mono inter_subset_left)
  refine ⟨q,⟨hKD hq.1,hq.2⟩,?_⟩
  intro w hw
  rcases le_total b (finLogLikelihood (L f) x w) with h|h
  · exact hmax (show w ∈ pair '' K ∩ S from ⟨hlevel w hw.1 h,hw.2⟩)
  · exact h.trans (hmax hi)

theorem exists_global (h : Tail f C r) (hn : 0 < n) (x : Fin n → ℝ)
    (hm : ∀ j, r * mult x j < n * (r - 1)) :
    ∃ q ∈ D, IsMaxOn (finLogLikelihood (L f) x) D q := by
  have hp : (!₂[0,1] : V) ∈ D := (zero_lt_one : (0 : ℝ) < 1)
  simpa using exists_global_on isClosed_univ hp (mem_univ _) h hn x hm

theorem distinct_global_on {S : Set V} (hS : IsClosed S) {p : V} (hp : p ∈ D) (ht : p ∈ S)
    (h : Tail f C r) (x : Fin n → ℝ)
    (hx : Function.Injective x) (hn : r < n * (r - 1)) :
    ∃ q ∈ D ∩ S, IsMaxOn (finLogLikelihood (L f) x) (D ∩ S) q := by
  have hpos : 0 < n := by
    by_contra! hh
    have he : n = 0 := Nat.eq_zero_of_le_zero hh
    rw [he, Nat.cast_zero, zero_mul] at hn
    linarith [h.order]
  refine exists_global_on hS hp ht h hpos x ?_
  intro j
  simpa [mult,hx.eq_iff] using hn

theorem distinct_global (h : Tail f C r) (x : Fin n → ℝ)
    (hx : Function.Injective x) (hn : r < n * (r - 1)) :
    ∃ q ∈ D, IsMaxOn (finLogLikelihood (L f) x) D q := by
  have hp : (!₂[0,1] : V) ∈ D := (zero_lt_one : (0 : ℝ) < 1)
  simpa using distinct_global_on isClosed_univ hp (mem_univ _) h x hx hn

private theorem selector {S : Set V} (hs : IsClosed S) {p : V} (hp : p ∈ D) (ht : p ∈ S)
    (h : Tail f C r) (n : ℕ) :
    ∃ a : (Fin n → ℝ) → V, Measurable a ∧ ∀ x, a x ∈ D ∩ S ∧
      (Function.Injective x → r < n * (r - 1) →
        IsMaxOn (finLogLikelihood (L f) x) (D ∩ S) (a x)) := by
  let F := fun x : Fin n → ℝ ↦ fun p : V ↦ (finLogLikelihood (L f) x p : EReal)
  have hu (K : Set V) (hk : K ⊆ D ∩ S) (_ : IsCompact K) (_ : K.Nonempty) :
      UpperSemicontinuousOn (Function.uncurry F) (univ ×ˢ K) := by
    apply ContinuousOn.upperSemicontinuousOn
    apply continuous_coe_real_ereal.comp_continuousOn
    apply continuousOn_finsetSum
    intro i _
    have hc (j : Fin 2) : Continuous (fun z : (Fin n → ℝ) × V ↦ z.2 j) :=
      (PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) j).comp continuous_snd
    have hn (z : (Fin n → ℝ) × V) (hz : z ∈ univ ×ˢ K) : z.2 1 ≠ 0 :=
      (show 0 < z.2 1 from (hk hz.2).1).ne'
    have hd := (((continuous_apply i).comp continuous_fst).sub (hc 0)).continuousOn.div
      (hc 1).continuousOn hn
    exact (h.cont.comp_continuousOn hd).sub ((hc 1).continuousOn.log hn)
  have hd : IsOpen D :=
    isOpen_lt continuous_const (PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) 1)
  let := hd.locallyCompactSpace
  have hS : IsSigmaCompact D := isSigmaCompact_iff_sigmaCompactSpace.mpr inferInstance
  have hK : IsSigmaCompact (D ∩ S) := by
    obtain ⟨K,hk,hcov⟩ := hS
    exact ⟨fun n ↦ K n ∩ S,fun n ↦ (hk n).inter_right hs,by rw [← iUnion_inter,hcov]⟩
  obtain ⟨a, ha, hmax⟩ := exists_measurable_argmax_when_attained hK ⟨p,hp,ht⟩ hu
  refine ⟨a,ha,fun x ↦ ⟨(hmax x).1,?_⟩⟩
  intro hx hn
  obtain ⟨p,hp,hb⟩ := distinct_global_on hs hp ht h x hx hn
  have hh := (hmax x).2 ⟨p,hp,fun q hq ↦ EReal.coe_le_coe_iff.mpr (hb hq)⟩
  exact fun q hq ↦ EReal.coe_le_coe_iff.mp (hh hq)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {ν : Measure ℝ}

private theorem distinct (s : IIDSample P ν) (ha : ∀ x, ν {x} = 0) :
    ∀ᵐ ω ∂P, Function.Injective (fun i ↦ s.obs i ω) := by
  let := (s.law 0).isProbabilityMeasure_iff.mp inferInstance
  have h (i j : ℕ) : ∀ᵐ ω ∂P, i ≠ j → s.obs i ω ≠ s.obs j ω := by
    by_cases hn : i = j
    · simp [hn]
    simp only [hn, ne_eq, not_false_eq_true, true_implies]
    have he : MeasurableSet {x : ℝ × ℝ | x.1 ≠ x.2} :=
      (measurableSet_eq_fun measurable_fst measurable_snd).compl
    have hind := (s.independent.indepFun hn).map_prod_eq_prod_map_map
      (s.law i).aemeasurable (s.law j).aemeasurable
    rw [(s.law i).map_eq, (s.law j).map_eq] at hind
    rw [← ae_map_iff ((s.law i).aemeasurable.prodMk (s.law j).aemeasurable) he, hind]
    refine (Measure.ae_prod_iff_ae_ae he).2 (ae_of_all _ fun x ↦ ?_)
    rw [ae_iff]
    simpa [eq_comm] using ha x
  filter_upwards [ae_all_iff.mpr fun i ↦ ae_all_iff.mpr (h i)] with ω hω
  exact fun i j e ↦ by_contra fun hne ↦ hω i j hne e

theorem exists_consistent_on {S : Set V} (hS : IsClosed S) {p : V} (hp : p ∈ D) (ht : p ∈ S)
    (s : IIDSample P ν)
    (h : Tail f C r) (hl : Law f p ν) :
    ∃ m : EstimatorSequence Ω V, MaximizesInProbability s (L f) (D ∩ S) m ∧
      Consistent P m.estimate p := by
  let := (s.law 0).isProbabilityMeasure_iff.mp inferInstance
  choose a ha hm using selector hS hp ht h
  let obs (i : ℕ) := (s.law i).aemeasurable.mk (s.obs i)
  have ho (i : ℕ) : Measurable (obs i) := (s.law i).aemeasurable.measurable_mk
  let m : EstimatorSequence Ω V :=
    ⟨fun n ω ↦ a n (fun i ↦ obs i ω), fun n ↦ (ha n).comp
      (Measurable.of_eval fun i : Fin n ↦ ho i)⟩
  have hr := sub_pos.mpr h.order
  have hmax : MaximizesInProbability s (L f) (D ∩ S) m := by
    obtain ⟨N,hN⟩ := exists_nat_gt (r / (r - 1))
    refine tendsto_const_nhds.congr' ?_
    filter_upwards [eventually_ge_atTop N] with n hn
    have he : ∀ᵐ ω ∂P, ∀ i, s.obs i ω = obs i ω :=
      ae_all_iff.mpr fun i ↦ (s.law i).aemeasurable.ae_eq_mk
    suffices hb : ∀ᵐ ω ∂P, m.estimate n ω ∈ D ∩ S ∧
        IsMaxOn (sampleLogLikelihood s (L f) n ω) (D ∩ S) (m.estimate n ω) from (ae_iff.mp hb).symm
    filter_upwards [he,distinct s hl.atomless] with ω hω hdist
    let x := fun i : Fin n ↦ obs i ω
    have heq : sampleLogLikelihood s (L f) n ω = finLogLikelihood (L f) x := by
      funext q
      rw [sampleLogLikelihood_eq_fin]
      exact congrArg (fun d ↦ finLogLikelihood (L f) d q) (funext fun i : Fin n ↦ hω i)
    rw [heq]
    refine ⟨(hm n x).1, (hm n x).2 ?_ ((div_lt_iff₀ hr).mp
      (hN.trans_le (by exact_mod_cast hn)))⟩
    intro i j hij
    apply Fin.ext
    apply hdist
    change s.obs i ω = s.obs j ω
    rw [hω, hω]
    exact hij
  exact ⟨m,hmax,GQuantileWald.consistent_on h hl hp s inter_subset_left ⟨hp,ht⟩ m hmax⟩

theorem exists_consistent {p : V} (hp : p ∈ D) (s : IIDSample P ν)
    (h : Tail f C r) (hl : Law f p ν) :
    ∃ m : EstimatorSequence Ω V, MaximizesInProbability s (L f) D m ∧
      Consistent P m.estimate p := by
  simpa using exists_consistent_on isClosed_univ hp (mem_univ _) s h hl

end
end Asymptotics.GQuantileAttainment
end
