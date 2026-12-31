module

public import Asymptotics.Families.GandhZeroModel
public import Asymptotics.Families.GQuantileAttainment
import all Asymptotics.Families.GQuantileAttainment

/-!
# Consistency on the one-sided g-and-h section

The product likelihood is continuous on the entire positive scale
half-plane, including zero at data outside a candidate's support. For a
nonconstant sample the graph theorem supplies a positive global maximum,
which the measurable selection theorem can then attain.

## Deviations

Fixed nonzero g and h = 0. The consistency theorem also covers restricted
domains through the true parameter. No rate of convergence is asserted.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Set Filter Topology Real UnivariateML UnivariateML.GQuantile
open Asymptotics.GQuantileTransport Asymptotics.GQuantileWald
open Asymptotics.GandhZeroModel Asymptotics.GandhZeroWald

namespace Asymptotics.GandhZeroConsistency

noncomputable section

variable {n : ℕ} {g : ℝ} {p q : V}

/-- Product likelihood with its common factor omitted. -/
def lik (g : ℝ) (x : Fin n → ℝ) (p : V) := ∏ i, pdf g (x i) p

private theorem all_pos (x : Fin n → ℝ) (hp : p ∈ D) (hl : 0 < lik g x p) (i : Fin n) :
    0 < pdf g (x i) p := by
  apply lt_of_le_of_ne (nn g _ hp)
  intro he
  exact hl.ne' (Finset.prod_eq_zero (Finset.mem_univ i) he.symm)

private theorem at_graph (hg : g ≠ 0) (hp : p ∈ D) (x z : Fin n → ℝ)
    (hz : ∀ i, forward (Gandh.shape g) (p 0) (p 1) 0 (z i) = x i) :
    lik g x p = exp (∑ i, score (Gandh.shape g) (p 1) 0 (z i)) := by
  rw [lik,Real.exp_sum]
  refine Finset.prod_congr rfl fun i _ ↦ ?_
  rw [← hz i]
  exact pdf_eq hg hp (z i)

def domain (S : ℝ → ℝ → Prop) : Set V := D ∩ {q | S (q 0) (q 1)}

private theorem global_max (hg : g ≠ 0) (x : Fin n → ℝ) {S : ℝ → ℝ → Prop}
    (hm : ∃ v, IsGreatest (values Gandh.shape x
      fun μ σ a b ↦ a = g ∧ b = 0 ∧ S μ σ) v) :
    ∃ p ∈ domain S, IsMaxOn (lik g x) (domain S) p := by
  obtain ⟨_,⟨μ,σ,a,b,z,⟨ha,hb,hr⟩,hs,_,hz,_,rfl⟩,hmax⟩ := hm
  subst a
  subst b
  let p : V := !₂[μ,σ]
  have hp : p ∈ D := hs
  refine ⟨p,⟨hp,hr⟩,fun q hq' ↦ ?_⟩
  have hq : q ∈ D := hq'.1
  change lik g x q ≤ lik g x p
  rw [at_graph hg hp x z hz]
  by_cases h : 0 < lik g x q
  · have he (i : Fin n) : 0 < q 1 + g * (x i - q 0) := by
      linarith [(positive_iff hg hq _).mp (all_pos x hq h i)]
    choose y hy using fun i ↦ GandhZero.inverse hq (he i)
    rw [at_graph hg hq x y hy,exp_le_exp]
    exact hmax ⟨q 0,q 1,g,0,y,⟨rfl,rfl,hq'.2⟩,hq,le_rfl,hy,
      fun _ ↦ (Gandh.regular g).positive hq le_rfl _,rfl⟩
  · exact (le_of_not_gt h).trans (exp_pos _).le

private theorem compare (x : Fin n → ℝ) (hq : q ∈ D)
    (hp : ∀ i, 0 < pdf g (x i) p) (hl : lik g x p ≤ lik g x q) :
    0 ≤ ∑ i, clip (pdf g) p (x i) q := by
  have h1 : 0 < lik g x p := Finset.prod_pos (fun i _ ↦ hp i)
  have h2 := h1.trans_le hl
  have hi := log_le_log h1 hl
  have ha := all_pos x hq h2
  rw [lik,lik,Real.log_prod (fun i _ ↦ (hp i).ne'),
    Real.log_prod (fun i _ ↦ (ha i).ne')] at hi
  have hb : 0 ≤ ∑ i, (log (pdf g (x i) q) - log (pdf g (x i) p)) / d q := by
    rw [← Finset.sum_div,Finset.sum_sub_distrib]
    exact div_nonneg (sub_nonneg.mpr hi) (d_pos _).le
  refine hb.trans (Finset.sum_le_sum fun i _ ↦ ?_)
  unfold clip ratio
  rw [ite_eq_left (hp i),← log_div (ha i).ne' (hp i).ne']
  exact div_le_div_of_nonneg_right (log_le_log (div_pos (ha i) (hp i))
    (le_max_right _ _)) (d_pos _).le

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

def Fits {ν : Measure ℝ} (s : IIDSample P ν) (g : ℝ) (S : Set V)
    (m : EstimatorSequence Ω V) : Prop :=
  Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ S ∧
    IsMaxOn (lik g (fun i : Fin n ↦ s.obs i ω)) S (m.estimate n ω))}) atTop (𝓝 0)

theorem consistent (hg : g ≠ 0) {S : Set V} (hs : S ⊆ D) (hp : p ∈ S)
    (s : IIDSample P (law (Gandh.shape g) 0 p)) (m : EstimatorSequence Ω V)
    (hm : Fits s g S m) : Consistent P m.estimate p := by
  let := (s.law 0).isProbabilityMeasure_iff.mp inferInstance
  have h := model hg (hs hp)
  apply GandhZeroWald.consistent h s m
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hm
    (fun _ ↦ bot_le) (fun n ↦ measure_mono_ae ?_)
  have ht (i : ℕ) : ∀ᵐ ω ∂P, 0 < pdf g (s.obs i ω) p := by
    have hr : ∀ᵐ x ∂P.map (s.obs i), 0 < pdf g x p := by
      rw [(s.law i).map_eq]
      exact h.pos
    exact ae_of_ae_map (s.law i).aemeasurable hr
  filter_upwards [ae_all_iff.mpr ht] with ω hω
  intro hb hf
  apply hb
  refine ⟨hs hf.1,?_⟩
  rw [← Fin.sum_univ_eq_sum_range]
  exact compare _ (hs hf.1) (fun i ↦ hω i) (hf.2 hp)

private theorem selector (hg : g ≠ 0) {S : ℝ → ℝ → Prop}
    (hs : IsClosed {q : V | S (q 0) (q 1)}) (hp : p ∈ domain S) (n : ℕ) :
    ∃ a : (Fin n → ℝ) → V, Measurable a ∧ ∀ x, a x ∈ domain S ∧
      ((∃ v, IsGreatest (values Gandh.shape x
        fun μ σ c b ↦ c = g ∧ b = 0 ∧ S μ σ) v) →
          IsMaxOn (lik g x) (domain S) (a x)) := by
  let F := fun x : Fin n → ℝ ↦ fun p : V ↦ (lik g x p : EReal)
  have hu (K : Set V) (hk : K ⊆ domain S) (_ : IsCompact K) (_ : K.Nonempty) :
      UpperSemicontinuousOn (Function.uncurry F) (univ ×ˢ K) := by
    apply ContinuousOn.upperSemicontinuousOn
    apply continuous_coe_real_ereal.comp_continuousOn
    apply continuousOn_finsetProd
    intro i _
    have hc (j : Fin 2) : Continuous (fun z : (Fin n → ℝ) × V ↦ z.2 j) :=
      (PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) j).comp continuous_snd
    have hn (z : (Fin n → ℝ) × V) (hz : z ∈ univ ×ˢ K) : z.2 1 ≠ 0 :=
      (show 0 < z.2 1 from (hk hz.2).1).ne'
    have hd := (((continuous_apply i).comp continuous_fst).sub (hc 0)).continuousOn.div
      (hc 1).continuousOn hn
    exact ((core_cont hg).comp_continuousOn (continuousOn_const.add
      (continuousOn_const.mul hd))).div (hc 1).continuousOn hn
  have hd : IsOpen D :=
    isOpen_lt continuous_const (PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) 1)
  let := hd.locallyCompactSpace
  have hD : IsSigmaCompact D := isSigmaCompact_iff_sigmaCompactSpace.mpr inferInstance
  have hK : IsSigmaCompact (domain S) := by
    obtain ⟨K,hk,hcov⟩ := hD
    exact ⟨fun n ↦ K n ∩ {q : V | S (q 0) (q 1)},fun n ↦ (hk n).inter_right hs,
      by rw [← iUnion_inter,hcov]; rfl⟩
  obtain ⟨a,ha,hmax⟩ := exists_measurable_argmax_when_attained hK
    ⟨p,hp⟩ hu
  refine ⟨a,ha,fun x ↦ ⟨(hmax x).1,?_⟩⟩
  intro hx
  obtain ⟨q,hq,hb⟩ := global_max hg x hx
  have hh := (hmax x).2 ⟨q,hq,fun u hu ↦ EReal.coe_le_coe_iff.mpr (hb hu)⟩
  exact fun u hu ↦ EReal.coe_le_coe_iff.mp (hh hu)

private theorem existence (hg : g ≠ 0) {S : ℝ → ℝ → Prop}
    (hs : IsClosed {q : V | S (q 0) (q 1)}) (hp : p ∈ domain S)
    (he : ∀ {n : ℕ} (x : Fin n → ℝ), 0 < n → (∃ i j, x i ≠ x j) →
      ∃ v, IsGreatest (values Gandh.shape x fun μ σ a b ↦ a = g ∧ b = 0 ∧ S μ σ) v)
    (s : IIDSample P (law (Gandh.shape g) 0 p)) :
    ∃ m : EstimatorSequence Ω V, Fits s g (domain S) m ∧ Consistent P m.estimate p := by
  let := (s.law 0).isProbabilityMeasure_iff.mp inferInstance
  choose a ha hm using selector hg hs hp
  let obs (i : ℕ) := (s.law i).aemeasurable.mk (s.obs i)
  have ho (i : ℕ) : Measurable (obs i) := (s.law i).aemeasurable.measurable_mk
  let m : EstimatorSequence Ω V :=
    ⟨fun n ω ↦ a n (fun i ↦ obs i ω), fun n ↦ (ha n).comp
      (Measurable.of_eval fun i : Fin n ↦ ho i)⟩
  have hmax : Fits s g (domain S) m := by
    refine tendsto_const_nhds.congr' ?_
    filter_upwards [eventually_ge_atTop 2] with n hn
    have hobs : ∀ᵐ ω ∂P, ∀ i, s.obs i ω = obs i ω :=
      ae_all_iff.mpr fun i ↦ (s.law i).aemeasurable.ae_eq_mk
    suffices hb : ∀ᵐ ω ∂P, m.estimate n ω ∈ domain S ∧
        IsMaxOn (lik g (fun i : Fin n ↦ s.obs i ω)) (domain S) (m.estimate n ω) from
      (ae_iff.mp hb).symm
    filter_upwards [hobs,GQuantileAttainment.distinct s (model hg hp.1).atomless]
      with ω hω hdist
    let x := fun i : Fin n ↦ obs i ω
    rw [show (fun i : Fin n ↦ s.obs i ω) = x from funext fun i ↦ hω i]
    refine ⟨(hm n x).1,(hm n x).2 (he x (by omega) ?_)⟩
    refine ⟨⟨0,by omega⟩,⟨1,hn⟩,?_⟩
    change obs 0 ω ≠ obs 1 ω
    rw [← hω,← hω]
    exact hdist.ne zero_ne_one
  exact ⟨m,hmax,consistent hg inter_subset_left hp s m hmax⟩

theorem joint (hg : g ≠ 0) (hp : p ∈ D) (s : IIDSample P (law (Gandh.shape g) 0 p)) :
    ∃ m : EstimatorSequence Ω V, Fits s g D m ∧ Consistent P m.estimate p := by
  have h := existence hg (S := fun _ _ ↦ True) (by simp) ⟨hp,trivial⟩
    (fun x hn hx ↦ by simpa only [and_true] using (GandhZero.held_shapes_iff hn x g).mpr hx) s
  simpa [domain] using h

theorem median (hg : g ≠ 0) (hp : p ∈ D) (s : IIDSample P (law (Gandh.shape g) 0 p)) :
    ∃ m : EstimatorSequence Ω V, Fits s g (D ∩ {q | q 1 = p 1}) m ∧
      Consistent P m.estimate p :=
  existence hg (S := fun _ σ ↦ σ = p 1)
    (isClosed_eq (PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) 1) continuous_const)
    ⟨hp,rfl⟩ (fun x hn _ ↦ GandhZero.median_only hn x g hp) s

theorem scale (hg : g ≠ 0) (hp : p ∈ D) (s : IIDSample P (law (Gandh.shape g) 0 p)) :
    ∃ m : EstimatorSequence Ω V, Fits s g (D ∩ {q | q 0 = p 0}) m ∧
      Consistent P m.estimate p := by
  refine existence hg (S := fun μ _ ↦ μ = p 0)
    (isClosed_eq (PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) 0) continuous_const)
    ⟨hp,rfl⟩ ?_ s
  intro n x hn hx
  obtain ⟨i,j,he⟩ := hx
  apply (GandhZero.scale_only_iff hn x (p 0) g).mpr
  by_contra! h
  exact he ((h i).trans (h j).symm)

end
end Asymptotics.GandhZeroConsistency
end
