module

public import Asymptotics.Families.Disc2BurrUnique
import Mathlib.Tactic

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.Disc2BurrCompact
open Disc2BurrPoissonPath Disc2BurrUnique
local notation "sp" => UnivariateML.BurrHeld.softplus

/-- Compactified endpoint displacement, together with a disjoint sharp
branch. At endpoint infinity the exponentiated relative likelihood is zero. -/
noncomputable def K (R : ℝ) : Set (ℝ×ℝ) :=
  {(0,0)}∪(Icc 0 1 ×ˢ Icc (1/2) R)

theorem K_compact (R : ℝ) : IsCompact (K R) := isCompact_singleton.union (isCompact_Icc.prod isCompact_Icc)
instance (R : ℝ) : CompactSpace (K R) := isCompact_iff_compactSpace.mp (K_compact R)

noncomputable def decode (u : ℝ) := u/(1-u)
noncomputable def encode (t : ℝ) := t/(1+t)

theorem decode_nonneg {u : ℝ} (hu : u∈Icc (0:ℝ) 1) : 0≤decode u :=
  div_nonneg hu.1 (sub_nonneg.mpr hu.2)

theorem encode_mem {t : ℝ} (ht : 0≤t) : encode t∈Ico (0:ℝ) 1 := by
  unfold encode
  exact ⟨by positivity,(div_lt_one (by positivity)).mpr (by linarith)⟩

theorem decode_encode {t : ℝ} (ht : 0≤t) : decode (encode t)=t := by
  unfold decode encode
  have H : 0<1-t/(1+t) := sub_pos.mpr (encode_mem ht).2
  field_simp [H.ne']
  <;> ring

theorem encode_decode {u : ℝ} (hu : u∈Ico (0:ℝ) 1) : encode (decode u)=u := by
  unfold decode encode
  have H : 0<1-u := sub_pos.mpr hu.2
  have H' : 0≤u/(1-u) := div_nonneg hu.1 H.le
  field_simp [H.ne']
  <;> ring

theorem decode_tends : Tendsto decode (𝓝[<] (1:ℝ)) atTop := by
  have H : Tendsto (fun u : ℝ ↦ 1-u) (𝓝[<] (1:ℝ)) (𝓝[>] (0:ℝ)) := by
    apply tendsto_nhdsWithin_iff.mpr
    refine ⟨?_,?_⟩
    · have h : Tendsto (fun u : ℝ ↦ 1-u) (𝓝 (1:ℝ)) (𝓝 (1-1)) :=
        (continuous_const.sub continuous_id : Continuous (fun u : ℝ ↦ 1-u)).continuousAt.tendsto
      simpa using h.mono_left (nhdsWithin_le_nhds : 𝓝[<] (1:ℝ)≤𝓝 1)
    · filter_upwards [self_mem_nhdsWithin] with u hu
      exact sub_pos.mpr hu
  have H' := tendsto_inv_nhdsGT_zero.comp H
  have h := H'.atTop_mul_pos (show (0:ℝ)<1 by norm_num)
    (continuous_id.continuousAt.tendsto.mono_left (nhdsWithin_le_nhds : 𝓝[<] (1:ℝ)≤𝓝 1))
  unfold decode
  simpa [div_eq_mul_inv,Function.comp_def,mul_comm] using h

/-- Lower softplus contact bound using any k marks within D. It is
uniform over bounded width and extends to the infinite race. -/
theorem finite_loss_lower {n : ℕ} (x : Fin n→ℝ) {t v R D : ℝ}
    (hv : 0<v) (hvR : v≤R) (ht : D≤t) (S : Finset (Fin n))
    (hS : ∀ i∈S,x i≤D) :
    (S.card:ℝ)*((t-D)/R)≤∑ i,sp ((t-x i)/v) := by
  calc
    _=∑ i∈S,(t-D)/R := by simp
    _≤∑ i∈S,sp ((t-x i)/v) := by
      apply Finset.sum_le_sum
      intro i hi
      apply (le_trans _ (BurrParetoEdge.softplus_ge _))
      exact (div_le_div_of_nonneg_left (sub_nonneg.mpr ht) hv hvR).trans
        (div_le_div_of_nonneg_right (by linarith [hS i hi]) hv.le)
    _≤_ := Finset.sum_le_sum_of_subset_of_nonneg (Finset.subset_univ _) (fun i _ _ ↦ BurrParetoEdge.softplus_nonneg _)

theorem infinite_loss_lower {g : ℕ→ℝ} {t v R D : ℝ}
    (hv : 0<v) (hvR : v≤R) (ht : D≤t)
    (hs : Summable (fun i ↦ exp (-g i/v))) {k : ℕ}
    (hS : ∀ i<k,g i≤D) :
    (k:ℝ)*((t-D)/R)≤tailLoss g t v := by
  calc
    _=∑ i∈Finset.range k,(t-D)/R := by simp
    _≤∑ i∈Finset.range k,sp ((t-g i)/v) := by
      apply Finset.sum_le_sum
      intro i hi
      apply (le_trans _ (BurrParetoEdge.softplus_ge _))
      exact (div_le_div_of_nonneg_left (sub_nonneg.mpr ht) hv hvR).trans
        (div_le_div_of_nonneg_right (by linarith [hS i (Finset.mem_range.mp hi)]) hv.le)
    _≤_ := (loss_summable hv hs).sum_le_tsum _ (fun i _ ↦ BurrParetoEdge.softplus_nonneg _)

/-- Exponential tail envelope on the compactification, allowing a
candidate bulk coefficient in [1/2,2]. -/
theorem exp_tail_bound {c t D loss v R k : ℝ}
    (hc : c≤2) (ht : 0≤t) (hv : 0<v) (hvR : v≤R)
    (hD : D≤t) (hk : 3*R≤k) (hloss : k*((t-D)/R)≤loss)
    {z : ℝ} (hz : 1≤z) :
    exp (c*t-z*loss)≤exp (3*D-t) := by
  have hR : 0<R := hv.trans_le hvR
  have H := mul_le_mul_of_nonneg_right hk (div_nonneg (sub_nonneg.mpr hD) hR.le)
  rw [show 3*R*((t-D)/R)=3*(t-D) by field_simp] at H
  have hL : 0≤loss := (mul_nonneg (show 0≤k by linarith) (div_nonneg (sub_nonneg.mpr hD) hR.le)).trans hloss
  have hzc := mul_le_mul_of_nonneg_right hz hL
  apply exp_le_exp.mpr
  nlinarith only [H,hloss,hzc,mul_le_mul_of_nonneg_right hc ht]

noncomputable def positiveDomain (R : ℝ) : Set (ℝ×ℝ) := Ici 0 ×ˢ Icc (1/2) R

noncomputable def extended (F : ℝ×ℝ→ℝ) (q : ℝ×ℝ) :=
  if q.2=0 then 1 else if q.1=1 then 0 else F (decode q.1,q.2)

theorem extended_continuous {R : ℝ} {F : ℝ×ℝ→ℝ}
    (hc : ContinuousOn F (positiveDomain R))
    (htail : ∀ ε>0,∃ L : ℝ,∀ p∈positiveDomain R,L≤p.1 → ‖F p‖<ε) :
    ContinuousOn (extended F) (K R) := by
  unfold K
  apply ContinuousOn.union_of_isClosed (s:={(0,0)}) (t:=Icc (0:ℝ) 1 ×ˢ Icc (1/2) R) _ _ isClosed_singleton (isClosed_Icc.prod isClosed_Icc)
  · exact continuousOn_singleton _ _
  · intro q hq
    have hv : 0<q.2 := (by norm_num : (0:ℝ)<1/2).trans_le hq.2.1
    by_cases h : q.1=1
    · have he : extended F q=0 := by simp [extended,hv.ne',h]
      rw [Metric.continuousWithinAt_iff,he]
      intro ε hε
      obtain ⟨L,hL⟩ := htail ε hε
      have H := (decode_tends.eventually (eventually_ge_atTop L))
      have H' : ∀ᶠ u : ℝ in 𝓝 (1:ℝ), u<1 → L≤decode u := by
        rw [eventually_nhdsWithin_iff] at H
        exact H
      obtain ⟨δ,hδ,hb⟩ := Metric.eventually_nhds_iff.mp H'
      refine ⟨δ,hδ,?_⟩
      intro p hp hd
      have hu : p.1≤1 := hp.1.2
      have hv' : 0<p.2 := (by norm_num : (0:ℝ)<1/2).trans_le hp.2.1
      by_cases hp1 : p.1=1
      · simpa [extended,hv'.ne',hp1] using hε
      · have hp' : p.1<1 := lt_of_le_of_ne hu hp1
        have hd' : dist p.1 1<δ := by
          rw [← h]
          rw [Prod.dist_eq] at hd
          exact (le_max_left _ _).trans_lt hd
        have hU := hb hd' hp'
        rw [extended,if_neg hv'.ne',if_neg hp1,dist_zero_right]
        exact hL (decode p.1,p.2) ⟨decode_nonneg hp.1,hp.2⟩ hU
    · let f (p : ℝ×ℝ) := (decode p.1,p.2)
      have hf : ContinuousAt f q := by
        unfold f decode
        exact (continuous_fst.continuousAt.div
          ((continuous_const.sub continuous_fst).continuousAt) (sub_ne_zero.mpr (Ne.symm h))).prodMk
          continuous_snd.continuousAt
      have hmaps : MapsTo f (Icc (0:ℝ) 1 ×ˢ Icc (1/2) R) (positiveDomain R) :=
        fun p hp ↦ ⟨decode_nonneg hp.1,hp.2⟩
      have hf' := (hc (f q) (hmaps hq)).comp hf.continuousWithinAt hmaps
      apply hf'.congr_of_eventuallyEq
      have H : ∀ᶠ p : ℝ×ℝ in 𝓝[Icc (0:ℝ) 1 ×ˢ Icc (1/2) R] q,
          p.1≠1 ∧ 0<p.2 := by
        apply Filter.Eventually.filter_mono nhdsWithin_le_nhds
        exact (continuous_fst.continuousAt.eventually_ne h).and
          (continuous_snd.continuousAt.eventually (Ioi_mem_nhds hv))
      filter_upwards [H] with p hp
      simp [extended,hp.1,hp.2.ne',f,Function.comp_def]
      simp [extended,h,hv.ne',f,Function.comp_def]

/-- Uniform compactified convergence follows from local uniform
convergence and common uniform tail estimates. -/
theorem extended_uniform {R : ℝ} {F : ℕ→ℝ×ℝ→ℝ} {G : ℝ×ℝ→ℝ}
    (hlocal : ∀ L>0,TendstoUniformlyOn F G atTop (Icc 0 L ×ˢ Icc (1/2) R))
    (htail : ∀ ε>0,∃ L>0,∀ᶠ n in atTop,∀ p∈positiveDomain R,L≤p.1 →
      ‖F n p‖<ε ∧ ‖G p‖<ε) :
    TendstoUniformlyOn (fun n ↦ extended (F n)) (extended G) atTop (K R) := by
  rw [Metric.tendstoUniformlyOn_iff]
  intro ε hε
  obtain ⟨L,hL,ht⟩ := htail (ε/2) (half_pos hε)
  have H := (Metric.tendstoUniformlyOn_iff.mp (hlocal L hL)) ε hε
  filter_upwards [H,ht] with n hn htn q hq
  rcases hq with h|h
  · have he : q=(0,0) := h
    simp [extended,he,hε]
  have hv : 0<q.2 := (by norm_num : (0:ℝ)<1/2).trans_le h.2.1
  by_cases h1 : q.1=1
  · simp [extended,hv.ne',h1,hε]
  rw [extended,extended,if_neg hv.ne',if_neg hv.ne',if_neg h1,if_neg h1]
  have hp : (decode q.1,q.2)∈positiveDomain R := ⟨decode_nonneg h.1,h.2⟩
  by_cases hL' : decode q.1≤L
  · exact hn _ ⟨⟨hp.1,hL'⟩,h.2⟩
  · have h := htn _ hp (le_of_lt (lt_of_not_ge hL'))
    rw [dist_eq_norm]
    exact (norm_sub_le _ _).trans_lt (by linarith [h.1,h.2])

#print axioms extended_continuous
#print axioms extended_uniform
#print axioms exp_tail_bound
end Asymptotics.Disc2BurrCompact
end
