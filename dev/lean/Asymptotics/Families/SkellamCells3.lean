module

public import Asymptotics.Families.SkellamCells2
public import Asymptotics.Families.SkellamRegular
public import Asymptotics.Lattice.CountableGap3
import all UnivariateML.Family.Discrete3Skellam
import all UnivariateML.Family.Discrete4Skellam
import UnivariateML.Family.FinishSkellam
import Asymptotics.Face.NBinomUnconditional

set_option linter.style.header false

public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped NNReal Matrix
open UnivariateML.Discrete3Skellam UnivariateML.Discrete4Skellam

namespace Asymptotics.SkellamLeakage

theorem positive_axis_mass (r : ℝ) (k : ℕ) :
    mass (k:ℤ) (r,0)=poissonMass r k := by
  rw [zero_second_mass]
  simp

private theorem poisson_reference_mass (r : ℝ≥0) (k : ℕ) :
    (poissonMeasure r).real {k}=poissonMass (r:ℝ) k := by
  rw [poissonMeasure_real_singleton]
  rfl

private theorem log_factorial_bound (k : ℕ) :
    log (k.factorial:ℝ)≤(k:ℝ)^2 := by
  cases k with
  | zero => simp
  | succ k =>
    have h1 : 0<((k+1:ℕ):ℝ) := by positivity
    have h2 : 0<(k+1).factorial := Nat.factorial_pos _
    have hh : ((k+1).factorial:ℝ)≤((k+1:ℕ):ℝ)^(k+1) := by exact_mod_cast Nat.factorial_le_pow (k+1)
    have h := log_le_log (by exact_mod_cast h2) hh
    rw [log_pow] at h
    have hlog := log_le_sub_one_of_pos h1
    have h' := mul_le_mul_of_nonneg_left hlog h1.le
    push_cast at h h' ⊢
    nlinarith

theorem poisson_log_integrable (r : ℝ≥0) (hr : 0<r) :
    Integrable (fun k : ℕ ↦ -log ((poissonMeasure r).real {k})) (poissonMeasure r) := by
  have hr' : 0<(r:ℝ) := by exact_mod_cast hr
  have h1 : Integrable (fun k : ℕ ↦ (k:ℝ)) (poissonMeasure r) := by
    simpa using Face.NBinom.integrable_power r 1
  have h2 := Face.NBinom.integrable_power r 2
  have hg : Integrable (fun k : ℕ ↦ (r:ℝ)+|log (r:ℝ)| * (k:ℝ)+(k:ℝ)^2) (poissonMeasure r) :=
    ((integrable_const _).add (h1.const_mul _)).add h2
  apply hg.mono' Measurable.of_discrete.aestronglyMeasurable
  exact ae_of_all _ fun k ↦ by
    rw [Real.norm_of_nonneg (neg_nonneg.mpr (log_nonpos measureReal_nonneg measureReal_le_one)),
      poisson_reference_mass,poissonMass,log_div (by positivity) (by positivity),log_mul (exp_pos _).ne' (pow_pos hr' _).ne',
      log_exp,log_pow]
    have hlog := mul_le_mul_of_nonneg_left (neg_le_abs (log (r:ℝ))) (Nat.cast_nonneg k : (0:ℝ)≤k)
    linarith [log_factorial_bound k]

private theorem bounded_negative_mass {p : ℝ×ℝ} (hp : p∈domain) {R δ : ℝ}
    (hR1 : p.1≤R) (hR2 : p.2≤R) (hδ : 0<δ) (ht : δ≤p.2) :
    exp (-2*R)*δ≤mass (-1) p := by
  have h := (mass_summable (-1) hp).le_tsum 0
    (fun j _ ↦ mul_nonneg (poisson_nonneg hp.1 _) (poisson_nonneg hp.2 _))
  change poissonMass p.1 (0+(-1:ℤ).toNat)*poissonMass p.2 (0+(-(-1:ℤ)).toNat)≤mass (-1) p at h
  norm_num [poissonMass,← exp_add] at h
  have hE : exp (-2*R)≤exp (-p.1-p.2) := exp_le_exp.mpr (by linarith)
  exact (mul_le_mul hE ht hδ.le (exp_pos _).le).trans (by rw [sub_eq_add_neg,exp_add,mul_assoc]; exact h)

private theorem nonnegative_mass_loss {p : ℝ×ℝ} (hp : p∈domain) (m : ℕ) :
    (∑ k∈Finset.range m, mass (k:ℤ) p)+mass (-1) p≤1 := by
  let z : SkellamRegular.Parameter := !₂[p.1,p.2]
  have hz : z∈SkellamRegular.fullDomain := ⟨hp.1,hp.2⟩
  let ν := SkellamRegular.signedLaw z
  let F := (Finset.range m).image (fun k : ℕ ↦ (k:ℤ))
  have hF : ∑ k∈F, ν.real {k}=∑ k∈Finset.range m, mass (k:ℤ) p := by
    rw [Finset.sum_image (fun a _ b _ h ↦ by exact_mod_cast h)]
    apply Finset.sum_congr rfl
    intro k _
    exact SkellamRegular.signedLaw_singleton hz k
  have hneg : (-1:ℤ)∉F := by
    intro h
    obtain ⟨k,_,he⟩ := Finset.mem_image.mp h
    omega
  have h := measureReal_le_one (μ:=ν) (s:= ↑(insert (-1:ℤ) F))
  rw [← sum_measureReal_singleton,Finset.sum_insert hneg,hF,
    show ν.real {-1}=mass (-1) p from SkellamRegular.signedLaw_singleton hz (-1)] at h
  linarith

/-- Against a positive Poisson truth, all candidates with opposite
rate bounded below by any fixed delta lose eventually, uniformly in
both rates. Large rates are handled by the atom envelope; the compact
remainder loses a definite mass to negative counts. -/
theorem opposite_rate_excluded {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (r : ℝ≥0) (hr : 0<r) (s : IIDSample P (poissonMeasure r)) (δ : ℝ) (hδ : 0<δ) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ p∈domain, δ≤p.2 →
      likelihood (fun i : Fin n ↦ (s.obs i ω:ℤ)) p <
        likelihood (fun i : Fin n ↦ (s.obs i ω:ℤ)) ((r:ℝ),0) := by
  let f : ℕ→ℝ := fun k ↦ -log ((poissonMeasure r).real {k})
  have hi := poisson_log_integrable r hr
  let H := (∫ k, f k ∂poissonMeasure r)+1
  have hmean := s.empiricalMean_tendsto_ae (f:=f) Measurable.of_discrete hi
  have hp (k : ℕ) : 0<(poissonMeasure r).real {k} := by
    rw [poisson_reference_mass]
    exact poisson_pos (by exact_mod_cast hr) k
  obtain ⟨B,hB⟩ := poisson_atoms_uniform_tail (exp_pos (-H))
  let R := max B δ
  let γ := min 1 (exp (-2*R)*δ)
  have hγ : 0<γ := lt_min one_pos (by positivity)
  let C : Set (ℕ→ℝ) := {q | ∃ p∈domain, p.1≤R ∧ p.2≤R ∧ δ≤p.2 ∧ q=fun k : ℕ ↦ mass (k:ℤ) p}
  have hrec := Lattice.countable_missingMass_gap (poissonMeasure r) s hp hi γ hγ (min_le_left _ _) C
    (by rintro q ⟨p,hp,_,_,_,rfl⟩ k; exact ⟨mass_nonneg _ hp,mass_le_one _ hp⟩)
    (by rintro q ⟨p,hp,h1,h2,h3,rfl⟩ m
        have h := nonnegative_mass_loss hp m
        have hh := bounded_negative_mass hp h1 h2 hδ h3
        have hle : γ≤exp (-2*R)*δ := min_le_right _ _
        linarith)
  filter_upwards [hrec,hmean] with ω hw hm
  have hH : (∫ k, f k ∂poissonMeasure r)<H := by dsimp [H]; linarith
  filter_upwards [hw,hm.eventually (Iio_mem_nhds hH),eventually_gt_atTop (0:ℕ)] with n hn ht hn0
  intro p hpdom hδp
  have htruth : likelihood (fun i : Fin n ↦ (s.obs i ω:ℤ)) ((r:ℝ),0)=
      ∏ i : Fin n, (poissonMeasure r).real {s.obs i ω} := by
    unfold likelihood
    simp_rw [positive_axis_mass,poisson_reference_mass]
  rw [htruth]
  by_cases hR : p.1≤R ∧ p.2≤R
  · exact hn _ ⟨p,hpdom,hR.1,hR.2,hδp,rfl⟩
  have hlate : ∀ k : ℕ, mass (k:ℤ) p≤exp (-H) := by
    intro k
    by_cases hh : R<p.1
    · exact mass_le_bound_first _ hpdom (exp_pos _).le
        (fun j ↦ (hB p.1 ((le_max_left B δ).trans_lt hh) hpdom.1 j).le)
    · have hh' : R<p.2 := by push Not at hR; exact hR (le_of_not_gt hh)
      exact mass_le_bound_second _ hpdom (exp_pos _).le
        (fun j ↦ (hB p.2 ((le_max_left B δ).trans_lt hh') hpdom.2 j).le)
  have hsum : ∑ i : Fin n, log ((poissonMeasure r).real {s.obs i ω}) > -(n:ℝ)*H := by
    unfold empiricalMean at ht
    rw [smul_eq_mul,← div_eq_inv_mul,← Fin.sum_univ_eq_sum_range (f:=fun i : ℕ ↦ f (s.obs i ω))] at ht
    have hh := (div_lt_iff₀ (Nat.cast_pos.mpr hn0)).mp ht
    dsimp [f] at hh
    rw [Finset.sum_neg_distrib] at hh
    linarith
  have hprod : (exp (-H))^n < ∏ i : Fin n, (poissonMeasure r).real {s.obs i ω} := by
    apply (strictMonoOn_log.lt_iff_lt (pow_pos (exp_pos _) _) (Finset.prod_pos fun i _ ↦ hp _)).mp
    rw [log_pow,log_exp,log_prod (fun i _ ↦ (hp _).ne')]
    linarith
  unfold likelihood
  exact (Finset.prod_le_prod₀ (fun i _ ↦ mass_nonneg _ hpdom) (fun i _ ↦ hlate _)).trans_lt
    (by simpa using hprod)

private theorem axis_max {n : ℕ} (hn : 0<n) (x : Fin n→ℕ) :
    let d := UnivariateML.Discrete.avg x
    ∀ a≥0, likelihood (fun i ↦ (x i:ℤ)) (a,0)≤likelihood (fun i ↦ (x i:ℤ)) (d,0) := by
  intro d a ha
  have hd : 0≤d := div_nonneg (Finset.sum_nonneg fun i _ ↦ Nat.cast_nonneg _) (Nat.cast_nonneg _)
  have hm := (UnivariateML.Discrete.Poisson.unique_mle hd d hd).2 rfl
  unfold likelihood
  simp_rw [positive_axis_mass]
  rw [positive_poisson_product hn x a ha,positive_poisson_product hn x d hd]
  apply div_le_div_of_nonneg_right _ (by positivity)
  apply pow_le_pow_left₀ _ (hm ha)
  unfold UnivariateML.Discrete.Poisson.likelihood
  split
  · split <;> norm_num
  · exact (exp_pos _).le

/-- With both rates free, the global Skellam fit at a positive Poisson
truth is eventually exactly on the correct axis and mean-matching.
This is not just a fixed-positive-rate score comparison. -/
theorem allFree_positive_face_exact {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (r : ℝ≥0) (hr : 0<r) (s : IIDSample P (poissonMeasure r)) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop,
      let x : Fin n→ℕ := fun i ↦ s.obs i ω
      let d := UnivariateML.Discrete.avg x
      0<d ∧ (d,0)∈domain ∧
        (∀ p∈domain, IsMaxOn (likelihood (fun i ↦ (x i:ℤ))) domain p ↔ p=(d,0)) := by
  let e := exp (-(r:ℝ))
  let δ := min ((r:ℝ)/4) (e/8)
  have hδ : 0<δ := lt_min (div_pos (show 0<(r:ℝ) by exact_mod_cast hr) (by norm_num)) (by dsimp [e]; positivity)
  have hδr : δ≤(r:ℝ)/4 := min_le_left _ _
  have hδe : δ≤e/8 := min_le_right _ _
  have hrR : 0<(r:ℝ) := by exact_mod_cast hr
  obtain ⟨hint,hmean⟩ := endpoint_score_mean r hr
  have hscore := s.empiricalMean_tendsto_ae (f:=fun k : ℕ ↦ -1+(r:ℝ)/(k+1)) Measurable.of_discrete hint
  rw [hmean] at hscore
  have hmeanS := s.empiricalMean_tendsto_ae (f:=fun k : ℕ ↦ (k:ℝ)) Measurable.of_discrete
    (by simpa using Face.NBinom.integrable_power r 1)
  rw [(Face.NBinom.poisson_raw_moments r).1] at hmeanS
  have hlarge := opposite_rate_excluded r hr s δ hδ
  filter_upwards [hscore,hmeanS,hlarge] with ω hsc hmn hlg
  have h1 : -(exp (-(r:ℝ)))< -e/2 := by dsimp [e]; linarith [exp_pos (-(r:ℝ))]
  have h2 : (r:ℝ)∈Ioo ((r:ℝ)-δ) ((r:ℝ)+δ) := ⟨by linarith,by linarith⟩
  filter_upwards [hsc.eventually (Iio_mem_nhds h1),hmn.eventually (Ioo_mem_nhds h2.1 h2.2),
    hlg,eventually_gt_atTop (0:ℕ)] with n hnsc hnm hnlg hn0
  let x : Fin n→ℕ := fun i ↦ s.obs i ω
  let d := UnivariateML.Discrete.avg x
  have hd_eq : empiricalMean s (fun k : ℕ ↦ (k:ℝ)) n ω=d := by
    unfold empiricalMean d UnivariateML.Discrete.avg
    rw [smul_eq_mul,div_eq_inv_mul,Fin.sum_univ_eq_sum_range (f:=fun i : ℕ ↦ (s.obs i ω:ℝ))]
  rw [hd_eq] at hnm
  have hd : 0<d := by have hh := hnm.1; linarith
  have hdom : (d,(0:ℝ))∈domain := ⟨hd.le,le_rfl⟩
  have hnR : 0<(n:ℝ) := Nat.cast_pos.mpr hn0
  have he0 : ∑ i : Fin n, (-1+(r:ℝ)/((x i:ℝ)+1)) < (n:ℝ)*(-e/2) := by
    unfold empiricalMean at hnsc
    rw [smul_eq_mul,← div_eq_inv_mul,← Fin.sum_univ_eq_sum_range
      (f:=fun i : ℕ ↦ -1+(r:ℝ)/((s.obs i ω:ℝ)+1))] at hnsc
    have hh := (div_lt_iff₀ hnR).mp hnsc
    simpa [x,mul_comm] using hh
  have hsmall (t : ℝ) (ht : 0<t) (htδ : t<δ) :
      likelihood (fun i ↦ (x i:ℤ)) (d+t,t)<likelihood (fun i ↦ (x i:ℤ)) (d,0) := by
    have hdt : d+t<(r:ℝ)+2*δ := by have := hnm.2; linarith
    have hpoint (i : Fin n) : -1+(d+t)/((x i:ℝ)+1)≤
        (-1+(r:ℝ)/((x i:ℝ)+1))+2*δ := by
      have hden : 0<(x i:ℝ)+1 := by positivity
      have hh := div_le_div_of_nonneg_right hdt.le hden.le
      simp only [add_div] at hh ⊢
      have hh' := div_le_self (show 0≤2*δ by positivity) (show 1≤(x i:ℝ)+1 by linarith [Nat.cast_nonneg (α:=ℝ) (x i)])
      linarith
    have hsum := Finset.sum_le_sum (fun i (_ : i∈Finset.univ) ↦ hpoint i)
    simp only [Finset.sum_add_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul] at hsum he0
    have hneg : ∑ i : Fin n, (-1+(d+t)/((x i:ℝ)+1))<0 := by
      have h := mul_le_mul_of_nonneg_left hδe hnR.le
      have he : 0<e := exp_pos _
      simp only [Finset.sum_add_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul]
      nlinarith [mul_pos hnR he]
    exact (held_rate_exact_of_score x (add_pos hd ht) hneg t ht).trans_le
      (axis_max hn0 x (d+t) (by positivity))
  have winner (p : ℝ×ℝ) (hp : p∈domain)
      (hm : IsMaxOn (likelihood (fun i : Fin n ↦ (x i:ℤ))) domain p) : p=(d,0) := by
    have hdiff := UnivariateML.FinishSkellam.maximizing_rate_difference hn0 (fun i : Fin n ↦ (x i:ℤ)) p hp hm
    simp only [Int.cast_natCast] at hdiff
    change p.1-p.2=d at hdiff
    have hz : p.2=0 := by
      by_contra hne
      have ht : 0<p.2 := lt_of_le_of_ne hp.2 (fun h ↦ hne h.symm)
      by_cases hδp : δ≤p.2
      · exact (hnlg p hp hδp).not_ge (hm ⟨hrR.le,le_rfl⟩)
      · have he : p=(d+p.2,p.2) := Prod.ext (by linarith) rfl
        have h := hsmall p.2 ht (lt_of_not_ge hδp)
        rw [← he] at h
        exact h.not_ge (hm hdom)
    exact Prod.ext (by linarith) hz
  obtain ⟨p,hp,hm⟩ := joint_attained hn0 (fun i : Fin n ↦ (x i:ℤ))
  have hwin := winner p hp hm
  have hm' : IsMaxOn (likelihood (fun i : Fin n ↦ (x i:ℤ))) domain (d,0) := hwin ▸ hm
  exact ⟨hd,hdom,fun p hp ↦ ⟨winner p hp,fun h ↦ h.symm ▸ hm'⟩⟩

theorem allFree_negative_face_exact {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (r : ℝ≥0) (hr : 0<r) (s : IIDSample P (poissonMeasure r)) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop,
      let x : Fin n→ℕ := fun i ↦ s.obs i ω
      let d := UnivariateML.Discrete.avg x
      0<d ∧ (0,d)∈domain ∧
        (∀ p∈domain, IsMaxOn (likelihood (fun i ↦ -(x i:ℤ))) domain p ↔ p=(0,d)) := by
  filter_upwards [allFree_positive_face_exact r hr s] with ω hω
  filter_upwards [hω] with n hn
  dsimp at hn ⊢
  refine ⟨hn.1,⟨le_rfl,hn.1.le⟩,?_⟩
  intro p hp
  have hps : p.swap∈domain := ⟨hp.2,hp.1⟩
  have he : IsMaxOn (likelihood (fun i : Fin n ↦ -(s.obs i ω:ℤ))) domain p ↔
      IsMaxOn (likelihood (fun i : Fin n ↦ (s.obs i ω:ℤ))) domain p.swap := by
    constructor
    · intro h q hq
      have hh := h (show q.swap∈domain from ⟨hq.2,hq.1⟩)
      change likelihood (fun i : Fin n ↦ -(s.obs i ω:ℤ)) q.swap ≤ likelihood (fun i : Fin n ↦ -(s.obs i ω:ℤ)) p at hh
      change likelihood (fun i : Fin n ↦ (s.obs i ω:ℤ)) q ≤ likelihood (fun i : Fin n ↦ (s.obs i ω:ℤ)) p.swap
      rw [UnivariateML.HeldSweepSkellam.likelihood_reflection] at hh
      have hh' := UnivariateML.HeldSweepSkellam.likelihood_reflection
        (fun i : Fin n ↦ (s.obs i ω:ℤ)) p.swap
      rw [Prod.swap_swap] at hh'
      rw [hh'] at hh
      exact hh
    · intro h q hq
      have hh := h (show q.swap∈domain from ⟨hq.2,hq.1⟩)
      have h1 := UnivariateML.HeldSweepSkellam.likelihood_reflection
        (fun i : Fin n ↦ (s.obs i ω:ℤ)) q.swap
      have h2 := UnivariateML.HeldSweepSkellam.likelihood_reflection
        (fun i : Fin n ↦ (s.obs i ω:ℤ)) p.swap
      rw [Prod.swap_swap] at h1 h2
      change likelihood (fun i : Fin n ↦ (s.obs i ω:ℤ)) q.swap ≤ likelihood (fun i : Fin n ↦ (s.obs i ω:ℤ)) p.swap at hh
      change likelihood (fun i : Fin n ↦ -(s.obs i ω:ℤ)) q ≤ likelihood (fun i : Fin n ↦ -(s.obs i ω:ℤ)) p
      rw [← h1,← h2] at hh
      exact hh
  rw [he,(hn.2.2 p.swap hps)]
  exact ⟨fun h ↦ Prod.ext (congrArg Prod.snd h) (congrArg Prod.fst h),
    fun h ↦ by rw [h]; rfl⟩

end Asymptotics.SkellamLeakage
end
