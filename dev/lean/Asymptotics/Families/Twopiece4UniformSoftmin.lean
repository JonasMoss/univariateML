module
public import Asymptotics.Families.Twopiece3PoissonProfileUnique
public import Asymptotics.Families.RateupArgmaxUnique
import Mathlib.MeasureTheory.Group.Prod
import Mathlib.Probability.Distributions.Exponential
public import PaperLib.Probability.FunctionalLimit.PoissonLimit
import TauCeti.Probability.Distributions.Exponential.Basic
import Mathlib.Analysis.Normed.Group.FunctionSeries
import Mathlib.Analysis.SpecialFunctions.Log.NegMulLog

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.Twopiece4UniformSoftmin

/-- First mark removed before summation. The normalized sum has a unit
contribution at every temperature, including zero. -/
noncomputable def tail (u : ℕ→ℝ) (t τ : ℝ) :=
  ∑' i, if τ=0 then 0 else exp ((t-u i)/τ)

theorem tail_continuousOn (u : ℕ→ℝ) {t R : ℝ} (_hR : 0<R)
    (hu : ∀ i,t<u i) (hs : Summable (fun i ↦ exp ((t-u i)/R))) :
    ContinuousOn (tail u t) (Icc 0 R) := by
  unfold tail
  refine continuousOn_tsum ?_ hs ?_
  · intro i τ hτ
    by_cases h : τ=0
    · subst τ
      have hlim : Tendsto (fun s : ℝ ↦ exp ((t-u i)/s)) (𝓝[>] 0) (𝓝 0) := by
        have h : Tendsto (fun x : ℝ ↦ x⁻¹) (𝓝[>] 0) atTop := tendsto_inv_nhdsGT_zero
        have h' := (tendsto_const_mul_atBot_of_neg (f:=fun x : ℝ ↦ x⁻¹) (l:=𝓝[>] (0:ℝ)) (sub_neg.mpr (hu i))).2 h
        apply tendsto_exp_atBot.comp
        exact h'.congr (fun x ↦ (div_eq_mul_inv _ _).symm)
      rw [← continuousWithinAt_sdiff_self]
      change Tendsto _ _ (𝓝 (if (0:ℝ)=0 then 0 else exp ((t-u i)/0)))
      simp only [ite_true]
      apply (hlim.mono_left (nhdsWithin_mono _ ?_)).congr'
      · filter_upwards [self_mem_nhdsWithin (s:=Icc (0:ℝ) R \ {0})] with s hs
        have hne : s≠0 := hs.2
        simp [hne]
      · intro s hs
        exact lt_of_le_of_ne hs.1.1 (Ne.symm hs.2)
    · have hnear : ∀ᶠ s : ℝ in 𝓝[ Icc 0 R] τ,s≠0 :=
        nhdsWithin_le_nhds (isOpen_ne.mem_nhds h)
      apply ContinuousWithinAt.congr_of_eventuallyEq
        (show ContinuousWithinAt (fun s : ℝ ↦ exp ((t-u i)/s)) (Icc 0 R) τ from
          continuous_exp.continuousAt.comp_continuousWithinAt ((continuousAt_const.div continuousAt_id h).continuousWithinAt))
      · filter_upwards [hnear] with s hs
        simp [hs]
      · simp [h]
  · intro i τ hτ
    by_cases hz : τ=0
    · simp [hz,(exp_pos _).le]
    · rw [ite_eq_right hz,Real.norm_eq_abs,abs_of_pos (exp_pos _)]
      apply exp_le_exp.mpr
      have hh := div_le_div_of_nonneg_left (sub_nonneg.mpr (hu i).le) (lt_of_le_of_ne hτ.1 (Ne.symm hz)) hτ.2
      rw [show t-u i= -(u i-t) by ring,neg_div,neg_div]
      exact neg_le_neg hh


theorem tail_nonneg (u : ℕ→ℝ) (t τ : ℝ) : 0≤tail u t τ := by
  apply tsum_nonneg
  intro i
  split <;> positivity

/-- The profiled one-edge objective measured in units of inverse edge
intensity. The zero-temperature value is exactly the nearest mark. -/
noncomputable def edgeProfile (u : ℕ→ℝ) (t τ : ℝ) :=
  t+(eulerMascheroniConstant-1)*τ+τ*log τ-τ*log (1+tail u t τ)

theorem edgeProfile_continuousOn (u : ℕ→ℝ) {t R : ℝ} (hR : 0<R)
    (hu : ∀ i,t<u i) (hs : Summable (fun i ↦ exp ((t-u i)/R))) :
    ContinuousOn (edgeProfile u t) (Icc 0 R) := by
  unfold edgeProfile
  exact ((continuousOn_const.add (continuousOn_const.mul continuousOn_id)).add
    continuous_mul_log.continuousOn).sub
    (continuousOn_id.mul ((continuousOn_const.add (tail_continuousOn u hR hu hs)).log
      (fun τ _ ↦ (show 0<1+tail u t τ by linarith [tail_nonneg u t τ]).ne')))

theorem edgeProfile_zero (u : ℕ→ℝ) (t : ℝ) : edgeProfile u t 0=t := by
  simp [edgeProfile]

/-- The unit mark makes the logarithm uniformly stable, including at
zero. This bound enables absolute tail truncation without lower-tail
estimates for the unnormalized shot noise. -/
theorem normalized_log_lip {a b : ℝ} (ha : 0≤a) (hb : 0≤b) :
    |log (1+a)-log (1+b)|≤|a-b| := by
  have hab : 0<1+a := by linarith
  have hbb : 0<1+b := by linarith
  have h₁ := log_le_sub_one_of_pos (div_pos hab hbb)
  have h₂ := log_le_sub_one_of_pos (div_pos hbb hab)
  rw [log_div hab.ne' hbb.ne'] at h₁
  rw [log_div hbb.ne' hab.ne'] at h₂
  apply abs_le.mpr
  constructor
  · by_cases h : b≤a
    · rw [abs_of_nonneg (sub_nonneg.mpr h)]
      have hh := log_le_log hbb (show 1+b≤1+a by linarith)
      linarith
    · have hd : 0≤b-a := by linarith
      have hdiv : (1+b)/(1+a)-1≤b-a := by
        rw [div_sub_one hab.ne']
        apply (div_le_iff₀ hab).2
        nlinarith [mul_nonneg hd ha]
      rw [abs_of_nonpos (by linarith : a-b≤0)]
      linarith
  · by_cases h : a≤b
    · have hh := log_le_log hab (show 1+a≤1+b by linarith)
      linarith [abs_nonneg (a-b)]
    · have hd : 0≤a-b := by linarith
      have hdiv : (1+a)/(1+b)-1≤a-b := by
        rw [div_sub_one hbb.ne']
        apply (div_le_iff₀ hbb).2
        nlinarith [mul_nonneg hd hb]
      rw [abs_of_nonneg hd]
      linarith


/-- Exact identification with the perturbation profile used by the
countable-ties theorem. The unnormalized shot-noise sum is never
evaluated at zero. -/
theorem edgeProfile_eq (u : ℕ→ℝ) (t τ : ℝ) (hτ : 0≤τ)
    (hs : τ≠0 → Summable (fun i ↦ exp (-u i/τ))) :
    edgeProfile u t τ = Twopiece3PoissonProfileUnique.profile u 1
      (fun r ↦ (eulerMascheroniConstant-1)*r+r*log r) t τ := by
  by_cases hz : τ=0
  · simp [hz,edgeProfile,Twopiece3PoissonProfileUnique.profile]
  · have ht : 0<τ := lt_of_le_of_ne hτ (Ne.symm hz)
    have hp : 0<exp (-t/τ)+Twopiece3PoissonProfileUnique.tailSum u τ :=
      add_pos (exp_pos _) (Twopiece3PoissonProfileUnique.tailSum_positive u (hs hz))
    have he : exp (t/τ)*exp (-t/τ)=1 := by
      rw [← exp_add,show t/τ+ -t/τ=0 by ring,exp_zero]
    have hrel : tail u t τ=exp (t/τ)*Twopiece3PoissonProfileUnique.tailSum u τ := by
      simp only [tail,ite_eq_right hz]
      exact Twopiece3PoissonProfileUnique.relative_sum_eq u t τ
    have hlog : log (1+tail u t τ)=t/τ+log (exp (-t/τ)+Twopiece3PoissonProfileUnique.tailSum u τ) := by
      rw [hrel,← he,← mul_add,log_mul (exp_pos _).ne' hp.ne',log_exp]
    rw [edgeProfile,hlog,Twopiece3PoissonProfileUnique.profile,ite_eq_right hz]
    field_simp [hz]
    ring

/-- The exact one-edge endpoint optimizer after taking the Poisson
profile. Its shape coordinate is effective width fraction times n/ν. -/
theorem optimal_side_value (u : ℕ→ℝ) (t : ℝ) {τ : ℝ} (hτ : 0<τ)
    (hs : Summable (fun i ↦ exp (-u i/τ))) :
    let A := exp (-t/τ)+Twopiece3PoissonProfileUnique.tailSum u τ
    eulerMascheroniConstant*τ+
      Twopiece2UniformProfile.side 1 1 τ A
        (Twopiece2UniformProfile.optimum 1 1 τ A)=edgeProfile u t τ := by
  dsimp only
  let A := exp (-t/τ)+Twopiece3PoissonProfileUnique.tailSum u τ
  have hA : 0<A := add_pos (exp_pos _) (Twopiece3PoissonProfileUnique.tailSum_positive u hs)
  have he := Twopiece2UniformProfile.optimum_exp one_pos one_pos hτ hA
  change A*exp (-Twopiece2UniformProfile.optimum 1 1 τ A/(1*τ))=1*1*τ at he
  rw [edgeProfile_eq u t τ hτ.le (fun _ ↦ hs)]
  unfold Twopiece2UniformProfile.side
  rw [he]
  unfold Twopiece2UniformProfile.optimum Twopiece3PoissonProfileUnique.profile
  rw [ite_eq_right hτ.ne',one_mul,one_mul,one_mul,log_div hA.ne' hτ.ne']
  dsimp [A]
  ring

/-- Joint free-skew shape profiling separates into two scalar problems.
No strict maximum in the raw ratio is asserted at (0,0). -/
noncomputable def splitProfile (u v : ℕ→ℝ) (l r : ℝ) (p : ℝ×ℝ) :=
  edgeProfile u l p.1+edgeProfile v r p.2

theorem split_unique (u v : ℕ→ℝ) (l r : ℝ) (K L : Set ℝ)
    {p q : ℝ} (hp : IsMaxOn (edgeProfile u l) K p) (hq : IsMaxOn (edgeProfile v r) L q)
    (_hpK : p∈K) (_hqL : q∈L)
    (hpu : ∀ x∈K, IsMaxOn (edgeProfile u l) K x → x=p)
    (hqu : ∀ y∈L, IsMaxOn (edgeProfile v r) L y → y=q) :
    IsMaxOn (splitProfile u v l r) (K×ˢL) (p,q) ∧
      ∀ z∈K×ˢL, IsMaxOn (splitProfile u v l r) (K×ˢL) z → z=(p,q) := by
  constructor
  · intro z hz
    exact add_le_add (hp hz.1) (hq hz.2)
  · intro z hz hm
    have hl : IsMaxOn (edgeProfile u l) K z.1 := by
      intro x hx
      have h := hm (show (x,z.2)∈K×ˢL from ⟨hx,hz.2⟩)
      exact le_of_add_le_add_right h
    have hr : IsMaxOn (edgeProfile v r) L z.2 := by
      intro y hy
      have h := hm (show (z.1,y)∈K×ˢL from ⟨hz.1,hy⟩)
      exact le_of_add_le_add_left h
    exact Prod.ext (hpu _ hz.1 hl) (hqu _ hz.2 hr)


section Ties
variable {R : ℝ}
local notation "K" => Icc (0:ℝ) R

/-- A measurable continuous-map-valued profile on the triangle t<d,
where d is the second mark and v are subsequent offsets. -/
noncomputable def trianglePath (v : ℕ→ℝ) (hv : ∀ i,0≤v i)
    (hR : 0<R) (hs : Summable (fun i ↦ exp (-v i/R))) (z : ℝ×ℝ) : C(K,ℝ) := by
  classical
  by_cases hz : z.2<z.1
  · refine ⟨fun τ ↦ edgeProfile (fun i ↦ z.1+v i) z.2 τ,?_⟩
    have hC := edgeProfile_continuousOn (fun i ↦ z.1+v i) (t:=z.2) hR (fun i ↦ by linarith [hv i])
    apply ContinuousOn.domRestrict (f:=edgeProfile (fun i ↦ z.1+v i) z.2)
    apply hC
    convert hs.mul_left (exp ((z.2-z.1)/R)) using 1
    ext i
    rw [← exp_add]
    congr 1
    ring
  · exact 0

theorem trianglePath_eval (v : ℕ→ℝ) (hv : ∀ i,0≤v i)
    (hR : 0<R) (hs : Summable (fun i ↦ exp (-v i/R))) {z : ℝ×ℝ}
    (hz : z.2<z.1) (τ : K) :
    trianglePath v hv hR hs z τ=edgeProfile (fun i ↦ z.1+v i) z.2 τ := by
  simp [trianglePath,hz]
  rfl

theorem trianglePath_measurable (v : ℕ→ℝ) (hv : ∀ i,0≤v i)
    (hR : 0<R) (hs : Summable (fun i ↦ exp (-v i/R))) :
    Measurable (trianglePath v hv hR hs) := by
  apply ContinuousMap.measurable_iff_eval.2
  intro τ
  have hf : Measurable (fun z : ℝ×ℝ ↦ tail (fun i ↦ z.1+v i) z.2 τ) := by
    unfold tail
    apply Measurable.tsum
    intro i
    by_cases ht : (τ:ℝ)=0
    · simp [ht]
    · simp only [ite_eq_right ht]
      fun_prop
  have hE : Measurable (fun z : ℝ×ℝ ↦ edgeProfile (fun i ↦ z.1+v i) z.2 τ) := by
    unfold edgeProfile
    exact ((measurable_snd.add measurable_const).add measurable_const).sub
      (measurable_const.mul ((measurable_const.add hf).log))
  have hI := hE.indicator (measurableSet_lt measurable_snd measurable_fst)
  convert hI using 1
  ext z
  by_cases hz : z.2<z.1 <;> simp [trianglePath,hz,indicator]
  rfl

/-- Conditional atomlessness of the first mark, with the second mark
fixed, gives almost sure uniqueness simultaneously on a whole compact
shape window. The shear converts two independent exponential gaps
to the first two arrival times. Subsequent offsets may be fixed
arbitrarily subject to summability. -/
theorem first_two_arrival_unique (v : ℕ→ℝ) (hv : ∀ i,0≤v i)
    (hR : 0<R) (hs : Summable (fun i ↦ exp (-v i/R))) :
    ∀ᵐ z ∂(expMeasure 1).prod (expMeasure 1),
      0<z.2 → ∀ a b : K,
        IsMaxOn (trianglePath v hv hR hs (z.1+z.2,z.1)) univ a →
        IsMaxOn (trianglePath v hv hR hs (z.1+z.2,z.1)) univ b → a=b := by
  let F := trianglePath v hv hR hs
  let bad : Set C(K,ℝ) := {f | ∃ a b : K,a≠b ∧ IsMaxOn f univ a ∧ IsMaxOn f univ b}
  let A : Set (ℝ×ℝ) := {z | z.2<z.1 → F z∉bad}
  have hm : MeasurableSet A := by
    rw [show A = {z : ℝ×ℝ | z.2<z.1}ᶜ ∪ F ⁻¹' badᶜ by ext z; simp [A,imp_iff_not_or]]
    exact (measurableSet_lt measurable_snd measurable_fst).compl.union
      (RateupArgmaxUnique.measurable_nonunique_max.compl.preimage (trianglePath_measurable v hv hR hs))
  have hA : ∀ᵐ z ∂(volume:Measure ℝ).prod volume,z∈A := by
    apply (Measure.ae_prod_iff_ae_ae hm).2
    apply ae_of_all
    intro d
    let u (i : ℕ) := d+v i
    have hS : ∀ τ∈K, τ≠0 → Summable (fun i ↦ exp (-u i/τ)) := by
      intro τ ht hne
      have hp : 0<τ := lt_of_le_of_ne ht.1 (Ne.symm hne)
      have hdom : ∀ i,exp (-v i/τ)≤exp (-v i/R) := by
        intro i
        apply exp_le_exp.mpr
        rw [neg_div,neg_div]
        exact neg_le_neg (div_le_div_of_nonneg_left (hv i) hp ht.2)
      have hsum := Summable.of_nonneg_of_le (fun i ↦ (exp_pos _).le) hdom hs
      convert hsum.mul_left (exp (-d/τ)) using 1
      ext i
      rw [← exp_add]
      congr 1
      dsimp [u]
      ring
    have hc := Twopiece3PoissonProfileUnique.first_mark_countable_ties u one_pos
      (fun i ↦ le_add_of_nonneg_right (hv i))
      (fun r ↦ (eulerMascheroniConstant-1)*r+r*log r) K
      (fun _ h ↦ h.1) hS
    apply ae_iff.mpr
    apply measure_mono_null _ (hc.measure_zero volume)
    intro t ht
    have ht' : t<d ∧ F (d,t)∈bad := by simpa [A] using ht
    obtain ⟨a,b,hab,ha,hb⟩ := ht'.2
    have ha' : IsMaxOn (edgeProfile u t) K a := by
      intro x hx
      simpa [F,u,trianglePath_eval v hv hR hs (z:=(d,t)) ht'.1] using ha (mem_univ (⟨x,hx⟩:K))
    have hb' : IsMaxOn (edgeProfile u t) K b := by
      intro x hx
      simpa [F,u,trianglePath_eval v hv hR hs (z:=(d,t)) ht'.1] using hb (mem_univ (⟨x,hx⟩:K))
    have hconvert (a : K) (h : IsMaxOn (edgeProfile u t) K a) :
        IsMaxOn (Twopiece3PoissonProfileUnique.profile u 1
          (fun r ↦ (eulerMascheroniConstant-1)*r+r*log r) t) K a := by
      intro x hx
      change Twopiece3PoissonProfileUnique.profile u 1 (fun r ↦ (eulerMascheroniConstant-1)*r+r*log r) t x ≤ Twopiece3PoissonProfileUnique.profile u 1 (fun r ↦ (eulerMascheroniConstant-1)*r+r*log r) t a
      rw [← edgeProfile_eq u t x hx.1 (hS x hx),← edgeProfile_eq u t a a.property.1 (hS a a.property)]
      exact h hx
    have hn : (a:ℝ)≠b := fun h ↦ hab (Subtype.ext h)
    rcases lt_or_gt_of_ne hn with h|h
    · exact ⟨ht'.1,a,a.property,b,b.property,h,hconvert a ha',hconvert b hb'⟩
    · exact ⟨ht'.1,b,b.property,a,a.property,h,hconvert b hb',hconvert a ha'⟩
  have hshear : MeasurePreserving (fun z : ℝ×ℝ ↦ (z.1+z.2,z.1))
      ((volume:Measure ℝ).prod volume) (volume.prod volume) := by
    exact (Measure.measurePreserving_swap (μ:=(volume:Measure ℝ)) (ν:=volume)).comp
      (measurePreserving_prod_add (volume:Measure ℝ) volume)
  have hExp : expMeasure 1 ≪ (volume:Measure ℝ) := by
    unfold expMeasure gammaMeasure
    exact withDensity_absolutelyContinuous _ _
  have hgood := (hExp.prod hExp).ae_le (hshear.quasiMeasurePreserving.ae hA)
  filter_upwards [hgood] with z hz hp a b ha hb
  by_contra hne
  exact (show F (z.1+z.2,z.1)∉bad from hz (by linarith)) ⟨a,b,hne,ha,hb⟩


theorem first_two_arrival_tilt_unique (v : ℕ→ℝ) (hv : ∀ i,0≤v i)
    (hR : 0<R) (hs : Summable (fun i ↦ exp (-v i/R)))
    (H : C(K,ℝ)) :
    ∀ᵐ z ∂(expMeasure 1).prod (expMeasure 1),
      0<z.2 → ∀ a b : K,
        IsMaxOn (trianglePath v hv hR hs (z.1+z.2,z.1)+H) univ a →
        IsMaxOn (trianglePath v hv hR hs (z.1+z.2,z.1)+H) univ b → a=b := by
  let F := fun z ↦ trianglePath v hv hR hs z+H
  let bad : Set C(K,ℝ) := {f | ∃ a b : K,a≠b ∧ IsMaxOn f univ a ∧ IsMaxOn f univ b}
  let A : Set (ℝ×ℝ) := {z | z.2<z.1 → F z∉bad}
  have hm : MeasurableSet A := by
    rw [show A = {z : ℝ×ℝ | z.2<z.1}ᶜ ∪ F ⁻¹' badᶜ by ext z; simp [A,imp_iff_not_or]]
    exact (measurableSet_lt measurable_snd measurable_fst).compl.union
      (RateupArgmaxUnique.measurable_nonunique_max.compl.preimage ((trianglePath_measurable v hv hR hs).add measurable_const))
  have hA : ∀ᵐ z ∂(volume:Measure ℝ).prod volume,z∈A := by
    apply (Measure.ae_prod_iff_ae_ae hm).2
    apply ae_of_all
    intro d
    let u (i : ℕ) := d+v i
    have hS : ∀ τ∈K, τ≠0 → Summable (fun i ↦ exp (-u i/τ)) := by
      intro τ ht hne
      have hp : 0<τ := lt_of_le_of_ne ht.1 (Ne.symm hne)
      have hdom : ∀ i,exp (-v i/τ)≤exp (-v i/R) := by
        intro i
        apply exp_le_exp.mpr
        rw [neg_div,neg_div]
        exact neg_le_neg (div_le_div_of_nonneg_left (hv i) hp ht.2)
      have hsum := Summable.of_nonneg_of_le (fun i ↦ (exp_pos _).le) hdom hs
      convert hsum.mul_left (exp (-d/τ)) using 1
      ext i
      rw [← exp_add]
      congr 1
      dsimp [u]
      ring
    let C (r : ℝ) := (eulerMascheroniConstant-1)*r+r*log r+if hr : r∈K then H ⟨r,hr⟩ else 0
    have hc := Twopiece3PoissonProfileUnique.first_mark_countable_ties u one_pos
      (fun i ↦ le_add_of_nonneg_right (hv i))
      C K
      (fun _ h ↦ h.1) hS
    apply ae_iff.mpr
    apply measure_mono_null _ (hc.measure_zero volume)
    intro t ht
    have ht' : t<d ∧ F (d,t)∈bad := by simpa [A] using ht
    obtain ⟨a,b,hab,ha,hb⟩ := ht'.2
    have hconvert (a : K) (h : IsMaxOn (F (d,t)) univ a) :
        IsMaxOn (Twopiece3PoissonProfileUnique.profile u 1 C t) K a := by
      intro x hx
      have he (y : K) : Twopiece3PoissonProfileUnique.profile u 1 C t y = F (d,t) y := by
        rw [show F (d,t) y=edgeProfile u t y+H y by
          change trianglePath v hv hR hs (d,t) y+H y=_
          rw [trianglePath_eval v hv hR hs (z:=(d,t)) ht'.1 y]]
        rw [edgeProfile_eq u t y y.property.1 (hS y y.property)]
        unfold Twopiece3PoissonProfileUnique.profile C
        rw [dite_eq_left y.property]
        ring
      change Twopiece3PoissonProfileUnique.profile u 1 C t x ≤ Twopiece3PoissonProfileUnique.profile u 1 C t a
      exact (he ⟨x,hx⟩).trans_le (h (mem_univ (⟨x,hx⟩:K))) |>.trans_eq (he a).symm
    have hn : (a:ℝ)≠b := fun h ↦ hab (Subtype.ext h)
    rcases lt_or_gt_of_ne hn with h|h
    · exact ⟨ht'.1,a,a.property,b,b.property,h,hconvert a ha,hconvert b hb⟩
    · exact ⟨ht'.1,b,b.property,a,a.property,h,hconvert b hb,hconvert a ha⟩
  have hshear : MeasurePreserving (fun z : ℝ×ℝ ↦ (z.1+z.2,z.1))
      ((volume:Measure ℝ).prod volume) (volume.prod volume) := by
    exact (Measure.measurePreserving_swap (μ:=(volume:Measure ℝ)) (ν:=volume)).comp
      (measurePreserving_prod_add (volume:Measure ℝ) volume)
  have hExp : expMeasure 1 ≪ (volume:Measure ℝ) := by
    unfold expMeasure gammaMeasure
    exact withDensity_absolutelyContinuous _ _
  have hgood := (hExp.prod hExp).ae_le (hshear.quasiMeasurePreserving.ae hA)
  filter_upwards [hgood] with z hz hp a b ha hb
  by_contra hne
  exact (show F (z.1+z.2,z.1)∉bad from hz (by linarith)) ⟨a,b,hne,ha,hb⟩


/-- Subsequent Poisson arrival offsets, beginning at zero. -/
noncomputable def offset (w : ℕ→ℝ) (i : ℕ) : ℝ :=
  ∑ j∈Finset.range i,(stdPoissonInterarrival j w:ℝ)

theorem offset_measurable (i : ℕ) : Measurable (fun w ↦ offset w i) := by
  unfold offset
  exact Finset.measurable_fun_sum _ (fun j _ ↦ measurable_coe_nnreal_real.comp (measurable_stdPoissonInterarrival j))

theorem offset_nonneg (w : ℕ→ℝ) (i : ℕ) : 0≤offset w i :=
  Finset.sum_nonneg fun _ _ ↦ NNReal.coe_nonneg _

def goodTail : Set (ℕ→ℝ) := {w | ∃ N : ℕ, ∀ i≥N,(i:ℝ)/2≤offset w i}

theorem goodTail_measurable : MeasurableSet goodTail := by
  rw [show goodTail=⋃ N : ℕ, ⋂ j : ℕ, {w | (N ≤ j) → (j : ℝ) / 2 ≤ offset w j} by
    ext w; simp [goodTail]]
  apply MeasurableSet.iUnion
  intro N
  apply MeasurableSet.iInter
  intro i
  by_cases h : N ≤ i
  · simpa [h] using measurableSet_le measurable_const (offset_measurable i)
  · simp [h]

theorem offset_average_ae :
    ∀ᵐ w ∂stdExpSpace,Tendsto (fun i : ℕ ↦ offset w i/(i:ℝ)) atTop (𝓝 1) := by
  let X (j : ℕ) (w : ℕ→ℝ) := (stdPoissonInterarrival j w:ℝ)
  have hL := strong_law_ae_real X
    ((hasLaw_stdPoissonInterarrival 0).integrable
      (by change Integrable (fun x : ℝ ↦ x) (expMeasure 1); simpa using TauCeti.Probability.integrable_pow_expMeasure (r:=1) one_pos 1))
    (fun i j hij ↦ (iIndepFun_stdPoissonInterarrival.indepFun hij).comp
      measurable_coe_nnreal_real measurable_coe_nnreal_real)
    (fun j ↦ (hasLaw_stdPoissonInterarrival j).identDistrib (hasLaw_stdPoissonInterarrival 0))
  have hm : (∫ w,X 0 w ∂stdExpSpace)=1 := by
    rw [(hasLaw_stdPoissonInterarrival 0).integral_eq,TauCeti.Probability.integral_id_expMeasure one_pos,inv_one]
  rw [hm] at hL
  exact hL

theorem goodTail_ae : ∀ᵐ w ∂stdExpSpace,w∈goodTail := by
  filter_upwards [offset_average_ae] with w hw
  obtain ⟨N,hN⟩ := eventually_atTop.1 (hw.eventually (Ioi_mem_nhds (by norm_num : (1/2:ℝ)<1)))
  refine ⟨max N 1,fun i hi ↦ ?_⟩
  have h := hN i ((le_max_left _ _).trans hi)
  have hi0 : 0<(i:ℝ) := Nat.cast_pos.mpr (zero_lt_one.trans_le ((le_max_right _ _).trans hi))
  have hh : 1/2<offset w i/i := h
  linarith [(lt_div_iff₀ hi0).mp hh]

theorem offset_summable {w : ℕ→ℝ} (hw : w∈goodTail) {R : ℝ} (hR : 0<R) :
    Summable (fun i ↦ exp (-offset w i/R)) := by
  obtain ⟨N,hN⟩ := hw
  have hgeom : Summable (fun i : ℕ ↦ exp (-(i:ℝ)/(2*R))) := by
    convert (summable_geometric_of_lt_one (exp_pos (-1/(2*R))).le
      (exp_lt_one_iff.mpr (div_neg_of_neg_of_pos (by norm_num : (-1:ℝ)<0) (by positivity)))) using 1
    ext i
    rw [← exp_nat_mul]
    congr 1
    ring
  rw [← summable_nat_add_iff N] at hgeom ⊢
  apply Summable.of_nonneg_of_le (fun i ↦ (exp_pos _).le) _ hgeom
  intro i
  apply exp_le_exp.mpr
  have h := hN (i+N) (Nat.le_add_left N i)
  rw [neg_div,neg_div]
  apply neg_le_neg
  calc
    _ = ((i+N:ℕ):ℝ)/2/R := by ring
    _ ≤ _ := div_le_div_of_nonneg_right h hR.le

/-- The canonical rate-one Poisson path, represented by a product of
the two initial exponential gaps and subsequent independent gaps. -/
noncomputable def poissonPath (R : ℝ) (hR : 0<R) (z : (ℕ→ℝ)×(ℝ×ℝ)) : C(↑(Icc (0:ℝ) R),ℝ) := by
  classical
  by_cases hw : z.1∈goodTail
  · exact trianglePath (offset z.1) (offset_nonneg _) hR (offset_summable hw hR)
      (z.2.1+z.2.2,z.2.1)
  · exact 0

theorem poissonPath_measurable (R : ℝ) (hR : 0<R) :
    Measurable (poissonPath R hR) := by
  apply ContinuousMap.measurable_iff_eval.2
  intro τ
  let G : Set ((ℕ→ℝ)×(ℝ×ℝ)) := {z | z.1∈goodTail ∧ 0<z.2.2}
  have hG : MeasurableSet G := (goodTail_measurable.preimage measurable_fst).inter
    (measurableSet_lt measurable_const measurable_snd.snd)
  let u (z : (ℕ→ℝ)×(ℝ×ℝ)) (i : ℕ) := z.2.1+z.2.2+offset z.1 i
  have hU (i : ℕ) : Measurable (fun z ↦ u z i) :=
    (measurable_snd.fst.add measurable_snd.snd).add ((offset_measurable i).comp measurable_fst)
  have htail : Measurable (fun z : (ℕ→ℝ)×(ℝ×ℝ) ↦ tail (u z) z.2.1 τ) := by
    unfold tail
    apply Measurable.tsum
    intro i
    by_cases ht : (τ:ℝ)=0
    · simp [ht]
    · simp only [ite_eq_right ht]
      exact ((measurable_snd.fst.sub (hU i)).div_const _).exp
  have hE : Measurable (fun z : (ℕ→ℝ)×(ℝ×ℝ) ↦ edgeProfile (u z) z.2.1 τ) := by
    unfold edgeProfile
    exact ((measurable_snd.fst.add measurable_const).add measurable_const).sub
      (measurable_const.mul ((measurable_const.add htail).log))
  convert hE.indicator hG using 1
  ext z
  classical
  by_cases hw : z.1∈goodTail
  · by_cases hz : 0<z.2.2
    · have ht : z.2.1<z.2.1+z.2.2 := by linarith
      simp only [poissonPath,hw,dite_eq_left,trianglePath_eval _ _ hR _ (z:=(z.2.1+z.2.2,z.2.1)) ht,
        indicator_of_mem (show z∈G from ⟨hw,hz⟩),u]
    · have ht : ¬z.2.1<z.2.1+z.2.2 := by linarith
      simp [poissonPath,hw,trianglePath,ht,indicator_of_notMem (show z∉G from fun h ↦ hz h.2)]
  · simp [poissonPath,hw,indicator_of_notMem (show z∉G from fun h ↦ hw h.1)]

/-- Actual a.s. uniqueness on the canonical product Poisson experiment,
not merely conditional countability for deterministic marks. -/
theorem poissonPath_unique (R : ℝ) (hR : 0<R) :
    ∀ᵐ z ∂stdExpSpace.prod ((expMeasure 1).prod (expMeasure 1)),
      ∀ a b : ↑(Icc (0:ℝ) R),IsMaxOn (poissonPath R hR z) univ a →
        IsMaxOn (poissonPath R hR z) univ b → a=b := by
  let _ := isProbabilityMeasure_expMeasure (r:=1) one_pos
  let bad : Set C(↑(Icc (0:ℝ) R),ℝ) := {f | ∃ a b : ↑(Icc (0:ℝ) R),a≠b ∧ IsMaxOn f univ a ∧ IsMaxOn f univ b}
  have hM : MeasurableSet {z | poissonPath R hR z∉bad} :=
    RateupArgmaxUnique.measurable_nonunique_max.compl.preimage (poissonPath_measurable R hR)
  have h : ∀ᵐ z ∂stdExpSpace.prod ((expMeasure 1).prod (expMeasure 1)),poissonPath R hR z∉bad := by
    apply (Measure.ae_prod_iff_ae_ae hM).2
    filter_upwards [goodTail_ae] with w hw
    have hp : ∀ᵐ z ∂(expMeasure 1).prod (expMeasure 1),0<z.2 := by
      apply (Measure.ae_prod_iff_ae_ae (measurableSet_lt measurable_const measurable_snd)).2
      apply ae_of_all
      intro a
      exact TauCeti.Probability.ae_pos_of_hasLaw_expMeasure (HasLaw.id (μ:=expMeasure 1))
    filter_upwards [hp,first_two_arrival_unique (offset w) (offset_nonneg w) hR (offset_summable hw hR)] with z hz hu
    rintro ⟨a,b,hab,ha,hb⟩
    exact hab (hu hz a b (by simpa [poissonPath,hw] using ha) (by simpa [poissonPath,hw] using hb))
  filter_upwards [h] with z hz a b ha hb
  by_contra hn
  exact hz ⟨a,b,hn,ha,hb⟩

end Ties

#print axioms poissonPath_unique
#print axioms first_two_arrival_tilt_unique
#print axioms first_two_arrival_unique
#print axioms edgeProfile_eq
#print axioms optimal_side_value
#print axioms split_unique
#print axioms edgeProfile_continuousOn
#print axioms normalized_log_lip
end Asymptotics.Twopiece4UniformSoftmin
