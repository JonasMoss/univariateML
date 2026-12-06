module

public import Asymptotics.Families.Disc2BurrJointRace
public import Asymptotics.Families.BurrParetoTail
import Mathlib.Analysis.Calculus.SmoothSeries
import Mathlib.Analysis.Calculus.Monotone
import Mathlib.Tactic

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.Disc2BurrUnique

local notation "sp" => UnivariateML.BurrHeld.softplus

noncomputable def sig (z : ℝ) := exp z/(1+exp z)

theorem sig_pos (z : ℝ) : 0<sig z := by unfold sig; positivity

theorem sig_lt_one (z : ℝ) : sig z<1 := by
  unfold sig
  exact (div_lt_one (by positivity)).mpr (by linarith)

theorem sig_le_exp (z : ℝ) : sig z≤exp z := by
  unfold sig
  apply (div_le_iff₀ (by positivity)).mpr
  nlinarith [sq_nonneg (exp z)]

theorem sp_deriv (z : ℝ) : HasDerivAt (fun z ↦ sp z) (sig z) z := by
  unfold UnivariateML.BurrHeld.softplus sig
  simpa using (((hasDerivAt_id z).exp.const_add 1).log (by positivity))

noncomputable def tailLoss (g : ℕ→ℝ) (d v : ℝ) := ∑' i,sp ((d-g i)/v)

noncomputable def tailScore (g : ℕ→ℝ) (d v : ℝ) := ∑' i,sig ((d-g i)/v)/v

theorem loss_summable {g : ℕ→ℝ} {d v : ℝ} (hv : 0<v)
    (hs : Summable (fun i ↦ exp (-g i/v))) :
    Summable (fun i ↦ sp ((d-g i)/v)) := by
  apply Summable.of_nonneg_of_le (fun _ ↦ BurrParetoEdge.softplus_nonneg _) _ (hs.mul_left (exp (d/v)))
  intro i
  rw [← exp_add]
  exact (BurrParetoEdge.softplus_le_exp _).trans (by rw [sub_div,neg_div]; ring_nf; rfl)

theorem score_summable {g : ℕ→ℝ} {d v : ℝ} (hv : 0<v)
    (hs : Summable (fun i ↦ exp (-g i/v))) :
    Summable (fun i ↦ sig ((d-g i)/v)/v) := by
  apply Summable.of_nonneg_of_le (fun _ ↦ div_nonneg (sig_pos _).le hv.le) _ ((hs.mul_left (exp (d/v))).div_const v)
  intro i
  rw [← exp_add]
  apply div_le_div_of_nonneg_right _ hv.le
  convert sig_le_exp ((d-g i)/v) using 1
  congr 1
  ring

theorem loss_hasDerivAt {g : ℕ→ℝ} {d v : ℝ} (hv : 0<v)
    (hs : Summable (fun i ↦ exp (-g i/v))) :
    HasDerivAt (fun d ↦ tailLoss g d v) (tailScore g d v) d := by
  unfold tailLoss tailScore
  let U := Iio (d+1)
  have hU : d∈U := by show d<d+1; linarith
  apply hasDerivAt_tsum_of_isPreconnected (u:=fun i ↦ exp ((d+1)/v)*exp (-g i/v)/v)
    ((hs.mul_left _).div_const _) isOpen_Iio (convex_Iio _).isPreconnected
    (y₀:=d) _ _ hU (loss_summable hv hs) hU
  · intro i y hy
    have H := (sp_deriv ((y-g i)/v)).comp y (((hasDerivAt_id y).sub_const (g i)).div_const v)
    convert H using 1 <;> simp [Function.comp_def,div_eq_mul_inv,mul_comm]
  · intro i y hy
    rw [Real.norm_of_nonneg (div_nonneg (sig_pos _).le hv.le)]
    apply div_le_div_of_nonneg_right _ hv.le
    rw [← exp_add]
    apply (sig_le_exp _).trans
    apply exp_le_exp.mpr
    have H : y≤d+1 := le_of_lt hy
    rw [← add_div]
    exact div_le_div_of_nonneg_right (by linarith) hv.le

/-- The derivative share of a later point, expressed in terms of the
first point's derivative share rather than the endpoint. -/
noncomputable def share (p v g : ℝ) :=
  p/(1+(1-v*p)*(exp (g/v)-1))

theorem share_eq {t v g : ℝ} (hv : 0<v) :
    sig ((t-g)/v)/v=share (sig (t/v)/v) v g := by
  unfold share sig
  have ht := exp_pos (t/v)
  have hg := exp_pos (g/v)
  rw [sub_div,exp_sub]
  let T := exp (t/v)
  let G := exp (g/v)
  change (T/G)/(1+T/G)/v = (T/(1+T)/v)/(1+(1-v*(T/(1+T)/v))*(G-1))
  have hT : 0<T := ht
  have hG : 0<G := hg
  have H : G+T≠0 := by positivity
  field_simp [H]
  <;> ring
  rw [← add_mul,mul_inv_cancel₀ H]

theorem share_strict {p v w g : ℝ} (hp : 0<p) (hv : 0<v)
    (hvw : v<w) (hw : w*p<1) (hg : 0<g) :
    share p v g<share p w g := by
  have hw0 := hv.trans hvw
  have hvp : v*p<w*p := mul_lt_mul_of_pos_right hvw hp
  have h₁ : 0<1-w*p := sub_pos.mpr hw
  have h₂ : 1-w*p<1-v*p := by linarith
  have he₁ : 0<exp (g/w)-1 := sub_pos.mpr (one_lt_exp_iff.mpr (div_pos hg hw0))
  have he₂ : exp (g/w)-1<exp (g/v)-1 := by
    exact sub_lt_sub_right (exp_lt_exp.mpr (div_lt_div_of_pos_left hg hv hvw)) _
  unfold share
  apply div_lt_div_of_pos_left hp (by positivity)
  linarith [mul_lt_mul h₂ he₂.le he₁ (by linarith : 0≤1-v*p)]

theorem score_share_strict {g : ℕ→ℝ} {x t s v w : ℝ}
    (hx : 0<x) (hg : ∀ i,0≤g i)
    (hv : 0<v) (hvw : v<w)
    (hs : ∀ r>0,Summable (fun i ↦ exp (-g i/r)))
    (hshare : sig (t/v)/v=sig (s/w)/w) :
    tailScore g (t-x) v<tailScore g (s-x) w := by
  have hw := hv.trans hvw
  let p := sig (t/v)/v
  have hp : 0<p := div_pos (sig_pos _) hv
  have hwp : w*p<1 := by
    rw [show p=sig (s/w)/w from hshare,mul_div_cancel₀ _ hw.ne']
    exact sig_lt_one _
  have H (i : ℕ) : sig ((t-x-g i)/v)/v<sig ((s-x-g i)/w)/w := by
    rw [show t-x-g i=t-(x+g i) by ring, show s-x-g i=s-(x+g i) by ring,
      share_eq hv,share_eq hw,← hshare]
    exact share_strict hp hv hvw hwp (by linarith [hg i])
  unfold tailScore
  exact Summable.tsum_lt_tsum (fun i ↦ (H i).le) (H 0) (score_summable hv (hs v hv)) (score_summable hw (hs w hw))

/-- Width-window parameter set with the separate sharp branch. The
endpoint is not truncated, so every positive-branch maximizer has
an ordinary endpoint score identity. -/
noncomputable def domain (R : ℝ) : Set (ℝ×ℝ) :=
  {(0,0)} ∪ (Ici 0 ×ˢ Icc (1/2) R)

noncomputable def criterion (g : ℕ→ℝ) (x : ℝ) (p : ℝ×ℝ) :=
  if p.2=0 then 0 else p.1-sp (p.1/p.2)-tailLoss g (p.1-x) p.2

theorem criterion_sharp (g : ℕ→ℝ) (x : ℝ) : criterion g x (0,0)=0 := by simp [criterion]

theorem domain_sharp (R : ℝ) : (0,0)∈domain R := Or.inl (mem_singleton _)

theorem sig_injective : Function.Injective sig := by
  intro a b h
  unfold sig at h
  have H := (div_eq_div_iff (show 1+exp a≠0 by positivity) (show 1+exp b≠0 by positivity)).mp h
  exact exp_injective (by nlinarith only [H])

theorem endpoint_deriv {g : ℕ→ℝ} {x t v : ℝ} (hv : 0<v)
    (hs : Summable (fun i ↦ exp (-g i/v))) :
    HasDerivAt (fun t ↦ criterion g x (t,v))
      (1-sig (t/v)/v-tailScore g (t-x) v) t := by
  have H := (sp_deriv (t/v)).comp t ((hasDerivAt_id t).div_const v)
  have H' := (loss_hasDerivAt (d:=t-x) hv hs).comp t ((hasDerivAt_id t).sub_const x)
  convert ((hasDerivAt_id t).sub H).sub H' using 1
  · funext u; simp [criterion,hv.ne',Function.comp_def]
  · simp [div_eq_mul_inv,mul_comm]

theorem gap_deriv {g : ℕ→ℝ} {x : ℝ} {p : ℝ×ℝ} (hv : 0<p.2)
    (hs : Summable (fun i ↦ exp (-g i/p.2))) :
    HasDerivAt (fun x ↦ criterion g x p) (tailScore g (p.1-x) p.2) x := by
  have H := (loss_hasDerivAt (d:=p.1-x) hv hs).comp x ((hasDerivAt_id x).const_sub p.1)
  convert H.const_sub (p.1-sp (p.1/p.2)) using 1
  · funext u; simp [criterion,hv.ne',Function.comp_def]
  · simp

theorem score_pos {g : ℕ→ℝ} {d v : ℝ} (hv : 0<v)
    (hs : Summable (fun i ↦ exp (-g i/v))) : 0<tailScore g d v := by
  unfold tailScore
  exact (div_pos (sig_pos _) hv).trans_le
    ((score_summable hv hs).le_tsum 0 (fun i _ ↦ div_nonneg (sig_pos _).le hv.le))

theorem loss_nonneg (g : ℕ→ℝ) (d v : ℝ) : 0≤tailLoss g d v :=
  tsum_nonneg fun _ ↦ BurrParetoEdge.softplus_nonneg _

theorem positive_endpoint {g : ℕ→ℝ} {x R : ℝ} {p : ℝ×ℝ} (hp : p∈domain R)
    (hv : 0<p.2) (hm : IsMaxOn (criterion g x) (domain R) p) : 0<p.1 := by
  have hp' : p∈Ici (0:ℝ)×ˢ Icc (1/2) R := by
    rcases hp with h|h
    · have he : p=(0,0) := h
      simp [he] at hv
    · exact h
  by_contra! ht
  have ht0 : p.1=0 := le_antisymm ht hp'.1
  have H := hm (domain_sharp R)
  change criterion g x (0,0)≤criterion g x p at H
  rw [criterion_sharp,criterion,if_neg hv.ne',ht0,zero_div] at H
  have hsp : 0<sp 0 := by unfold UnivariateML.BurrHeld.softplus; simp; exact log_pos (by norm_num)
  linarith [loss_nonneg g (0-x) p.2]

theorem endpoint_score {g : ℕ→ℝ} {x R : ℝ} {p : ℝ×ℝ} (hp : p∈domain R)
    (hv : 0<p.2) (hs : Summable (fun i ↦ exp (-g i/p.2)))
    (hm : IsMaxOn (criterion g x) (domain R) p) :
    sig (p.1/p.2)/p.2+tailScore g (p.1-x) p.2=1 := by
  have ht := positive_endpoint hp hv hm
  have hp' : p.2∈Icc (1/2:ℝ) R := by
    rcases hp with h|h
    · have he : p=(0,0) := h
      simp [he] at hv
    · exact h.2
  have H : IsMaxOn (fun t ↦ criterion g x (t,p.2)) (Ioi 0) p.1 := by
    intro t ht'
    have ht'' : (t,p.2)∈domain R := Or.inr ⟨le_of_lt ht',hp'⟩
    have he := hm ht''
    change criterion g x (t,p.2)≤criterion g x p at he
    exact he
  have hd := (H.isLocalMax (Ioi_mem_nhds ht)).hasDerivAt_eq_zero (endpoint_deriv (t:=p.1) hv hs)
  linarith

/-- At any differentiability point of the optimal value as a function
of the first gap, two maximizers have identical gap scores. Endpoint
stationarity then identifies the first-point share, and strict
monotonicity of all later shares identifies width. -/
theorem unique_at_differentiable {g : ℕ→ℝ} {x R : ℝ}
    (hx : 0<x) (hg : ∀ i,0≤g i)
    (hs : ∀ v>0,Summable (fun i ↦ exp (-g i/v)))
    (F : ℝ→ℝ) (hF : DifferentiableAt ℝ F x)
    (hupper : ∀ y p,p∈domain R → criterion g y p≤F y)
    {p q : ℝ×ℝ} (hp : p∈domain R) (hq : q∈domain R)
    (hpm : criterion g x p=F x) (hqm : criterion g x q=F x) : p=q := by
  have hmaxp : IsMaxOn (criterion g x) (domain R) p := by
    intro u hu; change criterion g x u≤criterion g x p; rw [hpm]; exact hupper x u hu
  have hmaxq : IsMaxOn (criterion g x) (domain R) q := by
    intro u hu; change criterion g x u≤criterion g x q; rw [hqm]; exact hupper x u hu
  let D (u : ℝ×ℝ) := if u.2=0 then 0 else tailScore g (u.1-x) u.2
  have hD (u : ℝ×ℝ) (hu : u∈domain R) (hm : criterion g x u=F x) : D u=deriv F x := by
    have hder : HasDerivAt (fun y ↦ criterion g y u) (D u) x := by
      by_cases hv : u.2=0
      · simpa [criterion,D,hv] using hasDerivAt_const x (0:ℝ)
      · have hv' : 0<u.2 := by
          rcases hu with hh|hh
          · have he : u=(0,0) := hh
            exact False.elim (hv (by simp [he]))
          · exact (by norm_num : (0:ℝ)<1/2).trans_le hh.2.1
        simpa [D,hv] using gap_deriv (x:=x) hv' (hs _ hv')
    have hlocal : IsLocalMax (fun y ↦ criterion g y u-F y) x := by
      apply IsMaxOn.isLocalMax (s:=univ) _ (by simp)
      intro y _
      change criterion g y u-F y≤criterion g x u-F x
      rw [hm,sub_self]
      exact sub_nonpos.mpr (hupper y u hu)
    linarith [(hlocal.hasDerivAt_eq_zero (hder.sub hF.hasDerivAt))]
  have hshare := (hD p hp hpm).trans (hD q hq hqm).symm
  rcases hp with hp0|hp'
  · rcases hq with hq0|hq'
    · exact (show p=(0,0) from hp0).trans (show q=(0,0) from hq0).symm
    · have hqv : 0<q.2 := (by norm_num : (0:ℝ)<1/2).trans_le hq'.2.1
      have hpos := score_pos (d:=q.1-x) hqv (hs _ hqv)
      have he : p=(0,0) := hp0
      simp [D,he,hqv.ne'] at hshare
      linarith
  · have hpv : 0<p.2 := (by norm_num : (0:ℝ)<1/2).trans_le hp'.2.1
    rcases hq with hq0|hq'
    · have hpos := score_pos (d:=p.1-x) hpv (hs _ hpv)
      have he : q=(0,0) := hq0
      simp [D,he,hpv.ne'] at hshare
      linarith
    · have hqv : 0<q.2 := (by norm_num : (0:ℝ)<1/2).trans_le hq'.2.1
      simp only [D,hpv.ne',hqv.ne',if_false] at hshare
      have hps := endpoint_score (Or.inr hp') hpv (hs _ hpv) hmaxp
      have hqs := endpoint_score (Or.inr hq') hqv (hs _ hqv) hmaxq
      have hs0 : sig (p.1/p.2)/p.2=sig (q.1/q.2)/q.2 := by linarith
      have hv : p.2=q.2 := by
        rcases lt_trichotomy p.2 q.2 with h|h|h
        · exact False.elim ((ne_of_lt (score_share_strict hx hg hpv h hs hs0)) hshare)
        · exact h
        · exact False.elim ((ne_of_lt (score_share_strict hx hg hqv h hs hs0.symm)) hshare.symm)
      apply Prod.ext _ hv
      rw [hv] at hs0
      have h := (div_left_inj' hqv.ne').mp hs0
      exact (div_left_inj' hqv.ne').mp (sig_injective h)

theorem criterion_upper {g : ℕ→ℝ} {x R : ℝ}
    (hs : ∀ v>0,Summable (fun i ↦ exp (-g i/v))) :
    ∃ D≥0,∀ p∈domain R,criterion g x p≤D ∧ (D<p.1 → criterion g x p<0) := by
  obtain ⟨k,hk⟩ := exists_nat_gt (max 1 (2*R))
  let D := 1+∑ i∈Finset.range k,|x+g i|
  have hD : 0<D := by unfold D; positivity
  refine ⟨2*D,by positivity,?_⟩
  intro p hp
  rcases hp with h|h
  · have he : p=(0,0) := h
    rw [he,criterion_sharp]
    exact ⟨by positivity,by intro H; linarith⟩
  have hv : 0<p.2 := (by norm_num : (0:ℝ)<1/2).trans_le h.2.1
  have hR : 0<R := hv.trans_le h.2.2
  have hnon := loss_nonneg g (p.1-x) p.2
  have hsp := BurrParetoEdge.softplus_nonneg (p.1/p.2)
  rw [criterion,if_neg hv.ne']
  have H : 2*D<p.1 → p.1-sp (p.1/p.2)-tailLoss g (p.1-x) p.2<0 := by
    intro H'
    have hK : (k:ℝ)*((p.1-D)/R)≤tailLoss g (p.1-x) p.2 := by
      calc
        _ = ∑ i∈Finset.range k,((p.1-D)/R) := by simp
        _ ≤ ∑ i∈Finset.range k,sp ((p.1-x-g i)/p.2) := by
          apply Finset.sum_le_sum
          intro i hi
          have HG : x+g i≤D := by
            have H' := Finset.single_le_sum (f:=fun i ↦ |x+g i|) (fun _ _ ↦ abs_nonneg _) hi
            unfold D; linarith [le_abs_self (x+g i)]
          apply (le_trans _ (BurrParetoEdge.softplus_ge _))
          exact (div_le_div_of_nonneg_left (by linarith : 0≤p.1-D) hv h.2.2).trans
            (div_le_div_of_nonneg_right (by linarith) hv.le)
        _ ≤ _ := (loss_summable hv (hs _ hv)).sum_le_tsum _ (fun _ _ ↦ BurrParetoEdge.softplus_nonneg _)
    have hk' : 2*R<(k:ℝ) := (le_max_right _ _).trans_lt hk
    have hP : 0<(p.1-D)/R := by positivity [show 0<p.1-D by linarith]
    have H := mul_lt_mul_of_pos_right hk' hP
    rw [show 2*R*((p.1-D)/R)=2*(p.1-D) by field_simp] at H
    linarith
  refine ⟨?_,H⟩
  by_cases H' : p.1≤2*D
  · linarith
  · exact (H (lt_of_not_ge H')).le.trans (by positivity)

theorem criterion_mono {g : ℕ→ℝ}
    (hs : ∀ v>0,Summable (fun i ↦ exp (-g i/v))) {R : ℝ} {p : ℝ×ℝ} (hp : p∈domain R) :
    Monotone (fun x ↦ criterion g x p) := by
  intro x y hxy
  rcases hp with h|h
  · have he : p=(0,0) := h
    simp [he,criterion_sharp]
  have hv : 0<p.2 := (by norm_num : (0:ℝ)<1/2).trans_le h.2.1
  have H : tailLoss g (p.1-y) p.2≤tailLoss g (p.1-x) p.2 := by
    unfold tailLoss
    apply (loss_summable hv (hs _ hv)).tsum_le_tsum _ (loss_summable hv (hs _ hv))
    intro i
    unfold UnivariateML.BurrHeld.softplus
    apply log_le_log (by positivity)
    gcongr
  simp only [criterion,hv.ne',if_false]
  linarith

noncomputable def optimum (g : ℕ→ℝ) (R x : ℝ) :=
  sSup (criterion g x '' domain R)

theorem criterion_bdd {g : ℕ→ℝ} {R x : ℝ}
    (hs : ∀ v>0,Summable (fun i ↦ exp (-g i/v))) :
    BddAbove (criterion g x '' domain R) := by
  obtain ⟨D,hD,hb⟩ := criterion_upper (x:=x) (R:=R) hs
  exact ⟨D,by rintro _ ⟨p,hp,rfl⟩; exact (hb p hp).1⟩

theorem optimum_mono {g : ℕ→ℝ} (R : ℝ)
    (hs : ∀ v>0,Summable (fun i ↦ exp (-g i/v))) : Monotone (optimum g R) := by
  intro x y hxy
  unfold optimum
  apply csSup_le (⟨0,⟨(0,0),domain_sharp R,criterion_sharp g x⟩⟩ : (criterion g x '' domain R).Nonempty)
  rintro _ ⟨p,hp,rfl⟩
  exact (criterion_mono hs hp hxy).trans (le_csSup (criterion_bdd hs) ⟨p,hp,rfl⟩)

theorem optimum_eq_of_max {g : ℕ→ℝ} {R x : ℝ}
    (hs : ∀ v>0,Summable (fun i ↦ exp (-g i/v))) {p : ℝ×ℝ} (hp : p∈domain R)
    (hm : IsMaxOn (criterion g x) (domain R) p) :
    criterion g x p=optimum g R x := by
  unfold optimum
  apply le_antisymm (le_csSup (criterion_bdd hs) ⟨p,hp,rfl⟩)
  exact csSup_le ⟨_,⟨p,hp,rfl⟩⟩ (by rintro _ ⟨q,hq,rfl⟩; exact hm hq)

/-- Atomlessness of the first gap alone gives conditional uniqueness
on every fixed width window. No a priori uniqueness of the profile
or concavity in the width coordinate is assumed. -/
theorem conditional_unique (g : ℕ→ℝ) (hg : ∀ i,0≤g i)
    (hs : ∀ v>0,Summable (fun i ↦ exp (-g i/v))) (R : ℝ) :
    ∀ᵐ x ∂expMeasure 1,0<x → ∀ p∈domain R,∀ q∈domain R,
      IsMaxOn (criterion g x) (domain R) p → IsMaxOn (criterion g x) (domain R) q → p=q := by
  have h := (optimum_mono R hs).ae_differentiableAt
  have h' : ∀ᵐ x ∂expMeasure 1,DifferentiableAt ℝ (optimum g R) x := by
    exact (withDensity_absolutelyContinuous _ _).ae_le h
  filter_upwards [h'] with x hx hx0 p hp q hq hm hn
  exact unique_at_differentiable hx0 hg hs (optimum g R) hx
    (fun y p hp ↦ le_csSup (criterion_bdd hs) ⟨p,hp,rfl⟩) hp hq
    (optimum_eq_of_max hs hp hm) (optimum_eq_of_max hs hq hn)

#print axioms conditional_unique
#print axioms unique_at_differentiable
#print axioms score_share_strict
#print axioms loss_hasDerivAt
end Asymptotics.Disc2BurrUnique
end
