module

public import Asymptotics.Families.Disc2BBinomRate
import all Asymptotics.Families.Disc2BBinomPoissonModel
import all Asymptotics.Families.Disc2BBinomRate
import all Asymptotics.Families.Disc2BBinomInfo
import all Asymptotics.Families.Disc2BBinomWeightTaylor
import Mathlib.Tactic

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal InnerProductSpace
namespace Asymptotics.Disc2BBinomPoissonLimit
open Face
open Disc2BBinomPoissonModel (Label Represents good valid cell model effective)
open Disc2BBinomInfo
open Disc2BBinomRate
open Disc2BBinomWeightTaylor (H)
open BetaBinomialPoissonEffective (effectiveChart)
local notation "E" => EuclideanSpace ℝ (Fin 3)
local notation "op" => Matrix.toEuclideanCLM (n:=Fin 3) (𝕜:=ℝ)

def cone : Set E := {v | 0≤v 2}

def mesh (μ : ℝ) (n : ℕ) : Set E := {h | ∃ p Q,Represents p Q ∧ X μ p n=h}

theorem mesh_subset (μ : ℝ) (n : ℕ) : mesh μ n⊆cone := by
  rintro h ⟨p,Q,hp,rfl⟩
  change 0≤scale n*(p.2.1*p.2.2-0)
  exact mul_nonneg (scale_pos n).le (by rw [sub_zero]; exact mul_nonneg hp.1.2.1 hp.1.2.2.1)

theorem scale_tendsto : Tendsto scale atTop atTop := Disc2HyperPoissonLimit.scale_tendsto

theorem recover_positive {μ : ℝ} (hμ : 0<μ) (y : E) (hy : 0<y 2) {ε : ℝ} (hε : 0<ε) :
    ∀ᶠ n : ℕ in atTop,∃ v∈mesh μ n,dist v y<ε := by
  let b := sqrt (y 2)
  have hb : 0<b := sqrt_pos.mpr hy
  let L n := sqrt (scale n)
  have hL : Tendsto L atTop atTop := tendsto_sqrt_atTop.comp scale_tendsto
  have hLp n : 0<L n := sqrt_pos.mpr (scale_pos n)
  let N n := Nat.ceil (b⁻¹*L n)
  let t n := (N n:ℝ)⁻¹
  let m n := μ+y 0/scale n
  let u n := (t n+y 1/scale n)/(1-(m n+1)*t n)
  have hm : Tendsto m atTop (𝓝 μ) := by
    simpa [m] using tendsto_const_nhds.add (tendsto_const_nhds.div_atTop scale_tendsto :
      Tendsto (fun n : ℕ ↦ y 0/scale n) atTop (𝓝 0))
  have hN : Tendsto (fun n : ℕ ↦ (N n:ℝ)/L n) atTop (𝓝 b⁻¹) :=
    (tendsto_nat_ceil_mul_div_atTop (inv_nonneg.mpr hb.le)).comp hL
  have hNpos : ∀ n : ℕ,0<N n := by
    intro n
    have H := Nat.le_ceil (b⁻¹*L n)
    exact_mod_cast (mul_pos (inv_pos.mpr hb) (hLp n)).trans_le H
  have hLt : Tendsto (fun n : ℕ ↦ L n*t n) atTop (𝓝 b) := by
    have H := hN.inv₀ (inv_ne_zero hb.ne')
    rw [inv_inv] at H
    apply H.congr
    intro n
    unfold t
    field_simp [(hLp n).ne',show (N n:ℝ)≠0 by exact_mod_cast (hNpos n).ne']
  have ht : Tendsto t atTop (𝓝 0) := by
    have H := hLt.mul (tendsto_inv_atTop_zero.comp hL)
    rw [mul_zero] at H
    apply H.congr
    intro n
    change L n*t n*(L n)⁻¹=t n
    field_simp [(hLp n).ne']
  have hden : Tendsto (fun n : ℕ ↦ 1-(m n+1)*t n) atTop (𝓝 1) := by
    simpa [add_comm] using ((hm.const_add 1).mul ht).const_sub 1
  have hnum : Tendsto (fun n : ℕ ↦ L n*t n+y 1/L n) atTop (𝓝 b) := by
    simpa using hLt.add (tendsto_const_nhds.div_atTop hL : Tendsto (fun n : ℕ ↦ y 1/L n) atTop (𝓝 0))
  have hLu : Tendsto (fun n : ℕ ↦ L n*u n) atTop (𝓝 b) := by
    have H := hnum.div hden one_ne_zero
    rw [div_one] at H
    apply H.congr
    intro n
    have he : (L n)^2=scale n := sq_sqrt (scale_pos n).le
    change (L n*t n+y 1/L n)/(1-(m n+1)*t n)=L n*((t n+y 1/scale n)/(1-(m n+1)*t n))
    rw [← mul_div_assoc,mul_add,← he]
    congr 1
    field_simp [(hLp n).ne'] <;> ring
  have hprod : Tendsto (fun n : ℕ ↦ scale n*(u n*t n)) atTop (𝓝 (y 2)) := by
    have H := hLu.mul hLt
    rw [← pow_two,sq_sqrt hy.le] at H
    apply H.congr
    intro n
    rw [← sq_sqrt (scale_pos n).le]
    unfold L
    ring
  have hgood : ∀ᶠ n : ℕ in atTop,0<m n ∧ 0<u n ∧ m n*t n<1 ∧ 0<1-(m n+1)*t n := by
    filter_upwards [hm.eventually (Ioi_mem_nhds hμ),hLu.eventually (Ioi_mem_nhds hb),
      (hm.mul ht).eventually (Iio_mem_nhds (by simp : μ*0<1)),hden.eventually (Ioi_mem_nhds one_pos)] with n h₁ h₂ h₃ h₄
    exact ⟨h₁,pos_of_mul_pos_right h₂ (hLp n).le,h₃,h₄⟩
  let p n : Label := (m n,u n,t n)
  let v n := X μ (p n) n
  have hv : Tendsto v atTop (𝓝 y) := by
    have hv' : Tendsto (fun n : ℕ ↦ fun i : Fin 3 ↦ v n i) atTop (𝓝 (fun i : Fin 3 ↦ y i)) := by
      apply tendsto_pi_nhds.mpr
      intro i
      fin_cases i
      · refine tendsto_const_nhds.congr ?_
        intro n
        change y 0=scale n*(m n-μ)
        unfold m
        field_simp [(scale_pos n).ne'] <;> ring
      · refine tendsto_const_nhds.congr' ?_
        filter_upwards [hgood] with n hn
        change y 1=scale n*(u n-t n-(m n+1)*(u n*t n)-0)
        have H : u n*(1-(m n+1)*t n)=t n+y 1/scale n := div_mul_cancel₀ _ hn.2.2.2.ne'
        have he : scale n*(y 1/scale n)=y 1 := by field_simp [(scale_pos n).ne']
        nlinarith only [H, congrArg (fun x ↦ scale n*x) H,he]
      · exact hprod.congr (fun n ↦ by change _=scale n*(u n*t n-0); ring)
    exact (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).continuousAt.tendsto.comp hv'
  filter_upwards [hgood,hv.eventually (Metric.ball_mem_nhds y hε)] with n hn hdist
  let a := (u n)⁻¹
  let c := a*((N n:ℝ)/m n-1)
  have ha : 0<a := inv_pos.mpr hn.2.1
  have hN0 : 0<(N n:ℝ) := by exact_mod_cast hNpos n
  have hnt : m n/(N n:ℝ)<1 := by simpa [t,div_eq_mul_inv] using hn.2.2.1
  have hc : 0<c := by unfold c; exact mul_pos ha (sub_pos.mpr ((lt_div_iff₀ hn.1).mpr (by simpa using (div_lt_one hN0).mp hnt)))
  let Q := BetaBinomialAtoms.law (N n) a c ha hc
  have he : ((N n:ℝ)*a/(a+c),a⁻¹,(N n:ℝ)⁻¹)=p n := by
    apply Prod.ext
    · change (N n:ℝ)*a/(a+c)=m n
      have h : a+c=a*(N n/m n) := by unfold c; ring
      rw [h]
      field_simp [ha.ne',hn.1.ne',hN0.ne']
    · simp [a,p,t]
  have hrep := Disc2BBinomPoissonModel.finite_rep (hNpos n) ha hc
  rw [he] at hrep
  exact ⟨v n,⟨p n,Q,hrep,rfl⟩,hdist⟩

theorem recover_mesh {μ : ℝ} (hμ : 0<μ) (y : E) (hy : y∈cone) {ε : ℝ} (hε : 0<ε) :
    ∀ᶠ n : ℕ in atTop,∃ v∈mesh μ n,dist v y<ε := by
  let y' : E := WithLp.toLp 2 ![y 0,y 1,y 2+ε/2]
  have hy' : 0<y' 2 := by change 0≤y 2 at hy; change 0<y 2+ε/2; linarith
  have hdist : dist y' y≤ε/2 := by
    rw [dist_eq_norm]
    have he : y'-y=EuclideanSpace.single 2 (ε/2) := by ext i; fin_cases i <;> simp [y']
    rw [he,EuclideanSpace.single,PiLp.norm_single,Real.norm_eq_abs,abs_of_pos (half_pos hε)]
  filter_upwards [recover_positive hμ y' hy' (half_pos hε)] with n hn
  obtain ⟨v,hv,hd⟩ := hn
  exact ⟨v,hv,(dist_triangle v y' y).trans_lt (by linarith)⟩


variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem support_collar {μ : ℝ} (hμ : 0<μ) {p : Label} {Q : ProbabilityMeasure ℕ}
    (hp : Represents p Q) (hR : ‖effective p-truth μ‖≤1)
    (k : ℕ) (hc : H (μ+1) k*‖effective p-truth μ‖≤1/2) : 0<cell Q k := by
  obtain ⟨hM,hd,hs⟩ := coord (μ:=μ) p
  have hm : p.1≤μ+1 := by linarith [(abs_le.mp hM).2]
  let q := effectiveChart p.1 p.2.1 p.2.2
  have hXY := Disc2BBinomWeightTaylor.XY_bound hp.1.1 hm (norm_nonneg _) hd hs k
  have hx : 0<1+Disc2BBinomPoissonExpansion.X p.1 q.2.1 q.2.2 k := by
    linarith [neg_abs_le (Disc2BBinomPoissonExpansion.X p.1 q.2.1 q.2.2 k),
      abs_nonneg (Disc2BBinomPoissonExpansion.Y p.1 q.2.1 q.2.2 k)]
  have he : 1+Disc2BBinomPoissonExpansion.X p.1 q.2.1 q.2.2 k=(1-p.2.2*(k:ℝ))*(1+p.2.1*k) := by
    unfold q effectiveChart Disc2BBinomPoissonExpansion.X
    ring
  rw [he] at hx
  have hpos : 0<1+p.2.1*(k:ℝ) := by positivity [hp.1.2.1]
  exact (hp.2.1 k).mpr (by linarith [pos_of_mul_pos_left hx hpos.le])

theorem Hpow_integrable (μ : ℝ) : Integrable (fun k : ℕ ↦ (H (μ+1) k)^4) (poissonMeasure μ.toNNReal) := by
  have h : Integrable (fun k : ℕ ↦ ((k:ℝ)+1)^8) (poissonMeasure μ.toNNReal) := by
    refine ((Face.NBinom.integrable_power μ.toNNReal 8).add (integrable_const 1)).const_mul (2^8:ℝ) |>.mono'
      Measurable.of_discrete.aestronglyMeasurable (ae_of_all _ fun k ↦ ?_)
    rw [Real.norm_eq_abs,abs_of_nonneg (by positivity)]
    rcases Nat.eq_zero_or_pos k with rfl|hk
    · norm_num
    · have hk' : (1:ℝ)≤k := by exact_mod_cast hk
      have H := pow_le_pow_left₀ (show 0≤(k:ℝ)+1 by positivity) (show (k:ℝ)+1≤2*k by linarith) 8
      rw [mul_pow] at H
      exact H.trans (by change _≤(2^8:ℝ)*((k:ℝ)^8+1); linarith)
  convert h.const_mul ((8*(μ+2)^2)^4) using 1
  funext k
  unfold H
  ring

theorem count_event {μ : ℝ} (s : IIDSample P (poissonMeasure μ.toNNReal)) (T : ℝ) (hT : 0<T) :
    Tendsto (fun n ↦ P {w | ¬∀ i∈Finset.range n,H (μ+1) (s.obs i w)*T/scale n≤1/2}) atTop (𝓝 0) := by
  let g (k : ℕ) := (H (μ+1) k)^4
  have hg : Integrable g (poissonMeasure μ.toNNReal) := Hpow_integrable μ
  let m := ∫ k,g k ∂poissonMeasure μ.toNNReal
  let B := |m|+1
  have hB : 0<B := by unfold B; positivity
  have HH := tendstoInMeasure_of_tendsto_ae (fun n ↦ (Face.NBinom.empirical_aemeasurable s g n).aestronglyMeasurable)
      (s.empiricalMean_tendsto_ae Measurable.of_discrete hg)
  have H' := tendstoInMeasure_iff_norm.mp HH 1 one_pos
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds H'
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [eventually_gt_atTop (0:ℕ),(tendsto_natCast_atTop_atTop (R:=ℝ)).eventually
    (eventually_gt_atTop (16*B*T^4))] with n hn hn'
  apply measure_mono
  intro w hw
  by_contra! h
  have hE : empiricalMean s g n w≤B := by
    change ¬1≤‖empiricalMean s g n w-m‖ at h
    rw [Real.norm_eq_abs,not_le] at h
    unfold B
    linarith [(abs_lt.mp h).2,le_abs_self m]
  apply hw
  intro i hi
  have hnR : 0<(n:ℝ) := by exact_mod_cast hn
  have hsum : (∑ j∈Finset.range n,g (s.obs j w))≤(n:ℝ)*B := by
    change (n:ℝ)⁻¹*(∑ j∈Finset.range n,g (s.obs j w))≤B at hE
    rw [← div_eq_inv_mul] at hE
    exact (div_le_iff₀ hnR).mp hE |>.trans_eq (by ring)
  have HH' := (Finset.single_le_sum (f:=fun j ↦ g (s.obs j w)) (fun j _ ↦ by unfold g; positivity) hi).trans hsum
  let y := H (μ+1) (s.obs i w)
  change y^4≤_ at HH'
  have hs : 0<scale n := scale_pos n
  by_contra! hh
  have hY := (lt_div_iff₀ hs).mp hh
  have hpow := pow_lt_pow_left₀ hY (by positivity) (by decide : (4:ℕ)≠0)
  have hs2 : (scale n)^2=(n:ℝ) := by rw [scale_eq hn,sq_sqrt (by positivity)]
  have he : (1/2*scale n)^4=(n:ℝ)^2/16 := by
    rw [mul_pow,show (scale n)^4=((scale n)^2)^2 by ring,hs2]
    ring
  rw [he,mul_pow] at hpow
  have H'' := mul_le_mul_of_nonneg_right HH' (pow_nonneg hT.le 4)
  nlinarith [mul_pos hnR (show 0<(n:ℝ)-16*B*T^4 by linarith)]

theorem approximate_fit {μ : ℝ} (hμ : 0<μ) (s : IIDSample P (poissonMeasure μ.toNNReal))
    (fit : ℕ→Ω→ProbabilityMeasure ℕ) (z : ℕ→Ω→Label)
    (hz : ∀ n w,Represents (z n w) (fit n w) ∨ ¬good (fit n w))
    (hfit : Tendsto (fun n ↦ P {w | ¬IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w))
      model (fit n w)}) atTop (𝓝 0)) :
    let Y := rootNError (fun n w ↦ effective (z n w)) (truth μ)
    let U := normalizedScore s (score μ)
    ∀ S>0,∀ ε>0,Tendsto (fun n ↦ P {w | ¬(Y n w∈mesh μ n ∧
      ∀ v∈mesh μ n,‖v‖≤S → criterion (op (Jmat μ)) (U n w) (Y n w)≤
        criterion (op (Jmat μ)) (U n w) v+ε)}) atTop (𝓝 0) := by
  dsimp only
  intro S hS ε hε
  let Y := rootNError (fun n w ↦ effective (z n w)) (truth μ)
  let U := normalizedScore s (score μ)
  let Q (n : ℕ) (w : Ω) := criterion (op (Jmat μ)) (U n w)
  have ht := rootN_tight hμ s fit z hz hfit
  have hgood := Disc2BBinomPoissonModel.good_event (show 0<μ.toNNReal by positivity) s fit hfit
  refine tendsto_order.2 ⟨fun _ h ↦ Eventually.of_forall fun _ ↦ h.trans_le bot_le,?_⟩
  intro η hη
  have hη2 : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨R,hR,hRt⟩ := ht (η/2) hη2
  let T := max R S+1
  have hT : 0<T := by dsimp [T]; linarith [le_max_left R S]
  let δ := ε/(4*T^2)
  have hδ : 0<δ := by unfold δ; positivity
  obtain ⟨r,hr,G,hG,hrel⟩ := relative_event hμ s hδ
  let A (n : ℕ) := {w | R<‖Y n w‖}
  let B (n : ℕ) := {w | ¬IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w)) model (fit n w)}
  let C (n : ℕ) := {w | ¬good (fit n w)}
  let D (n : ℕ) := {w | ¬∀ i∈Finset.range n,H (μ+1) (s.obs i w)*T/scale n≤1/2}
  have hbad : Tendsto (fun n ↦ P (G n)ᶜ+P (B n)+(P (C n)+P (D n))) atTop (𝓝 0) := by
    simpa only [add_zero] using (hG.add hfit).add (hgood.add (count_event s T hT))
  filter_upwards [hRt,hbad.eventually (Iio_mem_nhds hη2),eventually_gt_atTop (0:ℕ),
    scale_tendsto.eventually (eventually_gt_atTop (T/r)),scale_tendsto.eventually (eventually_gt_atTop T)] with n htail hbad' hn hsmall hTsmall
  have hU : P (A n∪(((G n)ᶜ∪B n)∪(C n∪D n)))<η := by
    calc
      _≤P (A n)+(P (G n)ᶜ+P (B n)+(P (C n)+P (D n))) :=
        (measure_union_le _ _).trans (add_le_add_right
          ((measure_union_le _ _).trans (add_le_add (measure_union_le _ _) (measure_union_le _ _))) _)
      _<η/2+η/2 := ENNReal.add_lt_add htail hbad'
      _=η := ENNReal.add_halves _
  refine (measure_mono (t:=A n∪(((G n)ᶜ∪B n)∪(C n∪D n))) ?_).trans_lt hU
  intro w hfail
  by_contra hnot
  simp only [mem_union,mem_compl_iff,not_or,not_not,A,B,C,D,mem_setOf_eq,not_lt] at hnot
  have Bound (p : Label) (q : ProbabilityMeasure ℕ) (hp : Represents p q) (hnorm : ‖X μ p n‖≤T) :
      |loss s n w q-Q n w (X μ p n)|≤ε/4 := by
    have he : ‖X μ p n‖=scale n*‖effective p-truth μ‖ := by
      unfold X; rw [norm_smul,Real.norm_of_nonneg (scale_pos n).le]
    have hnear : ‖effective p-truth μ‖≤r := by
      have hScale := (div_lt_iff₀ hr).mp hsmall
      rw [he] at hnorm
      exact (le_of_lt (lt_of_mul_lt_mul_left (lt_of_le_of_lt hnorm (by simpa [mul_comm] using hScale)) (scale_pos n).le))
    have hR : ‖effective p-truth μ‖≤T/scale n := by
      apply (le_div_iff₀ (scale_pos n)).mpr
      rwa [mul_comm,← he]
    have hR1 : ‖effective p-truth μ‖≤1 := hR.trans ((div_le_one (scale_pos n)).mpr hTsmall.le)
    have hcollar (i : ℕ) (hi : i∈Finset.range n) : H (μ+1) (s.obs i w)*‖effective p-truth μ‖≤1/2 :=
      (mul_le_mul_of_nonneg_left hR (by unfold H; positivity)).trans (by rw [← mul_div_assoc]; exact hnot.2.2.2 i hi)
    have hpos i hi := support_collar hμ hp hR1 (s.obs i w) (hcollar i hi)
    have HH := (hrel n w hn hnot.2.1.1 p q hp hnear hpos).2 hcollar
    refine HH.trans ?_
    calc
      _≤δ*T^2 := mul_le_mul_of_nonneg_left (pow_le_pow_left₀ (norm_nonneg _) hnorm 2) hδ.le
      _=ε/4 := by unfold δ; field_simp
  let p := z n w
  have he : X μ p n=Y n w := by unfold X Y rootNError; rw [scale_eq hn]
  have hX : ‖X μ p n‖≤T := by rw [he]; exact hnot.1.trans (by dsimp [T]; linarith [le_max_left R S])
  have hp := (hz n w).resolve_right (not_not_intro hnot.2.2.1)
  have HX := Bound p (fit n w) hp hX
  rw [he] at HX
  apply hfail
  constructor
  · exact ⟨p,fit n w,hp,he⟩
  · intro v hv hvs
    obtain ⟨p',q',hp',he'⟩ := hv
    have hnorm' : ‖X μ p' n‖≤T := by rw [he']; exact hvs.trans (by dsimp [T]; linarith [le_max_right R S])
    have HV := Bound p' q' hp' hnorm'
    rw [he'] at HV
    have hpos (i : ℕ) (hi : i∈Finset.range n) : 0<(q':Measure ℕ).real {s.obs i w} := by
      have hx : scale n*‖effective p'-truth μ‖≤T := by
        simpa [X,norm_smul,Real.norm_eq_abs,abs_of_pos (scale_pos n)] using hnorm'
      have hR : ‖effective p'-truth μ‖≤T/scale n := (le_div_iff₀ (scale_pos n)).mpr (by simpa [mul_comm] using hx)
      have hR1 : ‖effective p'-truth μ‖≤1 := hR.trans ((div_le_one (scale_pos n)).mpr hTsmall.le)
      exact support_collar hμ hp' hR1 (s.obs i w)
        ((mul_le_mul_of_nonneg_left hR (by unfold H; positivity)).trans (by rw [← mul_div_assoc]; exact hnot.2.2.2 i hi))
    have hopt := loss_max hμ s hnot.2.1.2 (show q'∈model from ⟨p',hp'⟩) hpos
    change Q n w (Y n w)≤Q n w v+ε
    linarith [(abs_le.mp HX).1,(abs_le.mp HV).2]



noncomputable def projection (g : E) : E := WithLp.toLp 2 ![g 0,g 1,max 0 (g 2)]

theorem projection_continuous : Continuous projection := by
  unfold projection
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp
  apply continuous_pi
  intro i; fin_cases i <;> simp <;> fun_prop

theorem projection_unique {μ : ℝ} (hμ : 0<μ) (g x : E) (hx : x∈cone)
    (hm : ∀ y∈cone,criterion (op (Jmat μ)) (op (Jmat μ) g) x≤criterion (op (Jmat μ)) (op (Jmat μ) g) y) :
    x=projection g := by
  let b := projection g
  have hb : b∈cone := by unfold b projection cone; simp
  have hI := matrixInformation (posDef hμ)
  have hconv : Convex ℝ cone := by
    intro a ha b hb x y hx hy _
    change 0≤x*a 2+y*b 2
    exact add_nonneg (mul_nonneg hx ha) (mul_nonneg hy hb)
  have hmin : IsMinOn (criterion (op (Jmat μ)) (op (Jmat μ) g)) cone b := by
    intro y hy
    change criterion (op (Jmat μ)) (op (Jmat μ) g) b≤criterion (op (Jmat μ)) (op (Jmat μ) g) y
    have hb0 : b 0=g 0 := rfl
    have hb1 : b 1=g 1 := rfl
    have hb2 : b 2=max 0 (g 2) := rfl
    have hy2 : 0≤y 2 := hy
    unfold criterion
    simp_rw [information_inner,hb0,hb1,hb2]
    by_cases h : 0≤g 2
    · rw [max_eq_right h]
      have H0 := mul_nonneg (inv_nonneg.mpr hμ.le) (sq_nonneg (y 0-g 0))
      have H1 := mul_nonneg (sq_nonneg μ) (sq_nonneg (y 1-g 1))
      have H2 := mul_nonneg (pow_nonneg hμ.le 3) (sq_nonneg (y 2-g 2))
      nlinarith only [H0,H1,H2]
    · rw [max_eq_left (le_of_not_ge h)]
      have H0 := mul_nonneg (inv_nonneg.mpr hμ.le) (sq_nonneg (y 0-g 0))
      have H1 := mul_nonneg (sq_nonneg μ) (sq_nonneg (y 1-g 1))
      have H2 := mul_nonneg (pow_nonneg hμ.le 3) (sq_nonneg (y 2))
      have H3 := mul_nonpos_of_nonneg_of_nonpos (pow_nonneg hμ.le 3)
        (mul_nonpos_of_nonpos_of_nonneg (le_of_not_ge h) hy2)
      nlinarith only [H0,H1,H2,H3]
  exact argmax_unique hconv hI hx hb hm hmin

/-- Actual all-free beta-binomial/closure global-MLE law at positive Poisson
truth in the effective coordinates (mean, signed dispersion, inverse product).
The physical chart and all support changes are part of the proved localization. -/
theorem mle_limit {μ : ℝ} (hμ : 0<μ) (s : IIDSample P (poissonMeasure μ.toNNReal))
    (fit : ℕ→Ω→ProbabilityMeasure ℕ) (z : EstimatorSequence Ω Label)
    (hz : ∀ n w,Represents (z.estimate n w) (fit n w) ∨ ¬good (fit n w))
    (hfit : Tendsto (fun n ↦ P {w | ¬IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w))
      model (fit n w)}) atTop (𝓝 0)) :
    TendstoInDistribution (rootNError (fun n w ↦ effective (z.estimate n w)) (truth μ))
      atTop projection (fun _ ↦ P) (multivariateGaussian 0 (Jmat μ)⁻¹) := by
  let U := normalizedScore s (score μ)
  let Z n w := op (Jmat μ)⁻¹ (U n w)
  have hmid (x : E) : op (Jmat μ) (op (Jmat μ)⁻¹ x)=x := by
    rw [← mul_apply_eq_comp,← map_mul,Matrix.mul_nonsing_inv _ ((Matrix.isUnit_iff_isUnit_det _).mp (posDef hμ).isUnit),map_one]
    rfl
  have hcoord : Continuous (fun v : E ↦ v 2) := by fun_prop
  have hC : IsClosed cone := isClosed_le continuous_const hcoord
  have hF : Continuous (fun w : E×E ↦ criterion (op (Jmat μ)) (op (Jmat μ) w.1) w.2) :=
    (continuous_criterion (op (Jmat μ))).comp (((op (Jmat μ)).continuous.comp continuous_fst).prodMk continuous_snd)
  apply RateupMeshTransfer.mesh_limit (F:=fun g h ↦ criterion (op (Jmat μ)) (op (Jmat μ) g) h) hC (mesh μ) (Eventually.of_forall (mesh_subset μ))
    (fun y hy ε hε ↦ recover_mesh hμ y hy hε) hF Z _
    ((score_moments hμ).inverse_information_clt s)
  · intro n
    have hc : Continuous effective := by
      unfold effective effectiveChart
      apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp
      apply continuous_pi
      intro i; fin_cases i <;> simp <;> fun_prop
    exact (((hc.measurable.comp (z.measurable_estimate n)).sub_const _).const_smul (sqrt (n:ℝ))).aemeasurable
  · exact rootN_tight hμ s fit z.estimate hz hfit
  · intro S hS ε hε
    have H := approximate_fit hμ s fit z.estimate hz hfit S hS ε hε
    simpa [Z,U,hmid] using H
  · exact projection_continuous.measurable
  · exact ae_of_all _ fun g x hx hm ↦ projection_unique hμ g x hx hm


/-- Report the squared inverse size rather than the smooth inverse product. -/
noncomputable def reported (p : Label) : E :=
  WithLp.toLp 2 ![p.1,p.2.1-p.2.2-(p.1+1)*p.2.2^2,p.2.2^2]

theorem report_error {μ : ℝ} (hμ : 0<μ) {p : Label} (hp : valid p)
    (hr : ‖effective p-truth μ‖≤1) :
    ‖reported p-effective p‖≤(μ+3)^2*p.2.2*‖effective p-truth μ‖ := by
  let R := ‖effective p-truth μ‖
  let d := (effectiveChart p.1 p.2.1 p.2.2).2.1
  let s := p.2.1*p.2.2
  let e := p.2.2^2-s
  obtain ⟨hm,hd,hs⟩ := coord (μ:=μ) p
  change |d|≤R at hd
  change |s|≤R at hs
  have hm' : p.1≤μ+1 := by linarith [(abs_le.mp hm).2]
  have ht : 0≤p.2.2 := hp.2.2.1
  have hM := hp.1
  have he : e= -p.2.2*(d+(p.1+1)*s) := by unfold e d s effectiveChart; ring
  have hE : |e|≤p.2.2*(μ+3)*R := by
    rw [he,abs_mul,abs_neg,abs_of_nonneg ht]
    rw [mul_assoc]
    apply mul_le_mul_of_nonneg_left _ ht
    refine (abs_add_le _ _).trans ?_
    rw [abs_mul,abs_of_pos (by positivity : 0<p.1+1)]
    change |d|+ (p.1+1)*|s|≤_
    have H := mul_le_mul (by linarith : p.1+1≤μ+2) hs (abs_nonneg _) (by positivity)
    linarith only [hd,H]
  have hvec : reported p-effective p=WithLp.toLp 2 ![(0:ℝ),-(p.1+1)*e,e] := by
    ext i
    fin_cases i <;> simp [reported,effective,e,s,effectiveChart] <;> ring
  have hnorm : ‖reported p-effective p‖^2=((p.1+1)*e)^2+e^2 := by
    rw [hvec,EuclideanSpace.real_norm_sq_eq]
    simp [Fin.sum_univ_succ]
    ring
  have H1 := pow_le_pow_left₀ (abs_nonneg e) hE 2
  have H2 : (p.1+1)^2+1≤(μ+3)^2 := by
    have H := pow_le_pow_left₀ (by positivity : 0≤p.1+1) (show p.1+1≤μ+2 by linarith) 2
    nlinarith
  have H3 : ‖reported p-effective p‖^2≤((μ+3)^2*p.2.2*R)^2 := by
    rw [hnorm]
    rw [sq_abs] at H1
    have H := mul_le_mul H2 H1 (sq_nonneg _) (sq_nonneg _)
    convert H using 1 <;> ring
  exact le_of_pow_le_pow_left₀ (by decide : (2:ℕ)≠0) (by positivity) H3

theorem margin_bound {μ : ℝ} (hμ : 0<μ) {p : Label} (hp : valid p) (hr : ‖effective p-truth μ‖≤1) :
    p.2.2≤(μ+3)*‖effective p-truth μ‖+sqrt ‖effective p-truth μ‖ := by
  let R := ‖effective p-truth μ‖
  let d := (effectiveChart p.1 p.2.1 p.2.2).2.1
  let s := p.2.1*p.2.2
  obtain ⟨hm,hd,hs⟩ := coord (μ:=μ) p
  change |d|≤R at hd
  change |s|≤R at hs
  have hm' : p.1≤μ+1 := by linarith [(abs_le.mp hm).2]
  have ht := hp.2.2.1
  have hu := hp.2.1
  have hM := hp.1
  have he : p.2.1-p.2.2=d+(p.1+1)*s := by unfold d s effectiveChart; ring
  have hdiff : |p.2.1-p.2.2|≤(μ+3)*R := by
    rw [he]
    refine (abs_add_le _ _).trans ?_
    rw [abs_mul,abs_of_pos (by positivity : 0<p.1+1)]
    have H := mul_le_mul (by linarith : p.1+1≤μ+2) hs (abs_nonneg _) (by positivity)
    linarith only [hd,H]
  exact (BetaBinomialPoissonEffective.cancelling_size_bound hu ht).1.trans
    (add_le_add hdiff (sqrt_le_sqrt ((le_abs_self _).trans hs)))

theorem reported_limit {μ : ℝ} (hμ : 0<μ) (s : IIDSample P (poissonMeasure μ.toNNReal))
    (fit : ℕ→Ω→ProbabilityMeasure ℕ) (z : EstimatorSequence Ω Label)
    (hz : ∀ n w,Represents (z.estimate n w) (fit n w) ∨ ¬good (fit n w))
    (hfit : Tendsto (fun n ↦ P {w | ¬IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w))
      model (fit n w)}) atTop (𝓝 0)) :
    TendstoInDistribution (rootNError (fun n w ↦ reported (z.estimate n w)) (truth μ))
      atTop projection (fun _ ↦ P) (multivariateGaussian 0 (Jmat μ)⁻¹) := by
  let Y := rootNError (fun n w ↦ effective (z.estimate n w)) (truth μ)
  let W := rootNError (fun n w ↦ reported (z.estimate n w)) (truth μ)
  have H := mle_limit hμ s fit z hz hfit
  have hW : ∀ n,AEMeasurable (W n) P := by
    intro n
    have hc : Continuous reported := by
      unfold reported
      apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp
      apply continuous_pi
      intro i; fin_cases i <;> simp <;> fun_prop
    exact (((hc.measurable.comp (z.measurable_estimate n)).sub_const _).const_smul (sqrt (n:ℝ))).aemeasurable
  apply limit_of_sub_tendstoInMeasure H hW
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  have ht := rootN_tight hμ s fit z.estimate hz hfit
  have hg := Disc2BBinomPoissonModel.good_event (show 0<μ.toNNReal by positivity) s fit hfit
  refine tendsto_order.2 ⟨fun _ h ↦ Eventually.of_forall fun _ ↦ h.trans_le bot_le,?_⟩
  intro η hη
  have hη2 : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨R,hR,hRt⟩ := ht (η/2) hη2
  let f n := R/scale n
  have hf : Tendsto f atTop (𝓝 0) := tendsto_const_nhds.div_atTop scale_tendsto
  have hF : Tendsto (fun n ↦ (μ+3)^2*((μ+3)*f n+sqrt (f n))*R) atTop (𝓝 0) := by
    have Hf := ((hf.const_mul (μ+3)).add (continuous_sqrt.continuousAt.tendsto.comp hf)).const_mul ((μ+3)^2*R)
    convert Hf using 1
    · funext n; simp only [Function.comp_apply]; ring
    · simp
  filter_upwards [hRt,hg.eventually (Iio_mem_nhds hη2),eventually_gt_atTop (0:ℕ),
    hf.eventually (Iio_mem_nhds (show (0:ℝ)<1 by norm_num)),hF.eventually (Iio_mem_nhds hε)] with n htail hbad hn hf1 hsmall
  refine (measure_mono (t:={w | R<‖Y n w‖}∪{w | ¬good (fit n w)}) ?_).trans_lt
    ((measure_union_le _ _).trans_lt ((ENNReal.add_lt_add htail hbad).trans_eq (ENNReal.add_halves _)))
  intro w hw
  by_contra hh
  simp only [mem_union,not_or,mem_setOf_eq,not_lt,not_not] at hh
  let p := z.estimate n w
  have hp := (hz n w).resolve_right (not_not_intro hh.2)
  have he : ‖Y n w‖=scale n*‖effective p-truth μ‖ := by
    unfold Y rootNError
    rw [← scale_eq hn,norm_smul,Real.norm_of_nonneg (scale_pos n).le]
  have hR' : ‖effective p-truth μ‖≤f n := by
    apply (le_div_iff₀ (scale_pos n)).mpr
    rw [mul_comm,← he]
    exact hh.1
  have hR1 : ‖effective p-truth μ‖≤1 := hR'.trans hf1.le
  have hdiff : ‖W n w-Y n w-0‖=scale n*‖reported p-effective p‖ := by
    unfold W Y rootNError
    rw [← scale_eq hn,sub_zero,← smul_sub,sub_sub_sub_cancel_right,norm_smul,Real.norm_of_nonneg (scale_pos n).le]
  have ht' := (margin_bound hμ hp.1 hR1).trans (add_le_add
    (mul_le_mul_of_nonneg_left hR' (by positivity)) (sqrt_le_sqrt hR'))
  have hd := report_error hμ hp.1 hR1
  change ε≤‖W n w-Y n w-0‖ at hw
  rw [hdiff] at hw
  have H' := mul_le_mul_of_nonneg_left hd (scale_pos n).le
  have H'' : scale n*((μ+3)^2*p.2.2*‖effective p-truth μ‖)≤(μ+3)^2*((μ+3)*f n+sqrt (f n))*R := by
    rw [show scale n*((μ+3)^2*p.2.2*‖effective p-truth μ‖)=(μ+3)^2*p.2.2*(scale n*‖effective p-truth μ‖) by ring,← he]
    have hf0 : 0≤f n := div_nonneg hR (scale_pos n).le
    exact mul_le_mul (mul_le_mul_of_nonneg_left ht' (sq_nonneg _)) hh.1 (norm_nonneg _) (by positivity)
  exact (not_lt_of_ge hw) ((H'.trans H'').trans_lt hsmall)


#print axioms reported_limit
#print axioms mle_limit
#print axioms approximate_fit
end Asymptotics.Disc2BBinomPoissonLimit
end
