module

public import Asymptotics.Families.GEVNegativeHessian
public import Asymptotics.Families.GEVNegativeInformation

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory Real

namespace Asymptotics.GEVRegular.Negative

@[expose] noncomputable def weight (a x : ℝ) : ℝ :=
  1+x+(min (x/2) (a/4))⁻¹

theorem weight_ge {a x : ℝ} (ha : 0<a) (hx : 0<x) :
    1≤weight a x ∧ x≤weight a x ∧ (min (x/2) (a/4))⁻¹≤weight a x := by
  have hc : 0<min (x/2) (a/4) := lt_min (by positivity) (by positivity)
  unfold weight
  exact ⟨by linarith [inv_nonneg.mpr hc.le],by linarith [inv_nonneg.mpr hc.le],by linarith⟩

/-- In contrast to light-edge proofs, the envelope uses precisely the
second inverse-distance moment. The polynomial right-tail factor is
harmless since the inverse cutoff is constant there. -/
theorem weight_integrable {a k : ℝ} (ha : 0<a) (hk : k< -2) (N : ℕ) :
    Integrable (fun x ↦ (1+x)^N*(weight a x)^2) (Endpoint.GEV.distanceLaw a (-k)) := by
  let ν := Endpoint.GEV.distanceLaw a (-k)
  let := Endpoint.GEV.distanceLaw_probability (α:= -k) ha
  have hi := Endpoint.GEV.distance_power_integrable (β:=(-2:ℝ)) ha
    (show 1< -k by linarith) (by linarith)
  have hj := Endpoint.GEV.distance_power_integrable (β:=((N+2:ℕ):ℝ)) ha
    (show 1< -k by linarith) (by linarith [Nat.cast_nonneg (α:=ℝ) (N+2)])
  have hi' : Integrable (fun x : ℝ ↦ (x⁻¹)^2) ν := by
    apply hi.congr
    filter_upwards [(Endpoint.GEV.edgeLaw ha (show 0< -k by linarith)).distance_pos] with x hx
    rw [Real.rpow_neg hx.le,Real.rpow_two,inv_pow]
  have hj' : Integrable (fun x : ℝ ↦ x^(N+2)) ν := by
    simpa only [Real.rpow_natCast] using hj
  let C := (3+4/a)^2*2^(N+2)
  apply (((integrable_const (1:ℝ)).add hi').add hj').const_mul C |>.mono'
    (by unfold weight; fun_prop)
  filter_upwards [(Endpoint.GEV.edgeLaw ha (show 0< -k by linarith)).distance_pos] with x hx
  have hcut : (min (x/2) (a/4))⁻¹≤2/x+4/a := by
    rcases le_or_gt (x/2) (a/4) with h|h
    · rw [min_eq_left h,inv_div]
      linarith [div_nonneg (by norm_num : (0:ℝ)≤4) ha.le]
    · rw [min_eq_right h.le,inv_div]
      linarith [div_nonneg (by norm_num : (0:ℝ)≤2) hx.le]
  have hwi := (weight_ge ha hx).1
  rw [norm_of_nonneg (by positivity : 0≤(1+x)^N*(weight a x)^2)]
  by_cases h : x≤1
  · have hxI : 1≤x⁻¹ := one_le_inv₀ hx |>.mpr h
    have hw : weight a x≤(4+4/a)*x⁻¹ := by
      unfold weight
      rw [show 2/x=2*x⁻¹ by ring] at hcut
      nlinarith [mul_le_mul_of_nonneg_left hxI (show 0≤4/a by positivity)]
    have hp := pow_le_pow_left₀ (show 0≤1+x by positivity) (show 1+x≤2 by linarith) N
    have hs := pow_le_pow_left₀ (zero_le_one.trans hwi) hw 2
    have hh := mul_le_mul hp hs (sq_nonneg _) (by positivity : 0≤(2:ℝ)^N)
    rw [mul_pow] at hh
    have hC : (2:ℝ)^N*(4+4/a)^2≤C := by
      unfold C
      rw [pow_add]
      have H : (4+4/a)^2≤(3+4/a)^2*2^2 := by nlinarith [div_nonneg (by norm_num : (0:ℝ)≤4) ha.le]
      nlinarith [mul_le_mul_of_nonneg_left H (pow_nonneg (by norm_num : (0:ℝ)≤2) N)]
    calc
      _≤(2:ℝ)^N*((4+4/a)^2*(x⁻¹)^2) := hh
      _≤C*(x⁻¹)^2 := by nlinarith only [mul_le_mul_of_nonneg_right hC (sq_nonneg x⁻¹)]
      _≤_ := by
        change C*(x⁻¹)^2≤C*(1+(x⁻¹)^2+x^(N+2))
        apply mul_le_mul_of_nonneg_left _ (by dsimp [C]; positivity)
        linarith [pow_nonneg hx.le (N+2)]
  · have hx1 : 1≤x := (lt_of_not_ge h).le
    have hxI : x⁻¹≤1 := inv_le_one_of_one_le₀ hx1
    have hw : weight a x≤(4+4/a)*x := by
      unfold weight
      rw [show 2/x=2*x⁻¹ by ring] at hcut
      nlinarith [mul_le_mul_of_nonneg_left hx1 (show 0≤4/a by positivity)]
    have hp := pow_le_pow_left₀ (show 0≤1+x by positivity) (show 1+x≤2*x by linarith) N
    have hs := pow_le_pow_left₀ (zero_le_one.trans hwi) hw 2
    have hh := mul_le_mul hp hs (sq_nonneg _) (by positivity : 0≤(2*x)^N)
    have hC : (2:ℝ)^N*(4+4/a)^2≤C := by
      unfold C
      rw [pow_add]
      have H : (4+4/a)^2≤(3+4/a)^2*2^2 := by nlinarith [div_nonneg (by norm_num : (0:ℝ)≤4) ha.le]
      nlinarith [mul_le_mul_of_nonneg_left H (pow_nonneg (by norm_num : (0:ℝ)≤2) N)]
    calc
      _≤(2*x)^N*((4+4/a)*x)^2 := hh
      _=((2:ℝ)^N*(4+4/a)^2)*x^(N+2) := by rw [mul_pow,mul_pow,pow_add]; ring
      _≤C*x^(N+2) := mul_le_mul_of_nonneg_right hC (pow_nonneg hx.le _)
      _≤_ := by
        change C*x^(N+2)≤C*(1+(x⁻¹)^2+x^(N+2))
        apply mul_le_mul_of_nonneg_left _ (by dsimp [C]; positivity)
        linarith [sq_nonneg x⁻¹]

theorem log_gap_bounds {a k m M : ℝ} (ha : 0<a) (hk : k< -2)
    (hm : 0<m) (hM : m≤M) :
    ∃ C>0, ∀ {x : ℝ}, 0<x → ∀ p v : Param, |p.2.1|≤1 →
      m≤p.2.2 → p.2.2≤M → |v.2.1|≤1 → |v.2.2|≤1 →
      |majorantLogGap (k,0,a) x p|≤C*weight a x ∧
      |majorantLogGapD (k,0,a) x p v|≤C*weight a x ∧
      |majorantLogGapDD (k,0,a) x p v|≤C*(weight a x)^2 := by
  let C := (1+a/4)/m+1/m+2*M+2+m⁻¹+16+(m⁻¹)^2
  have hM0 := hm.trans_le hM
  have hC : 0<C := by dsimp [C]; positivity
  refine ⟨C,hC,?_⟩
  intro x hx p v hnear hs hs' hvμ hvσ
  let c := cutoff (k,0,a) x
  let g := majorantGap (k,0,a) x p
  let T := weight a x
  have hc : 0<c := cutoff_pos ⟨hk,ha⟩ hx
  have hg : 0<g := gap_pos hc _
  have hs0 := hm.trans_le hs
  obtain ⟨hT,hxT,hcT⟩ := weight_ge ha hx
  have hcT' : c⁻¹≤T := by simpa [c,cutoff,Frechet.cutoff,T] using hcT
  obtain ⟨hgl,hgu,_⟩ := boundedGap_bounds hc (x-p.2.1)
  have hgI : g⁻¹≤2*T := by
    have hh := (inv_le_inv₀ hg (by positivity : 0<c/2)).mpr hgl
    rw [inv_div,div_eq_mul_inv] at hh
    linarith
  have hgu' : g≤x+1+a/4 := by
    change g≤max c (x-p.2.1) at hgu
    apply hgu.trans
    apply max_le
    · have hh : c≤a/4 := min_le_right _ _
      linarith
    · linarith [(abs_le.mp hnear).1]
  have hratio : g/p.2.2≤( (1+a/4)/m+1/m)*T := by
    rw [div_eq_mul_inv]
    have hh := mul_le_mul hgu' ((inv_le_inv₀ hs0 hm).mpr hs)
      (inv_nonneg.mpr hs0.le) (by positivity : 0≤x+1+a/4)
    have h₁ := mul_le_mul_of_nonneg_left hT (show 0≤(1+a/4)/m by positivity)
    have h₂ := mul_le_mul_of_nonneg_left hxT (inv_nonneg.mpr hm.le)
    simp only [div_eq_mul_inv] at h₁ h₂ ⊢
    nlinarith
  have hratioInv : (g/p.2.2)⁻¹≤2*M*T := by
    rw [inv_div,div_eq_mul_inv]
    nlinarith only [mul_le_mul hs' hgI (inv_nonneg.mpr hg.le) hM0.le]
  have hL : |majorantLogGap (k,0,a) x p|≤((1+a/4)/m+1/m+2*M)*T := by
    unfold majorantLogGap
    rw [← Real.log_div hg.ne' hs0.ne']
    have hh := Frechet.abs_log_le_ratio (div_pos hg hs0)
    linarith
  have hgd : |majorantGapD (k,0,a) x p v|≤1 := by
    unfold majorantGapD
    rw [abs_mul,abs_neg]
    exact (mul_le_mul hvμ (boundedGapD_bound _ _) (abs_nonneg _) zero_le_one).trans_eq (one_mul _)
  have hgdd : |majorantGapDD (k,0,a) x p v|≤6/c := by
    unfold majorantGapDD
    rw [abs_mul,abs_of_nonneg (sq_nonneg _)]
    have hh : v.2.1^2≤1 := by simpa [sq_abs] using pow_le_pow_left₀ (abs_nonneg _) hvμ 2
    exact (mul_le_mul hh (boundedGapDD_bound hc _) (abs_nonneg _) zero_le_one).trans_eq (one_mul _)
  have hD : |majorantGapD (k,0,a) x p v/g|≤2*T := by
    rw [abs_div,abs_of_pos hg,div_eq_mul_inv]
    exact (mul_le_mul hgd hgI (inv_nonneg.mpr hg.le) zero_le_one).trans_eq (one_mul _)
  have hDD : |majorantGapDD (k,0,a) x p v/g|≤12*T^2 := by
    rw [abs_div,abs_of_pos hg,div_eq_mul_inv]
    have hh := mul_le_mul hgdd hgI (inv_nonneg.mpr hg.le) (by positivity : 0≤6/c)
    have h' := mul_le_mul_of_nonneg_right hcT' (show 0≤12*T by linarith)
    rw [div_eq_mul_inv] at hh
    nlinarith only [hh,h']
  have hS : |v.2.2/p.2.2|≤m⁻¹ := by
    rw [abs_div,abs_of_pos hs0,div_eq_mul_inv]
    exact (mul_le_mul hvσ ((inv_le_inv₀ hs0 hm).mpr hs) (inv_nonneg.mpr hs0.le) zero_le_one).trans_eq (one_mul _)
  have hL1 : |majorantLogGapD (k,0,a) x p v|≤(2+m⁻¹)*T := by
    unfold majorantLogGapD
    change |_ - _|≤_
    have hh := abs_sub (majorantGapD (k,0,a) x p v/g) (v.2.2/p.2.2)
    nlinarith [mul_le_mul_of_nonneg_left hT (inv_nonneg.mpr hm.le)]
  have hL2 : |majorantLogGapDD (k,0,a) x p v|≤(16+(m⁻¹)^2)*T^2 := by
    unfold majorantLogGapDD
    have h₁ := abs_add_le (majorantGapDD (k,0,a) x p v/g-(majorantGapD (k,0,a) x p v/g)^2)
      ((v.2.2/p.2.2)^2)
    have h₂ := abs_sub (majorantGapDD (k,0,a) x p v/g) ((majorantGapD (k,0,a) x p v/g)^2)
    rw [abs_of_nonneg (sq_nonneg (v.2.2/p.2.2))] at h₁
    rw [abs_of_nonneg (sq_nonneg (majorantGapD (k,0,a) x p v/g))] at h₂
    have h₃ := pow_le_pow_left₀ (abs_nonneg _) hD 2
    have h₄ := pow_le_pow_left₀ (abs_nonneg _) hS 2
    rw [sq_abs,mul_pow] at h₃
    rw [sq_abs] at h₄
    have hT2 : 1≤T^2 := one_le_pow₀ hT
    nlinarith only [h₁,h₂,h₃,h₄,hDD,mul_le_mul_of_nonneg_left hT2 (sq_nonneg m⁻¹)]
  refine ⟨hL.trans ?_,hL1.trans ?_,hL2.trans ?_⟩
  · apply mul_le_mul_of_nonneg_right _ (zero_le_one.trans hT)
    dsimp [C]
    linarith [inv_nonneg.mpr hm.le,sq_nonneg m⁻¹]
  · apply mul_le_mul_of_nonneg_right _ (zero_le_one.trans hT)
    dsimp [C]
    linarith [hM0.le,div_nonneg (show 0≤1+a/4 by positivity) hm.le,div_nonneg (show 0≤(1:ℝ) by norm_num) hm.le,inv_nonneg.mpr hm.le,sq_nonneg m⁻¹]
  · apply mul_le_mul_of_nonneg_right _ (sq_nonneg _)
    dsimp [C]
    linarith [hM0.le,div_nonneg (show 0≤1+a/4 by positivity) hm.le,div_nonneg (show 0≤(1:ℝ) by norm_num) hm.le,inv_nonneg.mpr hm.le]

theorem exponent_bound {a k m M : ℝ} (ha : 0<a) (hk : k< -2)
    (hm : 0<m) (hM : m≤M) :
    ∃ C>0, ∃ N : ℕ, ∀ {x : ℝ}, 0<x → ∀ p : Param, |p.2.1|≤1 →
      m≤ -p.1 → -p.1≤M → m≤p.2.2 →
      Real.exp (majorantExponent (k,0,a) x p)≤C*(1+x)^N := by
  obtain ⟨N,hN⟩ := exists_nat_ge M
  let B := max 1 ((2+a/4)/m)
  let C := B^N
  have hB : 1≤B := le_max_left _ _
  have hB0 : 0<B := zero_lt_one.trans_le hB
  refine ⟨C,by dsimp [C]; positivity,N,?_⟩
  intro x hx p hnear hkL hkU hs
  let c := cutoff (k,0,a) x
  let g := majorantGap (k,0,a) x p
  have hc : 0<c := cutoff_pos ⟨hk,ha⟩ hx
  have hg : 0<g := gap_pos hc _
  have hscale := hm.trans_le hs
  obtain ⟨_,hgu,_⟩ := boundedGap_bounds hc (x-p.2.1)
  have hgU : g≤x+1+a/4 := by
    change g≤max c (x-p.2.1) at hgu
    apply hgu.trans
    apply max_le
    · have h : c≤a/4 := min_le_right _ _
      linarith
    · linarith [(abs_le.mp hnear).1]
  have hratio : g/p.2.2≤B*(1+x) := by
    apply (div_le_iff₀ hscale).mpr
    have hb : 2+a/4≤B*m := (div_le_iff₀ hm).mp (le_max_right _ _)
    have h := mul_le_mul_of_nonneg_right hb (show 0≤1+x by positivity)
    have h' := mul_le_mul_of_nonneg_left hs (show 0≤B*(1+x) by positivity)
    nlinarith
  have he : Real.exp (majorantExponent (k,0,a) x p)=(g/p.2.2)^(-p.1) := by
    unfold majorantExponent majorantLogGap
    change Real.exp (-p.1*(Real.log g-Real.log p.2.2))=_
    rw [Real.rpow_def_of_pos (div_pos hg hscale),Real.log_div hg.ne' hscale.ne']
    congr 1
    ring
  rw [he]
  by_cases h : g/p.2.2≤1
  · exact (Real.rpow_le_one (div_nonneg hg.le hscale.le) h (hm.trans_le hkL).le).trans
      (one_le_mul_of_one_le_of_one_le (one_le_pow₀ hB) (one_le_pow₀ (by linarith)))
  · have hh := Real.rpow_le_rpow_of_exponent_le (le_of_not_ge h) (hkU.trans hN)
    rw [Real.rpow_natCast] at hh
    exact hh.trans ((pow_le_pow_left₀ (div_nonneg hg.le hscale.le) hratio N).trans_eq (by rw [mul_pow]))

/-- An integrable absolute Hessian bound on the full fixed ball in the
negative-shape chart, with no restriction on competitor feasibility. -/
theorem majorantHessian_envelope {a k m M : ℝ} (ha : 0<a) (hk : k< -2)
    (hm : 0<m) (hM : m≤M) :
    ∃ E : ℝ→ℝ, Integrable E (Endpoint.GEV.distanceLaw a (-k)) ∧
      ∀ᵐ x ∂Endpoint.GEV.distanceLaw a (-k), ∀ p v : Param, |p.2.1|≤1 →
        m≤ -p.1 → -p.1≤M → m≤p.2.2 → p.2.2≤M →
        |v.1|≤1 → |v.2.1|≤1 → |v.2.2|≤1 →
        |majorantHessianD (k,0,a) x p v|≤E x := by
  obtain ⟨B,hB,hLB⟩ := log_gap_bounds ha hk hm hM
  obtain ⟨C,hC,N,hEC⟩ := exponent_bound ha hk hm hM
  have hM0 := hm.trans_le hM
  let D := B+M*B
  let F := 2*B+M*B
  let K := 2*(m⁻¹)^2+2*B+(1+M)*B+C*(F+D^2)
  have hD : 0<D := by unfold D; positivity
  have hF : 0<F := by unfold F; positivity
  have hK : 0<K := by unfold K; positivity
  refine ⟨fun x ↦ K*((1+x)^N*(weight a x)^2),
    (weight_integrable ha hk N).const_mul K,?_⟩
  filter_upwards [(Endpoint.GEV.edgeLaw ha (show 0< -k by linarith)).distance_pos] with x hx
  intro p v hnear hkL hkU hs hs' hv hvμ hvσ
  let T := weight a x
  let U := (1+x)^N
  have hT : 1≤T := (weight_ge ha hx).1
  have hT0 : 0≤T := zero_le_one.trans hT
  have hT2 : 1≤T^2 := one_le_pow₀ hT
  have hT12 : T≤T^2 := by nlinarith
  have hU : 1≤U := one_le_pow₀ (by linarith)
  have hU0 : 0≤U := zero_le_one.trans hU
  obtain ⟨hL,hL1,hL2⟩ := hLB hx p v hnear hs hs' hvμ hvσ
  have hExp := hEC hx p hnear hkL hkU hs
  have hkp : p.1<0 := by linarith
  have hW1 : |majorantExponentD (k,0,a) x p v|≤D*T := by
    unfold majorantExponentD
    apply (abs_sub _ _).trans
    rw [abs_mul,abs_mul,abs_neg,abs_of_neg hkp]
    have h1 := mul_le_mul hv hL (abs_nonneg _) zero_le_one
    have h2 := mul_le_mul hkU hL1 (abs_nonneg _) hM0.le
    unfold D
    nlinarith only [h1,h2]
  have hW2 : |majorantExponentDD (k,0,a) x p v|≤F*T^2 := by
    unfold majorantExponentDD
    apply (abs_sub _ _).trans
    rw [abs_mul,abs_mul,abs_mul,abs_of_nonpos (by norm_num : (-2:ℝ)≤0),abs_of_neg hkp]
    norm_num
    have h1 := mul_le_mul hv (hL1.trans (mul_le_mul_of_nonneg_left hT12 hB.le)) (abs_nonneg _) zero_le_one
    have h2 := mul_le_mul hkU hL2 (abs_nonneg _) hM0.le
    unfold F
    nlinarith only [h1,h2]
  have hW1sq : (majorantExponentD (k,0,a) x p v)^2≤D^2*T^2 := by
    have h := pow_le_pow_left₀ (abs_nonneg _) hW1 2
    rw [sq_abs,mul_pow] at h
    exact h
  have hQ : |majorantExponentDD (k,0,a) x p v+(majorantExponentD (k,0,a) x p v)^2|≤(F+D^2)*T^2 := by
    apply (abs_add_le _ _).trans
    rw [abs_of_nonneg (sq_nonneg (majorantExponentD (k,0,a) x p v))]
    nlinarith only [hW2,hW1sq]
  have hinv (a b : ℝ) (ha : |a|≤1) (hb : m≤|b|) : (a/b)^2≤(m⁻¹)^2 := by
    have hbp := hm.trans_le hb
    have h : |a/b|≤m⁻¹ := by
      rw [abs_div,div_eq_mul_inv]
      exact (mul_le_mul ha ((inv_le_inv₀ hbp hm).mpr hb) (inv_nonneg.mpr hbp.le)
        zero_le_one).trans_eq (one_mul _)
    simpa [sq_abs] using pow_le_pow_left₀ (abs_nonneg _) h 2
  have h1 := hinv v.1 p.1 hv (by rwa [abs_of_neg hkp])
  have h2 := hinv v.2.2 p.2.2 hvσ (by rwa [abs_of_pos (hm.trans_le hs)])
  have h3 : |2*v.1*majorantLogGapD (k,0,a) x p v|≤2*B*T^2 := by
    rw [abs_mul,abs_mul,abs_of_nonneg (by norm_num : 0≤(2:ℝ))]
    have h := mul_le_mul hv (hL1.trans (mul_le_mul_of_nonneg_left hT12 hB.le)) (abs_nonneg _) zero_le_one
    nlinarith only [h]
  have h4 : |(1+p.1)*majorantLogGapDD (k,0,a) x p v|≤(1+M)*B*T^2 := by
    rw [abs_mul]
    have h : |1+p.1|≤1+M := (abs_add_le _ _).trans (by rw [abs_one,abs_of_neg hkp]; linarith)
    have hh := mul_le_mul h hL2 (abs_nonneg _) (by positivity : 0≤1+M)
    nlinarith only [hh]
  have h5 : |Real.exp (majorantExponent (k,0,a) x p)*
      (majorantExponentDD (k,0,a) x p v+(majorantExponentD (k,0,a) x p v)^2)|≤C*(F+D^2)*(U*T^2) := by
    rw [abs_mul,abs_of_pos (Real.exp_pos _)]
    have hh := mul_le_mul hExp hQ (abs_nonneg _) (by positivity : 0≤C*U)
    nlinarith only [hh]
  let A := (v.1/p.1)^2
  let B' := (v.2.2/p.2.2)^2
  let C' := 2*v.1*majorantLogGapD (k,0,a) x p v
  let D' := (1+p.1)*majorantLogGapDD (k,0,a) x p v
  let E' := Real.exp (majorantExponent (k,0,a) x p)*
    (majorantExponentDD (k,0,a) x p v+(majorantExponentD (k,0,a) x p v)^2)
  have htriA := abs_add_le (-A) B'
  have htriB := abs_sub (-A+B') C'
  have htriC := abs_sub (-A+B'-C') D'
  have htriD := abs_sub (-A+B'-C'-D') E'
  rw [abs_neg,abs_of_nonneg (show 0≤A from sq_nonneg _),abs_of_nonneg (show 0≤B' from sq_nonneg _)] at htriA
  have hsum : |-A+B'-C'-D'-E'|≤A+B'+|C'|+|D'|+|E'| := by linarith only [htriA,htriB,htriC,htriD]
  change |-A+B'-C'-D'-E'|≤K*(U*T^2)
  apply hsum.trans
  change A≤(m⁻¹)^2 at h1
  change B'≤(m⁻¹)^2 at h2
  change |C'|≤2*B*T^2 at h3
  change |D'|≤(1+M)*B*T^2 at h4
  change |E'|≤C*(F+D^2)*(U*T^2) at h5
  have hprod : T^2≤U*T^2 := by nlinarith [mul_le_mul_of_nonneg_right hU (sq_nonneg T)]
  have hp1 := hT2.trans hprod
  unfold K
  nlinarith only [h1,h2,h3,h4,h5,
    mul_le_mul_of_nonneg_left hp1 (sq_nonneg (m⁻¹)),
    mul_le_mul_of_nonneg_left hprod (show 0≤2*B by positivity),
    mul_le_mul_of_nonneg_left hprod (show 0≤(1+M)*B by positivity)]

end Asymptotics.GEVRegular.Negative
end
