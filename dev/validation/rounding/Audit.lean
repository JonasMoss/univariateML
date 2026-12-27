import UnivariateML.Family.DoubleParetoScaleCheck
import UnivariateML.Family.DoubleParetoRateCheck
import UnivariateML.Family.GompertzHazardCheck
import UnivariateML.Family.GompertzGrowthCheck
import UnivariateML.Family.LogTransformCheck
import UnivariateML.Family.LogSeriesCheck
import UnivariateML.Family.DigammaBounds
import UnivariateML.Family.GammaProfiles
import UnivariateML.Family.GammaCheck
import UnivariateML.Family.BetaCheck
import UnivariateML.Family.BetaTransferCheck
import UnivariateML.Family.TrGammaCheck
import UnivariateML.Family.PowerGammaExact
import UnivariateML.Family.BurrRateCheck
import UnivariateML.Family.GammaCollapse
import UnivariateML.Family.InverseCheck
import UnivariateML.Family.UniformCheck
import UnivariateML.Family.ParetoPowerCheck
import UnivariateML.Family.LomaxHeldCheck
import UnivariateML.Family.InvParetoCheck
import UnivariateML.Family.ParetoIICheck
import UnivariateML.Family.CMBCheck
import UnivariateML.Family.UrnCheck
import UnivariateML.Family.UrnPopulationCheck
import UnivariateML.Family.ExtremeValueCheck
import UnivariateML.Family.BBinomTrials
import UnivariateML.Family.ShiftedGompertzCheck
import UnivariateML.Family.GEDLocationCheck
import UnivariateML.Family.GammaPrimitive
import UnivariateML.Family.GammaRatioShift
import UnivariateML.Family.GammaRatioCheck
import UnivariateML.Family.SkewGammaCheck
import UnivariateML.Family.SGEDLaplaceCheck
import UnivariateML.Family.SGEDPowerCheck
import UnivariateML.Family.GEDLossBox
import UnivariateML.Family.GEDScaleCheck
import UnivariateML.Family.GEDJointCheck
import UnivariateML.Family.GEDMedianCheck
import UnivariateML.Family.GEDNormal
import UnivariateML.Family.GenGammaLocationCheck
import UnivariateML.Family.PowerLocationZero
import UnivariateML.Family.GEDKnotCheck
import UnivariateML.Family.GEDHalfCheck
import UnivariateML.Family.GenGammaScaleCheck
import UnivariateML.Family.GenGammaProfile
import UnivariateML.Family.GenGammaJointCheck
import UnivariateML.Family.GPDCheck
import UnivariateML.Family.TriangularCheck
import UnivariateML.Family.TukeyCheck
import UnivariateML.Family.CMPCheck
import UnivariateML.Family.YuleSimonCheck
import UnivariateML.Family.ZetaCheck
import UnivariateML.Family.LomaxMidpoint
import UnivariateML.Family.KumaraswamyOverflow
import UnivariateML.Family.KumaraswamyCheck
import UnivariateML.Family.NegBinomialCut
import UnivariateML.Family.PigCut
import UnivariateML.Family.PigProfile
import UnivariateML.Family.PigJoint
import UnivariateML.Family.AsymmetricCounts
import UnivariateML.Family.AsymmetricRank
import UnivariateML.Family.AsymmetricScaledPair
import UnivariateML.Family.AsymmetricHuge
import UnivariateML.Family.AsymmetricProfile
import UnivariateML.Family.AsymmetricTailProfile
import UnivariateML.Family.AsymmetricBalanced
import UnivariateML.Family.HuberCheck
import UnivariateML.Family.GompertzScaledCheck
import UnivariateML.Family.CauchyDiskCheck
import UnivariateML.Family.PortableRational
import UnivariateML.Family.CauchyDisk
import UnivariateML.Family.AsymmetricLevels
import UnivariateML.Family.AsymmetricPairOverflow
import UnivariateML.Family.CauchyChord
import UnivariateML.Family.HuberActive
import UnivariateML.Family.AsymmetricLogisticCheck
import UnivariateML.Family.GompertzCheck
import UnivariateML.Family.AsymmetricLogisticBracket
import UnivariateML.Family.StudentScaleCheck
import UnivariateML.Family.StudentSkewCheck
import UnivariateML.Family.FatigueSearch
import UnivariateML.Family.Huber
import UnivariateML.Family.ScaledCheck
import UnivariateML.Family.PortableExact
import UnivariateML.Generic.NativeWord
import UnivariateML.Family.ExactCapacity
import UnivariateML.Family.Certificate
import UnivariateML.Family.HeldCheck
import UnivariateML.Family.LogLogisticCheck
import UnivariateML.Family.GumbelCheck
import UnivariateML.Family.FrechetCheck
import UnivariateML.Family.WeibullCheck
import UnivariateML.Family.DiscreteLaplaceFit
import UnivariateML.Family.NegBinomialFit
import UnivariateML.Family.LaplaceFit
import UnivariateML.Family.CountFit
import UnivariateML.Family.PositiveFit
import UnivariateML.Family.HalfNormalFit
import UnivariateML.Family.NormalHeldFit
import UnivariateML.Family.NormalDistance
import UnivariateML.Generic.ScalarFit
import UnivariateML.Family.NormalFit
import UnivariateML.Family.NormalCapacity
import UnivariateML.Generic.FixedProduct
import UnivariateML.Generic.FixedMagnitude
import UnivariateML.Generic.Binary64Search
import UnivariateML.Family.WeibullRounding
import UnivariateML.Family.NormalRounding

#print axioms UnivariateML.Generic.Rounding.bracket
#print axioms UnivariateML.Generic.Rounding.residual
#print axioms UnivariateML.Generic.Rounding.increasing
#print axioms UnivariateML.Generic.Rounding.decreasing
#print axioms UnivariateML.Generic.Rounding.in_cell
#print axioms UnivariateML.Generic.RationalExp.reduced_correct
#print axioms UnivariateML.ScaledCheck.gumbel_correct
#print axioms UnivariateML.ScaledCheck.logistic_correct
#print axioms UnivariateML.Weibull.shape_certificate
#print axioms UnivariateML.Weibull.scale_mono
#print axioms UnivariateML.Weibull.joint_certificate
#print axioms UnivariateML.Generic.RationalExp.bounds_correct
#print axioms UnivariateML.Generic.RationalExp.log_correct
#print axioms UnivariateML.Generic.RationalExp.power_correct
#print axioms UnivariateML.Weibull.Check.accept_correct
#print axioms UnivariateML.Weibull.Check.check_correct
#print axioms UnivariateML.Weibull.at_maximum
#print axioms UnivariateML.Weibull.Check.interior
#print axioms UnivariateML.Weibull.Check.cast_rational
#print axioms UnivariateML.Weibull.Check.data_rational
#print axioms UnivariateML.Weibull.Check.bracket_correct
#print axioms UnivariateML.Gumbel.logLik_weibull
#print axioms UnivariateML.Gumbel.jointMLE
#print axioms UnivariateML.Gumbel.Check.check_correct
#print axioms UnivariateML.Frechet.Check.check_correct
#print axioms UnivariateML.Generic.ExactAccumulator.add_exact
#print axioms UnivariateML.Generic.ExactAccumulator.accumulate_exact
#print axioms UnivariateML.Generic.ExactAccumulator.total_exact
#print axioms UnivariateML.Generic.ExactAccumulator.moments
#print axioms UnivariateML.Generic.ExactAccumulator.prefer_upper
#print axioms UnivariateML.Generic.ExactAccumulator.linear_cell
#print axioms UnivariateML.Generic.ExactAccumulator.square_cell
#print axioms UnivariateML.Normal.joint_cells
#print axioms UnivariateML.Generic.Binary64.unpack
#print axioms UnivariateML.Generic.Binary64.parity
#print axioms UnivariateML.Generic.Binary64.successor
#print axioms UnivariateML.Generic.Binary64.midpoint
#print axioms UnivariateML.Generic.Binary64.overflow
#print axioms UnivariateML.Generic.Binary64.coord_bound
#print axioms UnivariateML.Generic.Binary64.cell_nearest
#print axioms UnivariateML.Generic.Binary64.signed_cell
#print axioms UnivariateML.Normal.joint_binary64

#print axioms UnivariateML.Generic.Binary64.Search.probe_bounds
#print axioms UnivariateML.Generic.Binary64.Search.loop_spec
#print axioms UnivariateML.Generic.Binary64.Search.run_spec
#print axioms UnivariateML.Generic.Binary64.Search.bracket_cell
#print axioms UnivariateML.Generic.Binary64.Search.sentinel_iff
#print axioms UnivariateML.Generic.Binary64.Search.overflow_iff
#print axioms UnivariateML.Generic.Binary64.Search.result_rounds

#print axioms UnivariateML.Generic.FixedMagnitude.carry_eq
#print axioms UnivariateML.Generic.FixedMagnitude.addAt_length
#print axioms UnivariateML.Generic.FixedMagnitude.addAt_valid
#print axioms UnivariateML.Generic.FixedMagnitude.addAt_zero
#print axioms UnivariateML.Generic.FixedMagnitude.addAt_no_overflow
#print axioms UnivariateML.Generic.FixedMagnitude.addAt_exact
#print axioms UnivariateML.Generic.FixedMagnitude.split_word
#print axioms UnivariateML.Generic.FixedMagnitude.deposit_exact
#print axioms UnivariateML.Generic.FixedMagnitude.compare_exact
#print axioms UnivariateML.Generic.FixedMagnitude.subWord_exact
#print axioms UnivariateML.Generic.FixedMagnitude.difference_exact

#print axioms UnivariateML.Generic.FixedProduct.cross_exact
#print axioms UnivariateML.Generic.FixedProduct.half_product
#print axioms UnivariateML.Generic.FixedProduct.product_exact
#print axioms UnivariateML.Generic.FixedProduct.partial_bounds
#print axioms UnivariateML.Generic.FixedProduct.terms_exact
#print axioms UnivariateML.Generic.FixedProduct.multiply_exact

#print axioms UnivariateML.Normal.Capacity.unpack_bounds
#print axioms UnivariateML.Normal.Capacity.cut_bound
#print axioms UnivariateML.Normal.Capacity.variance_order
#print axioms UnivariateML.Normal.Capacity.normal_bounds

#print axioms UnivariateML.Normal.scaled_sd
#print axioms UnivariateML.Normal.WordFit.range_bounds
#print axioms UnivariateML.Normal.WordFit.positive_iff
#print axioms UnivariateML.Normal.WordFit.encode_exact
#print axioms UnivariateML.Normal.WordFit.sparseMultiply_eq
#print axioms UnivariateML.Normal.WordFit.wordCmp_exact
#print axioms UnivariateML.Normal.WordFit.comparisons
#print axioms UnivariateML.Normal.WordFit.signs
#print axioms UnivariateML.Normal.WordFit.solve_correct
#print axioms UnivariateML.Normal.WordFit.exact_comparators
#print axioms UnivariateML.Normal.WordFit.fit_correct

#print axioms UnivariateML.Generic.ScalarFit.positive_word
#print axioms UnivariateML.Generic.ScalarFit.scaled_cmp
#print axioms UnivariateML.Generic.ScalarFit.search_correct
#print axioms UnivariateML.Generic.ScalarFit.ratio_correct
#print axioms UnivariateML.Generic.ScalarFit.root_correct

#print axioms UnivariateML.Normal.HeldFit.dist2_zero
#print axioms UnivariateML.Normal.HeldFit.rms_eq
#print axioms UnivariateML.Normal.HeldFit.coord_pos
#print axioms UnivariateML.Normal.HeldFit.rms_correct

#print axioms UnivariateML.Normal.HeldFit.fitMean_correct
#print axioms UnivariateML.Normal.HeldFit.fitSd_correct

#print axioms UnivariateML.HalfNormal.WordFit.heldSpread_correct
#print axioms UnivariateML.HalfNormal.WordFit.heldCenter_correct
#print axioms UnivariateML.HalfNormal.WordFit.fit_correct

#print axioms UnivariateML.PositiveFit.valid_iff
#print axioms UnivariateML.PositiveFit.exponential_correct
#print axioms UnivariateML.PositiveFit.rayleigh_correct
#print axioms UnivariateML.PositiveFit.rayleigh_no_overflow

#print axioms UnivariateML.CountFit.fit_correct
#print axioms UnivariateML.CountFit.domain_flag

#print axioms UnivariateML.CountFit.unique_of_mem
#print axioms UnivariateML.CountFit.below_overflow
#print axioms UnivariateML.CountFit.round_ratio
#print axioms UnivariateML.CountFit.rounded_nonneg
#print axioms UnivariateML.CountFit.one_point
#print axioms UnivariateML.CountFit.open_unit_iff
#print axioms UnivariateML.CountFit.rounded_le_one

#print axioms UnivariateML.Laplace.WordFit.distance_exact
#print axioms UnivariateML.Laplace.WordFit.scale_eq
#print axioms UnivariateML.Laplace.WordFit.fit_correct

#print axioms UnivariateML.NegBinomial.WordFit.fit_correct
#print axioms UnivariateML.NegBinomial.WordFit.domain_flag

#print axioms UnivariateML.DiscreteLaplace.WordFit.exact_cmp
#print axioms UnivariateML.DiscreteLaplace.WordFit.fit_correct
#print axioms UnivariateML.DiscreteLaplace.scale_spec

#print axioms UnivariateML.LocScaleInstances.logistic_deriv
#print axioms UnivariateML.Logistic.psi_strict
#print axioms UnivariateML.Logistic.psi_continuous
#print axioms UnivariateML.Logistic.scores
#print axioms UnivariateML.Logistic.bracket
#print axioms UnivariateML.Logistic.Bounds.correct
#print axioms UnivariateML.Logistic.Sym.reflection
#print axioms UnivariateML.Logistic.Sym.add_correct
#print axioms UnivariateML.Logistic.Sym.mul_correct
#print axioms UnivariateML.Logistic.Check.valid_correct
#print axioms UnivariateML.Logistic.Check.fits_correct
#print axioms UnivariateML.Logistic.Check.check_correct
#print axioms UnivariateML.LogLogistic.Check.check_correct

#print axioms UnivariateML.Weibull.hasDerivAt_held
#print axioms UnivariateML.Weibull.heldScore_strictAnti
#print axioms UnivariateML.Logistic.objective_eq
#print axioms UnivariateML.Logistic.loc_deriv
#print axioms UnivariateML.Logistic.precision_deriv
#print axioms UnivariateML.Logistic.Bounds.diff_has
#print axioms UnivariateML.Logistic.Bounds.product_has
#print axioms UnivariateML.Logistic.Bounds.total_has
#print axioms UnivariateML.Weibull.Held.center
#print axioms UnivariateML.Weibull.Held.precision
#print axioms UnivariateML.Weibull.Held.center_unique
#print axioms UnivariateML.Weibull.Held.precision_unique
#print axioms UnivariateML.Logistic.Held.center
#print axioms UnivariateML.Logistic.Held.precision
#print axioms UnivariateML.Logistic.Held.center_unique
#print axioms UnivariateML.Logistic.Held.precision_unique
#print axioms UnivariateML.Gumbel.Held.center
#print axioms UnivariateML.Gumbel.Held.precision
#print axioms UnivariateML.Gumbel.Held.center_unique
#print axioms UnivariateML.Gumbel.Held.precision_unique
#print axioms UnivariateML.Frechet.Held.center
#print axioms UnivariateML.Frechet.Held.precision
#print axioms UnivariateML.Frechet.Held.center_unique
#print axioms UnivariateML.Frechet.Held.precision_unique
#print axioms UnivariateML.LogLogistic.Held.center
#print axioms UnivariateML.LogLogistic.Held.precision
#print axioms UnivariateML.LogLogistic.Held.precision_unique
#print axioms UnivariateML.Weibull.Held.differs
#print axioms UnivariateML.Logistic.Held.center_zero
#print axioms UnivariateML.LogLogistic.heldShape_unique
#print axioms UnivariateML.Held.axis_has
#print axioms UnivariateML.Held.score_has
#print axioms UnivariateML.Held.test_correct
#print axioms UnivariateML.Held.reflection_correct
#print axioms UnivariateML.Held.localize
#print axioms UnivariateML.Held.unique
#print axioms UnivariateML.Held.check_correct

#print axioms UnivariateML.Generic.NativeWord.exponentBits_eq
#print axioms UnivariateML.Generic.NativeWord.fraction_eq
#print axioms UnivariateML.Generic.NativeWord.unpack_eq
#print axioms UnivariateML.Generic.NativeWord.cut_eq
#print axioms UnivariateML.Generic.NativeWord.midpoint
#print axioms UnivariateML.Generic.NativeWord.tie_bit
#print axioms UnivariateML.Generic.NativeWord.addStep_eq
#print axioms UnivariateML.Generic.NativeWord.subStep_eq
#print axioms UnivariateML.Generic.NativeWord.addStep_exact
#print axioms UnivariateML.Generic.NativeWord.subStep_exact

#print axioms UnivariateML.ExactCapacity.bucket_exact
#print axioms UnivariateML.ExactCapacity.ratio_bounds
#print axioms UnivariateML.ExactCapacity.count_bounds
#print axioms UnivariateML.ExactCapacity.negative_binomial_bounds
#print axioms UnivariateML.ExactCapacity.int64_distance
#print axioms UnivariateML.ExactCapacity.discrete_laplace_bounds
#print axioms UnivariateML.ExactCapacity.spread_bounds
#print axioms UnivariateML.ExactCapacity.uncentered_bounds
#print axioms UnivariateML.ExactCapacity.expansion_eq
#print axioms UnivariateML.ExactCapacity.centered_bucket_bounds
#print axioms UnivariateML.ExactCapacity.centered_bounds

#print axioms UnivariateML.Certificate.normal_correct
#print axioms UnivariateML.Certificate.weibull_correct

#print axioms UnivariateML.PortableExact.signedWord_correct

#print axioms UnivariateML.Huber.joint_of_scores
#print axioms UnivariateML.Fatigue.joint_score_sign
#print axioms UnivariateML.Fatigue.joint_shape_cut_rat
#print axioms UnivariateML.Fatigue.Search.fit_correct
#print axioms UnivariateML.LocationScale.Score.bracket
#print axioms UnivariateML.AsymmetricLogistic.existsUnique_mle
#print axioms UnivariateML.AsymmetricLogistic.bracket
#print axioms UnivariateML.TDist.Check.ordinary
#print axioms UnivariateML.TDist.Check.standardized
#print axioms UnivariateML.TDist.Check.boundary_cases
#print axioms UnivariateML.StudentSkew.Check.Scale.correct
#print axioms UnivariateML.StudentSkew.Check.Joint.correct
#print axioms UnivariateML.StudentSkew.Check.Critical.correct
#print axioms UnivariateML.StudentSkew.Check.JointCritical.correct
#print axioms UnivariateML.StudentSkew.Check.Collapse.correct
#print axioms UnivariateML.StudentSkew.Check.Slant.correct
#print axioms UnivariateML.StudentSkew.Check.Flat.correct
#print axioms UnivariateML.StudentSkew.Check.OneSide.correct

#print axioms UnivariateML.Cauchy.joint_of_scores
#print axioms UnivariateML.Cauchy.joint_of_moment_zero
#print axioms UnivariateML.Cauchy.radial_bound
#print axioms UnivariateML.Cauchy.disk_gap_iff
#print axioms UnivariateML.Huber.joint_all_tail
#print axioms UnivariateML.Huber.joint_active
#print axioms UnivariateML.Huber.joint_active_singleton
#print axioms UnivariateML.Huber.quadratic_cut
#print axioms UnivariateML.Huber.Active.test_correct
#print axioms UnivariateML.Huber.Active.word_correct
#print axioms UnivariateML.AsymmetricLogistic.Check.bounds
#print axioms UnivariateML.AsymmetricLogistic.Check.correct
#print axioms UnivariateML.Gompertz.Check.endpoint
#print axioms UnivariateML.Gompertz.Check.bracket
#print axioms UnivariateML.Gompertz.Check.correct
#print axioms UnivariateML.Gompertz.Check.certified
#print axioms UnivariateML.AsymmetricLogistic.Check.words

#print axioms UnivariateML.PortableRational.excess_cast
#print axioms UnivariateML.PortableRational.fatigue_correct
#print axioms UnivariateML.PortableRational.ordinary
#print axioms UnivariateML.PortableRational.standardized
#print axioms UnivariateML.PortableRational.half_joint
#print axioms UnivariateML.PortableRational.support
#print axioms UnivariateML.PortableRational.boundary
#print axioms UnivariateML.PortableRational.half_held
#print axioms UnivariateML.Cauchy.Disk.scores
#print axioms UnivariateML.Cauchy.Disk.localized
#print axioms UnivariateML.Cauchy.Disk.box
#print axioms UnivariateML.AsymmetricLogistic.Public.density_eq
#print axioms UnivariateML.AsymmetricLogistic.Public.likelihood_eq
#print axioms UnivariateML.AsymmetricLogistic.Public.logs_vary
#print axioms UnivariateML.AsymmetricLogistic.Public.maximum
#print axioms UnivariateML.AsymmetricLogistic.Public.certified
#print axioms UnivariateML.Cauchy.Disk.Check.mass
#print axioms UnivariateML.Cauchy.Disk.Check.certified
#print axioms UnivariateML.Cauchy.Disk.Check.reflection
#print axioms UnivariateML.Cauchy.Disk.Check.unbounded
#print axioms UnivariateML.Cauchy.Disk.Check.multiple
#print axioms UnivariateML.Cauchy.Disk.Check.unattained
#print axioms UnivariateML.AsymmetricLogistic.Public.invalid_excess
#print axioms UnivariateML.Huber.Check.unbounded
#print axioms UnivariateML.Huber.Check.multiple
#print axioms UnivariateML.Huber.Check.certified
#print axioms UnivariateML.Gompertz.ScaledCheck.endpoint
#print axioms UnivariateML.Gompertz.ScaledCheck.invalid
#print axioms UnivariateML.Gompertz.ScaledCheck.unbounded
#print axioms UnivariateML.Gompertz.ScaledCheck.unattained
#print axioms UnivariateML.Gompertz.ScaledCheck.certified
#print axioms UnivariateML.AsymmetricLogistic.Public.unbounded
#print axioms UnivariateML.AsymmetricLogistic.Public.wide_certified
#print axioms UnivariateML.AsymmetricLogistic.pair_scores
#print axioms UnivariateML.AsymmetricLogistic.pair_location
#print axioms UnivariateML.AsymmetricLogistic.Pair.checked
#print axioms UnivariateML.AsymmetricLogistic.Pair.certified
#print axioms UnivariateML.AsymmetricLogistic.general_pair_scores
#print axioms UnivariateML.AsymmetricLogistic.general_pair_location
#print axioms UnivariateML.AsymmetricLogistic.Pair.general_certified
#print axioms UnivariateML.AsymmetricLogistic.Pair.tie_certified
#print axioms UnivariateML.AsymmetricLogistic.spread_independent
#print axioms UnivariateML.AsymmetricLogistic.location_identity
#print axioms UnivariateML.AsymmetricLogistic.algebraic_scale_identity
#print axioms UnivariateML.AsymmetricLogistic.Pair.scaled_certified
#print axioms UnivariateML.AsymmetricLogistic.Symmetry.scale_eq
#print axioms UnivariateML.AsymmetricLogistic.Symmetry.certified
#print axioms UnivariateML.AsymmetricLogistic.Symmetry.matching_counts
#print axioms UnivariateML.AsymmetricLogistic.Symmetry.pairing
#print axioms UnivariateML.AsymmetricLogistic.Symmetry.algebraic_scale_pairing
#print axioms UnivariateML.AsymmetricLogistic.Symmetry.algebraic_scale_iff
#print axioms UnivariateML.AsymmetricLogistic.Pair.extreme_certified
#print axioms UnivariateML.AsymmetricLogistic.Pair.overflow
#print axioms UnivariateML.AsymmetricLogistic.Pair.weighted_checked
#print axioms UnivariateML.AsymmetricLogistic.Pair.Levels.scores
#print axioms UnivariateML.AsymmetricLogistic.Pair.Levels.certified
#print axioms UnivariateML.AsymmetricLogistic.Profile.certified
#print axioms UnivariateML.AsymmetricLogistic.Tail.resp_has
#print axioms UnivariateML.AsymmetricLogistic.Gap.nonneg
#print axioms UnivariateML.AsymmetricLogistic.Midpoint.below
#print axioms UnivariateML.AsymmetricLogistic.Midpoint.below_scale
#print axioms UnivariateML.AsymmetricLogistic.Midpoint.above_scale
#print axioms UnivariateML.AsymmetricLogistic.TailProfile.certified
#print axioms UnivariateML.AsymmetricLogistic.Balanced.certified
#print axioms UnivariateML.AsymmetricLogistic.Huge.certified

#print axioms UnivariateML.NegBinomial.Cut.score_order
#print axioms UnivariateML.NegBinomial.Cut.probe_correct
#print axioms UnivariateML.NegBinomial.Cut.probability_cut
#print axioms UnivariateML.NegBinomial.Cut.certified
#print axioms UnivariateML.PigCut.Quad.nonneg_iff
#print axioms UnivariateML.PigCut.cleared_correct
#print axioms UnivariateML.PigCut.side_iff
#print axioms UnivariateML.PigCut.shape_rounds
#print axioms UnivariateML.PigCut.profile_eq
#print axioms UnivariateML.PigCut.crossing_of_profile
#print axioms UnivariateML.PigCut.joint_rounds
#print axioms UnivariateML.PigCut.variance_bound
#print axioms UnivariateML.PigCut.curvature
#print axioms UnivariateML.PigCut.profile_anti
#print axioms UnivariateML.PigCut.accepted_root
#print axioms UnivariateML.PigCut.derivProf
#print axioms UnivariateML.PigCut.prof_best
#print axioms UnivariateML.PigCut.reduce
#print axioms UnivariateML.PigCut.certified
#print axioms UnivariateML.Kumaraswamy.profile_deriv
#print axioms UnivariateML.Kumaraswamy.Check.shape_mono
#print axioms UnivariateML.Kumaraswamy.Check.bracket
#print axioms UnivariateML.Kumaraswamy.Check.Probe.correct
#print axioms UnivariateML.Kumaraswamy.Check.certified
#print axioms UnivariateML.Kumaraswamy.Check.held_a_certified
#print axioms UnivariateML.Kumaraswamy.Check.held_b_certified
#print axioms UnivariateML.Kumaraswamy.Check.Tail.power
#print axioms UnivariateML.Kumaraswamy.Check.Tail.log_gap
#print axioms UnivariateML.Kumaraswamy.Check.Tail.enclose
#print axioms UnivariateML.Kumaraswamy.Check.Tail.overflow
#print axioms UnivariateML.Kumaraswamy.Check.Tail.held_overflow
#print axioms UnivariateML.Kumaraswamy.Check.Tail.certified
#print axioms UnivariateML.Generic.Binary64.Search.no_rounds_of_overflow

#print axioms UnivariateML.Lomax.Check.HeldRate.certified
#print axioms UnivariateML.Lomax.Check.HeldShape.certified
#print axioms UnivariateML.Lomax.Check.RateOverflow.certified
#print axioms UnivariateML.Lomax.Check.ShapeOverflow.certified
#print axioms UnivariateML.Lomax.Midpoint.tie_dvd
#print axioms UnivariateML.Lomax.Midpoint.no_normal_tie

#print axioms UnivariateML.InverseCheck.InvExp.certified
#print axioms UnivariateML.InverseCheck.Joint.certified
#print axioms UnivariateML.InverseCheck.HeldMean.certified
#print axioms UnivariateML.InverseCheck.HeldShape.certified
#print axioms UnivariateML.InverseCheck.Constant.unbounded

#print axioms UnivariateML.UniformCheck.Bounds.discrete
#print axioms UnivariateML.UniformCheck.Candidates.continuous
#print axioms UnivariateML.UniformCheck.Candidates.collapse
#print axioms UnivariateML.UniformCheck.Excludes.discrete
#print axioms UnivariateML.UniformCheck.Excludes.continuous

#print axioms UnivariateML.Endpoint.ParetoPower.Check.Accept.certified
#print axioms UnivariateML.Endpoint.ParetoPower.Check.Unbounded.certified

#print axioms UnivariateML.LogTransformCheck.Accept.joint
#print axioms UnivariateML.LogTransformCheck.Accept.heldScale
#print axioms UnivariateML.LogTransformCheck.Accept.heldLoc
#print axioms UnivariateML.LogTransformCheck.Collapse.joint
#print axioms UnivariateML.LogTransformCheck.Collapse.heldLoc

#print axioms UnivariateML.LogSeries.Check.Accept.certified
#print axioms UnivariateML.LogSeries.Check.Boundary.unattained

#print axioms UnivariateML.Gamma.Bounds.gap_bounds
#print axioms UnivariateML.Gamma.Bounds.shift_eq
#print axioms UnivariateML.Gamma.Bounds.enclosure_correct
#print axioms UnivariateML.Gamma.Bounds.Accept.correct

#print axioms UnivariateML.Gamma.Profiles.joint
#print axioms UnivariateML.Gamma.Profiles.heldShape
#print axioms UnivariateML.Gamma.Profiles.heldOther

#print axioms UnivariateML.Gamma.Check.Accept.joint
#print axioms UnivariateML.Gamma.Check.Accept.heldShape
#print axioms UnivariateML.Gamma.Check.Accept.heldOther
#print axioms UnivariateML.Gamma.Check.Constant.joint
#print axioms UnivariateML.Gamma.Check.NakaConstant.unbounded
#print axioms UnivariateML.Beta.rectangle
#print axioms UnivariateML.Beta.Check.Accept.joint
#print axioms UnivariateML.Beta.Check.Accept.heldFirst
#print axioms UnivariateML.Beta.Check.Accept.heldSecond
#print axioms UnivariateML.Beta.Check.Constant.unbounded
#print axioms UnivariateML.Beta.Transfer.Good.correct
#print axioms UnivariateML.Beta.Transfer.Accept.joint
#print axioms UnivariateML.Beta.Transfer.Accept.heldFirst
#print axioms UnivariateML.Beta.Transfer.Accept.heldSecond
#print axioms UnivariateML.Beta.Transfer.Constant.unbounded
#print axioms UnivariateML.TrGamma.Check.Accept.correct
#print axioms UnivariateML.PowerGamma.joint
#print axioms UnivariateML.PowerGamma.heldShape
#print axioms UnivariateML.PowerGamma.constant_unbounded
#print axioms UnivariateML.PowerGamma.Check.Accept.joint
#print axioms UnivariateML.PowerGamma.Check.Accept.heldShape
#print axioms UnivariateML.PowerGamma.Check.Constant.unbounded
#print axioms UnivariateML.PowerGamma.Check.Exact.correct
#print axioms UnivariateML.BurrRate.Check.Accept.correct
#print axioms UnivariateML.Gompertz.GrowthCheck.Accept.correct
#print axioms UnivariateML.Gompertz.GrowthCheck.Face.correct
#print axioms UnivariateML.Gompertz.GrowthCheck.Flat.correct
#print axioms UnivariateML.Gompertz.HazardCheck.Accept.correct
#print axioms UnivariateML.Gompertz.HazardCheck.Zero.correct
#print axioms UnivariateML.DoublePareto.RateCheck.Missing.correct
#print axioms UnivariateML.DoublePareto.RateCheck.Accept.correct
#print axioms UnivariateML.DoublePareto.RateCheck.Boundary.pareto
#print axioms UnivariateML.DoublePareto.RateCheck.Boundary.power
#print axioms UnivariateML.DoublePareto.RateCheck.Boundary.unbounded
#print axioms UnivariateML.DoublePareto.ScaleCheck.Accept.correct
#print axioms UnivariateML.Transfer.InvPareto.Check.HeldScale.certified
#print axioms UnivariateML.Transfer.InvPareto.Check.HeldShape.certified
#print axioms UnivariateML.YuleSimon.Check.Accept.correct
#print axioms UnivariateML.YuleSimon.Check.Boundary.unattained
#print axioms UnivariateML.Zeta.Check.tail
#print axioms UnivariateML.Zeta.Check.Valid.correct
#print axioms UnivariateML.Zeta.Check.Accept.correct
#print axioms UnivariateML.Zeta.Check.AllOnes.correct
#print axioms UnivariateML.Transfer.ParetoII.Check.HeldScale.certified
#print axioms UnivariateML.Transfer.ParetoII.Check.HeldShape.certified
#print axioms UnivariateML.CMP.Check.Accept.correct
#print axioms UnivariateML.CMP.Check.Geometric.correct
#print axioms UnivariateML.CMP.Check.Zero.correct
#print axioms UnivariateML.CMB.Check.Accept.correct
#print axioms UnivariateML.CMB.Check.Endpoint.correct
#print axioms UnivariateML.Urn.Check.Accept.correct
#print axioms UnivariateML.Urn.Check.Hyper.correct
#print axioms UnivariateML.Urn.Check.Negative.correct
#print axioms UnivariateML.Urn.Check.Joint.correct
#print axioms UnivariateML.Urn.Check.ZeroHyper.correct
#print axioms UnivariateML.Urn.Check.ZeroNegative.correct
#print axioms UnivariateML.ExtremeValueCheck.Location.correct
#print axioms UnivariateML.ExtremeValueCheck.Scale.correct
#print axioms UnivariateML.ExtremeValueCheck.Joint.correct
#print axioms UnivariateML.BBinomTrials.Accept.correct
#print axioms UnivariateML.Generic.ArbReplay.ExpBall.sound
#print axioms UnivariateML.Generic.ArbReplay.Cuts.sound
#print axioms UnivariateML.ShiftedGompertzCheck.Accept.correct
#print axioms UnivariateML.BBinomTrials.Overflow.correct
#print axioms UnivariateML.ExtremeValueCheck.TwoLevel.correct
#print axioms UnivariateML.ExtremeValueCheck.Majority.correct
#print axioms UnivariateML.ExtremeValueCheck.Pareto.correct
#print axioms UnivariateML.LocScaleGPD.held_scale_root
#print axioms UnivariateML.GPDCheck.Accept.correct
#print axioms UnivariateML.GPDCheck.Unbounded.correct
#print axioms UnivariateML.GPDCheck.Critical.correct
#print axioms UnivariateML.TriangularCheck.Modes.correct
#print axioms UnivariateML.TriangularCheck.Upper.correct
#print axioms UnivariateML.TriangularCheck.Lower.correct
#print axioms UnivariateML.TriangularCheck.Collapse.correct
#print axioms UnivariateML.TukeyHalf.weight_formula
#print axioms UnivariateML.TukeyHalf.graph_log
#print axioms UnivariateML.TukeyHalf.graph_best
#print axioms UnivariateML.TukeyCheck.Location.correct
#print axioms UnivariateML.TukeyCheck.Scale.correct
#print axioms UnivariateML.TukeyCheck.Joint.correct
#print axioms UnivariateML.TukeyCheck.Interval.correct
#print axioms UnivariateML.TukeyCheck.Smallest.correct
#print axioms UnivariateML.TukeyCheck.Cover.correct
#print axioms UnivariateML.TukeyCheck.Shape.correct
#print axioms UnivariateML.TukeyCheck.Radius.correct
#print axioms UnivariateML.TukeyCheck.Balanced.correct
#print axioms UnivariateML.TukeyCheck.Collapse.correct
#print axioms UnivariateML.Generic.ArbReplay.LogBall.sound
#print axioms UnivariateML.Generic.ArbReplay.PowerBall.sound
#print axioms UnivariateML.ShapeFacesShiftedGompertz.held_shape_rate_score
#print axioms UnivariateML.ShiftedGompertzCheck.Rate.correct
#print axioms UnivariateML.ShiftedGompertzCheck.Joint.correct
#print axioms UnivariateML.ShiftedGompertzCheck.Escape.rate
#print axioms UnivariateML.ShiftedGompertzCheck.Escape.joint
#print axioms UnivariateML.GEDLocationCheck.Accept.correct
#print axioms UnivariateML.GammaPrimitive.bounds
#print axioms UnivariateML.GammaRatioShift.shift
#print axioms UnivariateML.GammaRatioCheck.Valid.sound
#print axioms UnivariateML.SkewGammaCheck.Inside.sound
#print axioms UnivariateML.SkewGammaCheck.SGED.sound
#print axioms UnivariateML.SkewGammaCheck.SSTD.sound
#print axioms UnivariateML.SkewGammaCheck.ST.sound
#print axioms UnivariateML.SGEDLaplaceCheck.Modes.sound
#print axioms UnivariateML.SGEDLaplaceCheck.held
#print axioms UnivariateML.SGEDLaplaceCheck.joint
#print axioms UnivariateML.SGEDLaplaceCheck.Word.sound
#print axioms UnivariateML.SGEDLaplaceCheck.Held.correct
#print axioms UnivariateML.SGEDLaplaceCheck.Joint.correct
#print axioms UnivariateML.SGEDPowerCheck.threePoint
#print axioms UnivariateML.SGEDPowerCheck.Valid.sound
#print axioms UnivariateML.SGEDPowerCheck.Good.sound
#print axioms UnivariateML.SGEDPowerCheck.Ratio.OK.sound
#print axioms UnivariateML.SGEDPowerCheck.Moments.OK.sound
#print axioms UnivariateML.SGEDPowerCheck.Width.OK.sound
#print axioms UnivariateML.SGEDPowerCheck.Held.correct
#print axioms UnivariateML.SGEDPowerCheck.Joint.correct
#print axioms UnivariateML.GEDLossBox.sound
#print axioms UnivariateML.GEDLocationCheck.Bracket.correct
#print axioms UnivariateML.GEDScaleCheck.Valid.sound
#print axioms UnivariateML.GEDScaleCheck.Held.correct
#print axioms UnivariateML.GEDJointCheck.Knots.correct
#print axioms UnivariateML.GEDJointCheck.Joint.correct
#print axioms UnivariateML.GEDMedianCheck.Middle.correct
#print axioms UnivariateML.GEDMedianCheck.Scale.correct
#print axioms UnivariateML.GEDMedianCheck.joint
#print axioms UnivariateML.Ged.logLik_two
#print axioms UnivariateML.Ged.joint_two
#print axioms UnivariateML.Ged.heldScale_two
#print axioms UnivariateML.Ged.heldLocation_two
#print axioms UnivariateML.GenGammaLocationCheck.location
#print axioms UnivariateML.GenGammaLocationCheck.Accept.correct
#print axioms UnivariateML.PowerLocationZero.Symmetric.correct
#print axioms UnivariateML.PowerLocationZero.UnitMean.correct
#print axioms UnivariateML.GEDKnotCheck.Reflection.eq_loss
#print axioms UnivariateML.GEDKnotCheck.Accept.correct
#print axioms UnivariateML.GEDKnotCheck.Accept.joint
#print axioms UnivariateML.GEDHalfCheck.Scale.correct
#print axioms UnivariateML.GEDHalfCheck.Joint.correct
#print axioms UnivariateML.GenGammaScaleCheck.Accept.correct
#print axioms UnivariateML.GenGammaScaleCheck.Escape.correct
#print axioms UnivariateML.Shape2GenGamma.held_Q_sigma_location_profile
#print axioms UnivariateML.Shape2GenGamma.fixed_nonzero_shape_mle
#print axioms UnivariateML.GenGammaProfile.profile
#print axioms UnivariateML.GenGammaJointCheck.Accept.correct
#print axioms UnivariateML.GenGammaJointCheck.Escape.correct
