(* Closed forms come back in different but equivalent shapes, so compare them symbolically *)
symbolicEqualQ[assumptions_][actual_, expected_] := TrueQ @ FullSimplify[actual == expected, assumptions];
symbolicEqualQ[actual_, expected_] := symbolicEqualQ[True][actual, expected];

numericCloseQ[tolerance_][actual_?NumericQ, expected_?NumericQ] := Abs[actual - expected] < tolerance;
numericCloseQ[_][_, _] := False;

(* ========================================================================= *)
(* Identical distributions                                                   *)
(* ========================================================================= *)

BeginTestSection["KullbackLeiblerDivergence-Identical"]

TestCreate[
	KullbackLeiblerDivergence[NormalDistribution[], NormalDistribution[]]
	,
	0
	,
	TestID -> "KullbackLeiblerDivergence-IdenticalNormal-Zero"
]

(* The identical-argument rule fires before arguments or options are checked *)
TestCreate[
	KullbackLeiblerDivergence[NormalDistribution[], NormalDistribution[], Method -> "Invalid"]
	,
	0
	,
	TestID -> "KullbackLeiblerDivergence-IdenticalWithInvalidMethod-Zero"
]

TestCreate[
	KullbackLeiblerDivergence[NormalDistribution[m, s], NormalDistribution[m, s]]
	,
	0
	,
	TestID -> "KullbackLeiblerDivergence-IdenticalSymbolic-Zero"
]

EndTestSection[]

(* ========================================================================= *)
(* Closed forms with Method -> Expectation (default)                         *)
(* ========================================================================= *)

BeginTestSection["KullbackLeiblerDivergence-Expectation"]

TestCreate[
	KullbackLeiblerDivergence[NormalDistribution[0, 1], NormalDistribution[1, 2]]
	,
	Log[2] - 1/4
	,
	TestID -> "KullbackLeiblerDivergence-Normal-ClosedForm",
	SameTest -> symbolicEqualQ
]

TestCreate[
	KullbackLeiblerDivergence[NormalDistribution[1, 2], NormalDistribution[0, 1]]
	,
	2 - Log[2]
	,
	TestID -> "KullbackLeiblerDivergence-NormalReversed-Asymmetric",
	SameTest -> symbolicEqualQ
]

(* No Assumptions needed: the parameter assumptions of the distributions are used automatically *)
TestCreate[
	KullbackLeiblerDivergence[NormalDistribution[m1, s1], NormalDistribution[m2, s2]]
	,
	Log[s2 / s1] + (s1^2 + (m1 - m2)^2) / (2 * s2^2) - 1/2
	,
	TestID -> "KullbackLeiblerDivergence-NormalSymbolicNoAssumptions-ClosedForm",
	SameTest -> symbolicEqualQ[And[s1 > 0, s2 > 0, Element[m1 | m2, Reals]]]
]

TestCreate[
	KullbackLeiblerDivergence[
		NormalDistribution[m1, s1],
		NormalDistribution[m2, s2],
		Assumptions -> And[s1 > 0, s2 > 0, Element[m1 | m2, Reals]]
	]
	,
	Log[s2 / s1] + (s1^2 + (m1 - m2)^2) / (2 * s2^2) - 1/2
	,
	TestID -> "KullbackLeiblerDivergence-NormalSymbolic-ClosedForm",
	SameTest -> symbolicEqualQ[And[s1 > 0, s2 > 0, Element[m1 | m2, Reals]]]
]

TestCreate[
	KullbackLeiblerDivergence[ExponentialDistribution[1], ExponentialDistribution[2]]
	,
	1 - Log[2]
	,
	TestID -> "KullbackLeiblerDivergence-Exponential-ClosedForm",
	SameTest -> symbolicEqualQ
]

(* Different families: the exponential support [0, Infinity) lies inside the real line *)
TestCreate[
	KullbackLeiblerDivergence[ExponentialDistribution[l], NormalDistribution[m, s]]
	,
	Log[l] - 1 + Log[s * Sqrt[2 * Pi]] + (2 / l^2 - 2 * m / l + m^2) / (2 * s^2)
	,
	TestID -> "KullbackLeiblerDivergence-ExponentialToNormalSymbolic-ClosedForm",
	SameTest -> symbolicEqualQ[And[l > 0, s > 0, Element[m, Reals]]]
]

TestCreate[
	KullbackLeiblerDivergence[UniformDistribution[{0, 1}], UniformDistribution[{0, 2}]]
	,
	Log[2]
	,
	TestID -> "KullbackLeiblerDivergence-UniformNested-ClosedForm",
	SameTest -> symbolicEqualQ
]

TestCreate[
	KullbackLeiblerDivergence[PoissonDistribution[1], PoissonDistribution[2]]
	,
	1 - Log[2]
	,
	TestID -> "KullbackLeiblerDivergence-Poisson-ClosedForm",
	SameTest -> symbolicEqualQ
]

TestCreate[
	KullbackLeiblerDivergence[BernoulliDistribution[1/3], BernoulliDistribution[1/2]]
	,
	1/3 * Log[2/3] + 2/3 * Log[4/3]
	,
	TestID -> "KullbackLeiblerDivergence-Bernoulli-ClosedForm",
	SameTest -> symbolicEqualQ
]

TestCreate[
	KullbackLeiblerDivergence[BernoulliDistribution[p1], BernoulliDistribution[p2]]
	,
	p1 * Log[p1 / p2] + (1 - p1) * Log[(1 - p1) / (1 - p2)]
	,
	TestID -> "KullbackLeiblerDivergence-BernoulliSymbolic-ClosedForm",
	SameTest -> symbolicEqualQ[And[0 < p1 < 1, 0 < p2 < 1]]
]

TestCreate[
	KullbackLeiblerDivergence[BernoulliDistribution[p1], PoissonDistribution[l]]
	,
	(1 - p1) * Log[(1 - p1) / Exp[-l]] + p1 * Log[p1 / (l * Exp[-l])]
	,
	TestID -> "KullbackLeiblerDivergence-BernoulliToPoissonSymbolic-ClosedForm",
	SameTest -> symbolicEqualQ[And[0 < p1 < 1, l > 0]]
]

(* The finite support of the binomial lies inside the infinite support of the Poisson *)
TestCreate[
	KullbackLeiblerDivergence[BinomialDistribution[3, 1/2], PoissonDistribution[1]]
	,
	Sum[PDF[BinomialDistribution[3, 1/2], k] * Log[PDF[BinomialDistribution[3, 1/2], k] / PDF[PoissonDistribution[1], k]], {k, 0, 3}]
	,
	TestID -> "KullbackLeiblerDivergence-BinomialToPoisson-ClosedForm",
	SameTest -> symbolicEqualQ
]

TestCreate[
	KullbackLeiblerDivergence[EmpiricalDistribution[{1, 2, 3}], EmpiricalDistribution[{1, 2, 3, 4}]]
	,
	Log[4/3]
	,
	TestID -> "KullbackLeiblerDivergence-EmpiricalSubset-ClosedForm",
	SameTest -> symbolicEqualQ
]

TestCreate[
	KullbackLeiblerDivergence[EmpiricalDistribution[{"a", "b", "b"}], EmpiricalDistribution[{"a", "b", "c"}]]
	,
	2/3 * Log[2]
	,
	TestID -> "KullbackLeiblerDivergence-EmpiricalStrings-ClosedForm",
	SameTest -> symbolicEqualQ
]

TestCreate[
	KullbackLeiblerDivergence[BernoulliDistribution[p], EmpiricalDistribution[{0, 0, 1}]]
	,
	(1 - p) * Log[(1 - p) / (2/3)] + p * Log[p / (1/3)]
	,
	TestID -> "KullbackLeiblerDivergence-BernoulliToEmpirical-ClosedForm",
	SameTest -> symbolicEqualQ[0 < p < 1]
]

TestCreate[
	KullbackLeiblerDivergence[
		MultinormalDistribution[{0, 0}, IdentityMatrix[2]],
		MultinormalDistribution[{1, 1}, 2 * IdentityMatrix[2]]
	]
	,
	Log[2]
	,
	TestID -> "KullbackLeiblerDivergence-Multinormal-ClosedForm",
	SameTest -> symbolicEqualQ
]

(* Standard result for zero-mean, unit-variance bivariate normals: 1/2 (tr(S2^-1 S1) - 2 + Log[det S2 / det S1]) *)
TestCreate[
	KullbackLeiblerDivergence[BinormalDistribution[r1], BinormalDistribution[r2]]
	,
	(1 - r1 * r2) / (1 - r2^2) - 1 + 1/2 * Log[(1 - r2^2) / (1 - r1^2)]
	,
	TestID -> "KullbackLeiblerDivergence-BinormalSymbolic-ClosedForm",
	SameTest -> symbolicEqualQ[And[-1 < r1 < 1, -1 < r2 < 1]]
]

(* Slow (about 20 seconds): the expectation over the custom density is hard to integrate *)
TestCreate[
	KullbackLeiblerDivergence[
		ProbabilityDistribution[Sqrt[2] / (Pi * (1 + \[FormalX]^4)), {\[FormalX], -Infinity, Infinity}],
		NormalDistribution[]
	]
	,
	(1 + Pi - 4 * Log[2] - Log[Pi]) / 2
	,
	TestID -> "KullbackLeiblerDivergence-ProbabilityDistribution-ClosedForm",
	SameTest -> symbolicEqualQ
] // TagTest["PerformanceTest"]

EndTestSection[]

(* ========================================================================= *)
(* Assumptions                                                               *)
(* ========================================================================= *)

BeginTestSection["KullbackLeiblerDivergence-Assumptions"]

(* Without assumptions the support check cannot be decided, so the result is conditional *)
TestCreate[
	KullbackLeiblerDivergence[UniformDistribution[{0, n}], UniformDistribution[{0, m}]]
	,
	Piecewise[{{Log[m / n], m >= n}}, Indeterminate]
	,
	{KullbackLeiblerDivergence::supportValidationFail}
	,
	TestID -> "KullbackLeiblerDivergence-UniformSymbolicNoAssumptions-Piecewise"
]

TestCreate[
	KullbackLeiblerDivergence[UniformDistribution[{0, n}], UniformDistribution[{0, m}], Assumptions -> m > n]
	,
	Log[m / n]
	,
	TestID -> "KullbackLeiblerDivergence-UniformSymbolicWithAssumptions-ClosedForm",
	SameTest -> symbolicEqualQ[m > n > 0]
]

(* The support check cannot be decided and the expectation stays unevaluated *)
TestCreate[
	KullbackLeiblerDivergence[BernoulliDistribution[p2], BinomialDistribution[n, p1]]
	,
	_Expectation
	,
	{KullbackLeiblerDivergence::supportValidationFail}
	,
	TestID -> "KullbackLeiblerDivergence-BernoulliToSymbolicBinomial-Unevaluated",
	SameTest -> MatchQ
]

EndTestSection[]

(* ========================================================================= *)
(* Applications                                                              *)
(* ========================================================================= *)

BeginTestSection["KullbackLeiblerDivergence-Applications"]

(* Mutual information of the components of a bivariate normal *)
TestCreate[
	With[{dist = BinormalDistribution[{m1, m2}, {s1, s2}, r]},
		KullbackLeiblerDivergence[
			dist,
			ProductDistribution @@ Map[MarginalDistribution[dist, #] &, {1, 2}]
		]
	]
	,
	-1/2 * Log[1 - r^2]
	,
	TestID -> "KullbackLeiblerDivergence-MutualInformationBinormal-ClosedForm",
	SameTest -> symbolicEqualQ[-1 < r < 1]
]

TestCreate[
	KullbackLeiblerDivergence[EmpiricalDistribution[{0, 1, 1, 2, 2, 2, 3}], PoissonDistribution[mu]]
	,
	Total @ MapThread[
		#2 * Log[#2 / PDF[PoissonDistribution[mu], #1]] &,
		{{0, 1, 2, 3}, {1, 2, 3, 1} / 7}
	]
	,
	TestID -> "KullbackLeiblerDivergence-EmpiricalToPoissonSymbolic-ClosedForm",
	SameTest -> symbolicEqualQ[mu > 0]
]

(* Minimizing the divergence from the data is maximum likelihood: the Poisson estimate is the sample mean *)
TestCreate[
	Solve[
		D[KullbackLeiblerDivergence[EmpiricalDistribution[{0, 1, 1, 2, 2, 2, 3}], PoissonDistribution[mu]], mu] == 0,
		mu
	]
	,
	{{mu -> 11/7}}
	,
	TestID -> "KullbackLeiblerDivergence-EmpiricalToPoissonMinimum-SampleMean"
]

TestCreate[
	KullbackLeiblerDivergence[EmpiricalDistribution[{0, 1, 1, 2, 2, 2, 3}], GeometricDistribution[p]]
	,
	Total @ MapThread[
		#2 * Log[#2 / PDF[GeometricDistribution[p], #1]] &,
		{{0, 1, 2, 3}, {1, 2, 3, 1} / 7}
	]
	,
	TestID -> "KullbackLeiblerDivergence-EmpiricalToGeometricSymbolic-ClosedForm",
	SameTest -> symbolicEqualQ[0 < p < 1]
]

(* Continuous data needs a smooth density estimate instead of an EmpiricalDistribution *)
TestCreate[
	KullbackLeiblerDivergence[
		KernelMixtureDistribution[{-1.2, -0.4, 0.3, 0.7, 2.1}],
		NormalDistribution[],
		Method -> NExpectation
	]
	,
	_Real?Positive
	,
	TestID -> "KullbackLeiblerDivergence-KernelMixtureNExpectation-PositiveReal",
	SameTest -> MatchQ
]

EndTestSection[]

(* ========================================================================= *)
(* Numerical evaluation with Method -> NExpectation                          *)
(* ========================================================================= *)

BeginTestSection["KullbackLeiblerDivergence-NExpectation"]

TestCreate[
	KullbackLeiblerDivergence[NormalDistribution[0, 1], NormalDistribution[1, 2], Method -> NExpectation]
	,
	N[Log[2] - 1/4]
	,
	TestID -> "KullbackLeiblerDivergence-NExpectation-MatchesClosedForm",
	SameTest -> numericCloseQ[10^-6]
]

(* Sub-options after the method are passed on to NExpectation *)
TestCreate[
	KullbackLeiblerDivergence[
		NormalDistribution[0, 1],
		NormalDistribution[1, 2],
		Method -> {NExpectation, Method -> "MonteCarlo"}
	]
	,
	N[Log[2] - 1/4]
	,
	TestID -> "KullbackLeiblerDivergence-NExpectationMonteCarlo-CloseToClosedForm",
	SameTest -> numericCloseQ[0.05]
]

(* Method -> Expectation does not finish for this pair, NExpectation does *)
TestCreate[
	KullbackLeiblerDivergence[
		NormalDistribution[0., 1.],
		StableDistribution[1, 1.3, 0.5, 0., 2.],
		Method -> NExpectation
	]
	,
	0.98235
	,
	TestID -> "KullbackLeiblerDivergence-NExpectationStable-Numeric",
	SameTest -> numericCloseQ[10^-4]
]

TestCreate[
	KullbackLeiblerDivergence[
		NormalDistribution[0, 1],
		SetPrecision[StableDistribution[1, 1.3, 0.5, 0., 2.], 20],
		Method -> {NExpectation, AccuracyGoal -> 5, PrecisionGoal -> 5, WorkingPrecision -> 20}
	]
	,
	_?(And[Precision[#] >= 15, Abs[# - 0.98235050552919] < 10^-5] &)
	,
	TestID -> "KullbackLeiblerDivergence-NExpectationWorkingPrecision-HighPrecision",
	SameTest -> MatchQ
]

(* NExpectation needs numeric parameters to sample from *)
TestCreate[
	KullbackLeiblerDivergence[
		NormalDistribution[m, s],
		StableDistribution[1, 1.3, 0.5, 0., 2.],
		Method -> NExpectation
	]
	,
	$Failed
	,
	{KullbackLeiblerDivergence::randomSample}
	,
	TestID -> "KullbackLeiblerDivergence-NExpectationSymbolic-Failed"
]

EndTestSection[]

(* ========================================================================= *)
(* Support mismatches                                                        *)
(* ========================================================================= *)

BeginTestSection["KullbackLeiblerDivergence-Support"]

TestCreate[
	KullbackLeiblerDivergence[UniformDistribution[{0, 2}], UniformDistribution[{0, 1}]]
	,
	Undefined
	,
	{KullbackLeiblerDivergence::supportPQ}
	,
	TestID -> "KullbackLeiblerDivergence-UniformNotNested-Undefined"
]

TestCreate[
	KullbackLeiblerDivergence[NormalDistribution[], ExponentialDistribution[1]]
	,
	Undefined
	,
	{KullbackLeiblerDivergence::supportPQ}
	,
	TestID -> "KullbackLeiblerDivergence-RealLineToHalfLine-Undefined"
]

TestCreate[
	KullbackLeiblerDivergence[PoissonDistribution[1], BinomialDistribution[3, 1/2]]
	,
	Undefined
	,
	{KullbackLeiblerDivergence::supportPQ}
	,
	TestID -> "KullbackLeiblerDivergence-InfiniteToFiniteSupport-Undefined"
]

TestCreate[
	KullbackLeiblerDivergence[EmpiricalDistribution[{1, 2, 3, 4}], EmpiricalDistribution[{1, 2, 3}]]
	,
	Undefined
	,
	{KullbackLeiblerDivergence::supportPQ}
	,
	TestID -> "KullbackLeiblerDivergence-EmpiricalSuperset-Undefined"
]

TestCreate[
	KullbackLeiblerDivergence[MultinormalDistribution[{0, 0}, IdentityMatrix[2]], NormalDistribution[]]
	,
	Undefined
	,
	{KullbackLeiblerDivergence::supportPQ}
	,
	TestID -> "KullbackLeiblerDivergence-DimensionMismatch-Undefined"
]

TestCreate[
	KullbackLeiblerDivergence[MultinormalDistribution[IdentityMatrix[2]], MultinormalDistribution[IdentityMatrix[3]]]
	,
	Undefined
	,
	{KullbackLeiblerDivergence::supportPQ}
	,
	TestID -> "KullbackLeiblerDivergence-MultinormalDimensionMismatch-Undefined"
]

TestCreate[
	KullbackLeiblerDivergence[NormalDistribution[m, s], ExponentialDistribution[l]]
	,
	Undefined
	,
	{KullbackLeiblerDivergence::supportPQ}
	,
	TestID -> "KullbackLeiblerDivergence-RealLineToHalfLineSymbolic-Undefined"
]

TestCreate[
	KullbackLeiblerDivergence[PoissonDistribution[l], BernoulliDistribution[p1]]
	,
	Undefined
	,
	{KullbackLeiblerDivergence::supportPQ}
	,
	TestID -> "KullbackLeiblerDivergence-PoissonToBernoulliSymbolic-Undefined"
]

TestCreate[
	KullbackLeiblerDivergence[PoissonDistribution[mu], EmpiricalDistribution[{0, 1, 1, 2, 2, 2, 3}]]
	,
	Undefined
	,
	{KullbackLeiblerDivergence::supportPQ}
	,
	TestID -> "KullbackLeiblerDivergence-PoissonToEmpirical-Undefined"
]

(* The support of an EmpiricalDistribution of continuous data is only the data points *)
TestCreate[
	KullbackLeiblerDivergence[EmpiricalDistribution[{-1.2, 0.3, 0.7, 2.1}], NormalDistribution[]]
	,
	Undefined
	,
	{KullbackLeiblerDivergence::supportPQ}
	,
	TestID -> "KullbackLeiblerDivergence-ContinuousEmpiricalToNormal-Undefined"
]

TestCreate[
	KullbackLeiblerDivergence[BernoulliDistribution[1/2], NormalDistribution[]]
	,
	Undefined
	,
	{KullbackLeiblerDivergence::supportPQ}
	,
	TestID -> "KullbackLeiblerDivergence-DiscreteToContinuous-Undefined"
]

(* Same as above, but the Poisson domain is an infinite Span instead of a list *)
TestCreate[
	KullbackLeiblerDivergence[PoissonDistribution[1], NormalDistribution[]]
	,
	Undefined
	,
	{KullbackLeiblerDivergence::supportPQ}
	,
	TestID -> "KullbackLeiblerDivergence-InfiniteDiscreteToContinuous-Undefined"
]

TestCreate[
	KullbackLeiblerDivergence[NormalDistribution[], PoissonDistribution[1]]
	,
	Undefined
	,
	{KullbackLeiblerDivergence::supportPQ}
	,
	TestID -> "KullbackLeiblerDivergence-ContinuousToInfiniteDiscrete-Undefined"
]

EndTestSection[]

(* ========================================================================= *)
(* Invalid input                                                             *)
(* ========================================================================= *)

BeginTestSection["KullbackLeiblerDivergence-InvalidInput"]

TestCreate[
	KullbackLeiblerDivergence[NormalDistribution[0, 1], NormalDistribution[1, 2], Method -> "Invalid"]
	,
	$Failed
	,
	{KullbackLeiblerDivergence::method}
	,
	TestID -> "KullbackLeiblerDivergence-InvalidMethod-Failed"
]

TestCreate[
	KullbackLeiblerDivergence[1, 2]
	,
	HoldPattern @ KullbackLeiblerDivergence[1, 2]
	,
	TestID -> "KullbackLeiblerDivergence-NotDistributions-Unevaluated",
	SameTest -> MatchQ
]

(* Matrix distributions are not supported: DistributionParameterQ fails, so no definition applies *)
TestCreate[
	KullbackLeiblerDivergence[
		WishartMatrixDistribution[3, IdentityMatrix[2]],
		WishartMatrixDistribution[4, IdentityMatrix[2]]
	]
	,
	HoldPattern @ KullbackLeiblerDivergence[_WishartMatrixDistribution, _WishartMatrixDistribution]
	,
	TestID -> "KullbackLeiblerDivergence-MatrixDistribution-Unevaluated",
	SameTest -> MatchQ
]

EndTestSection[]
