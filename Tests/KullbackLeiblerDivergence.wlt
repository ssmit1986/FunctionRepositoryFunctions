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

EndTestSection[]
