(*
	The example matrix is the 3 by 4 interior of Junius and Oosterhaven (2003, Table 1), as used in the GCE balancing
	tests of the AlgebraicModeling project, with the row and column totals of their Table 2.
*)
paperMatrix = {{7, 3, 5, -3}, {2, 9, 8, 1}, {-2, 0, 2, 1}};
paperRows = {15, 26, -1};
paperColumns = {9, 16, 17, -2};

closeQ[tolerance_][actual_, expected_] := And[
	Dimensions[actual] === Dimensions[expected],
	Max[Abs[Normal[actual] - Normal[expected]], 0] <= tolerance
];

sumsResidual[matrix_, rows_, columns_] := Max[Abs[Total[matrix, {2}] - rows], Abs[Total[matrix] - columns]];

(* Weighted least squares with a pseudo-inverse, independent of the implementation *)
weightedLeastSquares[mean_, deviation_, matrix_, targets_] := With[{
	covariance = DiagonalMatrix[deviation^2],
	a = Normal[matrix]
},
	mean + covariance . Transpose[a] . PseudoInverse[a . covariance . Transpose[a]] . (targets - a . mean)
];

(*
	Optimality of the cross entropy: the tilt of each free element must lie in the row space of the constraints. For a
	normal prior the tilt is (x - m) / sd^2, and for a gamma prior with shape k it is k (1 / m - 1 / x).
*)
rowSpaceResidual[matrix_, tilt_] := With[{a = Transpose @ Normal[matrix]},
	Norm[tilt - a . LeastSquares[a, tilt]] / Max[Norm[tilt], 1]
];

(*
	A slow but readable reference implementation, for independent validation and to show the basic mathematics.

	Each element x[i] has an independent prior with mean mu[i] and standard deviation sigma[i]. Minimising the cross
	entropy from the priors subject to a . mean == b gives posteriors that are exponential tilts of the priors:
		posterior[i](x) ~ prior[i](x) Exp[theta[i] x],  with theta = Transpose[a] . lambda
	for a vector lambda of Lagrange multipliers, one per constraint. The mean of an exponentially tilted distribution is
	the derivative of the cumulant generating function (CGF) of the prior at the tilt: mean[i] = K[i]'(theta[i]). So it
	remains to solve the equations a . mean(lambda) == b for the multipliers.

	The priors are a NormalDistribution, or with keepSign a GammaDistribution with the same mean and standard
	deviation, mirrored for a negative mean. An element with sigma 0 is fixed. A sign-keeping element with mean 0 and
	a positive sigma has no defined prior, and is not supported.
*)
referenceReconciliation[
	priorMeans_?VectorQ,
	{a_?MatrixQ, b_?VectorQ},
	sigma : (Automatic | _?NumericQ | _?VectorQ) : Automatic,
	keepSign : (_?BooleanQ | {___?BooleanQ}) : False
] := Module[{
	n = Length[priorMeans],
	sigmas, keepSigns, lambda, multipliers, tilts, means, solution
},
	sigmas = Replace[sigma, {Automatic -> Abs[priorMeans], s_?NumericQ :> ConstantArray[s, n]}];
	keepSigns = If[BooleanQ[keepSign], ConstantArray[keepSign, n], keepSign];
	multipliers = Array[lambda, Length[b]];
	tilts = Transpose[a] . multipliers;
	means = MapThread[tiltedMean, {priorMeans, sigmas, keepSigns, tilts}];
	solution = FindRoot[
		Evaluate @ Thread[a . means == b],
		Evaluate @ Thread[{multipliers, 0}],
		MaxIterations -> 1000,
		(* 
			Use this to prevent going out-of-bounds if you use gamma priors. The lower the DampingFactor, the more
			stable the root search, but it will also reduce the convergence speed
		 *)
		DampingFactor -> 0.5
		
	];
	means /. solution
];

(* The mean of the prior tilted by theta: the derivative of the prior's CGF at theta. A fixed element does not move *)
tiltedMean[mu_, sigma_, _, _] /; sigma == 0 := mu;
tiltedMean[mu_, sigma_, False, theta_] := mu + sigma^2 theta;
tiltedMean[mu_, sigma_, True, theta_] := mu/(1 - (sigma^2 theta)/mu);

(* General definition that shows how the expression is derived *)
tiltedMean[mu_, sigma_, keepSign_, theta_] := Module[{t},
	D[CumulantGeneratingFunction[referencePrior[mu, sigma, keepSign], t], t] /. t -> theta
];

referencePrior[mu_, sigma_, False] := NormalDistribution[mu, sigma];
(* The gamma distribution with mean mu and standard deviation sigma has shape mu^2 / sigma^2 and scale sigma^2 / mu *)
referencePrior[mu_?Positive, sigma_, True] := GammaDistribution[mu^2 / sigma^2, sigma^2 / mu];
referencePrior[mu_?Negative, sigma_, True] := TransformedDistribution[
	-\[FormalX],
	\[FormalX] \[Distributed] referencePrior[-mu, sigma, True]
];

paperConstraints = LinearlyConstrainedReconciliation[paperMatrix, {paperRows, paperColumns}, "ConstraintArrays"];
paperFlatMatrix = ArrayReshape[paperConstraints[[1]], {7, 12}];

(* ========================================================================= *)
(* Normal priors                                                             *)
(* ========================================================================= *)

BeginTestSection["LinearlyConstrainedReconciliation-Normal"]

(* The default prior deviation is Scaled[1], so the zero cell is fixed and the other cells have sd = |x0| *)
TestCreate[
	LinearlyConstrainedReconciliation[paperMatrix, {paperRows, paperColumns}]
	,
	With[{free = Delete[Range[12], 10]},
		ArrayReshape[
			ReplacePart[
				N @ Flatten[paperMatrix],
				Thread[free -> weightedLeastSquares[
					N @ Flatten[paperMatrix][[free]],
					Abs @ N @ Flatten[paperMatrix][[free]],
					paperFlatMatrix[[All, free]],
					N @ Join[paperRows, paperColumns]
				]]
			],
			{3, 4}
		]
	]
	,
	SameTest -> closeQ[10^-9],
	TestID -> "LinearlyConstrainedReconciliation-NormalDefault-WeightedLeastSquares"
]

TestCreate[
	sumsResidual[LinearlyConstrainedReconciliation[paperMatrix, {paperRows, paperColumns}], paperRows, paperColumns]
	,
	_?(LessEqualThan[10^-10])
	,
	SameTest -> MatchQ,
	TestID -> "LinearlyConstrainedReconciliation-NormalDefault-MeetsSums"
]

TestCreate[
	LinearlyConstrainedReconciliation[paperMatrix, {paperRows, paperColumns}][[3, 2]]
	,
	0.
	,
	TestID -> "LinearlyConstrainedReconciliation-NormalDefault-ZeroStaysFixed"
]

(* An absolute deviation lets the zero cell move; the result is weighted least squares over all 12 cells *)
TestCreate[
	LinearlyConstrainedReconciliation[paperMatrix, {paperRows, paperColumns}, "StandardDeviation" -> 2]
	,
	ArrayReshape[
		weightedLeastSquares[N @ Flatten[paperMatrix], ConstantArray[2., 12], paperFlatMatrix, N @ Join[paperRows, paperColumns]],
		{3, 4}
	]
	,
	SameTest -> closeQ[10^-9],
	TestID -> "LinearlyConstrainedReconciliation-NormalAbsoluteDeviation-WeightedLeastSquares"
]

(* The scale of the deviations does not matter for normal priors, only their ratios *)
TestCreate[
	LinearlyConstrainedReconciliation[paperMatrix, {paperRows, paperColumns}, "StandardDeviation" -> Scaled[0.1]]
	,
	LinearlyConstrainedReconciliation[paperMatrix, {paperRows, paperColumns}]
	,
	SameTest -> closeQ[10^-9],
	TestID -> "LinearlyConstrainedReconciliation-NormalScaledDeviation-SameMeans"
]

TestCreate[
	LinearlyConstrainedReconciliation[paperMatrix, {paperRows, paperColumns}, "StandardDeviation"]
	,
	N @ Abs[paperMatrix]
	,
	SameTest -> closeQ[10^-12],
	TestID -> "LinearlyConstrainedReconciliation-NormalStandardDeviation-PriorDeviation"
]

(* Elements with a deviation of 0 stay fixed *)
TestCreate[
	With[{
		result = LinearlyConstrainedReconciliation[paperMatrix, {paperRows, paperColumns},
			"StandardDeviation" -> ReplacePart[ConstantArray[Scaled[1], {3, 4}], {{1, 1} -> 0, {2, 2} -> 0}]
		]
	},
		{result[[1, 1]], result[[2, 2]], sumsResidual[result, paperRows, paperColumns]}
	]
	,
	{7., 9., _?(LessEqualThan[10^-10])}
	,
	SameTest -> MatchQ,
	TestID -> "LinearlyConstrainedReconciliation-NormalFixedElements-Unchanged"
]

EndTestSection[]

(* ========================================================================= *)
(* Gamma priors                                                              *)
(* ========================================================================= *)

BeginTestSection["LinearlyConstrainedReconciliation-Gamma"]

(*
	One element with prior mean 1 and sd 1 / Sqrt[2] has a gamma prior with shape 2. Its posterior mean is 3, with
	scale 3 / 2 and deviation 3 / Sqrt[2]. The mirrored element gives the mirrored result.
*)
TestCreate[
	LinearlyConstrainedReconciliation[{1}, {{{1}}, {3}}, {"Values", "StandardDeviation"},
		"KeepSign" -> True, "StandardDeviation" -> 1 / Sqrt[2]
	]
	,
	<|"Values" -> {3.}, "StandardDeviation" -> {3 / Sqrt[2.]}|>
	,
	SameTest -> (closeQ[10^-9][Values[#1], Values[#2]] && Keys[#1] === Keys[#2]&),
	TestID -> "LinearlyConstrainedReconciliation-GammaSingleElement-PosteriorMoments"
]

TestCreate[
	LinearlyConstrainedReconciliation[{1}, {{{1}}, {3}}, "Distributions", "KeepSign" -> True, "StandardDeviation" -> 1 / Sqrt[2]]
	,
	{GammaDistribution[2., 1.5]}
	,
	SameTest -> (closeQ[10^-9][List @@@ #1, List @@@ #2] && Head /@ #1 === Head /@ #2&),
	TestID -> "LinearlyConstrainedReconciliation-GammaSingleElement-Distribution"
]

TestCreate[
	With[{
		result = LinearlyConstrainedReconciliation[{-1}, {{{1}}, {-3}}, {"Values", "Distributions"},
			"KeepSign" -> True, "StandardDeviation" -> 1 / Sqrt[2]
		]
	},
		{result["Values"], Mean /@ result["Distributions"], StandardDeviation /@ result["Distributions"]}
	]
	,
	{{-3.}, {-3.}, {3 / Sqrt[2.]}}
	,
	SameTest -> closeQ[10^-9],
	TestID -> "LinearlyConstrainedReconciliation-GammaNegativeElement-Mirrored"
]

TestCreate[
	With[{result = LinearlyConstrainedReconciliation[paperMatrix, {paperRows, paperColumns}, "KeepSign" -> True]},
		{
			sumsResidual[result, paperRows, paperColumns],
			Sign[result] === Sign[paperMatrix]
		}
	]
	,
	{_?(LessEqualThan[10^-9]), True}
	,
	SameTest -> MatchQ,
	TestID -> "LinearlyConstrainedReconciliation-GammaMatrix-MeetsSumsAndKeepsSigns"
]

(* With sd = |x0| / 2, the shape is 4 for every cell. The zero cell is fixed and left out *)
TestCreate[
	With[{
		free = Delete[Range[12], 10],
		result = Flatten @ LinearlyConstrainedReconciliation[paperMatrix, {paperRows, paperColumns},
			"KeepSign" -> True, "StandardDeviation" -> Scaled[1 / 2]
		],
		mean = N @ Flatten[paperMatrix]
	},
		rowSpaceResidual[paperFlatMatrix[[All, free]], 4 * (1 / mean[[free]] - 1 / result[[free]])]
	]
	,
	_?(LessEqualThan[10^-8])
	,
	SameTest -> MatchQ,
	TestID -> "LinearlyConstrainedReconciliation-GammaMatrix-Optimal"
]

(* KeepSign per element mixes gamma and normal priors *)
TestCreate[
	With[{
		keep = {{True, False, True, False}, {False, True, False, True}, {True, False, True, False}},
		free = Delete[Range[12], 10],
		mean = N @ Flatten[paperMatrix]
	},
		With[{
			result = Flatten @ LinearlyConstrainedReconciliation[paperMatrix, {paperRows, paperColumns}, "KeepSign" -> keep],
			gamma = Flatten[keep]
		},
			{
				sumsResidual[ArrayReshape[result, {3, 4}], paperRows, paperColumns],
				rowSpaceResidual[
					paperFlatMatrix[[All, free]],
					MapThread[
						If[#3, 1 / #1 - 1 / #2, (#2 - #1) / #1^2]&,
						{mean[[free]], result[[free]], gamma[[free]]}
					]
				]
			}
		]
	]
	,
	{_?(LessEqualThan[10^-9]), _?(LessEqualThan[10^-8])}
	,
	SameTest -> MatchQ,
	TestID -> "LinearlyConstrainedReconciliation-MixedPriors-MeetsSumsAndOptimal"
]

EndTestSection[]

(* ========================================================================= *)
(* Reference implementation                                                  *)
(* ========================================================================= *)

BeginTestSection["LinearlyConstrainedReconciliation-Reference"]

(* A small example with the default sd = |x0|, so the zero cell is fixed *)
TestCreate[
	With[{
		matrix = {{1, -1, 2}, {3, 0, -1}},
		sums = {{5, 0}, {3, -2, 4}}
	},
		{
			Flatten @ LinearlyConstrainedReconciliation[matrix, sums],
			referenceReconciliation[
				Flatten[matrix],
				MapAt[ArrayReshape[#, {5, 6}]&, LinearlyConstrainedReconciliation[matrix, sums, "ConstraintArrays"], 1]
			]
		}
	]
	,
	_?(closeQ[10^-8] @@ #&)
	,
	SameTest -> MatchQ,
	TestID -> "LinearlyConstrainedReconciliation-ReferenceNormal-SameMeans"
]

(* The same example with gamma priors, which includes negative elements that keep their sign *)
TestCreate[
	With[{
		matrix = {{1, -1, 2}, {3, 0, -1}},
		sums = {{5, 0}, {3, -2, 4}}
	},
		{
			Flatten @ LinearlyConstrainedReconciliation[matrix, sums, "KeepSign" -> True],
			referenceReconciliation[
				Flatten[matrix],
				MapAt[ArrayReshape[#, {5, 6}]&, LinearlyConstrainedReconciliation[matrix, sums, "ConstraintArrays"], 1],
				Automatic,
				True
			]
		}
	]
	,
	_?(closeQ[10^-8] @@ #&)
	,
	SameTest -> MatchQ,
	TestID -> "LinearlyConstrainedReconciliation-ReferenceGammaNegative-SameMeans"
]

TestCreate[
	{
		Flatten @ LinearlyConstrainedReconciliation[paperMatrix, {paperRows, paperColumns},
			"KeepSign" -> True, "StandardDeviation" -> Scaled[1 / 2]
		],
		referenceReconciliation[
			Flatten[paperMatrix],
			{paperFlatMatrix, paperConstraints[[2]]},
			Abs[Flatten[paperMatrix]] / 2,
			True
		]
	}
	,
	_?(closeQ[10^-8] @@ #&)
	,
	SameTest -> MatchQ,
	TestID -> "LinearlyConstrainedReconciliation-ReferenceGamma-SameMeans"
]

TestCreate[
	With[{keep = {{True, False, True, False}, {False, True, False, True}, {True, False, True, False}}},
		{
			Flatten @ LinearlyConstrainedReconciliation[paperMatrix, {paperRows, paperColumns}, "KeepSign" -> keep],
			referenceReconciliation[
				Flatten[paperMatrix],
				{paperFlatMatrix, paperConstraints[[2]]},
				Automatic,
				Flatten[keep]
			]
		}
	]
	,
	_?(closeQ[10^-8] @@ #&)
	,
	SameTest -> MatchQ,
	TestID -> "LinearlyConstrainedReconciliation-ReferenceMixed-SameMeans"
]

EndTestSection[]

(* ========================================================================= *)
(* Constraint specifications                                                 *)
(* ========================================================================= *)

BeginTestSection["LinearlyConstrainedReconciliation-Constraints"]

(* The flat matrix, the shaped array and a list of arrays all give the same result *)
TestCreate[
	{
		LinearlyConstrainedReconciliation[paperMatrix, {paperFlatMatrix, Join[paperRows, paperColumns]}],
		LinearlyConstrainedReconciliation[paperMatrix, paperConstraints],
		LinearlyConstrainedReconciliation[paperMatrix, {Normal /@ paperConstraints[[1]], paperConstraints[[2]]}]
	}
	,
	ConstantArray[LinearlyConstrainedReconciliation[paperMatrix, {paperRows, paperColumns}], 3]
	,
	SameTest -> closeQ[10^-10],
	TestID -> "LinearlyConstrainedReconciliation-ConstraintLayouts-SameResult"
]

TestCreate[
	LinearlyConstrainedReconciliation[paperMatrix, {paperRows, paperColumns}, "ConstraintArrays"]
	,
	{_SparseArray?(Dimensions[#] === {7, 3, 4}&), {15., 26., -1., 9., 16., 17., -2.}}
	,
	SameTest -> MatchQ,
	TestID -> "LinearlyConstrainedReconciliation-ConstraintArrays-ShapedLayout"
]

(* A constraint built with a SparseArray pattern: the first row sums to 20, the others keep their sums *)
TestCreate[
	Total[
		LinearlyConstrainedReconciliation[paperMatrix, {{SparseArray[{{1, _} -> 1}, {3, 4}]}, {20}}],
		{2}
	]
	,
	{20., 20., 1.}
	,
	SameTest -> closeQ[10^-10],
	TestID -> "LinearlyConstrainedReconciliation-PatternConstraint-OnlyFirstRowChanges"
]

(* A rank-3 array with a constraint on all of its elements *)
TestCreate[
	Total[
		LinearlyConstrainedReconciliation[ConstantArray[1., {2, 2, 2}], {{ConstantArray[1, {2, 2, 2}]}, {16}}],
		Infinity
	]
	,
	16.
	,
	SameTest -> closeQ[10^-10],
	TestID -> "LinearlyConstrainedReconciliation-Rank3Array-MeetsTotal"
]

(* None leaves a sum free *)
TestCreate[
	With[{result = LinearlyConstrainedReconciliation[paperMatrix, {{15, None, None}, None}]},
		{Total[result[[1]]], result[[2 ;;]]}
	]
	,
	{15., N @ paperMatrix[[2 ;;]]}
	,
	SameTest -> closeQ[10^-10],
	TestID -> "LinearlyConstrainedReconciliation-NoneSums-OnlyConstrainedRowChanges"
]

(* A "Floating" row takes the sum of the matching column when that one is given *)
TestCreate[
	With[{result = LinearlyConstrainedReconciliation[paperMatrix, {{"Floating", None, None}, {9, None, None, None}}]},
		{Total[result[[1]]], Total[result[[All, 1]]]}
	]
	,
	{9., 9.}
	,
	SameTest -> closeQ[10^-10],
	TestID -> "LinearlyConstrainedReconciliation-FloatingRow-TakesColumnSum"
]

TestCreate[
	With[{result = LinearlyConstrainedReconciliation[{{1, 2, 3}, {4, 5, 6}, {7, 8, 9}}, "BalancedAccounts"]},
		Total[result, {2}] - Total[result]
	]
	,
	{0., 0., 0.}
	,
	SameTest -> closeQ[10^-10],
	TestID -> "LinearlyConstrainedReconciliation-BalancedAccounts-RowsEqualColumns"
]

TestCreate[
	LinearlyConstrainedReconciliation[{{1, 2, 3}, {4, 5, 6}, {7, 8, 9}}, "BalancedAccounts"]
	,
	LinearlyConstrainedReconciliation[{{1, 2, 3}, {4, 5, 6}, {7, 8, 9}}, {"Floating", "Floating"}]
	,
	TestID -> "LinearlyConstrainedReconciliation-BalancedAccounts-SameAsFloating"
]

(* Floating sums mixed with a known total *)
TestCreate[
	With[{
		result = LinearlyConstrainedReconciliation[{{1, 2, 3}, {4, 5, 6}, {7, 8, 9}}, {{"Floating", 20, "Floating"}, "Floating"}]
	},
		{Total[result[[2]]], Total[result[[All, 2]]], Total[result[[1]]] - Total[result[[All, 1]]]}
	]
	,
	{20., 20., 0.}
	,
	SameTest -> closeQ[10^-10],
	TestID -> "LinearlyConstrainedReconciliation-FloatingWithTotal-MeetsBoth"
]

(* Without constraints, the result is the input *)
TestCreate[
	LinearlyConstrainedReconciliation[paperMatrix, {None, None}]
	,
	N @ paperMatrix
	,
	TestID -> "LinearlyConstrainedReconciliation-NoConstraints-Unchanged"
]

(* Dependent constraints: the sums of the rows and of the columns are both the grand total *)
TestCreate[
	LinearlyConstrainedReconciliation[paperMatrix, {paperRows, paperColumns}, "FeasibilityChecks" -> False]
	,
	LinearlyConstrainedReconciliation[paperMatrix, {paperRows, paperColumns}]
	,
	SameTest -> closeQ[10^-9],
	TestID -> "LinearlyConstrainedReconciliation-NoChecks-SameResult"
]

TestCreate[
	LinearlyConstrainedReconciliation[paperMatrix, {paperRows, paperColumns}, "KeepSign" -> True, "FeasibilityChecks" -> False]
	,
	LinearlyConstrainedReconciliation[paperMatrix, {paperRows, paperColumns}, "KeepSign" -> True]
	,
	SameTest -> closeQ[10^-8],
	TestID -> "LinearlyConstrainedReconciliation-NoChecksGamma-SameResult"
]

(* "BalancedAccounts" alone lets the grand total of 45 move *)
TestCreate[
	With[{result = LinearlyConstrainedReconciliation[{{1, 2, 3}, {4, 5, 6}, {7, 8, 9}}, "BalancedAccounts", "TotalConstraint" -> Automatic]},
		{Total[result, 2], Total[result, {2}] - Total[result]}
	]
	,
	{45., {0., 0., 0.}}
	,
	SameTest -> closeQ[10^-10],
	TestID -> "LinearlyConstrainedReconciliation-TotalAutomatic-KeepsGrandTotal"
]

TestCreate[
	Total[
		LinearlyConstrainedReconciliation[{{1, 2, 3}, {4, 5, 6}, {7, 8, 9}}, "BalancedAccounts", "TotalConstraint" -> 50, "KeepSign" -> True],
		2
	]
	,
	50.
	,
	SameTest -> closeQ[10^-8],
	TestID -> "LinearlyConstrainedReconciliation-TotalValueGamma-MeetsTotal"
]

(* With normal priors and sd = |x0|, the adjustments to a total are proportional to x0^2 *)
TestCreate[
	LinearlyConstrainedReconciliation[{1, 2, 3}, {{}, {}}, "TotalConstraint" -> 12]
	,
	{1., 2., 3.} + 6. * {1, 4, 9} / 14
	,
	SameTest -> closeQ[10^-10],
	TestID -> "LinearlyConstrainedReconciliation-TotalOnly-WeightedLeastSquares"
]

(* None means no constraints. {{}, {}} is the same, also for a matrix, where {} would otherwise be row sums *)
TestCreate[
	{
		LinearlyConstrainedReconciliation[{1, 2, 3}, None],
		LinearlyConstrainedReconciliation[paperMatrix, None],
		LinearlyConstrainedReconciliation[paperMatrix, {{}, {}}],
		LinearlyConstrainedReconciliation[paperMatrix, None, "TotalConstraint" -> Automatic]
	}
	,
	{{1., 2., 3.}, N[paperMatrix], N[paperMatrix], N[paperMatrix]}
	,
	SameTest -> (And @@ MapThread[closeQ[10^-10], {#1, #2}]&),
	TestID -> "LinearlyConstrainedReconciliation-NoneConstraints-Unchanged"
]

TestCreate[
	{
		LinearlyConstrainedReconciliation[{1, 2, 3}, None, "TotalConstraint" -> 12],
		Total[LinearlyConstrainedReconciliation[paperMatrix, {{}, {}}, "TotalConstraint" -> 50], 2]
	}
	,
	{{1., 2., 3.} + 6. * {1, 4, 9} / 14, 50.}
	,
	SameTest -> (And[closeQ[10^-10][First[#1], First[#2]], Abs[Last[#1] - Last[#2]] < 10^-8]&),
	TestID -> "LinearlyConstrainedReconciliation-NoneConstraintsTotal-MeetsTotal"
]

TestCreate[
	LinearlyConstrainedReconciliation[paperMatrix, None, "ConstraintArrays"]
	,
	{{}, {}}
	,
	TestID -> "LinearlyConstrainedReconciliation-NoneConstraints-ConstraintArrays"
]

TestCreate[
	With[{arrays = LinearlyConstrainedReconciliation[paperMatrix, {paperRows, None}, "ConstraintArrays", "TotalConstraint" -> 1]},
		{Dimensions[arrays[[1]]], Normal @ Last[arrays[[1]]], arrays[[2]]}
	]
	,
	{{4, 3, 4}, ConstantArray[1., {3, 4}], {15., 26., -1., 1.}}
	,
	TestID -> "LinearlyConstrainedReconciliation-TotalConstraintArrays-AppendsOnes"
]

(* The row sums already imply a total of 40, so a total of 40 is redundant *)
TestCreate[
	LinearlyConstrainedReconciliation[paperMatrix, {paperRows, paperColumns}, "TotalConstraint" -> 40]
	,
	LinearlyConstrainedReconciliation[paperMatrix, {paperRows, paperColumns}]
	,
	SameTest -> closeQ[10^-9],
	TestID -> "LinearlyConstrainedReconciliation-RedundantTotal-SameResult"
]

(*
	A sparse 600 by 600 matrix has 1200 sum constraints, more than the limit for the dense eigensystem, so the
	dependency between the row and column sums is found with sparse Arnoldi iteration
*)
largeMatrix = BlockRandom[
	SparseArray[RandomInteger[{1, 600}, {6000, 2}] -> RandomReal[{1, 10}, 6000], {600, 600}],
	RandomSeeding -> 42
];
largeRows = BlockRandom[Total[largeMatrix, {2}] * RandomReal[{0.95, 1.05}, 600], RandomSeeding -> 43];
largeColumns = Total[largeMatrix] * Total[largeRows] / Total[largeMatrix, 2];

TestCreate[
	With[{result = LinearlyConstrainedReconciliation[largeMatrix, {largeRows, largeColumns}, "KeepSign" -> True]},
		{Head[result], sumsResidual[result, largeRows, largeColumns] / Max[largeRows], Min[result["NonzeroValues"]] > 0}
	]
	,
	{SparseArray, _?(LessEqualThan[10^-10]), True}
	,
	SameTest -> MatchQ,
	TestID -> "LinearlyConstrainedReconciliation-LargeSparse-MeetsSums"
]

TestCreate[
	LinearlyConstrainedReconciliation[largeMatrix, {largeRows, 1.01 * largeColumns}]
	,
	Failure["inconsistent", KeyValuePattern["MessageParameters" -> {1199, 1200}]]
	,
	{LinearlyConstrainedReconciliation::inconsistent}
	,
	SameTest -> MatchQ,
	TestID -> "LinearlyConstrainedReconciliation-LargeSparseInconsistent-Failure"
]

EndTestSection[]

(* ========================================================================= *)
(* Properties                                                                *)
(* ========================================================================= *)

BeginTestSection["LinearlyConstrainedReconciliation-Properties"]

TestCreate[
	LinearlyConstrainedReconciliation[paperMatrix, {paperRows, paperColumns}, "Properties"]
	,
	{
		"Values", "Mean", "StandardDeviation", "Around", "Distributions", "Quantiles", "ConstraintArrays",
		"PriorStandardDeviationArray", "Properties"
	}
	,
	TestID -> "LinearlyConstrainedReconciliation-Properties-List"
]

TestCreate[
	Keys @ LinearlyConstrainedReconciliation[paperMatrix, {paperRows, paperColumns}, {"Values", "Around", "Quantiles" -> 0.5}]
	,
	{"Values", "Around", "Quantiles"}
	,
	TestID -> "LinearlyConstrainedReconciliation-PropertyList-Association"
]

TestCreate[
	LinearlyConstrainedReconciliation[paperMatrix, {paperRows, paperColumns}, "Mean"]
	,
	LinearlyConstrainedReconciliation[paperMatrix, {paperRows, paperColumns}]
	,
	TestID -> "LinearlyConstrainedReconciliation-Mean-SameAsValues"
]

(* Scaled deviations resolve per element, and an array mixes absolute and scaled values *)
TestCreate[
	{
		LinearlyConstrainedReconciliation[paperMatrix, {paperRows, paperColumns}, "PriorStandardDeviationArray"],
		LinearlyConstrainedReconciliation[{1, -4}, {{}, {}}, "PriorStandardDeviationArray", "StandardDeviation" -> {2, Scaled[0.5]}]
	}
	,
	{N @ Abs[paperMatrix], {2., 2.}}
	,
	TestID -> "LinearlyConstrainedReconciliation-PriorStandardDeviationArray-Resolved"
]

(* Structural properties need no solution, so inconsistent constraints do not fail *)
TestCreate[
	LinearlyConstrainedReconciliation[paperMatrix, {paperRows, paperColumns + 1}, "PriorStandardDeviationArray", "StandardDeviation" -> 3]
	,
	ConstantArray[3., {3, 4}]
	,
	TestID -> "LinearlyConstrainedReconciliation-PriorStandardDeviationArray-NoSolve"
]

TestCreate[
	LinearlyConstrainedReconciliation[SparseArray[paperMatrix], {paperRows, paperColumns}, "PriorStandardDeviationArray"]
	,
	_SparseArray?(Normal[#] == N @ Abs[paperMatrix]&)
	,
	SameTest -> MatchQ,
	TestID -> "LinearlyConstrainedReconciliation-PriorStandardDeviationArraySparse-Sparse"
]

TestCreate[
	LinearlyConstrainedReconciliation[paperMatrix, {paperRows, paperColumns}, "PriorStandardDeviationArray", "StandardDeviation" -> -1]
	,
	Failure["sd", _]
	,
	{LinearlyConstrainedReconciliation::sd}
	,
	SameTest -> MatchQ,
	TestID -> "LinearlyConstrainedReconciliation-PriorStandardDeviationArrayInvalid-Failure"
]

(* Around matches Around of the posterior distributions, so gamma errors are asymmetric and stay on one side of 0 *)
TestCreate[
	With[{
		result = LinearlyConstrainedReconciliation[
			{{7, -3, 5}, {2, 9, 8}, {1, 4, 6}},
			{{11, 18, 11}, {10, 10, 20}},
			{"Distributions", "Around"},
			"KeepSign" -> True
		]
	},
		Max @ Abs[
			Map[{#["Value"], #["Uncertainty"]}&, Flatten[result["Around"]]]
			- Map[{#["Value"], #["Uncertainty"]}&, Around /@ Flatten[result["Distributions"]]]
		]
	]
	,
	0.
	,
	SameTest -> closeQ[10^-10],
	TestID -> "LinearlyConstrainedReconciliation-AroundGamma-MatchesDistributions"
]

(* Fixed elements are point masses, and Around of a fixed element is its value *)
TestCreate[
	With[{
		result = LinearlyConstrainedReconciliation[paperMatrix, {paperRows, paperColumns}, {"Distributions", "Around"}]
	},
		{
			Head /@ Flatten[result["Distributions"]],
			Mean[result["Distributions"][[3, 2]]],
			result["Around"][[3, 2]],
			Head[result["Around"][[1, 1]]]
		}
	]
	,
	{
		ReplacePart[ConstantArray[NormalDistribution, 12], 10 -> DataDistribution],
		0.,
		0.,
		Around
	}
	,
	TestID -> "LinearlyConstrainedReconciliation-Distributions-FixedIsPointMass"
]

TestCreate[
	With[{
		result = LinearlyConstrainedReconciliation[paperMatrix, {paperRows, paperColumns},
			{"Distributions", "Quantiles" -> 0.9},
			"KeepSign" -> {{True, False, True, False}, {False, True, False, True}, {True, False, True, False}}
		]
	},
		result["Quantiles"] - Map[Quantile[#, 0.9]&, result["Distributions"], {2}]
	]
	,
	ConstantArray[0., {3, 4}]
	,
	SameTest -> closeQ[10^-8],
	TestID -> "LinearlyConstrainedReconciliation-Quantiles-MatchDistributions"
]

(* A list of probabilities adds a last dimension *)
TestCreate[
	With[{
		result = LinearlyConstrainedReconciliation[paperMatrix, {paperRows, paperColumns}, {"Quantiles" -> {0.1, 0.9}, "Values"}]
	},
		{Dimensions[result["Quantiles"]], Min[result["Values"] - result["Quantiles"][[All, All, 1]]]}
	]
	,
	{{3, 4, 2}, _?(GreaterEqualThan[0])}
	,
	SameTest -> MatchQ,
	TestID -> "LinearlyConstrainedReconciliation-QuantileList-LastDimension"
]

TestCreate[
	With[{
		sparse = LinearlyConstrainedReconciliation[SparseArray[paperMatrix], {paperRows, paperColumns},
			{"Values", "StandardDeviation", "Around", "Distributions", "Quantiles" -> {0.1, 0.9}}
		],
		dense = LinearlyConstrainedReconciliation[paperMatrix, {paperRows, paperColumns},
			{"Values", "StandardDeviation", "Around", "Distributions", "Quantiles" -> {0.1, 0.9}}
		]
	},
		{
			Values[Head /@ sparse],
			Normal[sparse["Values"]] == dense["Values"],
			Normal[sparse["Quantiles"]] == dense["Quantiles"],
			Normal[sparse["Around"]] === dense["Around"]
		}
	]
	,
	{ConstantArray[SparseArray, 5], True, True, True}
	,
	TestID -> "LinearlyConstrainedReconciliation-SparseInput-SparseOutput"
]

EndTestSection[]

(* ========================================================================= *)
(* Failures                                                                  *)
(* ========================================================================= *)

BeginTestSection["LinearlyConstrainedReconciliation-Failures"]

(* The row totals add up to 40, the column totals to 41 *)
TestCreate[
	LinearlyConstrainedReconciliation[paperMatrix, {paperRows, paperColumns + {1, 0, 0, 0}}]
	,
	Failure["inconsistent", KeyValuePattern["MessageParameters" -> {6, 7}]]
	,
	{LinearlyConstrainedReconciliation::inconsistent}
	,
	SameTest -> MatchQ,
	TestID -> "LinearlyConstrainedReconciliation-InconsistentSums-Failure"
]

(* Without the checks, the least-squares compromise is returned with a warning *)
TestCreate[
	LinearlyConstrainedReconciliation[paperMatrix, {paperRows, paperColumns + {1, 0, 0, 0}}, "FeasibilityChecks" -> False]
	,
	_?(MatrixQ[#, Internal`RealValuedNumericQ]&)
	,
	{LinearlyConstrainedReconciliation::residual}
	,
	SameTest -> MatchQ,
	TestID -> "LinearlyConstrainedReconciliation-InconsistentNoChecks-ResidualWarning"
]

(* Fixing an element can make constraints inconsistent *)
TestCreate[
	LinearlyConstrainedReconciliation[{1, 2}, {{{1, 0}}, {5}}, "StandardDeviation" -> {0, 1}]
	,
	_Failure
	,
	{LinearlyConstrainedReconciliation::inconsistent}
	,
	SameTest -> MatchQ,
	TestID -> "LinearlyConstrainedReconciliation-InconsistentAfterFixing-Failure"
]

TestCreate[
	LinearlyConstrainedReconciliation[{1, 2}, {{{1, 1}}, {-1}}, "KeepSign" -> True]
	,
	_Failure
	,
	{LinearlyConstrainedReconciliation::infeasible}
	,
	SameTest -> MatchQ,
	TestID -> "LinearlyConstrainedReconciliation-KeepSignInfeasible-Failure"
]

TestCreate[
	LinearlyConstrainedReconciliation[{1, 0}, {{{1, 1}}, {3}}, "KeepSign" -> True, "StandardDeviation" -> 1]
	,
	_Failure
	,
	{LinearlyConstrainedReconciliation::gammazero}
	,
	SameTest -> MatchQ,
	TestID -> "LinearlyConstrainedReconciliation-GammaZeroMean-Failure"
]

(* A zero that is fixed has no prior, so KeepSign does not apply to it *)
TestCreate[
	LinearlyConstrainedReconciliation[{1, 0}, {{{1, 1}}, {3}}, "KeepSign" -> True]
	,
	{3., 0.}
	,
	SameTest -> closeQ[10^-9],
	TestID -> "LinearlyConstrainedReconciliation-GammaFixedZero-Allowed"
]

TestCreate[
	LinearlyConstrainedReconciliation[{{1, 2, 3}, {4, 5, 6}}, "BalancedAccounts"]
	,
	Failure["balanced", KeyValuePattern["MessageParameters" -> {{2, 3}}]]
	,
	{LinearlyConstrainedReconciliation::balanced}
	,
	SameTest -> MatchQ,
	TestID -> "LinearlyConstrainedReconciliation-BalancedAccountsRectangular-Failure"
]

TestCreate[
	LinearlyConstrainedReconciliation[{{1, 2, 3}, {4, 5, 6}}, {"Floating", "Floating"}]
	,
	Failure["floating", KeyValuePattern["MessageParameters" -> {{}, {3}}]]
	,
	{LinearlyConstrainedReconciliation::floating}
	,
	SameTest -> MatchQ,
	TestID -> "LinearlyConstrainedReconciliation-FloatingRectangular-Failure"
]

TestCreate[
	LinearlyConstrainedReconciliation[{1, 2, 3}, "BalancedAccounts"]
	,
	Failure["constraints", _]
	,
	{LinearlyConstrainedReconciliation::constraints}
	,
	SameTest -> MatchQ,
	TestID -> "LinearlyConstrainedReconciliation-BalancedAccountsVector-Failure"
]

TestCreate[
	LinearlyConstrainedReconciliation[paperMatrix, {{"Floating", None, None}, None}]
	,
	Failure["floating", KeyValuePattern["MessageParameters" -> {{1}, {}}]]
	,
	{LinearlyConstrainedReconciliation::floating}
	,
	SameTest -> MatchQ,
	TestID -> "LinearlyConstrainedReconciliation-FloatingWithNone-Failure"
]

TestCreate[
	LinearlyConstrainedReconciliation[paperMatrix, {paperRows, paperColumns}, "KeepSign" -> True, MaxIterations -> 1]
	,
	Failure["noconv", KeyValuePattern[{"Values" -> _?(MatrixQ[#, NumericQ]&), "Iterations" -> 1}]]
	,
	{LinearlyConstrainedReconciliation::noconv}
	,
	SameTest -> MatchQ,
	TestID -> "LinearlyConstrainedReconciliation-NoConvergence-FailureWithValues"
]

TestCreate[
	{
		LinearlyConstrainedReconciliation[paperMatrix, {paperRows, paperColumns}, "StandardDeviation" -> -1],
		LinearlyConstrainedReconciliation[paperMatrix, {paperRows, paperColumns}, "StandardDeviation" -> {1, 2}]
	}
	,
	{_Failure, _Failure}
	,
	{LinearlyConstrainedReconciliation::sd, LinearlyConstrainedReconciliation::sd}
	,
	SameTest -> MatchQ,
	TestID -> "LinearlyConstrainedReconciliation-InvalidDeviation-Failure"
]

TestCreate[
	LinearlyConstrainedReconciliation[paperMatrix, {paperRows, paperColumns}, "KeepSign" -> {True}]
	,
	_Failure
	,
	{LinearlyConstrainedReconciliation::keepsign}
	,
	SameTest -> MatchQ,
	TestID -> "LinearlyConstrainedReconciliation-InvalidKeepSign-Failure"
]

TestCreate[
	LinearlyConstrainedReconciliation[paperMatrix, {paperRows, paperColumns}, "TotalConstraint" -> 41]
	,
	Failure["inconsistent", _]
	,
	{LinearlyConstrainedReconciliation::inconsistent}
	,
	SameTest -> MatchQ,
	TestID -> "LinearlyConstrainedReconciliation-ConflictingTotal-Failure"
]

TestCreate[
	LinearlyConstrainedReconciliation[paperMatrix, "BalancedAccounts", "TotalConstraint" -> "Original"]
	,
	Failure["total", KeyValuePattern["MessageParameters" -> {"Original"}]]
	,
	{LinearlyConstrainedReconciliation::total}
	,
	SameTest -> MatchQ,
	TestID -> "LinearlyConstrainedReconciliation-InvalidTotal-Failure"
]

TestCreate[
	{
		LinearlyConstrainedReconciliation[{1, x}, {{{1, 1}}, {3}}],
		LinearlyConstrainedReconciliation[{1, 2}, {{{1, 1, 1}}, {3}}],
		LinearlyConstrainedReconciliation[{1, 2}, {{{1, 1}}, {3, 4}}],
		LinearlyConstrainedReconciliation[paperMatrix, {{1, 2}, None}]
	}
	,
	{_Failure, _Failure, _Failure, _Failure}
	,
	{
		LinearlyConstrainedReconciliation::array,
		LinearlyConstrainedReconciliation::matrix,
		LinearlyConstrainedReconciliation::matrix,
		LinearlyConstrainedReconciliation::sums
	}
	,
	SameTest -> MatchQ,
	TestID -> "LinearlyConstrainedReconciliation-InvalidArguments-Failure"
]

TestCreate[
	{
		LinearlyConstrainedReconciliation[paperMatrix, {paperRows, paperColumns}, "Unknown"],
		LinearlyConstrainedReconciliation[paperMatrix, {paperRows, paperColumns}, "Quantiles" -> 2],
		LinearlyConstrainedReconciliation[paperMatrix, {paperRows, paperColumns}, "Unknown" -> 1],
		LinearlyConstrainedReconciliation[paperMatrix]
	}
	,
	{_Failure, _Failure, _Failure, _Failure}
	,
	{
		LinearlyConstrainedReconciliation::prop,
		LinearlyConstrainedReconciliation::prop,
		LinearlyConstrainedReconciliation::optx,
		LinearlyConstrainedReconciliation::args
	}
	,
	SameTest -> MatchQ,
	TestID -> "LinearlyConstrainedReconciliation-InvalidPropertiesAndOptions-Failure"
]

EndTestSection[]
