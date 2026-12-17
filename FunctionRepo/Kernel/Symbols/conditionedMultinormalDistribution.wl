(* Wolfram Language Package *)

BeginPackage["FunctionRepo`ConditionedMultinormalDistribution`", {"FunctionRepo`"}]
(* Exported symbols added here with SymbolName::usage *)
GeneralUtilities`SetUsage[ConditionedMultinormalDistribution,
	"ConditionedMultinormalDistribution[dist$, {i$1 -> val$1, $$}, {j$1, j$2, $$}] gives the {j$1, j$2, $$} marginal of dist when the indices {i$1, $$} are conditioned to values {val$1, $$}"
];

Begin["`Private`"] (* Begin Private Context *)

ConditionedMultinormalDistribution::noDim = "Distribution has no dimensions left after conditioning on indices `1`";
ConditionedMultinormalDistribution::dupIndex = "Duplicate indices found among the conditioning indices `1` and marginalization indices `2`";
ConditionedMultinormalDistribution[dist_, {}] := dist;
ConditionedMultinormalDistribution[dist_, {}, All] := dist;

ConditionedMultinormalDistribution[dist_, {}, marginals_] := 
	MarginalDistribution[dist, marginals];

ConditionedMultinormalDistribution[dist_, rule_Rule, rest___] :=
	ConditionedMultinormalDistribution[dist, Flatten @ {Thread[rule]}, rest];

ConditionedMultinormalDistribution[Inactive[MultinormalDistribution][cov_?SquareMatrixQ], rest___] := 
	ConditionedMultinormalDistribution[
		Inactive[MultinormalDistribution][ConstantArray[0, Length[cov]], cov],
		rest
	];

ConditionedMultinormalDistribution[
	Alternatives[
		(head : MultinormalDistribution)[mu_, cov_]?DistributionParameterQ,
		(head : Inactive[MultinormalDistribution])[mu_ , cov_] /; With[
			{lm = Length[mu]},
			lm === Length[cov] && lm > 1
		]
	],
	rules : {(_Integer -> _) ..},
	marginals : (_Integer | {__Integer} | All) : All
] := With[{
	eval = ConditionedMultinormalDistribution[{mu, cov}, rules, marginals]
},
	Replace[
		ConditionedMultinormalDistribution[{mu, cov}, rules, marginals],
		{
			{m_?VectorQ, c_?MatrixQ} :> head[m, c],
			{m_, var_} :> NormalDistribution[m, Sqrt[var]]
		}
	] /; ListQ[eval]
];

ConditionedMultinormalDistribution[
	{mu_?VectorQ, cov_?SquareMatrixQ},
	rules : {(_Integer -> _) ..},
	marginals : (_Integer | {__Integer} | All) : All
] /; Replace[
	DuplicateFreeQ[Flatten @ {rules[[All, 1]], marginals}],
	False :> (Message[ConditionedMultinormalDistribution::dupIndex, rules[[All, 1]], marginals]; False)
]:= Module[{
	dim = Length[mu],
	indexKeep, indexDrop,
	partitionedMu, partionedCov ,
	rulesNoDup, conditionValues,
	inv22, dist,
	sparseQ, symmetrizedQ,
	numericQ
},
	Condition[
		sparseQ = Head[cov] === SparseArray;
		symmetrizedQ = Head[cov] === StructuredArray;
		rulesNoDup = AssociationThread[Mod[rules[[All, 1]], dim, 1], rules[[All, 2]]];
		indexDrop = Keys[rulesNoDup];
		conditionValues = Values[rulesNoDup];
		numericQ = MatrixQ[cov, NumericQ] && VectorQ[conditionValues, NumericQ];
		indexKeep = Replace[
			marginals,
			{
				All :> Complement[Range[dim], indexDrop], 
				i_Integer :> {Mod[i, dim, 1]},
				ints_List :> Mod[ints, dim, 1]
			}
		];
		partitionedMu = mu[[#]] & /@ {indexKeep, indexDrop};
		partionedCov = {
			{cov[[indexKeep, indexKeep]], cov[[indexKeep, indexDrop]]},
			{cov[[indexDrop, indexKeep]], cov[[indexDrop, indexDrop]]}
		};
		inv22 = Which[
			numericQ && sparseQ,
				LinearSolve[partionedCov[[2, 2]]],
			numericQ && symmetrizedQ, (* LinearSolve is better optimized for sparse numerical arrays *)
				LinearSolve[SparseArray @ partionedCov[[2, 2]]],
			True,
				With[{inv = Inverse[partionedCov[[2, 2]]]},
					Function[inv . #]
				]
		];
		dist = Quiet[
			{
				partitionedMu[[1]] + partionedCov[[1, 2]] . inv22[Subtract[conditionValues, partitionedMu[[2]]]],
				Replace[
					Subtract[
						partionedCov[[1, 1]], 
						partionedCov[[1, 2]] . If[ sparseQ,
							SparseArray @ inv22[partionedCov[[2, 1]]],
							inv22[partionedCov[[2, 1]]]
						]
					],
					m_?(MatrixQ[#, NumericQ]&) :> Divide[Transpose[m] + m, 2] (* guarantees symmetry of numerical results *)
				]
			},
			LinearSolve::exanexb
		];
		If[ IntegerQ[marginals],
			Flatten[dist],
			If[ symmetrizedQ,
				MapAt[SymmetrizedArray[#, Automatic, Symmetric[{1, 2}]]&, dist, 2],
				dist
			]
		]
		,
		And[
			Replace[
				Length[rules] < dim,
				False :> (Message[ConditionedMultinormalDistribution::noDim, rules[[All, 1]]]; False)
			],
			Length[cov] === dim
		]
	]
];

End[] (* End Private Context *)

EndPackage[]