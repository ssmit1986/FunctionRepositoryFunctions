(* Wolfram Language Package *)

(*
	Reconciles a numeric array with linear equality constraints by minimising the cross entropy (KL divergence) from
	independent priors centred on the array, as in generalised cross-entropy balancing of national accounts. Only the
	parametric priors are supported: a normal prior, which allows sign changes, and a gamma prior, which keeps the sign.
	The constraints hold for the posterior means, and each posterior is an exponential tilt of its prior.

	With normal priors only, the problem is generalised least squares and is solved in closed form. With any gamma
	prior, a damped Newton iteration solves the dual problem, ported from SolveGCE in the AlgebraicModeling project.
*)

BeginPackage["FunctionRepo`LinearlyConstrainedReconciliation`", {"FunctionRepo`"}]

GeneralUtilities`SetUsage[LinearlyConstrainedReconciliation, "
LinearlyConstrainedReconciliation[x$, {a$, b$}] adjusts the real array x$ so that its elements satisfy the linear \
constraints a$ . Flatten[x$] == b$, moving each element as little as its prior allows.
LinearlyConstrainedReconciliation[m$, {rows$, cols$}] adjusts the matrix m$ to have the row sums rows$ and the column \
sums cols$.
LinearlyConstrainedReconciliation[m$, 'BalancedAccounts'] adjusts the matrix m$ so that each row sum equals the sum of \
the matching column.
LinearlyConstrainedReconciliation[x$, None] imposes no constraints other than the option 'TotalConstraint'. Without a numeric \
total, x$ is returned unchanged. {{}, {}} is the same as None.
LinearlyConstrainedReconciliation[x$, spec$, prop$] gives the property prop$ of the reconciled array.
* Each element has an independent prior centred on its value in x$: a normal distribution, or a gamma distribution \
that keeps the sign of the element. The result is the array of posterior means that minimises the cross entropy from \
the priors. The constraints hold for these means.
* The constraint matrix a$ has the dimensions {k$, n$}, with n$ the number of elements of x$, or {k$, d$$} with d$$ \
the dimensions of x$. A list of k$ arrays with the dimensions of x$ works too. b$ is a vector of k$ reals.
* Each entry of rows$ and cols$ is a real (the required sum), None (no constraint) or 'Floating' (the same sum as the \
matching column or row). rows$ or cols$ can also be None or 'Floating' as a whole. 'BalancedAccounts' is the same as \
{'Floating', 'Floating'}.
* Array-valued results have the dimensions of x$, and are a SparseArray if x$ is one.
* The properties prop$ are:
	* 'Values' or 'Mean': the reconciled array (the default)
	* 'StandardDeviation': the posterior standard deviations
	* 'Around': Around of each posterior distribution: the median with asymmetric errors for gamma priors, the mean \
with the standard deviation for normal priors
	* 'Distributions': the posterior distribution of each element
	* 'Quantiles' -> q$: the posterior quantiles; a list of quantiles adds a last dimension
	* 'ConstraintArrays': the constraints {a$, b$}, with a$ of dimensions {k$, d$$}, without solving anything
	* 'PriorStandardDeviationArray': the prior standard deviations, as set by the option 'StandardDeviation', without solving anything
	* 'Properties': the list of properties
* A list of properties gives an association of their values.
* The options are:
	* 'StandardDeviation' -> Scaled[1]: the prior standard deviation, as a real, Scaled[r$] (r$ times the absolute value) \
or an array of these. Elements with standard deviation 0 are fixed.
	* 'KeepSign' -> False: True or False, or an array of these, to use a gamma prior that keeps the sign of an element
	* 'TotalConstraint' -> None: the required sum of all elements, as a real, Automatic (the sum of x$) or None (no constraint)
	* 'FeasibilityChecks' -> True: whether to check that the constraints are consistent and feasible before solving
	* MaxIterations -> 100: the maximum number of Newton iterations for gamma priors
"];

Begin["`Private`"] (* Begin Private Context *)

Options[LinearlyConstrainedReconciliation] = {
	"StandardDeviation" -> Scaled[1],
	"KeepSign"          -> False,
	"TotalConstraint"   -> None,
	"FeasibilityChecks" -> True,
	MaxIterations       -> 100
};

LinearlyConstrainedReconciliation::args = "LinearlyConstrainedReconciliation expects an array, a constraint \
specification, an optional property and options, but got `1` arguments.";
LinearlyConstrainedReconciliation::optx = "Unknown option `1` in LinearlyConstrainedReconciliation.";
LinearlyConstrainedReconciliation::array = "The first argument must be a non-empty array of real numbers, but got `1`.";
LinearlyConstrainedReconciliation::constraints = "`1` is not a valid constraint specification for an array of \
dimensions `2`. Use {a, b} with a constraint matrix a and a vector b, {rowSums, columnSums} for a matrix, \
\"BalancedAccounts\" for a matrix, or None for no constraints.";
LinearlyConstrainedReconciliation::targets = "The constraint values `1` must be a vector of real numbers.";
LinearlyConstrainedReconciliation::matrix = "The constraint matrix must be an array of real numbers with the \
dimensions `1` or `2`, but got `3`.";
LinearlyConstrainedReconciliation::sums = "The `1` sums `2` must be None, \"Floating\" or a list of `3` entries that \
are each a real number, None or \"Floating\".";
LinearlyConstrainedReconciliation::floating = "The \"Floating\" sums of the rows `1` and the columns `2` have no \
matching column or row sum: it either does not exist or is None.";
LinearlyConstrainedReconciliation::balanced = "\"BalancedAccounts\" requires a square matrix, but got a matrix of \
dimensions `1`.";
LinearlyConstrainedReconciliation::sd = "The option \"StandardDeviation\" must be a non-negative real, Scaled[r] with \
a non-negative real r, or an array of these with the dimensions `1`, but got `2`.";
LinearlyConstrainedReconciliation::keepsign = "The option \"KeepSign\" must be True, False or an array of these with \
the dimensions `1`, but got `2`.";
LinearlyConstrainedReconciliation::total = "The option \"TotalConstraint\" must be None, Automatic or a real number, but got `1`.";
LinearlyConstrainedReconciliation::checks = "The option \"FeasibilityChecks\" must be True or False, but got `1`.";
LinearlyConstrainedReconciliation::maxit = "The option MaxIterations must be a positive integer, but got `1`.";
LinearlyConstrainedReconciliation::prop = "`1` is not a known property. The known properties are `2`, and \
\"Quantiles\" -> q with q a probability or a list of probabilities.";
LinearlyConstrainedReconciliation::gammazero = "The `1` elements at the positions `2` keep their sign but are zero \
with a positive standard deviation, so they have no sign to keep. Use a small value with the intended sign and a \
standard deviation that is not much larger than that value, or fix them with a standard deviation of 0.";
LinearlyConstrainedReconciliation::inconsistent = "The constraints are inconsistent: the constraint matrix of the \
elements that can change has rank `1`, but with the constraint values added it has rank `2`.";
LinearlyConstrainedReconciliation::infeasible = "The constraints cannot be satisfied while the elements with \
\"KeepSign\" keep their signs.";
LinearlyConstrainedReconciliation::residual = "The result does not satisfy the constraints: the largest constraint \
residual is `1`. The constraints may be inconsistent; use \"FeasibilityChecks\" -> True to check them.";
LinearlyConstrainedReconciliation::noconv = "The iteration did not converge after `1` iterations. The largest \
constraint residual is `2`.";

$properties = {
	"Values", "Mean", "StandardDeviation", "Around", "Distributions", "Quantiles", "ConstraintArrays",
	"PriorStandardDeviationArray", "Properties"
};

(* The properties that need no solution *)
$structuralProperties = {"ConstraintArrays", "PriorStandardDeviationArray", "Properties"};

(* Residual of the scaled constraints at which the Newton iteration stops *)
$tolerance = 10^-10;

(*
	Residual of the scaled constraints above which a solution gets a warning. A consistent closed-form solution is
	exact up to rounding, so a larger residual means that inconsistent constraints were not caught by the checks.
*)
$residualTolerance = 10^-6;

(* Relative tolerance of the rank test. The ranks are taken from A.Sigma.A^T, which squares the singular values of A *)
$rankTolerance = 10^-12;

(* The largest relative component of b along a dependency of the constraints that still counts as consistent *)
$consistencyTolerance = 10^-8;

(* Above this number of constraints, the null vectors of the Gram matrix come from sparse Arnoldi iteration *)
$denseEigenLimit = 1000;

(* The smallest relative sign margin that counts as feasible in the KeepSign check *)
$minimumSignMargin = 10^-8;

realQ = Internal`RealValuedNumericQ;

sumEntryQ[entry_] := MatchQ[entry, _?realQ | None | "Floating"];
$sumsPattern = None | "Floating" | _?(VectorQ[#, sumEntryQ]&);

(* ================ Entry points ================ *)

With[{
	propertySpec = Alternatives[_String, "Quantiles" -> _, {(_String | ("Quantiles" -> _)) ..}]
},
	LinearlyConstrainedReconciliation[x_, spec_, prop : propertySpec, opts : OptionsPattern[]] := reconcile[
		x, spec, prop, {opts}
	];
	LinearlyConstrainedReconciliation[x_, spec_, opts : OptionsPattern[]] /; FreeQ[Flatten @ {opts}, "Quantiles" -> _, {1}] :=
		reconcile[x, spec, "Values", {opts}]
];

LinearlyConstrainedReconciliation[args___] := failure["args", {Length[{args}]}];

(* Enclose wraps a confirmed Failure in a "ConfirmationFailed" one; give back the original, which carries the message *)
unwrapFailure[enclosed : Failure["ConfirmationFailed", data_Association]] := Replace[
	Lookup[data, "Expression"],
	Except[_Failure] -> enclosed
];
unwrapFailure[result_] := result;

(* Issues the message LinearlyConstrainedReconciliation::tag and returns a Failure that carries it *)
failure[tag_String, parameters_List, data_Association : <||>] := (
	Message[MessageName[LinearlyConstrainedReconciliation, tag], Sequence @@ parameters];
	Failure[tag,
		Join[
			<|
				"MessageTemplate"   :> MessageName[LinearlyConstrainedReconciliation, tag],
				"MessageParameters" -> parameters
			|>,
			data
		]
	]
);

(* The arguments are bound to local variables before Enclose, so that large arrays are not inserted into its body *)
reconcile[x_, spec_, prop_, opts_List] := Module[{
	x0 = x, constraintSpec = spec, property = prop, options, dims, constraints, problem, solution
},
	unwrapFailure @ Enclose[
		options = Confirm @ checkOptions[opts];
		dims = Confirm @ checkArray[x0];
		Confirm @ checkProperty[property];
		constraints = totalConstraint[Confirm @ constraintSystem[dims, constraintSpec], options["TotalConstraint"], x0];
		If[ SubsetQ[$structuralProperties, Flatten[{property}]],
			problem = Confirm @ structuralProblem[x0, dims, constraints, options];
			solution = None
			,
			problem = Confirm @ reconciliationProblem[x0, dims, constraints, options];
			If[ options["FeasibilityChecks"],
				problem = Confirm @ checkFeasibility[problem]
			];
			solution = Confirm @ solveProblem[problem, options[MaxIterations], options["FeasibilityChecks"]]
		];
		propertyValue[problem, solution, property]
	]
];

(* ================ Argument checks ================ *)

checkOptions[opts_List] := Module[{
	unknown = FilterRules[opts, Except[Options[LinearlyConstrainedReconciliation]]],
	values
},
	If[unknown =!= {}, Return[failure["optx", {First[unknown]}], Module]];
	values = AssociationMap[
		OptionValue[LinearlyConstrainedReconciliation, opts, #]&,
		Keys @ Options[LinearlyConstrainedReconciliation]
	];
	Which[
		!MatchQ[values["TotalConstraint"], None | Automatic | _?realQ],
			failure["total", {values["TotalConstraint"]}]
		,
		!BooleanQ[values["FeasibilityChecks"]],
			failure["checks", {values["FeasibilityChecks"]}]
		,
		!MatchQ[values[MaxIterations], _Integer?Positive],
			failure["maxit", {values[MaxIterations]}]
		,
		True,
			values
	]
];

checkArray[x_] := If[ArrayQ[x, _, realQ] && Min[Dimensions[x]] > 0,
	Dimensions[x],
	failure["array", {Short[x]}]
];

checkProperty[props_List] := FirstCase[checkProperty /@ props, _Failure, Null];
checkProperty[prop_String] /; MemberQ[DeleteCases[$properties, "Quantiles"], prop] := Null;
checkProperty["Quantiles" -> q_] /; probabilitiesQ[q] := Null;
checkProperty[prop_] := failure["prop", {prop, DeleteCases[$properties, "Quantiles"]}];

probabilitiesQ[q_?realQ] := 0 <= q <= 1;
probabilitiesQ[q : {__?realQ}] := AllTrue[q, 0 <= # <= 1&];
probabilitiesQ[_] := False;

(* ================ Constraints ================ *)

(* An association with the flat constraint matrix, k by n and sparse, and the vector of its k values *)

(*
	No constraints, so only the option "TotalConstraint" can add one. Without constraints the matrix is {}, since a SparseArray
	with a dimension 0 evaluates to {}. This comes first, because {} also matches the pattern of row sums.
*)
constraintSystem[_, None | {{}, {}}] := <|"Matrix" -> {}, "Targets" -> {}|>;

constraintSystem[dims : {n_, n_}, "BalancedAccounts"] := constraintSystem[dims, {"Floating", "Floating"}];
constraintSystem[dims : {_, _}, "BalancedAccounts"] := failure["balanced", {dims}];

(* Row sums are a vector or a scalar, while a constraint matrix has at least two dimensions *)
constraintSystem[dims : {_, _}, {rows : $sumsPattern, columns_}] := sumConstraints[dims, rows, columns];

constraintSystem[dims_, {a_, b_}] := linearConstraints[dims, a, b];

constraintSystem[dims_, spec_] := failure["constraints", {Short[spec], dims}];

linearConstraints[dims_, a_, b_] := Module[{
	n = Times @@ dims,
	targets, k, matrix
},
	If[!VectorQ[b, realQ], Return[failure["targets", {Short[b]}], Module]];
	targets = Developer`ToPackedArray @ N @ Normal[b];
	k = Length[targets];
	matrix = Quiet @ SparseArray[a];
	Which[
		!MatchQ[matrix, _SparseArray?(ArrayQ[#, _, realQ]&)],
			failure["matrix", {{k, n}, Join[{k}, dims], Short[a]}]
		,
		Dimensions[matrix] === {k, n},
			<|"Matrix" -> N[matrix], "Targets" -> targets|>
		,
		Dimensions[matrix] === Join[{k}, dims],
			<|"Matrix" -> N @ ArrayReshape[matrix, {k, n}], "Targets" -> targets|>
		,
		True,
			failure["matrix", {{k, n}, Join[{k}, dims], Dimensions[matrix]}]
	]
];

(* Appends the constraint on the sum of all elements. A total that the other constraints imply is redundant *)
totalConstraint[constraints_, None, _] := constraints;
totalConstraint[constraints_, Automatic, x0_] := totalConstraint[constraints, Total[x0, Infinity], x0];
totalConstraint[constraints_, total_, x0_] := With[{
	ones = SparseArray[ConstantArray[1., {1, Times @@ Dimensions[x0]}]]
},
	<|
		"Matrix"  -> If[constraints["Matrix"] === {}, ones, Join[constraints["Matrix"], ones]],
		"Targets" -> Developer`ToPackedArray[Append[constraints["Targets"], N[total]], Real]
	|>
];

(* Row and column sums of a matrix, with "Floating" sums tied to the matching column or row *)
sumConstraints[dims : {m_, n_}, rowSpec_, columnSpec_] := Module[{
	rows, columns, equations, k
},
	unwrapFailure @ Enclose[
		rows = Confirm @ sumList[rowSpec, m, "row"];
		columns = Confirm @ sumList[columnSpec, n, "column"];
		Confirm @ checkFloating[rows, columns];
		equations = Join[
			MapIndexed[rowEquation[#1, First[#2], columns]&, rows],
			MapIndexed[columnEquation[#1, First[#2], rows]&, columns]
		];
		k = Length[equations];
		<|
			"Matrix"  -> If[k == 0, {}, sumMatrix[equations, dims]],
			"Targets" -> Developer`ToPackedArray[N @ equations[[All, 4]], Real]
		|>
	]
];

sumList[spec : None | "Floating", length_, _] := ConstantArray[spec, length];
sumList[spec : $sumsPattern, length_, _] /; Length[spec] == length := Normal[spec];
sumList[spec_, length_, name_] := failure["sums", {name, Short[spec], length}];

(* A "Floating" sum needs a matching sum on the other side that exists and is not None *)
checkFloating[rows_, columns_] := With[{
	badRows = Select[Range[Length[rows]], rows[[#]] === "Floating" && unmatchedQ[columns, #]&],
	badColumns = Select[Range[Length[columns]], columns[[#]] === "Floating" && unmatchedQ[rows, #]&]
},
	If[badRows === badColumns === {},
		Null,
		failure["floating", {badRows, badColumns}]
	]
];

unmatchedQ[sums_, i_] := i > Length[sums] || sums[[i]] === None;

(*
	Each equation is {row, column, column coefficient, value}: the sum of the row (if row > 0) plus the column
	coefficient times the sum of the column (if column > 0) equals the value. Two "Floating" sums give one equation,
	row i minus column i equals 0.
*)
rowEquation[None, _, _] := Nothing;
rowEquation[value_?realQ, i_, _] := {i, 0, 0, value};
rowEquation["Floating", i_, columns_] := Replace[columns[[i]], {
	"Floating" -> {i, i, -1, 0},
	value_ :> {i, 0, 0, value}
}];

columnEquation[None, _, _] := Nothing;
columnEquation[value_?realQ, j_, _] := {0, j, 1, value};
columnEquation["Floating", j_, rows_] := Replace[rows[[j]], {
	"Floating" -> Nothing,
	value_ :> {0, j, 1, value}
}];

(*
	The flat k by m n constraint matrix, built from index arrays. The row parts and the column parts each have
	distinct positions, so they are built separately and added: a "Floating" pair cancels on the diagonal element.
*)
sumMatrix[equations_, {m_, n_}] := With[{
	k = Length[equations],
	withRow = Flatten @ Position[equations[[All, 1]], _?Positive, {1}, Heads -> False],
	withColumn = Flatten @ Position[equations[[All, 2]], _?Positive, {1}, Heads -> False]
},
	Plus[
		sparsePart[k, m * n, withRow, n * (equations[[withRow, 1]] - 1), Range[n], ConstantArray[1., Length[withRow]]],
		sparsePart[k, m * n, withColumn, equations[[withColumn, 2]], n * Range[0, m - 1], N @ equations[[withColumn, 3]]]
	]
];

(*
	Equation e gets the coefficient c[[e]] on the flat positions offset[[e]] + steps. The equations and steps are
	increasing, so the column indices of each row are sorted and the matrix can be built from its raw (CSR) form.
*)
sparsePart[k_, length_, {}, ___] := SparseArray[{}, {k, length}, 0.];
sparsePart[k_, length_, equations_, offsets_, steps_, coefficients_] := Module[{
	counts = ConstantArray[0, k]
},
	counts[[equations]] = Length[steps];
	SparseArray[
		Automatic,
		{k, length},
		0.,
		{
			1,
			{Prepend[Accumulate[counts], 0], Partition[Flatten @ Outer[Plus, offsets, steps], 1]},
			Flatten @ Transpose[ConstantArray[coefficients, Length[steps]]]
		}
	]
];

(* ================ The problem ================ *)

(*
	The elements with a positive standard deviation are free; the fixed ones move to the right-hand side. All the
	quantities of the free elements are divided by the scale, so that the multipliers are of order 1.
*)
reconciliationProblem[x_, dims_, constraints_, options_] := Module[{
	x0 = Flatten[N[x]],
	matrix = constraints["Matrix"],
	deviations, keepSign, free, freeMatrix, mean, deviation, groups, scale
},
	unwrapFailure @ Enclose[
		deviations = Confirm @ resolveDeviations[options["StandardDeviation"], x0, dims];
		keepSign = Confirm @ resolveKeepSign[options["KeepSign"], dims];
		free = positivePositions[deviations];
		mean = Normal[x0[[free]]];
		deviation = Normal[deviations[[free]]];
		groups = PositionIndex @ If[BooleanQ[keepSign],
			ConstantArray[priorFamily[keepSign], Length[free]],
			priorFamily /@ Normal[keepSign[[free]]]
		];
		Confirm @ checkPriors[groups, free, mean, deviation, dims];
		(* Without constraints the matrix is {}, since a SparseArray with a dimension 0 evaluates to {} *)
		freeMatrix = If[matrix === {}, {}, matrix[[All, free]]];
		scale = If[free === {}, 1., Max[Abs[mean] + 3 * deviation]];
		<|
			"Dimensions"  -> dims,
			"Initial"     -> x0,
			"Free"        -> free,
			"Constraints" -> constraints,
			"Deviations"  -> deviations,
			"Mean"        -> mean,
			"Deviation"   -> deviation,
			"Groups"      -> groups,
			"Scale"       -> scale,
			"Matrix"      -> freeMatrix,
			"Targets"     -> If[matrix === {},
				{},
				Normal[constraints["Targets"] - matrix . x0 + freeMatrix . mean] / scale
			]
		|>
	]
];

(* The flat vector of prior standard deviations, sparse when the array is *)
(* The parts of the problem that the structural properties need, without the checks of the priors *)
structuralProblem[x_, dims_, constraints_, options_] := Module[{
	x0 = Flatten[N[x]]
},
	unwrapFailure @ Enclose[
		<|
			"Dimensions"  -> dims,
			"Initial"     -> x0,
			"Constraints" -> constraints,
			"Deviations"  -> Confirm @ resolveDeviations[options["StandardDeviation"], x0, dims]
		|>
	]
];

resolveDeviations[spec_, x0_, dims_] := Module[{
	deviations = Quiet @ deviationArray[spec, x0, dims]
},
	If[VectorQ[deviations, realQ] && Min[deviations, 0] >= 0,
		deviations,
		failure["sd", {dims, Short[spec]}]
	]
];

deviationArray[sd_?realQ, x0_, _] := ConstantArray[N[sd], Length[x0]];
deviationArray[Scaled[r_?realQ], x0_, _] := N[r] * Abs[x0];
deviationArray[sd_?(ArrayQ[#, _, realQ]&), x0_, dims_] /; Dimensions[sd] === dims := Flatten[N[sd]];
deviationArray[sd_?ArrayQ, x0_, dims_] /; Dimensions[sd] === dims := MapThread[
	Replace[#1, {Scaled[r_?realQ] :> N[r] * Abs[#2], value_?realQ :> N[value]}]&,
	{Flatten[Normal[sd]], Normal[x0]}
];
deviationArray[___] := $Failed;

resolveKeepSign[keep_?BooleanQ, _] := keep;
resolveKeepSign[keep_?(ArrayQ[#, _, BooleanQ]&), dims_] /; Dimensions[keep] === dims := Flatten[keep];
resolveKeepSign[keep_, dims_] := failure["keepsign", {dims, Short[keep]}];

positivePositions[vector_SparseArray] /; vector["Background"] == 0 := With[{
	positions = Flatten @ vector["NonzeroPositions"],
	values = vector["NonzeroValues"]
},
	Pick[positions, UnitStep[-values], 0]
];
positivePositions[vector_] := Pick[Range[Length[vector]], UnitStep[-Normal[vector]], 0];

(* Each family checks the priors of its elements. Fixed elements have no prior, so they are never checked *)
checkPriors[groups_, free_, mean_, deviation_, dims_] := FirstCase[
	KeyValueMap[
		checkFamilyPriors[#1, free[[#2]], mean[[#2]], deviation[[#2]], dims]&,
		groups
	],
	_Failure,
	Null
];

arrayPosition[index_, dims_] := IntegerDigits[index - 1, MixedRadix[dims], Length[dims]] + 1;

(* ================ Feasibility checks ================ *)

(*
	Rouche-Capelli: the constraints of the free elements are consistent if A and [A | b] have the same rank, that is, if
	b is orthogonal to every null vector z of A^T (z . A == 0). Those are the null vectors of the k by k Gram matrix
	A.Sigma.A^T, which has the rank of A. Each null vector is a dependency between the constraints; dropping one
	constraint per independent dependency, chosen by pivoted QR of the null vectors, leaves independent constraints.
*)
checkFeasibility[problem_] := If[Length[problem["Targets"]] > 0,
	independentConstraints[problem],
	problem
];

independentConstraints[problem_] := Module[{
	matrix = problem["Matrix"],
	targets = problem["Targets"],
	k, nullVectors, rank, scale, keep
},
	k = Length[targets];
	nullVectors = If[problem["Free"] === {},
		IdentityMatrix[k],
		gramNullVectors[gramMatrix[matrix, scaledVariance[problem]]]
	];
	If[nullVectors === {}, Return[problem, Module]];
	rank = k - Length[nullVectors];
	(* The size of b and of A . m, the image of the prior, against which a violation counts *)
	scale = Norm[targets] + If[problem["Free"] === {}, 0, Norm[matrix . problem["Mean"] / problem["Scale"]]];
	If[Max[Abs[nullVectors . targets]] > $consistencyTolerance * Max[scale, $MinMachineNumber],
		Return[failure["inconsistent", {rank, rank + 1}], Module]
	];
	keep = Complement[Range[k], Take[pivotOrder[nullVectors], k - rank]];
	Join[problem, <|"Matrix" -> matrix[[keep]], "Targets" -> targets[[keep]]|>]
];

(*
	An orthonormal basis of the null space of the symmetric positive semi-definite Gram matrix: the eigenvectors with
	eigenvalues below $rankTolerance times the largest. Large matrices use sparse shift-invert Arnoldi for the smallest
	eigenvalues, with a small negative shift to keep the shifted matrix definite, and ask for more until some of them
	are not null. If Arnoldi fails, the dense eigensystem is used.
*)
gramNullVectors[gram_] /; Length[gram] > $denseEigenLimit := Module[{
	k = Length[gram],
	bound = Max[Total[Abs[gram], {2}]],
	count = 8,
	system, null
},
	While[True,
		system = Quiet @ Check[Eigensystem[gram, -count, Method -> {"Arnoldi", "Shift" -> -10^-8 * bound}], $Failed];
		If[!MatchQ[system, {_?(VectorQ[#, realQ]&), _?(MatrixQ[#, realQ]&)}],
			Return[denseNullVectors[gram], Module]
		];
		null = Pick[system[[2]], Thread[Abs[system[[1]]] <= $rankTolerance * bound]];
		If[Length[null] < count || count >= k - 2, Break[]];
		count = Min[2 * count, k - 2]
	];
	If[null === {}, {}, Orthogonalize[null]]
];
gramNullVectors[gram_] := denseNullVectors[gram];

denseNullVectors[gram_] := With[{
	system = Eigensystem[Normal[gram]]
},
	(* A zero Gram matrix has only null vectors, and the comparison with 0 then keeps them all *)
	Pick[system[[2]], Thread[Abs[system[[1]]] <= $rankTolerance * Max[Abs[system[[1]]]]]]
];

(* The order of the columns that pivoted QR takes, most independent first *)
pivotOrder[matrix_] := With[{
	permutation = Last @ QRDecomposition[matrix, Pivoting -> True]
},
	If[MatrixQ[permutation], Range[Length[permutation]] . permutation, permutation]
];

(*
	The elements of a family that keeps the sign need a strictly positive margin to their sign. A linear program
	maximises the smallest margin relative to the prior mean, capped at 1, over the solutions of the constraints. A
	converged solution already proves feasibility, so this only runs when the Newton iteration fails, to tell
	infeasibility apart.
*)
signsFeasibleQ[problem_] := Module[{
	matrix = problem["Matrix"],
	mean = problem["Mean"] / problem["Scale"],
	gammaElements = signKeepingElements[problem],
	n, g, k, inequalities, solution
},
	n = Length[mean];
	g = Length[gammaElements];
	k = Length[problem["Targets"]];
	inequalities = SparseArray[
		Join[
			Thread[Thread[{Range[g], gammaElements}] -> Sign[mean[[gammaElements]]]],
			Thread[Thread[{Range[g], n + 1}] -> -Abs[mean[[gammaElements]]]],
			{{g + 1, n + 1} -> -1.}
		],
		{g + 1, n + 1}
	];
	solution = Quiet @ LinearOptimization[
		Append[ConstantArray[0., n], -1.],
		{inequalities, Append[ConstantArray[0., g], 1.]},
		{Join[matrix, SparseArray[{}, {k, 1}, 0.], 2], -problem["Targets"]}
	];
	VectorQ[solution, realQ] && Last[solution] > $minimumSignMargin
];

signKeepingElements[problem_] := Sort @ Flatten @ Values @ KeySelect[problem["Groups"], keepsSignQ];

(* ================ Solvers ================ *)

scaledVariance[problem_] := (problem["Deviation"] / problem["Scale"])^2;

gramMatrix[matrix_, variance_] := matrix . (variance * Transpose[matrix]);

(* Without the feasibility checks the Gram matrix can be singular: then take the minimum-norm solution *)
solveSymmetric[gram_, vector_] := Replace[
	Quiet @ Check[LinearSolve[gram, vector], $Failed],
	$Failed :> LeastSquares[Normal[gram], vector]
];

(*
	An association with the posterior means of the free elements, the iterations and the largest residual. When the
	iteration does not converge, the sign check tells an infeasible problem apart if checks are on.
*)
solveProblem[problem_, maxIterations_, checksQ_] := Module[{
	solution = Which[
		problem["Free"] === {} || Length[problem["Targets"]] == 0,
			<|"Values" -> problem["Mean"] / problem["Scale"], "Iterations" -> 0, "Converged" -> True|>
		,
		AllTrue[Keys[problem["Groups"]], closedFormQ],
			closedForm[problem]
		,
		True,
			newton[problem, maxIterations]
	]
},
	solution = <|
		solution,
		"Values"      -> problem["Scale"] * solution["Values"],
		"MaxResidual" -> problem["Scale"] * maxResidual[problem, solution["Values"]]
	|>;
	Which[
		solution["Converged"],
			If[solution["MaxResidual"] > $residualTolerance * problem["Scale"],
				Message[LinearlyConstrainedReconciliation::residual, solution["MaxResidual"]]
			];
			solution
		,
		checksQ && signKeepingElements[problem] =!= {} && !signsFeasibleQ[problem],
			failure["infeasible", {}]
		,
		True,
			failure["noconv", {solution["Iterations"], solution["MaxResidual"]},
				<|
					"Values"      -> assemble[problem, Identity, solution["Values"]],
					"Iterations"  -> solution["Iterations"],
					"MaxResidual" -> solution["MaxResidual"]
				|>
			]
	]
];

maxResidual[problem_, values_] := If[Length[problem["Targets"]] == 0,
	0.,
	Max[Abs[problem["Matrix"] . values - problem["Targets"]]]
];

(*
	Only for families whose posterior mean is linear in the tilt, K'[t] = m + v t (the normal one): generalised least
	squares, x = m + V A^T (A V A^T)^-1 (b - A m)
*)
closedForm[problem_] := Module[{
	matrix = problem["Matrix"],
	mean = problem["Mean"] / problem["Scale"],
	variance = scaledVariance[problem],
	multipliers
},
	multipliers = solveSymmetric[gramMatrix[matrix, variance], problem["Targets"] - matrix . mean];
	<|"Values" -> mean + variance * (multipliers . matrix), "Iterations" -> 0, "Converged" -> True|>
];

(*
	The dual of the cross-entropy problem: minimise Total[K[tilt]] - multipliers . targets with tilt = multipliers . A,
	where K is the cumulant generating function of each prior. Its derivatives give the posterior means and variances.
*)
dualState[problem_, multipliers_] := Module[{
	tilt = multipliers . problem["Matrix"],
	mean = problem["Mean"] / problem["Scale"],
	variance = scaledVariance[problem],
	posteriorMean, posteriorVariance,
	cumulantTotal = 0.
},
	posteriorMean = posteriorVariance = ConstantArray[0., Length[mean]];
	KeyValueMap[
		Function[{family, elements},
			With[{m = mean[[elements]], v = variance[[elements]], t = tilt[[elements]]},
				cumulantTotal += Total @ cumulant[family, m, v, t];
				posteriorMean[[elements]] = cumulantDerivative[family, m, v, t];
				posteriorVariance[[elements]] = cumulantSecondDerivative[family, m, v, t]
			]
		],
		problem["Groups"]
	];
	<|
		"Dual"     -> cumulantTotal - multipliers . problem["Targets"],
		"Gradient" -> problem["Matrix"] . posteriorMean - problem["Targets"],
		"Mean"     -> posteriorMean,
		"Variance" -> posteriorVariance
	|>
];

$minimumStepLength = 10^-10;

(* The largest fraction of the step for which every element stays in the domain of its cumulant function *)
stepLimit[problem_, multipliers_, step_] := With[{
	mean = problem["Mean"] / problem["Scale"],
	variance = scaledVariance[problem],
	tilt = multipliers . problem["Matrix"],
	tiltStep = step . problem["Matrix"]
},
	Min[
		Infinity,
		KeyValueMap[
			tiltStepLimit[#1, mean[[#2]], variance[[#2]], tilt[[#2]], tiltStep[[#2]]]&,
			problem["Groups"]
		]
	]
];

(* Backtracking with the Armijo condition, from at most 0.99 of the way to the domain boundary *)
lineSearch[problem_, multipliers_, state_, step_] := Module[{
	length = Min[1., 0.99 * stepLimit[problem, multipliers, step]],
	slope = state["Gradient"] . step,
	trial
},
	trial = dualState[problem, multipliers + length * step];
	While[length > $minimumStepLength && !(trial["Dual"] <= state["Dual"] + 10^-4 * length * slope),
		length /= 2;
		trial = dualState[problem, multipliers + length * step]
	];
	If[length > $minimumStepLength,
		{multipliers + length * step, trial, False},
		{multipliers, state, True}
	]
];

newton[problem_, maxIterations_] := Module[{
	multipliers = ConstantArray[0., Length[problem["Targets"]]],
	iterations = 0,
	stalled = False,
	state, step
},
	state = dualState[problem, multipliers];
	While[iterations < maxIterations && !stalled && Max[Abs[state["Gradient"]]] > $tolerance,
		iterations++;
		step = -solveSymmetric[gramMatrix[problem["Matrix"], state["Variance"]], state["Gradient"]];
		{multipliers, state, stalled} = lineSearch[problem, multipliers, state, step]
	];
	<|
		"Values"     -> state["Mean"],
		"Iterations" -> iterations,
		"Converged"  -> Max[Abs[state["Gradient"]]] <= $tolerance
	|>
];

(* ================ Properties ================ *)

propertyValue[problem_, solution_, props_List] := Association @ Map[
	propertyKey[#] -> propertyValue[problem, solution, #]&,
	props
];

propertyKey[name_ -> _] := name;
propertyKey[name_] := name;

propertyValue[_, _, "Properties"] := $properties;

propertyValue[problem_, _, "ConstraintArrays"] := With[{
	matrix = problem["Constraints", "Matrix"]
},
	{
		If[matrix === {}, {}, ArrayReshape[matrix, Join[{Length[matrix]}, problem["Dimensions"]]]],
		problem["Constraints", "Targets"]
	}
];

(* The prior standard deviations, as resolved from the option "StandardDeviation" *)
propertyValue[problem_, _, "PriorStandardDeviationArray"] := With[{
	deviations = ArrayReshape[problem["Deviations"], problem["Dimensions"]]
},
	If[SparseArray`SparseArrayQ[problem["Initial"]], SparseArray[deviations], deviations]
];

propertyValue[problem_, solution_, "Values" | "Mean"] := assemble[problem, Identity, solution["Values"]];

propertyValue[problem_, solution_, "StandardDeviation"] := assemble[
	problem,
	0. * #&,
	byFamily[posteriorDeviation, problem, solution]
];

propertyValue[problem_, solution_, "Around"] := assemble[
	problem,
	Identity,
	byFamily[posteriorAround, problem, solution]
];

propertyValue[problem_, solution_, "Distributions"] := assemble[
	problem,
	fixedDistributions,
	byFamily[posteriorDistributions, problem, solution]
];

propertyValue[problem_, solution_, "Quantiles" -> q_?realQ] := assemble[
	problem,
	Identity,
	byFamily[posteriorQuantile[##, N[q]]&, problem, solution]
];

(* A list of probabilities adds a last dimension *)
propertyValue[problem_, solution_, "Quantiles" -> q_List] := Module[{
	rank = Length[problem["Dimensions"]],
	arrays = propertyValue[problem, solution, "Quantiles" -> #]& /@ q
},
	If[SparseArray`SparseArrayQ[problem["Initial"]], arrays = SparseArray[arrays]];
	Transpose[arrays, Prepend[Range[rank], rank + 1]]
];

(*
	A vector over the free elements with function[family, prior means, prior deviations, posterior means] for the
	elements of each family, in the units of the input
*)
byFamily[function_, problem_, solution_] := Module[{
	result = ConstantArray[Null, Length[problem["Free"]]]
},
	KeyValueMap[
		(result[[#2]] = function[#1, problem["Mean"][[#2]], problem["Deviation"][[#2]], solution["Values"][[#2]]])&,
		problem["Groups"]
	];
	result
];

(* Fixed elements get a point mass. Repeated values share one distribution *)
fixedDistributions[values_] := With[{
	distributions = AssociationMap[EmpiricalDistribution[{#}]&, DeleteDuplicates[values]]
},
	Lookup[distributions, values]
];

(* ================ Prior families ================ *)

(*
	Every free element has a prior from a family, named by a string, with a mean m and a standard deviation s. The
	posterior is the exponential tilt of the prior that has the reconciled value as its mean. A family defines:

	* the cumulant generating function K of its prior and its first two derivatives, the mean and variance of the
	tilted distribution, as functions of the tilt t. These work in scaled units and take the prior mean m and
	variance v = s^2.
	* tiltStepLimit: the largest fraction of a tilt step that stays in the domain of K. The default is Infinity.
	* posteriorDistributions, posteriorDeviation and posteriorQuantile: the posterior from its mean x, in the units of
	the input.
	* posteriorAround: the Around of each posterior distribution, which is its median with the distances to the
	quantiles one standard normal deviation away. The default applies Around to posteriorDistributions.
	* checkFamilyPriors: Null or a Failure for priors the family cannot have.
	* closedFormQ: whether K' is linear in t, so that one linear solve gives the solution.
	* keepsSignQ: whether the family keeps the sign of its elements, which the feasibility check needs.

	All of these are vectorised over the elements of the family. Adding a family means adding these definitions and a
	way to select it in priorFamily.
*)

priorFamily[True] := "Gamma";
priorFamily[False] := "Normal";

tiltStepLimit[_, _, _, _, _] := Infinity;
checkFamilyPriors[_, _, _, _, _] := Null;
closedFormQ[_] := False;
keepsSignQ[_] := False;
posteriorAround[family_, m_, s_, x_] := Around /@ posteriorDistributions[family, m, s, x];

(* The probabilities that Around of a distribution uses for its lower and upper errors *)
$aroundProbabilities = N @ CDF[NormalDistribution[], {-1, 1}];

(* ---- Normal: K = m t + v t^2 / 2. The tilted normal has mean m + v t and keeps its variance ---- *)

cumulant["Normal", m_, v_, t_] := m * t + v * t^2 / 2;
cumulantDerivative["Normal", m_, v_, t_] := m + v * t;
cumulantSecondDerivative["Normal", _, v_, _] := v;

closedFormQ["Normal"] := True;

posteriorDistributions["Normal", _, s_, x_] := MapThread[NormalDistribution, {x, s}];
posteriorDeviation["Normal", _, s_, _] := s;
posteriorQuantile["Normal", _, s_, x_, q_] := x + s * InverseCDF[NormalDistribution[], q];
posteriorAround["Normal", _, s_, x_] := MapThread[Around, {x, s}];

(*
The Gamma, with shape k = m^2 / v and scale m / k (i.e., GammaDistribution[m^2/v, v/m]):
K = -k Log[1 - m t / k] on the domain m t < k. 
For a negative mean this is the mirrored gamma distribution. The tilted gamma keeps its shape k and has the mean m / (1 - m t / k), so its standard deviation is |x| / Sqrt[k] ----
*)

gammaShape[m_, v_] := m^2 / v;

cumulant["Gamma", m_, v_, t_] := With[{k = gammaShape[m, v]}, -k * Log[1 - m * t / k]];
cumulantDerivative["Gamma", m_, v_, t_] := With[{k = gammaShape[m, v]}, m / (1 - m * t / k)];
cumulantSecondDerivative["Gamma", m_, v_, t_] := With[{k = gammaShape[m, v]}, (m / (1 - m * t / k))^2 / k];

(* The fraction of the step at which the first element reaches m t = k *)
tiltStepLimit["Gamma", m_, v_, t_, step_] := With[{
	rate = m * step,
	k = gammaShape[m, v]
},
	With[{growing = Pick[Range[Length[rate]], UnitStep[-rate], 0]},
		Min[Infinity, (k - m * t)[[growing]] / rate[[growing]]]
	]
];

keepsSignQ["Gamma"] := True;

(* A gamma prior needs a non-zero mean to keep the sign of *)
checkFamilyPriors["Gamma", positions_, m_, _, dims_] := With[{
	zeros = Pick[positions, UnitStep[-Abs[m]], 1]
},
	If[zeros === {},
		Null,
		failure["gammazero", {Length[zeros], Short[arrayPosition[#, dims]& /@ zeros]}]
	]
];

posteriorDistributions["Gamma", m_, s_, x_] := MapThread[gammaDistribution, {gammaShape[m, s^2], x}];
posteriorDeviation["Gamma", m_, s_, x_] := Abs[x] / Sqrt[gammaShape[m, s^2]];
posteriorAround["Gamma", m_, s_, x_] := With[{
	median = posteriorQuantile["Gamma", m, s, x, 0.5],
	lower = posteriorQuantile["Gamma", m, s, x, First[$aroundProbabilities]],
	upper = posteriorQuantile["Gamma", m, s, x, Last[$aroundProbabilities]]
},
	MapThread[Around[#1, {#1 - #2, #3 - #1}]&, {median, lower, upper}]
];
posteriorQuantile["Gamma", m_, s_, x_, q_] := With[{k = gammaShape[m, s^2]},
	x / k * InverseGammaRegularized[k, 0, If[# > 0, q, 1 - q]& /@ x]
];

gammaDistribution[k_, x_?Positive] := GammaDistribution[k, x / k];
gammaDistribution[k_, x_] := TransformedDistribution[
	-\[FormalX],
	\[FormalX] \[Distributed] GammaDistribution[k, -x / k]
];

(*
	The array with the dimensions of the input: fixedFunction applied to the vector of initial values gives the fixed
	elements, and the free elements get freeValues. A sparse input gives a sparse array, whose background is
	fixedFunction of 0.
*)
assemble[problem_, fixedFunction_, freeValues_] := Module[{
	x0 = problem["Initial"],
	free = problem["Free"],
	values
},
	If[SparseArray`SparseArrayQ[x0],
		values = sparseVector[
			Length[x0],
			First @ fixedFunction[{0.}],
			Join[free, #],
			Join[freeValues, fixedFunction[Normal @ x0[[#]]]]
		]& @ Complement[Flatten @ x0["NonzeroPositions"], free]
		,
		values = fixedFunction[x0];
		values[[free]] = freeValues
	];
	ArrayReshape[values, problem["Dimensions"]]
];

(*
	A sparse vector built from its raw form. SparseArray[rules, n, background] drops every entry that is Equal to the
	background, and Around[9.6, 7.] == 0. is True, since Around compares within its uncertainty.
*)
sparseVector[length_, background_, positions_, values_] := With[{
	order = Ordering[positions]
},
	SparseArray[
		Automatic,
		{length},
		background,
		{1, {{0, Length[positions]}, Partition[positions[[order]], 1]}, values[[order]]}
	]
];

End[] (* End Private Context *)

EndPackage[]
