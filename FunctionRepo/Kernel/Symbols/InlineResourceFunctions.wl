(* Wolfram Language Package *)

BeginPackage["FunctionRepo`InlineResourceFunctions`", {"FunctionRepo`"}]


(* Exported symbols added here with SymbolName::usage *)
GeneralUtilities`SetUsage[InlineResourceFunctions,
	"InlineResourceFunctions[expr$] is a macro that replaces ResourceFunction['name$'] with ResourceFunction['name$', \"Function\"]."
];

Begin["`Private`"] (* Begin Private Context *)

GeneralUtilities`DefineMacro[
	InlineResourceFunctions,
	InlineResourceFunctions[body_] := mInlineResourceFunctions[body]
];

SetAttributes[InlineResourceFunctions, HoldAllComplete];

InlineResourceFunctions[body_] := GeneralUtilities`MacroEvaluate[InlineResourceFunctions[body]];

SetAttributes[mInlineResourceFunctions, HoldAllComplete];
mInlineResourceFunctions[body_] := Module[{
	qbody = GeneralUtilities`Quoted[body]
},
	qbody //= ReplaceAll[{
		HoldPattern[ResourceFunction[resource_, o : OptionsPattern[]]] :> With[{
			fun = ResourceFunction[resource, "Function", o]
		},
			fun /; MatchQ[fun, _Symbol]
		]
	}];
	qbody
];

End[] (* End Private Context *)

EndPackage[]
