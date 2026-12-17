(* Wolfram Language Package *)

BeginPackage["FunctionRepo`MultiSet`", {"FunctionRepo`"}]
(* Exported symbols added here with SymbolName::usage *)
GeneralUtilities`SetUsage[MultiSet, "MultiSet[list$] converts a list to a multiset. It can be used with multiset operations like Union and Intersection."];


Begin["`Private`"] (* Begin Private Context *)

MultiSet[assoc_?AssociationQ /; AnyTrue[assoc, NonPositive]] := MultiSet[Select[assoc, !TrueQ[NonPositive[#]]&]];
MultiSet[assoc_?AssociationQ /; !OrderedQ[Keys[assoc]]] := MultiSet[KeySort @ assoc];

MultiSet[list_List] := MultiSet[KeySort @ Counts[list]];
MultiSet /: Normal[MultiSet[assoc_?AssociationQ]] := Join @@ KeyValueMap[ConstantArray, assoc];

combiners = <|
	Union -> Max,
	Intersection -> Min,
	Plus -> Total,
	Complement -> Function[First[#] - Total[Rest[#]]]
|>;

KeyValueMap[
	Function[{fun, comb},
		MultiSet /: fun[sets : MultiSet[_?AssociationQ]..] := MultiSet[
			Merge[
				KeyUnion[{sets}[[All, 1]], 0&],
				comb
			]
		]
	],
	combiners
];

Map[
	Function[fun,
		MultiSet /: fun[MultiSet[assoc_?AssociationQ]] := fun[assoc]
	],
	{Keys, Values, Length, Total}
];

End[] (* End Private Context *)

EndPackage[]