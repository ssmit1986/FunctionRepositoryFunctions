(* Wolfram Language Package *)

BeginPackage["FunctionRepo`DeleteContainedStrings`", {"FunctionRepo`"}]
(* Exported symbols added here with SymbolName::usage *)
DeleteContainedStrings::usage = "DeleteContainedStrings[{str1, str2, ...}] deletes every string that is a substring of at least one other string in the list. Preserves ordering.";

Begin["`Private`"] (* Begin Private Context *)

Options[DeleteContainedStrings] = Options[StringContainsQ];
DeleteContainedStrings[{}, ___] := {};
DeleteContainedStrings[strings : {__String}, opts : OptionsPattern[]] := Module[{
	sorted = ReverseSortBy[strings, StringLength]
},
	SortBy[
		DeleteDuplicates[sorted, StringContainsQ[##, opts] &],
		FirstPosition[strings, #, Missing[], {1}, Heads -> False] &
	]
];

End[] (* End Private Context *)

EndPackage[]