(* Wolfram Language Package *)

BeginPackage["FunctionRepo`ConvertDataFormat`", {"FunctionRepo`"}]
(* Exported symbols added here with SymbolName::usage *)
ConvertDataFormat::usage = "ConvertDataFormat[data, type] attempts to convert machine learning data to a different format to make it easier to switch out fitting methods.";

Begin["`Private`"] (* Begin Private Context *)

ConvertDataFormat::uneqLen = "Input and output lists are of unequal length";
ConvertDataFormat::outDim = "Output data has to be 1D for matrix or vector output";
ConvertDataFormat::convertFail = "Failed to convert data from type `1` to `2`";
ConvertDataFormat::vectIncompatible = "The provided inputs are incompatible with the Vector output type.\nThe input data should be of the form Range[n] for some value n";
ConvertDataFormat::notImplemented = "Output type `1` has not been implemented for this data format";

$dataTypes = <|
	"Matrix" -> _?MatrixQ,
	"ListOfRules" -> {__Rule},
	"Vector" -> Except[{__Rule}, _?VectorQ],
	"RuleOfLists" -> (_List -> _List),
	"Association" -> _Association?(MatchQ[KeyValuePattern[{"Input" -> _List, "Output" -> _List}]])
|>;
emptyDataQ = MatchQ @ Alternatives[
	{}, {{}}, <||> ,
	({} -> {}), 
	_Association(MatchQ[KeyValuePattern[{"Input" -> {}, "Output" -> {}}]])
];

ConvertDataFormat[type_String][data_] := ConvertDataFormat[data, type];

ConvertDataFormat[_?emptyDataQ, "Matrix" | "Vector" | "ListOfRules"] := {};
ConvertDataFormat[_?emptyDataQ, "RuleOfLists"] := {} -> {};
ConvertDataFormat[_?emptyDataQ, "Assocation"] := <|"Input" -> {}, "Output" -> {}|>;

ConvertDataFormat[data_, typeOut_String] /; MemberQ[Keys[$dataTypes], typeOut] := Catch[
	Module[{
		typeIn = Catch @ KeyValueMap[
			Function[
				If[ MatchQ[data, #2],
					Throw[#1]
				]
			],
			$dataTypes
		],
		dataOut
	},
		Condition[
			If[ typeIn === typeOut, Throw[data, ConvertDataFormat]];
			
			dataOut = Developer`ToPackedArray /@ convertToRuleOfLists[data, typeIn];
			If[ UnsameQ @@ Map[Length, dataOut],
				Message[ConvertDataFormat::uneqLen];
				Throw[$Failed, ConvertDataFormat]
			];
			If[ And[
					MatchQ[typeOut, "Matrix" | "Vector"],
					MatchQ[dataOut, _ -> _?MatrixQ],
					MatchQ[Dimensions[dataOut[[2]]], {_, _?(# > 1&)}]
				]
				,
				Message[ConvertDataFormat::outDim];
				Throw[$Failed, ConvertDataFormat]
			];
			dataOut = convertToTargetType[dataOut, typeOut];
			If[ MatchQ[dataOut, $dataTypes[typeOut]]
				,
				dataOut
				,
				Message[ConvertDataFormat::convertFail, typeIn, typeOut];
				$Failed
			]
			,
			StringQ[typeIn]
		]
	],
	ConvertDataFormat
];
ConvertDataFormat[_, out_] := (
	Message[ConvertDataFormat::notImplemented, out];
	$Failed
);

With[{
	cf = Compile[{
		{lst, _Integer, 1}
	},
		Module[{
			i = 1,
			boole = True
		},
			Do[
				boole = j == i++;
				If[ !boole, Break[]],
				{j, lst}
			];
			boole
		]
	]
},
	(* Test if a list is equal to Range[n] for some n *)
	rangeQ[{}] := True;
	rangeQ[list : {__Integer}] := cf[list];
	rangeQ[list_?MatrixQ] /; MatchQ[Dimensions[list], {_, 1}] := rangeQ[list[[All, 1]]];
	rangeQ[_] := False
];

convertToRuleOfLists[data_, "Matrix"] := Switch[
	Dimensions[data]
	,
	{_, 1},
		Range[Length[data]] -> data[[All, 1]],
	{_, 2},
		data[[All, 1]] -> data[[All, 2]],
	_,
		data[[All, 1 ;; -2 ;; 1]] -> data[[All, -1]]
];
convertToRuleOfLists[data_, "Vector"] := Range[Length[data]] -> data;
convertToRuleOfLists[data_, "ListOfRules"] := data[[All, 1]] -> data[[All, 2]];
convertToRuleOfLists[data_, "RuleOfLists"] := data;
convertToRuleOfLists[data_, "Association"] := data["Input"] -> data["Output"];

convertToTargetType[in_ -> out_, "Matrix"] := Join[##, 2]& @@ Replace[
	{in, out},
	vec_List?VectorQ :> List /@ vec,
	{1}
];
convertToTargetType[in_ -> out_?VectorQ, "Vector"] /; rangeQ[in] := out;
convertToTargetType[in_ -> out_?MatrixQ, "Vector"] /; And[
	MatchQ[Dimensions[out], {_, 1}],
	rangeQ[in]
] := out[[All, 1]];
convertToTargetType[_, "Vector"] := (Message[ConvertDataFormat::vectIncompatible]; $Failed);
convertToTargetType[data_, "ListOfRules"] := Thread[data];
convertToTargetType[data_, "RuleOfLists"] := data
convertToTargetType[in_ -> out_, "Association"] := <|
	"Input" -> in,
	"Output" -> out
|>;

End[] (* End Private Context *)

EndPackage[]