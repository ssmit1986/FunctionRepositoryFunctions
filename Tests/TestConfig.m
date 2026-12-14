(*
	Configuration for UnitTestFramework (https://github.com/SjoerdSmitWolfram/UnitTestFramework).
	RunTests and Tests/run_tests.wls pick up this file automatically because its name starts with "TestConfig".
	Machine-specific overrides go in an untracked Tests/LocalConfig.m.

	The paclet lives in FunctionRepo/ next to this folder. With "PacletDirectory" -> Automatic the runner finds
	FunctionRepo/PacletInfo.wl and loads it with PacletDirectoryLoad. "PacletInitialization" -> Automatic then
	evaluates Get on the first of the "PacletContexts", which are read from PacletInfo.wl.
	Every function in Kernel/Symbols is created in the FunctionRepo` context, so tests can call them by their short names.
*)

BeginPackage["UnitTestFramework`"]

$TestConfig


Begin["`Private`"]


$TestConfig = <|
	"PacletContexts"         -> Automatic,
	"PacletContextAliases"   -> Automatic,
	"PacletDirectory"        -> Automatic,
	"PacletInitialization"   -> Automatic,

	"IgnoreLocalConfig"      -> False,
	"LocalDependencies"      -> None,
	"LocalDependenciesRoot"  -> None,

	"TestDirectory"          -> Automatic,
	"TestFiles"              -> All,
	"TestFilePattern"        -> Automatic,
	"RunFirstFiles"          -> {},

	"AbortOnFail"            -> False,
	"OnTestResult"           -> Automatic,
	"ReportType"             -> "Full",
	"SkipTags"               -> None,
	"TestSections"           -> All,

	"TestEvaluationFunction"     -> Automatic,
	"RandomSeeding"              -> 1234,
	"TestCategorizationFunction" -> Automatic,
	"TestReportOptions"          -> {},
	"TestFileContext"            -> Automatic
|>;


End[]

EndPackage[]


$TestConfig
