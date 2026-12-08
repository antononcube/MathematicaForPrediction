#!/usr/local/bin/wolframscript

(*
 wolframscript -file Brute-force-expressions-search-by-result-value.wls 2027 --digits=3456789 --s=10000 --tol=0.01 --d=2 --f=1000
*)

Needs["Wolfram`CommandLineParser`"];

posArgSpecs = {
    "target" -> NumericSpec["Real", "Target numerical result."]
};

optArgSpecs = {
    {"digits", "123456789"} -> StringSpec["Digits to use in arithmetic expressions."],
    {"sample-size", "1000"} -> NumericSpec["Integer", "Number of distinct expressions to check.", "Interval" -> {0, Infinity}],
    {"s", "-1"} -> NumericSpec["Integer", "Alias for sample-size."],
    {"tolerance", "1"} -> NumericSpec["Real", "Tolerance of found candidates.", "Interval" -> {0, Infinity}],
    {"tol", "-1"} -> NumericSpec["Real", "Alias for tolerance."],
    {"degree", "1"} -> NumericSpec["Integer", "Number of parallel kernels.", "Interval" -> {0, Infinity}],
    {"d", "-1"} -> NumericSpec["Integer", "Alias for degree."],
    {"max-factorial", "10000"} -> NumericSpec["Integer", "Maximum factorial argument.", "Interval" -> {0, Infinity}],
    {"f", "-1"} -> NumericSpec["Integer", "Alias for max-factorial."]
};

helpHeader = "Brute force of arithmetic expressions that yield a target result.";

spec = {posArgSpecs, optArgSpecs, helpHeader};

res = ParseCommandLine[spec, Rest@$ScriptCommandLine];

target = res[[1]]["target"];
opts = res[[2]];

Say[x_] := WriteString[OutputStream["stdout", 1], ToString[x] <> "\n"];

Proclaim[x_] := WriteString[OutputStream["stderr", 2], ToString[x] <> "\n"];

digitString = opts["digits"];

If[!StringMatchQ[digitString, DigitCharacter ..],
    Proclaim["The digits argument must be a nonempty string of digits."];
    Exit[1]
];

digits = Characters[digitString];

sampleSize = If[opts["s"] >= 0, opts["s"], opts["sample-size"]];

tolerance = If[opts["tol"] >= 0, opts["tol"], opts["tolerance"]];

degree = Max[1, If[opts["d"] >= 0, opts["d"], opts["degree"]]];

maxFactorial = If[opts["f"] >= 0, opts["f"], opts["max-factorial"]];

digitList = ToExpression /@ digits;

Print["Using the digits: ", digitList];

signs = {"", ".0+", ".0-", ".0*", ".0^", ".0/", ".0!+", ".0!-", ".0!/", ".0!*"};

candidates = Table[
    StringJoin[
        Riffle[ToString /@ digitList, RandomChoice[signs, Length[digitList] - 1]]
    ],
    {sampleSize}
];

candidates = DeleteDuplicates[candidates];

Print["Sample of 6 from ", Length[candidates], " candidates:"];

Scan[Print, RandomSample[candidates, UpTo[6]]];

Clear[evalCandidate];

evalCandidate[s_String] := Catch[Quiet[ToExpression[s]], _SystemException];

tStart = AbsoluteTime[];

candidateResults = AssociationThread[
    candidates,
    Map[evalCandidate, candidates]
];

tEnd = AbsoluteTime[];

Print[
    "Total time: ", N[tEnd - tStart],
    ", per EVAL: ", N[(tEnd - tStart)/(Length[candidates]/degree)]
];

Print["Sample result:"];

Scan[Print, RandomSample[Normal[candidateResults], UpTo[6]]];

Print["Close to ", target, " :"];

Scan[
    Print,
    Normal@Select[candidateResults, TrueQ[Abs[# - target] <= tolerance] &]
];

Exit[0];