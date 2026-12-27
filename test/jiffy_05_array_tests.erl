% This file is part of Jiffy released under the MIT license.
% See the LICENSE file for more information.

-module(jiffy_05_array_tests).


-include_lib("eunit/include/eunit.hrl").
-include("jiffy_util.hrl").


array_success_test_() ->
    [gen(ok, Case) || Case <- cases(ok)].


array_failure_test_() ->
    [gen(error, Case) || Case <- cases(error)].


nested_array_test_() ->
    Obj = nested(256),
    Enc = enc(Obj),
    ?_assertEqual(Obj, dec(Enc)).


nested(0) -> <<"bottom">>;
nested(N) -> [nested(N - 1)].


encode_deep_pretty_test() ->
    %% Here we're trying to go deeper than NUM_SHIFTS=8 in enc_shift
    Deep = lists:foldl(fun(_, Acc) -> [Acc] end, 1, lists:seq(1, 12)),
    Line = fun(N, S) -> ["\n", lists:duplicate(2 * N, $\s), S] end,
    Expected = [
        "[", [Line(N, "[") || N <- lists:seq(1, 11)], Line(12, "1"),
        [Line(N, "]") || N <- lists:seq(11, 0, -1)]
    ],
    ?assertEqual(iol2b(Expected), enc(Deep, [pretty])).


encode_pretty_test() ->
    Json = <<"[\n  {\n    \"a\" : 1,\n    \"b\" : 2\n  },\n  {\n    \"c\" : 3\n  }\n]">>,
    Obj = {[{a, 1}, {b, 2}]},
    ?assertEqual(Json, enc([Obj, {[{c, 3}]}], [pretty])),
    ?assertEqual(Json, enc([Obj, #{c => 3}], [pretty])).


gen(ok, {J, E}) ->
    gen(ok, {J, E, J});
gen(ok, {J1, E, J2}) ->
    {msg("~s", [J1]), [
        {"Decode", ?_assertEqual(E, dec(J1))},
        {"Encode", ?_assertEqual(J2, enc(E))}
    ]};

gen(error, J) ->
    {msg("Error: ~s", [J]), [
        ?_assertError(_, dec(J))
    ]}.


cases(ok) ->
    [
        {<<"[]">>, []},
        {<<"[\t[\n]\r]">>, [[]], <<"[[]]">>},
        {<<"[\t123, \r true\n]">>, [123, true], <<"[123,true]">>},
        {<<"[1,\"foo\"]">>, [1, <<"foo">>]},
        {<<"[11993444355.0,1]">>, [11993444355.0,1]},
        {
            <<"[\"\\u00A1\",\"\\u00FC\"]">>,
            [<<194, 161>>, <<195, 188>>],
            <<"[\"", 194, 161, "\",\"", 195, 188, "\"]">>
        }
    ];

cases(error) ->
    [
        <<"[">>,
        <<"]">>,
        <<"[,]">>,
        <<"[123">>,
        <<"[123}">>,
        <<"[123,]">>,
        <<"[32 true]">>
    ].
