% This file is part of Jiffy released under the MIT license.
% See the LICENSE file for more information.

-module(jiffy_13_whitespace_tests).

-include_lib("eunit/include/eunit.hrl").


trailing_whitespace_test_() ->
    Str = [<<"{\"a\":\"b\"}">>, gen_ws(2040)],
    Obj = {[{<<"a">>, <<"b">>}]},
    ?_assertEqual(Obj, jiffy:decode(Str)).


between_tokens_test() ->
    Tokens = ["[", "1", ",", "{", "\"a\"", ":", "null", "}", "]"],
    [
        ?assertEqual(
            [1, {[{<<"a">>, null}]}],
            jiffy:decode([W, lists:join(W, Tokens), W])
        )
     || N <- lists:seq(0, 40),
        W <- [gen_ws(N), ["\r\n", gen_ws(N)], [gen_ws(N), "\t"]]
    ].


% vtab, form feed and the chars next to space
not_whitespace_test() ->
    [
        ?assertError({N, invalid_json}, jiffy:decode([gen_ws(N - 1), C, "1"]))
     || N <- lists:seq(1, 40), C <- [11, 12, 31, $!]
    ].


gen_ws(N) ->
   [" " || _ <- lists:seq(1, N)].
