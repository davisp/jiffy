% This file is part of Jiffy released under the MIT license.
% See the LICENSE file for more information.

-module(jiffy_23_enc_buffer_boundary_tests).


-include_lib("eunit/include/eunit.hrl").
-include("jiffy_util.hrl").


% Specifically test large string around our buffer size of 2KB. We'd like the string
% to have lot of escapes but also runs of plain ASCII.

roundtrip(Bin) ->
    ?assertEqual(Bin, dec(enc(Bin))),
    ?assertEqual(Bin, dec(enc(Bin, [force_utf8]))).

lots_of_escapes_followed_by_ascii_test() ->
    Bin = <<(binary:copy(<<$\b>>, 1018))/binary, (binary:copy(<<"a">>, 4096))/binary>>,
    roundtrip(Bin).

% Test around the 2KB boundary
boundary_sweep_2k_test_() ->
    Run = binary:copy(<<"a">>, 4100),
    {timeout, 60, fun() ->
        lists:foreach(fun(N) ->
            Bin = <<(binary:copy(<<$\b>>, N))/binary, Run/binary>>,
            roundtrip(Bin)
        end, lists:seq(990, 1060))
    end}.

% Make longest number straddle the 2KB boundary
numbers_sweep_2k_test() ->
    Nums = [-(1 bsl 63), (1 bsl 64) - 1, -2.2250738585072014e-308],
    Fun = fun(N) -> roundtrip([binary:copy(<<"a">>, N) | Nums]) end,
    lists:foreach(Fun, lists:seq(1960, 2050)).

% Test around the doubling growth (we grow our buffer to MAX_CHUNK_SIZE = 64KB)
boundary_sweep_chunk_growth_test_() ->
    Run = binary:copy(<<"a">>, 70000),
    {timeout, 120, fun() ->
        lists:foreach(fun(N) ->
            Bin = <<(binary:copy(<<$\b>>, N))/binary, Run/binary>>,
            roundtrip(Bin)
        end, lists:seq(64450, 64500))
    end}.

% A test for escapes + forward slashes
forward_slash_test_() ->
    Run = binary:copy(<<"https://example.com/a/b/">>, 4096),
    {timeout, 30, fun() ->
        lists:foreach(fun(N) ->
            Bin = <<(binary:copy(<<$\b>>, N))/binary, Run/binary>>,
            roundtrip(Bin)
        end, lists:seq(1015, 1025))
    end}.

% A test for escapae + forward slashes with forward slash escape option
escape_forward_slashes_test_() ->
    Run = binary:copy(<<"a">>, 4100),
    {timeout, 30, fun() ->
        lists:foreach(fun(N) ->
            Bin = <<(binary:copy(<<$\b>>, N))/binary, Run/binary>>,
            ?assertEqual(Bin, dec(enc(Bin, [escape_forward_slashes])))
        end, lists:seq(1015, 1025))
    end}.

% Encoder saves room for the raw string beforehand. Enough escapes use that up,
% so a new buffer is allocated right before the ASCII-only run and that run
% doesn't fit that one either. (This was discovered by running lcov/gcov
% covarge, and yeah we're coveragemaxxing here)
escapes_use_up_reserved_space_test_() ->
    Run = binary:copy(<<"a">>, 5000),
    {timeout, 60, fun() ->
        lists:foreach(fun(N) ->
            Bin = <<(binary:copy(<<$\b>>, N))/binary, Run/binary>>,
            roundtrip(Bin)
        end, lists:seq(8170, 8200))
    end}.
