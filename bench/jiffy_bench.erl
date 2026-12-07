%% This file is part of Jiffy released under the MIT license.
%% See the LICENSE file for more information.
%%
%% Standalone throughput, BEAM heap-allocation, reductions, and multi-scheduler
%% tail-latency benchmark suite + automated A/B baseline-vs-optimized runner.
%%
%% Usage examples (always compile .beam into a temp directory, not the repo):
%%   erlc -o "$TEMP/jiffy_bench_ebin" bench/jiffy_bench.erl
%%   erl -noshell -pa "$TEMP/jiffy_ebin" -pa "$TEMP/jiffy_bench_ebin" -s jiffy_bench cli
%%   erl -noshell -pa "$TEMP/jiffy_ebin" -pa "$TEMP/jiffy_bench_ebin" -s jiffy_bench cli_quick
%%
%% Automated A/B comparison across two build ebin directories (or two .eterm report files):
%%   erl -noshell -pa "$TEMP/jiffy_bench_ebin" -s jiffy_bench cli_compare \
%%       -extra "$TEMP/jiffy_head_base/ebin" "$TEMP/jiffy_verify/ebin"

-module(jiffy_bench).

-export([
    run/0,
    run/1,
    run_quick/0,
    collect/0,
    collect/1,
    run_to_file/1,
    run_to_file/2,
    compare/2,
    compare/3,
    workloads/0,
    load_test_cases/0,
    load_test_cases/1,
    cli/0,
    cli_quick/0,
    cli_export/0,
    cli_compare/0,
    main/1
]).

%% ============================================================================
%% Public Entry Points
%% ============================================================================

run() ->
    run(#{}).

run(Opts) when is_map(Opts) ->
    Report = collect(Opts),
    print_report(Report),
    ok;
run(Opts) when is_list(Opts) ->
    run(maps:from_list(Opts)).

run_quick() ->
    run(#{quick => true}).

collect() ->
    collect(#{}).

collect(Opts0) when is_list(Opts0) ->
    collect(maps:from_list(Opts0));
collect(Opts0) when is_map(Opts0) ->
    Quick = maps:get(quick, Opts0, false),
    DefaultCfg = case Quick of
        true ->
            #{
                mode => quick,
                samples => 3,
                sample_target_ms => 25,
                warmup_ms => 10,
                sched_duration_ms => 350
            };
        false ->
            #{
                mode => full,
                samples => 7,
                sample_target_ms => 45,
                warmup_ms => 20,
                sched_duration_ms => 1000
            }
    end,
    Cfg = maps:merge(DefaultCfg, Opts0),
    %% Ensure jiffy NIF is loaded before timing or heap-auditing.
    _ = jiffy:decode(<<"true">>, [return_maps]),
    Workloads = workloads(),
    NoopHeap = measure_noop_heap(),
    WorkloadResults = [bench_workload(W, Cfg, NoopHeap) || W <- Workloads],
    LargeW = find_workload(large_nested, Workloads),
    SchedResults = bench_scheduler_responsiveness(LargeW, Cfg),
    #{
        meta => system_meta(Cfg),
        workloads => WorkloadResults,
        scheduler => SchedResults
    }.

run_to_file(FilePath) ->
    run_to_file(FilePath, #{}).

run_to_file(FilePath, Opts) ->
    Report = collect(Opts),
    case maps:get(quiet, Opts, false) of
        true -> ok;
        false -> print_report(Report)
    end,
    ok = write_report_file(FilePath, Report),
    ok.

%% Automated A/B comparison runner.
%% Accepts:
%%   1) Two report maps returned by collect/0,1
%%   2) Two saved .eterm report file paths produced by run_to_file/1,2
%%   3) Two ebin directory paths (spawns isolated child VMs so each loads its own jiffy NIF)
compare(Base, Opt) ->
    compare(Base, Opt, #{}).

compare(Base, Opt, Opts0) when is_list(Opts0) ->
    compare(Base, Opt, maps:from_list(Opts0));
compare(Base, Opt, Opts) when is_map(Opts) ->
    BaseReport = resolve_report(Base, "baseline", Opts),
    OptReport = resolve_report(Opt, "optimized", Opts),
    print_comparison(BaseReport, OptReport),
    #{baseline => BaseReport, optimized => OptReport}.

%% CLI helpers for `erl -noshell -s jiffy_bench <fn>` (avoids shell quoting issues).
cli() ->
    try
        run(#{}),
        erlang:halt(0)
    catch
        Class:Reason:Stack ->
            io:format(standard_error, "jiffy_bench:cli failed: ~p:~p~n~p~n",
                      [Class, Reason, Stack]),
            erlang:halt(1)
    end.

cli_quick() ->
    try
        run_quick(),
        erlang:halt(0)
    catch
        Class:Reason:Stack ->
            io:format(standard_error, "jiffy_bench:cli_quick failed: ~p:~p~n~p~n",
                      [Class, Reason, Stack]),
            erlang:halt(1)
    end.

cli_export() ->
    Args = init:get_plain_arguments(),
    try
        case Args of
            [OutFile] ->
                ok = run_to_file(OutFile, #{quiet => true}),
                erlang:halt(0);
            [OutFile, "quick"] ->
                ok = run_to_file(OutFile, #{quick => true, quiet => true}),
                erlang:halt(0);
            [OutFile, "full"] ->
                ok = run_to_file(OutFile, #{quick => false, quiet => true}),
                erlang:halt(0);
            [OutFile, ModeStr, ExpectedEbin] when ModeStr =:= "quick"; ModeStr =:= "full" ->
                assert_jiffy_from_dir(ExpectedEbin),
                ok = run_to_file(OutFile, #{quick => (ModeStr =:= "quick"), quiet => true}),
                erlang:halt(0);
            _ ->
                io:format(standard_error,
                          "Usage: ... -s jiffy_bench cli_export -extra <out_file> [quick|full] [expected_ebin]~n",
                          []),
                erlang:halt(2)
        end
    catch
        Class:Reason:Stack ->
            io:format(standard_error, "jiffy_bench:cli_export failed: ~p:~p~n~p~n",
                      [Class, Reason, Stack]),
            erlang:halt(1)
    end.

cli_compare() ->
    Args = init:get_plain_arguments(),
    try
        case Args of
            [Base, Opt] ->
                _ = compare(Base, Opt, #{}),
                erlang:halt(0);
            [Base, Opt, "quick"] ->
                _ = compare(Base, Opt, #{quick => true}),
                erlang:halt(0);
            [Base, Opt, "full"] ->
                _ = compare(Base, Opt, #{quick => false}),
                erlang:halt(0);
            _ ->
                io:format(standard_error,
                          "Usage: ... -s jiffy_bench cli_compare -extra <base_ebin_or_file> <opt_ebin_or_file> [quick|full]~n",
                          []),
                erlang:halt(2)
        end
    catch
        Class:Reason:Stack ->
            io:format(standard_error, "jiffy_bench:cli_compare failed: ~p:~p~n~p~n",
                      [Class, Reason, Stack]),
            erlang:halt(1)
    end.

main(Args) ->
    case Args of
        ["quick"] ->
            run_quick();
        ["export", OutFile] ->
            run_to_file(OutFile, #{});
        ["export", OutFile, "quick"] ->
            run_to_file(OutFile, #{quick => true});
        ["compare", Base, Opt] ->
            _ = compare(Base, Opt, #{}),
            ok;
        ["compare", Base, Opt, "quick"] ->
            _ = compare(Base, Opt, #{quick => true}),
            ok;
        _ ->
            run()
    end.

%% ============================================================================
%% Optional `test/cases/*.json` Corpus Loader
%% ============================================================================

load_test_cases() ->
    load_test_cases("test/cases").

load_test_cases(Dir) ->
    Pattern = filename:join(Dir, "*.json"),
    Files = lists:sort(filelib:wildcard(Pattern)),
    lists:filtermap(
        fun(Path) ->
            case file:read_file(Path) of
                {ok, Bin} ->
                    try jiffy:decode(Bin, [return_maps]) of
                        _ ->
                            Name = filename:basename(Path, ".json"),
                            {true, {Name, Bin}}
                    catch
                        _:_ ->
                            false
                    end;
                _ ->
                    false
            end
        end,
        Files
    ).

%% ============================================================================
%% Deterministic In-Memory Workload Generators
%% ============================================================================

workloads() ->
    [
        gen_small_objects(),
        gen_large_nested(),
        gen_numbers_heavy(),
        gen_utf8_intl(),
        gen_escaped_strings(),
        gen_pretty_json(),
        gen_partial_max_depth()
    ].

find_workload(Name, [#{name := Name} = W | _]) ->
    W;
find_workload(Name, [_ | Rest]) ->
    find_workload(Name, Rest).

%% 1. small_objects:
%% Array of 500 typical API objects with 6-10 short keys (<24B each),
%% exercising <32B SIMD bitmask string scanning and map/proplist construction.
gen_small_objects() ->
    Objs = [gen_small_obj(I) || I <- lists:seq(1, 500)],
    Json = encode_term_deterministic_small_objs(Objs),
    #{
        name => small_objects,
        description => "500 API objects, 6-10 short keys (<24B)",
        json => Json,
        bytes => byte_size(Json),
        decode_maps_opts => [return_maps],
        decode_props_opts => [],
        encode_opts => [],
        extra_encode => none
    }.

gen_small_obj(I) ->
    IdBin = integer_to_binary(I),
    Status = pick(I, {<<"active">>, <<"idle">>, <<"pending">>, <<"offline">>}),
    Role = pick(I, {<<"admin">>, <<"editor">>, <<"member">>, <<"viewer">>}),
    Active = (I rem 3) =/= 0,
    Base = [
        {<<"id">>, 10000 + I},
        {<<"username">>, <<"user_", IdBin/binary>>},
        {<<"status">>, Status},
        {<<"active">>, Active},
        {<<"role">>, Role},
        {<<"url">>, <<"/v1/users/", IdBin/binary>>}
    ],
    Extra0 = case I rem 5 of
        0 -> [];
        1 ->
            [{<<"org">>, <<"org_", (integer_to_binary(I rem 23))/binary>>}];
        2 ->
            [{<<"org">>, <<"org_", (integer_to_binary(I rem 23))/binary>>},
             {<<"tier">>, pick(I, {<<"free">>, <<"pro">>, <<"team">>})}];
        3 ->
            [{<<"org">>, <<"org_", (integer_to_binary(I rem 23))/binary>>},
             {<<"tier">>, pick(I, {<<"free">>, <<"pro">>, <<"team">>})},
             {<<"region">>, pick(I, {<<"us-east-1">>, <<"eu-west-1">>, <<"ap-east-1">>})}];
        4 ->
            [{<<"org">>, <<"org_", (integer_to_binary(I rem 23))/binary>>},
             {<<"tier">>, pick(I, {<<"free">>, <<"pro">>, <<"team">>})},
             {<<"region">>, pick(I, {<<"us-east-1">>, <<"eu-west-1">>, <<"ap-east-1">>})},
             {<<"ver">>, <<"v2.", (integer_to_binary(I rem 10))/binary>>}]
    end,
    Base ++ Extra0.

encode_term_deterministic_small_objs(Objs) ->
    Inner = lists:join(<<",">>, [encode_kv_list(KVs) || KVs <- Objs]),
    iolist_to_binary([<<"[">>, Inner, <<"]">>]).

%% 2. large_nested:
%% Complex deeply structured catalog (~680 KB, modeled on citm_catalog.json)
%% with nested objects, arrays of ints, strings, booleans, nulls.
%% Exceeds 40 KB yield threshold many times to exercise cooperative NIF yielding.
gen_large_nested() ->
    Areas = [
        {integer_to_binary(205705900 + I),
         <<"Orchestra Zone ", (integer_to_binary(I))/binary, " - Main Floor">>}
        || I <- lists:seq(1, 24)
    ],
    AudSubCats = [
        {integer_to_binary(337100800 + I),
         <<"Subscriber Category Tier ", (integer_to_binary(I))/binary>>}
        || I <- lists:seq(1, 16)
    ],
    SeatCatNames = [
        {integer_to_binary(338937200 + I),
         <<"First Balcony Category ", (integer_to_binary(I))/binary>>}
        || I <- lists:seq(1, 32)
    ],
    Events = [gen_catalog_event(I) || I <- lists:seq(1, 240)],
    Performances = [gen_catalog_perf(I) || I <- lists:seq(1, 490)],
    Venues = [
        {<<"PLEYEL_PLEYEL">>, <<"Salle Pleyel - Grande Salle">>},
        {<<"BERCY_ARENA">>, <<"Accor Arena Bercy Main Stage">>},
        {<<"CHATELET_TH">>, <<"Theatre du Chatelet Auditorium">>},
        {<<"OPERA_BAST">>, <<"Opera National Bastille">>},
        {<<"PHILHARMONIE">>, <<"Philharmonie de Paris Grande Salle">>},
        {<<"OLYMPIA_HALL">>, <<"Olympia Bruno Coquatrix">>}
    ],
    Json = iolist_to_binary([
        <<"{">>,
        <<"\"areaNames\":">>, encode_kv_list(Areas), <<",">>,
        <<"\"audienceSubCategoryNames\":">>, encode_kv_list(AudSubCats), <<",">>,
        <<"\"blockNames\":{},">>,
        <<"\"events\":">>, encode_kv_list(Events), <<",">>,
        <<"\"performances\":[">>, lists:join(<<",">>, Performances), <<"],">>,
        <<"\"seatCategoryNames\":">>, encode_kv_list(SeatCatNames), <<",">>,
        <<"\"subTopicNames\":{\"101\":\"Symphonic\",\"102\":\"Chamber\",\"103\":\"Baroque\",\"104\":\"Jazz\"},">>,
        <<"\"subjectNames\":{},">>,
        <<"\"topicNames\":{\"10\":\"Classical\",\"20\":\"Contemporary\",\"30\":\"World\",\"40\":\"Recital\"},">>,
        <<"\"topicSubTopics\":{\"10\":[101,102],\"20\":[103],\"30\":[104],\"40\":[101,104]},">>,
        <<"\"venueNames\":">>, encode_kv_list(Venues),
        <<"}">>
    ]),
    #{
        name => large_nested,
        description => "Deep citm_catalog-style structure (~680 KB, >40KB yielding)",
        json => Json,
        bytes => byte_size(Json),
        decode_maps_opts => [return_maps],
        decode_props_opts => [],
        encode_opts => [],
        extra_encode => none
    }.

gen_catalog_event(I) ->
    EventId = 138586300 + I,
    Key = integer_to_binary(EventId),
    IdBin = integer_to_binary(I),
    Desc = case I rem 3 of
        0 -> null;
        _ -> <<"Evening concert program #", IdBin/binary, " featuring full orchestral ensemble">>
    end,
    Logo = case I rem 4 of
        0 -> null;
        _ -> <<"/images/events/ev_", IdBin/binary, "_banner.png">>
    end,
    Subtitle = case I rem 2 of
        0 -> null;
        1 -> <<"Season Gala Series ", IdBin/binary>>
    end,
    T1 = 324846000 + (I rem 17),
    T2 = 324846100 + (I rem 13),
    T3 = 324846200 + (I rem 9),
    Val = {raw, iolist_to_binary([
        <<"{">>,
        <<"\"description\":">>, encode_scalar(Desc), <<",">>,
        <<"\"id\":">>, integer_to_binary(EventId), <<",">>,
        <<"\"logo\":">>, encode_scalar(Logo), <<",">>,
        <<"\"name\":\"Orchestre Symphonique Programme ">>, IdBin, <<"\",">>,
        <<"\"subTopicIds\":[101,">>, integer_to_binary(101 + (I rem 4)), <<"],">>,
        <<"\"subjectCode\":null,">>,
        <<"\"subtitle\":">>, encode_scalar(Subtitle), <<",">>,
        <<"\"topicIds\":[">>,
            integer_to_binary(T1), <<",">>,
            integer_to_binary(T2), <<",">>,
            integer_to_binary(T3),
        <<"]}">>
    ])},
    {Key, Val}.

gen_catalog_perf(I) ->
    PerfId = 138589900 + I,
    EventId = 138586300 + ((I rem 240) + 1),
    StartMs = 1378878600000 + (I * 86400000),
    Venue = pick(I, {
        <<"PLEYEL_PLEYEL">>, <<"BERCY_ARENA">>, <<"CHATELET_TH">>,
        <<"OPERA_BAST">>, <<"PHILHARMONIE">>, <<"OLYMPIA_HALL">>
    }),
    Prices = [
        iolist_to_binary([
            <<"{\"amount\":">>, integer_to_binary(1500 + (I rem 20) * 250 + P * 1250),
            <<",\"audienceSubCategoryId\":">>, integer_to_binary(337100801 + ((I + P) rem 16)),
            <<",\"seatCategoryId\":">>, integer_to_binary(338937201 + ((I + P) rem 32)),
            <<"}">>
        ])
        || P <- lists:seq(1, 5)
    ],
    SeatCats = [
        iolist_to_binary([
            <<"{\"areas\":[">>,
            lists:join(<<",">>, [
                [<<"{\"areaId\":">>, integer_to_binary(205705901 + ((I + S + A) rem 24)), <<"}">>]
                || A <- lists:seq(1, 4)
            ]),
            <<"],\"seatCategoryId\":">>, integer_to_binary(338937201 + ((I + S) rem 32)),
            <<"}">>
        ])
        || S <- lists:seq(1, 5)
    ],
    NameVal = case I rem 3 of
        0 -> <<"null">>;
        _ -> [<<"\"Performance Session ">>, integer_to_binary(I), <<"\"">>]
    end,
    Avail = case I rem 5 of
        0 -> <<"false">>;
        _ -> <<"true">>
    end,
    iolist_to_binary([
        <<"{">>,
        <<"\"available\":">>, Avail, <<",">>,
        <<"\"eventId\":">>, integer_to_binary(EventId), <<",">>,
        <<"\"id\":">>, integer_to_binary(PerfId), <<",">>,
        <<"\"logo\":null,">>,
        <<"\"name\":">>, NameVal, <<",">>,
        <<"\"prices\":[">>, lists:join(<<",">>, Prices), <<"],">>,
        <<"\"seatCategories\":[">>, lists:join(<<",">>, SeatCats), <<"],">>,
        <<"\"seatMapImage\":null,">>,
        <<"\"start\":">>, integer_to_binary(StartMs), <<",">>,
        <<"\"venueCode\":\"">>, Venue, <<"\"">>,
        <<"}">>
    ]).

%% 3. numbers_heavy:
%% Array of 10,000 mixed integers (1-digit, 5-digit, 15-digit, 19-digit int64)
%% and floats (-123.456, 1.23e-5, 3.141592653589793, scientific & boundary doubles).
gen_numbers_heavy() ->
    Nums = [gen_number_token(I) || I <- lists:seq(0, 9999)],
    Json = iolist_to_binary([<<"[">>, lists:join(<<",">>, Nums), <<"]">>]),
    #{
        name => numbers_heavy,
        description => "10,000 mixed 1/5/15/19-digit int64s and floats",
        json => Json,
        bytes => byte_size(Json),
        decode_maps_opts => [return_maps],
        decode_props_opts => [],
        encode_opts => [],
        extra_encode => none
    }.

gen_number_token(I) ->
    case I rem 10 of
        0 ->
            integer_to_binary(I rem 10);
        1 ->
            integer_to_binary(-(1 + (I rem 9)));
        2 ->
            integer_to_binary(10000 + ((I * 37) rem 89999));
        3 ->
            integer_to_binary(-(10000 + ((I * 53) rem 89999)));
        4 ->
            integer_to_binary(100000000000000 + (I * 87654321098));
        5 ->
            case I rem 30 of
                5 -> <<"9223372036854775807">>;
                15 -> <<"-9223372036854775808">>;
                25 -> integer_to_binary(1000000000000000000 + (I * 765432109876543))
            end;
        6 ->
            pick(I div 10, {<<"-123.456">>, <<"987.654">>, <<"-0.0625">>, <<"42.875">>});
        7 ->
            pick(I div 10, {<<"1.23e-5">>, <<"-4.56e-8">>, <<"6.02214076e23">>, <<"9.1093837e-31">>});
        8 ->
            pick(I div 10, {
                <<"3.141592653589793">>,
                <<"2.718281828459045">>,
                <<"-1.4142135623730951">>,
                <<"1.618033988749895">>
            });
        9 ->
            pick(I div 10, {
                <<"-98765.4321098765">>,
                <<"0.000789123456">>,
                <<"1234567.89012345">>,
                <<"-2.99792458e8">>
            })
    end.

%% 4. utf8_intl:
%% Array of strings rich in 2-byte (Latin/Cyrillic), 3-byte (CJK: Japanese/Chinese),
%% and 4-byte (emoji) UTF-8 sequences (~200 KB), straddling 16/32/64B SIMD lanes.
gen_utf8_intl() ->
    %% Built from explicit codepoints so this source file stays pure 7-bit ASCII.
    Latin2B = unicode:characters_to_binary([
        16#0043, 16#0072, 16#00E8, 16#006D, 16#0065, 32,
        16#0062, 16#0072, 16#00FB, 16#006C, 16#00E9, 16#0065, 32,
        16#0066, 16#0061, 16#00E7, 16#0061, 16#0064, 16#0065, 32,
        16#005A, 16#00FC, 16#0072, 16#0069, 16#0063, 16#0068, 32,
        16#00DF, 16#00E5, 16#00F6, 16#00F1
    ]),
    Cyrillic2B = unicode:characters_to_binary([
        16#0412, 16#044B, 16#0441, 16#043E, 16#043A, 16#043E,
        16#0441, 16#043A, 16#043E, 16#0440, 16#043E, 16#0441,
        16#0442, 16#043D, 16#043E, 16#0439, 32,
        16#0430, 16#043D, 16#0430, 16#043B, 16#0438, 16#0437,
        16#0430, 16#0442, 16#043E, 16#0440, 32, 16#0434, 16#0430,
        16#043D, 16#043D, 16#044B, 16#0445
    ]),
    Japanese3B = unicode:characters_to_binary([
        16#9AD8, 16#901F, 16#306A, 16#4E26, 16#5217, 16#51E6, 16#7406,
        16#3068, 16#6587, 16#5B57, 16#5217, 16#691C, 16#8A3C, 16#30D9,
        16#30F3, 16#30C1, 16#30DE, 16#30FC, 16#30AF
    ]),
    Chinese3B = unicode:characters_to_binary([
        16#9AD8, 16#6027, 16#80FD, 16#5206, 16#5E03, 16#5F0F, 16#7CFB,
        16#7EDF, 16#7ED3, 16#6784, 16#5316, 16#6570, 16#636E, 16#5E8F,
        16#5217, 16#5316, 16#4E0E, 16#89E3, 16#6790, 16#5F15, 16#64CE
    ]),
    Emoji4B = unicode:characters_to_binary([
        16#1F680, 16#1F525, 16#1F30D, 16#1F389, 16#1F9EA, 16#2728,
        32, 69, 114, 108, 97, 110, 103, 32,
        16#1F600, 16#1F4A1, 16#1F3C6, 16#1F52C, 16#1F4E6, 16#1F6E0
    ]),
    Mixed = <<Latin2B/binary, " | ", Japanese3B/binary, " | ", Emoji4B/binary>>,
    Pool = {Latin2B, Cyrillic2B, Japanese3B, Chinese3B, Emoji4B, Mixed},
    %% Vary ASCII prefix padding 0..37 bytes so multibyte sequences straddle all vector edges.
    PadBase = <<"abcdefghijklmnopqrstuvwxyz0123456789_">>,
    Items = [
        begin
            PadLen = I rem 38,
            Prefix = binary:part(PadBase, 0, PadLen),
            Body = pick(I, Pool),
            [<<"\"">>, Prefix, Body, <<"_">>, integer_to_binary(I), <<"\"">>]
        end
        || I <- lists:seq(1, 2100)
    ],
    Json = iolist_to_binary([<<"[">>, lists:join(<<",">>, Items), <<"]">>]),
    #{
        name => utf8_intl,
        description => "2-byte Latin/Cyrillic, 3-byte CJK, 4-byte emoji (~200 KB)",
        json => Json,
        bytes => byte_size(Json),
        decode_maps_opts => [return_maps],
        decode_props_opts => [],
        encode_opts => [],
        extra_encode => none
    }.

%% 5. escaped_strings:
%% Frequent \", \\, \n, \t, \/, \u00e9, and UTF-16 surrogate pairs \uD83D\uDE80 (~100 KB),
%% testing decode unescaping and both encode([]) and encode([escape_forward_slashes]).
gen_escaped_strings() ->
    Templates = {
        <<"line1\\nline2\\t\\\"quoted_key\\\"\\\\path\\\\to\\\\file.json">>,
        <<"https:\\/\\/api.example.com\\/v2\\/users\\/profile?redirect=\\/home&lang=fr_\\u00e9">>,
        <<"rocket_surrogate=\\uD83D\\uDE80 clef=\\uD834\\uDD1E party=\\uD83C\\uDF89 accent=\\u00e9\\u00f1">>,
        <<"cmd.exe /c \\\"C:\\\\Program Files\\\\App\\\\bin\\\\run.exe\\\" --msg=\\\"hello\\tworld\\n\\\"">>,
        <<"ctrl_bel=\\u0007_esc=\\u001b_slash=\\/backslash=\\\\quote=\\\"end">>
    },
    Entries = [
        [
            <<"{\"k\":">>, integer_to_binary(I),
            <<",\"msg\":\"item_">>, integer_to_binary(I), <<"_">>,
            pick(I, Templates),
            <<"\",\"url\":\"https:\\/\\/cdn.example.org\\/assets\\/">>,
            integer_to_binary(I), <<"\\/bundle.js\"}">>
        ]
        || I <- lists:seq(1, 680)
    ],
    Json = iolist_to_binary([<<"[">>, lists:join(<<",">>, Entries), <<"]">>]),
    #{
        name => escaped_strings,
        description => "Frequent \\\", \\\\, \\n, \\t, \\/, \\u00e9, \\uD83D\\uDE80 (~100 KB)",
        json => Json,
        bytes => byte_size(Json),
        decode_maps_opts => [return_maps],
        decode_props_opts => [],
        encode_opts => [],
        extra_encode => {encode_slashes, [escape_forward_slashes]}
    }.

%% 6. pretty_json:
%% 4-space pretty-printed deeply nested JSON (~250 KB, ~42% whitespace),
%% exercising jiffy_skip_whitespace.
gen_pretty_json() ->
    Clusters = [gen_pretty_cluster(I) || I <- lists:seq(1, 280)],
    Json = iolist_to_binary([
        <<"{\n">>,
        <<"    \"schemaVersion\": 2,\n">>,
        <<"    \"environment\": \"production-global\",\n">>,
        <<"    \"clusters\": [\n">>,
        lists:join(<<",\n">>, Clusters),
        <<"\n    ]\n}\n">>
    ]),
    WsPct = whitespace_percent(Json),
    Desc = lists:flatten(io_lib:format(
        "4-space pretty-printed nested JSON (~.1f% whitespace)", [WsPct])),
    #{
        name => pretty_json,
        description => Desc,
        json => Json,
        bytes => byte_size(Json),
        decode_maps_opts => [return_maps],
        decode_props_opts => [],
        encode_opts => [],
        extra_encode => none
    }.

gen_pretty_cluster(I) ->
    IdBin = integer_to_binary(I),
    Region = pick(I, {<<"us-east-1">>, <<"eu-central-1">>, <<"ap-northeast-1">>, <<"us-west-2">>}),
    Active = case I rem 4 of 0 -> <<"false">>; _ -> <<"true">> end,
    [
        <<"        {\n">>,
        <<"            \"clusterId\": \"cls-">>, IdBin, <<"\",\n">>,
        <<"            \"region\": \"">>, Region, <<"\",\n">>,
        <<"            \"active\": ">>, Active, <<",\n">>,
        <<"            \"routing\": {\n">>,
        <<"                \"weight\": ">>, integer_to_binary(10 + (I rem 90)), <<",\n">>,
        <<"                \"retries\": {\n">>,
        <<"                    \"maxAttempts\": ">>, integer_to_binary(1 + (I rem 5)), <<",\n">>,
        <<"                    \"backoffMs\": [\n">>,
        <<"                        100,\n">>,
        <<"                        250,\n">>,
        <<"                        500,\n">>,
        <<"                        1000\n">>,
        <<"                    ],\n">>,
        <<"                    \"retryOnTimeout\": true\n">>,
        <<"                },\n">>,
        <<"                \"endpoints\": [\n">>,
        <<"                    {\n">>,
        <<"                        \"host\": \"node-a-">>, IdBin, <<".internal\",\n">>,
        <<"                        \"port\": ">>, integer_to_binary(8080 + (I rem 20)), <<",\n">>,
        <<"                        \"tls\": true\n">>,
        <<"                    },\n">>,
        <<"                    {\n">>,
        <<"                        \"host\": \"node-b-">>, IdBin, <<".internal\",\n">>,
        <<"                        \"port\": ">>, integer_to_binary(9080 + (I rem 20)), <<",\n">>,
        <<"                        \"tls\": true\n">>,
        <<"                    }\n">>,
        <<"                ]\n">>,
        <<"            }\n">>,
        <<"        }">>
    ].

whitespace_percent(Bin) ->
    Ws = count_ws(Bin, 0),
    (Ws * 100.0) / max(1, byte_size(Bin)).

count_ws(<<>>, Acc) ->
    Acc;
count_ws(<<C, Rest/binary>>, Acc) when C =:= $\s; C =:= $\n; C =:= $\r; C =:= $\t ->
    count_ws(Rest, Acc + 1);
count_ws(<<_, Rest/binary>>, Acc) ->
    count_ws(Rest, Acc).

%% 7. partial_max_depth:
%% Array of 200 envelope objects {"id": ..., "route": ..., "payload": { ...large nested body... }}
%% decoded with [return_maps, {max_depth, 2}] (depth 1 = outer list, depth 2 = envelope map,
%% depth >= 3 = payload returned as {json, SubBinary}) and re-encoded via {json, Binary} pass-through.
gen_partial_max_depth() ->
    Envelopes = [gen_envelope(I) || I <- lists:seq(1, 200)],
    Json = iolist_to_binary([<<"[">>, lists:join(<<",">>, Envelopes), <<"]">>]),
    #{
        name => partial_max_depth,
        description => "200 envelopes w/ nested payload, {max_depth, 2} + {json, Bin}",
        json => Json,
        bytes => byte_size(Json),
        decode_maps_opts => [return_maps, {max_depth, 2}],
        decode_props_opts => [{max_depth, 2}],
        encode_opts => [],
        extra_encode => none
    }.

gen_envelope(I) ->
    IdBin = integer_to_binary(I),
    Route = pick(I, {
        <<"/v2/events/telemetry">>,
        <<"/v2/orders/checkout">>,
        <<"/v2/billing/invoice">>,
        <<"/v2/audit/trail">>
    }),
    Items = [
        [
            <<"{\"sku\":\"SKU-">>, integer_to_binary(I * 10 + K),
            <<"\",\"qty\":">>, integer_to_binary(1 + (K rem 5)),
            <<",\"price\":">>, integer_to_binary(995 + K * 250),
            <<",\"taxable\":">>, (case K rem 2 of 0 -> <<"true">>; 1 -> <<"false">> end),
            <<",\"tags\":[\"fast\",\"tier-">>, integer_to_binary(K), <<"\",\"verified\"]}">>
        ]
        || K <- lists:seq(1, 8)
    ],
    [
        <<"{\"id\":\"env-">>, IdBin,
        <<"\",\"route\":\"">>, Route,
        <<"\",\"seq\":">>, IdBin,
        <<",\"payload\":{">>,
            <<"\"actor\":{\"uid\":">>, integer_to_binary(500000 + I),
            <<",\"ip\":\"10.42.">>, integer_to_binary(I rem 250), <<".19\"",
              ",\"roles\":[\"service\",\"ingest\",\"reader\"],\"mfa\":true},">>,
            <<"\"context\":{\"traceId\":\"trc-99887766-">>, IdBin,
            <<"\",\"spanId\":\"spn-1122-"/utf8>>, IdBin,
            <<"\",\"sampled\":true,\"attempt\":1,\"note\":\"escaped \\\"tag\\\" ok\"},">>,
            <<"\"metrics\":{\"cpuPct\":42.75,\"memMb\":1024,\"latUs\":[120,145,189,210,340,512]},">>,
            <<"\"items\":[">>, lists:join(<<",">>, Items), <<"]">>,
        <<"}}">>
    ].

%% Small deterministic JSON construction helpers (independent of jiffy:encode).
encode_kv_list(KVs) ->
    Pairs = [
        [<<"\"">>, K, <<"\":">>, encode_val(V)]
        || {K, V} <- KVs
    ],
    [<<"{">>, lists:join(<<",">>, Pairs), <<"}">>].

encode_val({raw, Bin}) -> Bin;
encode_val(V) -> encode_scalar(V).

encode_scalar(null) -> <<"null">>;
encode_scalar(true) -> <<"true">>;
encode_scalar(false) -> <<"false">>;
encode_scalar(I) when is_integer(I) -> integer_to_binary(I);
encode_scalar(B) when is_binary(B) -> [<<"\"">>, B, <<"\"">>].

pick(Idx, Tuple) ->
    element((Idx rem tuple_size(Tuple)) + 1, Tuple).

%% ============================================================================
%% Single-Scheduler Throughput & BEAM Heap Allocation Audit
%% ============================================================================

bench_workload(W, Cfg, NoopHeap) ->
    #{
        name := Name,
        description := Desc,
        json := Json,
        bytes := Bytes,
        decode_maps_opts := DecMapOpts,
        decode_props_opts := DecPropOpts,
        encode_opts := EncOpts,
        extra_encode := ExtraEncode
    } = W,

    %% Decode once to obtain the canonical map structure for encode benchmarks
    %% and compute its exact encoded output byte count.
    MapTerm = jiffy:decode(Json, DecMapOpts),
    EncOutBytes = iolist_size(jiffy:encode(MapTerm, EncOpts)),

    DecMapsPerf = measure_throughput(
        fun() -> jiffy:decode(Json, DecMapOpts) end, Bytes, Cfg),
    DecPropsPerf = measure_throughput(
        fun() -> jiffy:decode(Json, DecPropOpts) end, Bytes, Cfg),
    EncMapsPerf = measure_throughput(
        fun() -> jiffy:encode(MapTerm, EncOpts) end, EncOutBytes, Cfg),

    DecMapsHeap = audit_heap(
        fun() -> Json end,
        fun(B) -> jiffy:decode(B, DecMapOpts) end,
        NoopHeap
    ),
    DecPropsHeap = audit_heap(
        fun() -> Json end,
        fun(B) -> jiffy:decode(B, DecPropOpts) end,
        NoopHeap
    ),
    EncMapsHeap = audit_heap(
        fun() -> jiffy:decode(Json, DecMapOpts) end,
        fun(M) -> jiffy:encode(M, EncOpts) end,
        NoopHeap
    ),

    ExtraRes = case ExtraEncode of
        none ->
            none;
        {Tag, ExtraOpts} ->
            ExtraBytes = iolist_size(jiffy:encode(MapTerm, ExtraOpts)),
            ExtraPerf = measure_throughput(
                fun() -> jiffy:encode(MapTerm, ExtraOpts) end, ExtraBytes, Cfg),
            ExtraHeap = audit_heap(
                fun() -> jiffy:decode(Json, DecMapOpts) end,
                fun(M) -> jiffy:encode(M, ExtraOpts) end,
                NoopHeap
            ),
            {Tag, #{bytes => ExtraBytes, perf => ExtraPerf, heap => ExtraHeap}}
    end,

    #{
        name => Name,
        description => Desc,
        bytes => Bytes,
        encode_bytes => EncOutBytes,
        decode_maps => #{perf => DecMapsPerf, heap => DecMapsHeap},
        decode_props => #{perf => DecPropsPerf, heap => DecPropsHeap},
        encode_maps => #{perf => EncMapsPerf, heap => EncMapsHeap},
        extra => ExtraRes
    }.

%% Runs warmup + S timed sample batches inside a fresh clean process so GC state
%% from prior workloads never contaminates measurements.
measure_throughput(Fun, Bytes, Cfg) ->
    Samples = maps:get(samples, Cfg, 7),
    SampleTargetMs = maps:get(sample_target_ms, Cfg, 45),
    WarmupMs = maps:get(warmup_ms, Cfg, 20),
    Parent = self(),
    Ref = make_ref(),
    Pid = spawn_opt(fun() ->
        Iters = calibrate_iters(Fun, WarmupMs, SampleTargetMs),
        BatchPairs = [run_timed_batch(Fun, Iters) || _ <- lists:seq(1, Samples)],
        NsList = [Ns || {Ns, _Reds} <- BatchPairs],
        RedsList = [Reds || {_Ns, Reds} <- BatchPairs],
        MedNsTotal = median(NsList),
        MedRedsTotal = median(RedsList),
        UsPerOp = (MedNsTotal / Iters) / 1000.0,
        %% 1 MB = 1,000,000 bytes => (Bytes / 1e6) / (Ns / 1e9) = (Bytes * 1000.0) / Ns
        MbPerSec = (Bytes * Iters * 1000.0) / max(1, MedNsTotal),
        RedsPerOp = round(MedRedsTotal / Iters),
        Parent ! {Ref, #{
            iters_per_sample => Iters,
            samples => Samples,
            us_per_op => UsPerOp,
            mb_per_s => MbPerSec,
            reds_per_op => RedsPerOp
        }}
    end, [{min_heap_size, 65536}]),
    receive
        {Ref, Res} ->
            _ = Pid,
            Res
    end.

calibrate_iters(Fun, WarmupMs, SampleTargetMs) ->
    WarmupNs = WarmupMs * 1000000,
    T0 = erlang:monotonic_time(nanosecond),
    WarmCount = warmup_loop(Fun, T0 + WarmupNs, 0),
    T1 = erlang:monotonic_time(nanosecond),
    ElapsedNs = max(1, T1 - T0),
    NsPerOp = ElapsedNs / max(1, WarmCount),
    TargetNs = SampleTargetMs * 1000000,
    max(1, min(50000, round(TargetNs / max(1.0, NsPerOp)))).

warmup_loop(Fun, DeadlineNs, Count) ->
    _ = Fun(),
    Count1 = Count + 1,
    case erlang:monotonic_time(nanosecond) >= DeadlineNs of
        true -> Count1;
        false -> warmup_loop(Fun, DeadlineNs, Count1)
    end.

run_timed_batch(Fun, Iters) ->
    erlang:garbage_collect(),
    {reductions, R0} = process_info(self(), reductions),
    T0 = erlang:monotonic_time(nanosecond),
    iter_loop(Fun, Iters),
    T1 = erlang:monotonic_time(nanosecond),
    {reductions, R1} = process_info(self(), reductions),
    {max(1, T1 - T0), max(0, R1 - R0)}.

iter_loop(_Fun, 0) ->
    ok;
iter_loop(Fun, N) ->
    _ = Fun(),
    iter_loop(Fun, N - 1).

%% Exact BEAM Process-Heap Allocation Audit:
%% Spawns a fresh process with `{min_heap_size, 233}` and `{fullsweep_after, 0}`,
%% prepares the input, runs two fullsweep GCs to establish a clean live baseline,
%% attaches `erlang:trace(Pid, true, [garbage_collection])` from outside `Pid`
%% (zero harness allocations inside `Pid`!), executes `BenchFun(Input)` once,
%% forces one final fullsweep GC while holding both `Input` and `Res` live, and
%% sums exact allocated & reclaimed words across all fullsweep GC trace pairs.
measure_noop_heap() ->
    raw_audit_heap(fun() -> ok end, fun(X) -> X end).

audit_heap(PrepFun, BenchFun, NoopHeap) ->
    Raw = raw_audit_heap(PrepFun, BenchFun),
    NoopAlloc = maps:get(alloc_words, NoopHeap, 0),
    NoopGarb = maps:get(garbage_words, NoopHeap, 0),
    Raw#{
        alloc_words := max(0, maps:get(alloc_words, Raw) - NoopAlloc),
        garbage_words := max(0, maps:get(garbage_words, Raw) - NoopGarb)
    }.

raw_audit_heap(PrepFun, BenchFun) ->
    Parent = self(),
    Ref = make_ref(),
    Pid = spawn_opt(fun() ->
        Input = PrepFun(),
        erlang:garbage_collect(),
        erlang:garbage_collect(),
        Parent ! {ready, Ref},
        receive go -> ok end,
        Res = BenchFun(Input),
        erlang:garbage_collect(),
        Flat = erts_debug:flat_size(Res),
        KeepAlive = erlang:phash2({Input, Res}, 1),
        Parent ! {done, Ref, Flat, KeepAlive},
        receive stop -> ok end
    end, [{min_heap_size, 233}, {fullsweep_after, 0}]),
    receive {ready, Ref} -> ok end,
    {garbage_collection_info, BaseInfo} = process_info(Pid, garbage_collection_info),
    {reductions, R0} = process_info(Pid, reductions),
    _ = erlang:trace(Pid, true, [garbage_collection, {tracer, Parent}]),
    Pid ! go,
    receive
        {done, Ref, Flat, _} ->
            _ = erlang:trace(Pid, false, [garbage_collection]),
            {reductions, R1} = process_info(Pid, reductions),
            Pid ! stop,
            Traces = flush_gc_traces(Pid, []),
            BaseLive = proplists:get_value(recent_size, BaseInfo, 0),
            Stats = analyze_gc_pairs(Traces, BaseLive, 0, 0, 0),
            Stats#{
                result_words => Flat,
                gc_reds => max(0, R1 - R0)
            }
    end.

flush_gc_traces(Pid, Acc) ->
    receive
        {trace, Pid, Tag, Info} ->
            flush_gc_traces(Pid, [{Tag, Info} | Acc])
    after 0 ->
        lists:reverse(Acc)
    end.

used_heap_words(Info) ->
    proplists:get_value(heap_size, Info, 0) +
    proplists:get_value(old_heap_size, Info, 0) +
    proplists:get_value(mbuf_size, Info, 0).

analyze_gc_pairs([{StartTag, S}, {EndTag, E} | Rest], PrevLive, AllocAcc, GarbAcc, Gcs)
  when (StartTag =:= gc_minor_start andalso EndTag =:= gc_minor_end);
       (StartTag =:= gc_major_start andalso EndTag =:= gc_major_end) ->
    Before = used_heap_words(S),
    After = used_heap_words(E),
    NewAlloc = max(0, Before - PrevLive),
    Reclaimed = max(0, Before - After),
    analyze_gc_pairs(Rest, After, AllocAcc + NewAlloc, GarbAcc + Reclaimed, Gcs + 1);
analyze_gc_pairs([_ | Rest], PrevLive, AllocAcc, GarbAcc, Gcs) ->
    analyze_gc_pairs(Rest, PrevLive, AllocAcc, GarbAcc, Gcs);
analyze_gc_pairs([], FinalLive, AllocAcc, GarbAcc, Gcs) ->
    #{
        alloc_words => AllocAcc,
        garbage_words => GarbAcc,
        final_live_words => FinalLive,
        gcs => Gcs
    }.

%% ============================================================================
%% Concurrent Scheduler Responsiveness Check (bench_scheduling.sh style)
%% ============================================================================

bench_scheduler_responsiveness(#{name := InputName, json := Json, bytes := Bytes}, Cfg) ->
    Scheds = erlang:system_info(schedulers_online),
    DurationMs = maps:get(sched_duration_ms, Cfg, 1000),
    Tiers = [
        {<<"1x">>, 1},
        {iolist_to_binary([integer_to_binary(Scheds), <<"x">>]), Scheds},
        {iolist_to_binary([integer_to_binary(Scheds * 2), <<"x">>]), Scheds * 2}
    ],
    Runs = [run_sched_tier(Label, Workers, Json, DurationMs) || {Label, Workers} <- Tiers],
    #{
        input => InputName,
        input_bytes => Bytes,
        duration_ms => DurationMs,
        schedulers_online => Scheds,
        tiers => Runs
    }.

run_sched_tier(Label, NumWorkers, Json, DurationMs) ->
    Parent = self(),
    Ref = make_ref(),
    Pids = [
        spawn_link(fun() ->
            %% Pre-warm one round-trip before the barrier so workers start hot.
            D0 = jiffy:decode(Json, [return_maps]),
            _ = jiffy:encode(D0),
            erlang:garbage_collect(),
            Parent ! {ready, Ref, self()},
            receive
                {start, Ref, DeadlineNs} ->
                    Samples = sched_worker_loop(Json, DeadlineNs, []),
                    Parent ! {done, Ref, self(), Samples}
            end
        end)
        || _ <- lists:seq(1, NumWorkers)
    ],
    lists:foreach(fun(Pid) -> receive {ready, Ref, Pid} -> ok end end, Pids),
    DeadlineNs = erlang:monotonic_time(nanosecond) + (DurationMs * 1000000),
    lists:foreach(fun(Pid) -> Pid ! {start, Ref, DeadlineNs} end, Pids),
    AllNs = lists:append([
        receive {done, Ref, Pid, Samples} -> Samples end
        || Pid <- Pids
    ]),
    SortedMs = lists:sort([Ns / 1000000.0 || Ns <- AllNs]),
    N = length(SortedMs),
    #{
        label => Label,
        workers => NumWorkers,
        n => N,
        p50_ms => percentile(SortedMs, 0.50),
        p95_ms => percentile(SortedMs, 0.95),
        p99_ms => percentile(SortedMs, 0.99),
        max_ms => case SortedMs of [] -> 0.0; _ -> lists:last(SortedMs) end
    }.

sched_worker_loop(Json, DeadlineNs, Acc) ->
    T0 = erlang:monotonic_time(nanosecond),
    case T0 >= DeadlineNs andalso Acc =/= [] of
        true ->
            Acc;
        false ->
            Decoded = jiffy:decode(Json, [return_maps]),
            Encoded = jiffy:encode(Decoded),
            _ = erlang:phash2(Encoded, 1),
            T1 = erlang:monotonic_time(nanosecond),
            sched_worker_loop(Json, DeadlineNs, [max(1, T1 - T0) | Acc])
    end.

%% ============================================================================
%% Statistics Helpers
%% ============================================================================

median(List) when List =/= [] ->
    Sorted = lists:sort(List),
    Len = length(Sorted),
    Mid = (Len div 2) + 1,
    case Len rem 2 of
        1 ->
            lists:nth(Mid, Sorted);
        0 ->
            (lists:nth(Mid - 1, Sorted) + lists:nth(Mid, Sorted)) / 2.0
    end.

percentile([], _P) ->
    0.0;
percentile(Sorted, P) ->
    Len = length(Sorted),
    Idx = max(1, min(Len, ceil_int(P * Len))),
    lists:nth(Idx, Sorted).

ceil_int(X) ->
    T = trunc(X),
    case X > T of
        true -> T + 1;
        false -> T
    end.

system_meta(Cfg) ->
    #{
        otp_release => erlang:system_info(otp_release),
        erts_version => erlang:system_info(version),
        system_arch => erlang:system_info(system_architecture),
        schedulers_online => erlang:system_info(schedulers_online),
        wordsize_bytes => erlang:system_info(wordsize),
        mode => maps:get(mode, Cfg, full),
        samples => maps:get(samples, Cfg, 7),
        jiffy_beam => code:which(jiffy)
    }.

%% ============================================================================
%% Markdown Report Formatting
%% ============================================================================

print_report(#{meta := Meta, workloads := Workloads, scheduler := Sched}) ->
    io:format("~n## Jiffy Performance & BEAM Heap Benchmark Report~n~n", []),
    io:format("- **OTP / ERTS**: OTP ~s (erts-~s), arch `~s`, wordsize ~pB, schedulers online: ~p~n",
              [maps:get(otp_release, Meta),
               maps:get(erts_version, Meta),
               maps:get(system_arch, Meta),
               maps:get(wordsize_bytes, Meta),
               maps:get(schedulers_online, Meta)]),
    io:format("- **Mode**: `~p` (~p timed batches/op, median reported; `1 MB = 1,000,000 bytes`)~n",
              [maps:get(mode, Meta), maps:get(samples, Meta)]),
    io:format("- **Loaded `jiffy`**: `~s`~n~n", [ fmt_path(maps:get(jiffy_beam, Meta)) ]),

    io:format("### 1. Single-Scheduler Throughput & Latency~n~n", []),
    io:format("| Workload | Size (KB) | Decode Maps (MB/s) | Decode Maps (us/op) | Decode Props (MB/s) | Decode Props (us/op) | Encode Maps (MB/s) | Encode Maps (us/op) |~n", []),
    io:format("|---|---:|---:|---:|---:|---:|---:|---:|~n", []),
    lists:foreach(
        fun(W) ->
            #{
                name := Name,
                bytes := Bytes,
                decode_maps := #{perf := DMP},
                decode_props := #{perf := DPP},
                encode_maps := #{perf := EMP},
                extra := Extra
            } = W,
            io:format("| `~s` | ~.1f | **~.1f** | ~.1f | **~.1f** | ~.1f | **~.1f** | ~.1f |~n",
                      [Name,
                       Bytes / 1000.0,
                       maps:get(mb_per_s, DMP), maps:get(us_per_op, DMP),
                       maps:get(mb_per_s, DPP), maps:get(us_per_op, DPP),
                       maps:get(mb_per_s, EMP), maps:get(us_per_op, EMP)]),
            case Extra of
                {encode_slashes, #{bytes := EBytes, perf := EP}} ->
                    io:format("| `escaped_strings` *(+slashes)* | ~.1f | - | - | - | - | **~.1f** | ~.1f |~n",
                              [EBytes / 1000.0,
                               maps:get(mb_per_s, EP),
                               maps:get(us_per_op, EP)]);
                _ ->
                    ok
            end
        end,
        Workloads
    ),

    WordBytes = maps:get(wordsize_bytes, Meta, 8),
    io:format("~n### 2. BEAM Process-Heap Allocation & Reductions Audit (`min_heap_size = 233`, ~pB words)~n~n",
              [WordBytes]),
    io:format("> `Flat Words` = `erts_debug:flat_size(Result)` (includes shared sub-binary headers); "
              "`Alloc Words` = new BEAM process-heap words allocated during the call; "
              "`Garbage Reclaimed` = temporary heap words swept by fullsweep GC.~n~n", []),
    io:format("| Workload | Operation | Flat Words | Alloc Words | Garbage Reclaimed | Reductions/op | GCs |~n", []),
    io:format("|---|---|---:|---:|---:|---:|---:|~n", []),
    lists:foreach(
        fun(W) ->
            #{
                name := Name,
                decode_maps := #{perf := DMP, heap := DMH},
                decode_props := #{perf := DPP, heap := DPH},
                encode_maps := #{perf := EMP, heap := EMH},
                extra := Extra
            } = W,
            print_heap_row(Name, "decode (maps)", DMP, DMH),
            print_heap_row(Name, "decode (props)", DPP, DPH),
            print_heap_row(Name, "encode (maps)", EMP, EMH),
            case Extra of
                {encode_slashes, #{perf := EP, heap := EH}} ->
                    print_heap_row(Name, "encode (+slashes)", EP, EH);
                _ ->
                    ok
            end
        end,
        Workloads
    ),

    #{
        input := SInput,
        input_bytes := SBytes,
        duration_ms := SDur,
        schedulers_online := SOnline,
        tiers := STiers
    } = Sched,
    io:format("~n### 3. Concurrent Scheduler Responsiveness Check (`~s`, ~.1f KB, ~p ms, ~p schedulers online)~n~n",
              [SInput, SBytes / 1000.0, SDur, SOnline]),
    io:format("```text~n", []),
    io:format("scheduler responsiveness check~n", []),
    io:format("  input:       ~s (~.1f KB) duration: ~p ms~n", [SInput, SBytes / 1000.0, SDur]),
    io:format("  schedulers:  ~p online~n~n", [SOnline]),
    io:format("[jiffy]~n", []),
    lists:foreach(
        fun(#{label := Lbl, n := N, p50_ms := P50, p95_ms := P95, p99_ms := P99, max_ms := Max}) ->
            Tag = string:pad(io_lib:format("~s encdec", [Lbl]), 15, trailing, $\s),
            io:format("  ~s n=~p p50=~.2fms p95=~.2fms p99=~.2fms max=~.2fms~n",
                      [Tag, N, P50, P95, P99, Max])
        end,
        STiers
    ),
    io:format("```~n~n", []),
    ok.

print_heap_row(Name, OpLabel, Perf, Heap) ->
    io:format("| `~s` | ~s | ~p | ~p | **~p** | ~p | ~p |~n",
              [Name,
               OpLabel,
               maps:get(result_words, Heap),
               maps:get(alloc_words, Heap),
               maps:get(garbage_words, Heap),
               maps:get(reds_per_op, Perf),
               maps:get(gcs, Heap)]).

fmt_path(P) when is_list(P) -> P;
fmt_path(Other) -> io_lib:format("~p", [Other]).

%% ============================================================================
%% Automated A/B Comparison Runner & Side-by-Side Delta Formatter
%% ============================================================================

resolve_report(Report, _Tag, _Opts) when is_map(Report) ->
    Report;
resolve_report(Path0, Tag, Opts) when is_binary(Path0) ->
    resolve_report(binary_to_list(Path0), Tag, Opts);
resolve_report(Path, Tag, Opts) when is_list(Path) ->
    case filelib:is_regular(Path) of
        true ->
            read_report_file(Path);
        false ->
            case filelib:is_dir(Path) of
                true ->
                    run_isolated_vm_report(Path, Tag, Opts);
                false ->
                    error({invalid_benchmark_target, Path})
            end
    end.

run_isolated_vm_report(EbinDir0, Tag, Opts) ->
    EbinDir = filename:absname(EbinDir0),
    BenchBeam = case code:which(?MODULE) of
        P when is_list(P) -> filename:absname(P);
        _ -> error({cannot_locate_beam_for, ?MODULE})
    end,
    {ok, BenchBeamBin} = file:read_file(BenchBeam),
    TempDir = temp_dir(),
    Uniq = integer_to_list(erlang:unique_integer([positive])),
    %% Stage ONLY jiffy_bench.beam into an isolated directory so even if the
    %% controller VM compiled jiffy_bench.beam into <new>/ebin alongside a
    %% sibling jiffy.beam, that sibling jiffy.beam is never on the child's path.
    StageDir = filename:join(TempDir, "jiffy_bench_stage_" ++ Tag ++ "_" ++ Uniq),
    StageBeam = filename:join(StageDir, atom_to_list(?MODULE) ++ ".beam"),
    ok = filelib:ensure_dir(StageBeam),
    ok = file:write_file(StageBeam, BenchBeamBin),
    ReportFile = filename:join(TempDir, "jiffy_bench_" ++ Tag ++ "_" ++ Uniq ++ ".eterm"),
    ModeArg = case maps:get(quick, Opts, false) of
        true -> "quick";
        false -> "full"
    end,
    ErlExe = find_erl_executable(),
    Args = [
        "-noshell",
        "-env", "ERL_CRASH_DUMP_BYTES", "0",
        "-pa", EbinDir,
        "-pz", StageDir,
        "-s", "jiffy_bench", "cli_export",
        "-extra", ReportFile, ModeArg, EbinDir
    ],
    try
        Port = erlang:open_port(
            {spawn_executable, ErlExe},
            [{args, Args}, {cd, TempDir}, exit_status, stderr_to_stdout, binary]
        ),
        {ExitCode, Output} = wait_port(Port, []),
        case ExitCode of
            0 ->
                Report = read_report_file(ReportFile),
                LoadedBeam = maps:get(jiffy_beam, maps:get(meta, Report)),
                assert_beam_in_dir(EbinDir, LoadedBeam),
                Report;
            _ ->
                error({child_vm_benchmark_failed, Tag, EbinDir, ExitCode, Output})
        end
    after
        _ = file:delete(ReportFile),
        _ = file:delete(StageBeam),
        _ = file:del_dir(StageDir)
    end.

assert_jiffy_from_dir(ExpectedDir) ->
    _ = code:add_patha(ExpectedDir),
    _ = code:ensure_loaded(jiffy),
    assert_beam_in_dir(ExpectedDir, code:which(jiffy)).

assert_beam_in_dir(ExpectedDir, LoadedBeam) when is_list(LoadedBeam) ->
    ExpCanon = canonical_dir(ExpectedDir),
    ActCanon = canonical_dir(filename:dirname(LoadedBeam)),
    case ActCanon =:= ExpCanon of
        true ->
            ok;
        false ->
            error({wrong_jiffy_loaded, #{
                expected_dir => ExpectedDir,
                loaded_beam => LoadedBeam
            }})
    end;
assert_beam_in_dir(ExpectedDir, LoadedBeam) ->
    error({jiffy_not_loaded_from_dir, #{
        expected_dir => ExpectedDir,
        loaded_beam => LoadedBeam
    }}).

canonical_dir(Dir0) ->
    Abs = filename:absname(Dir0),
    Slash = [case C of $\\ -> $/; _ -> C end || C <- Abs],
    Trimmed = string:trim(Slash, trailing, "/"),
    case os:type() of
        {win32, _} -> string:lowercase(Trimmed);
        _ -> Trimmed
    end.

wait_port(Port, Acc) ->
    receive
        {Port, {data, Bin}} ->
            wait_port(Port, [Bin | Acc]);
        {Port, {exit_status, Status}} ->
            {Status, iolist_to_binary(lists:reverse(Acc))}
    end.

find_erl_executable() ->
    Root = code:root_dir(),
    Erts = erlang:system_info(version),
    Candidates = [
        filename:join([Root, "erts-" ++ Erts, "bin", "erl.exe"]),
        filename:join([Root, "bin", "erl.exe"]),
        filename:join([Root, "erts-" ++ Erts, "bin", "erl"]),
        filename:join([Root, "bin", "erl"])
    ],
    case lists:dropwhile(fun(P) -> not filelib:is_regular(P) end, Candidates) of
        [Found | _] ->
            Found;
        [] ->
            case os:find_executable("erl") of
                false -> error(cannot_locate_erl_executable);
                Found -> Found
            end
    end.

temp_dir() ->
    Candidates = [os:getenv("TEMP"), os:getenv("TMP"), "/tmp"],
    case [D || D <- Candidates, is_list(D), D =/= "", filelib:is_dir(D)] of
        [Dir | _] -> Dir;
        [] -> "."
    end.

write_report_file(FilePath, Report) ->
    Data = io_lib:format("~tp.~n", [Report]),
    file:write_file(FilePath, Data).

read_report_file(FilePath) ->
    case file:consult(FilePath) of
        {ok, [Report | _]} when is_map(Report) ->
            Report;
        Other ->
            error({invalid_report_file, FilePath, Other})
    end.

print_comparison(BaseReport, OptReport) ->
    BaseMeta = maps:get(meta, BaseReport),
    OptMeta = maps:get(meta, OptReport),
    io:format("~n## Jiffy A/B Performance & BEAM Heap Comparison (Baseline vs Optimized)~n~n", []),
    io:format("- **Baseline `jiffy`**: `~s`~n", [fmt_path(maps:get(jiffy_beam, BaseMeta))]),
    io:format("- **Optimized `jiffy`**: `~s`~n", [fmt_path(maps:get(jiffy_beam, OptMeta))]),
    io:format("- **OTP / ERTS**: OTP ~s (erts-~s), schedulers online: ~p~n~n",
              [maps:get(otp_release, OptMeta),
               maps:get(erts_version, OptMeta),
               maps:get(schedulers_online, OptMeta)]),

    io:format("### 1. Throughput A/B Comparison (MB/s)~n~n", []),
    io:format("| Workload | Operation | Baseline (MB/s) | Optimized (MB/s) | Speedup |~n", []),
    io:format("|---|---|---:|---:|---:|~n", []),
    BaseWs = maps:get(workloads, BaseReport),
    OptWs = maps:get(workloads, OptReport),
    lists:foreach(
        fun({BW, OW}) ->
            Name = maps:get(name, OW),
            print_ab_perf_row(Name, "decode (maps)",
                              maps:get(decode_maps, BW), maps:get(decode_maps, OW)),
            print_ab_perf_row(Name, "decode (props)",
                              maps:get(decode_props, BW), maps:get(decode_props, OW)),
            print_ab_perf_row(Name, "encode (maps)",
                              maps:get(encode_maps, BW), maps:get(encode_maps, OW)),
            case {maps:get(extra, BW), maps:get(extra, OW)} of
                {{encode_slashes, BE}, {encode_slashes, OE}} ->
                    print_ab_perf_row(Name, "encode (+slashes)", BE, OE);
                _ ->
                    ok
            end
        end,
        lists:zip(BaseWs, OptWs)
    ),

    io:format("~n### 2. BEAM Process-Heap Allocation & Garbage Reduction Audit~n~n", []),
    io:format("| Workload | Operation | Base Alloc (w) | Opt Alloc (w) | Base Garbage (w) | Opt Garbage (w) | Garbage Delta |~n", []),
    io:format("|---|---|---:|---:|---:|---:|---:|~n", []),
    lists:foreach(
        fun({BW, OW}) ->
            Name = maps:get(name, OW),
            print_ab_heap_row(Name, "decode (maps)",
                              maps:get(decode_maps, BW), maps:get(decode_maps, OW)),
            print_ab_heap_row(Name, "decode (props)",
                              maps:get(decode_props, BW), maps:get(decode_props, OW)),
            print_ab_heap_row(Name, "encode (maps)",
                              maps:get(encode_maps, BW), maps:get(encode_maps, OW)),
            case {maps:get(extra, BW), maps:get(extra, OW)} of
                {{encode_slashes, BE}, {encode_slashes, OE}} ->
                    print_ab_heap_row(Name, "encode (+slashes)", BE, OE);
                _ ->
                    ok
            end
        end,
        lists:zip(BaseWs, OptWs)
    ),

    io:format("~n### 3. Multi-Scheduler Tail Latency A/B (`large_nested`)~n~n", []),
    io:format("| Tier | Variant | Completed (`n`) | p50 (ms) | p95 (ms) | p99 (ms) | max (ms) |~n", []),
    io:format("|---|---|---:|---:|---:|---:|---:|~n", []),
    BaseTiers = maps:get(tiers, maps:get(scheduler, BaseReport)),
    OptTiers = maps:get(tiers, maps:get(scheduler, OptReport)),
    lists:foreach(
        fun({BT, OT}) ->
            Lbl = maps:get(label, OT),
            io:format("| `~s` | Baseline | ~p | ~.2f | ~.2f | ~.2f | ~.2f |~n",
                      [Lbl, maps:get(n, BT), maps:get(p50_ms, BT),
                       maps:get(p95_ms, BT), maps:get(p99_ms, BT), maps:get(max_ms, BT)]),
            io:format("| `~s` | Optimized | **~p** | **~.2f** | **~.2f** | **~.2f** | **~.2f** |~n",
                      [Lbl, maps:get(n, OT), maps:get(p50_ms, OT),
                       maps:get(p95_ms, OT), maps:get(p99_ms, OT), maps:get(max_ms, OT)])
        end,
        lists:zip(BaseTiers, OptTiers)
    ),
    io:format("~n", []),
    ok.

print_ab_perf_row(Name, OpLabel, #{perf := BP}, #{perf := OP}) ->
    BMb = maps:get(mb_per_s, BP),
    OMb = maps:get(mb_per_s, OP),
    Ratio = OMb / max(0.001, BMb),
    Pct = (Ratio - 1.0) * 100.0,
    Sign = case Pct >= 0.0 of true -> "+"; false -> "" end,
    io:format("| `~s` | ~s | ~.1f | **~.1f** | **~.2fx** (~s~.1f%) |~n",
              [Name, OpLabel, BMb, OMb, Ratio, Sign, Pct]).

print_ab_heap_row(Name, OpLabel, #{heap := BH}, #{heap := OH}) ->
    BA = maps:get(alloc_words, BH),
    OA = maps:get(alloc_words, OH),
    BG = maps:get(garbage_words, BH),
    OG = maps:get(garbage_words, OH),
    DeltaStr = case BG of
        0 when OG =:= 0 ->
            "0.0%";
        0 ->
            lists:flatten(io_lib:format("+~p w", [OG]));
        _ ->
            Pct = ((OG - BG) * 100.0) / BG,
            Sign = case Pct > 0.0 of true -> "+"; false -> "" end,
            lists:flatten(io_lib:format("**~s~.1f%**", [Sign, Pct]))
    end,
    io:format("| `~s` | ~s | ~p | ~p | ~p | **~p** | ~s |~n",
              [Name, OpLabel, BA, OA, BG, OG, DeltaStr]).
