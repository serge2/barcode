%%
%%
%% The speed of the encoder, measured over the same grid the library is used
%% on: versions from 1 to 40, the levels, the modes of the data, a format
%% marker, an ECI header, a set.  This suite is not a correctness check — the
%% suites of the coder do that — it is a baseline: the numbers it prints are
%% the ones the next change is compared against.  The bounds it asserts are
%% deliberately far above the measured times, so that only a real regression
%% (a factor of ten, not a noisy machine) fails the run.
%%
%% The number of repetitions is read from the environment, so that a quick
%% pass and a careful one are the same suite: BENCH_RUNS=1 for a smoke run,
%% BENCH_RUNS=20 for a comparison.
-module(bar_qrcode_speed_SUITE).

-export([all/0, init_per_suite/1, end_per_suite/1]).

-export([versions/1, levels/1, modes/1, features/1, stages/1]).

-define(RUNS, bench_runs()).

all() -> [versions, levels, modes, features, stages].

init_per_suite(Config) ->
    {ok, _} = application:ensure_all_started(barcode),
    Config.

end_per_suite(_Config) ->
    ok.

%% The grid of versions: the same text of the size a version carries, at the
%% level that version is asked for.  The picture grows with the square of the
%% side, so this is the curve the cost of a symbol follows.
versions(_Config) ->
    measure([{v1,   bytes(12),   #{version => 1,  ecc_level => l}},
             {v5,   bytes(60),   #{version => 5,  ecc_level => l}},
             {v10,  bytes(150),  #{version => 10, ecc_level => l}},
             {v20,  bytes(500),  #{version => 20, ecc_level => l}},
             {v30,  bytes(1200), #{version => 30, ecc_level => l}},
             {v40,  bytes(2900), #{version => 40, ecc_level => l}}],
            20000).

%% The level alone: the same text, and the version the level leaves it.  A
%% stronger level means more redundancy to compute, but a smaller symbol.
levels(_Config) ->
    measure([{l, bytes(1200), #{ecc_level => l}},
             {m, bytes(1200), #{ecc_level => m}},
             {q, bytes(1200), #{ecc_level => q}},
             {h, bytes(1200), #{ecc_level => h}},
             %% nothing pinned: the coder walks the levels until one fits
             {auto, bytes(1200), #{}}],
            20000).

%% The mode of the data.  Digits are one run of one class; a mixed text is
%% many runs, and every boundary between them is a candidate the optimizer of
%% an auto segment has to price.
modes(_Config) ->
    measure([{digits, binary:copy(<<"0123456789">>, 60), #{}},
             {alphanumeric, binary:copy(<<"ABC-123 ">>, 60), #{}},
             {byte, bytes(480), #{}},
             {mixed, mixed_text(120), #{}},
             %% the modes given by the caller: no optimizing at all
             {segments, binary:copy(<<"AB">>, 240),
              fun(Payload, Options) ->
                  bar_qrcode:encode([{alphanumeric, Payload}, {byte, Payload}],
                                    Options)
              end}],
            20000).

%% The features that change what the coder does: a format marker, an ECI
%% header, a set of symbols instead of one, a picture without a quiet zone.
features(_Config) ->
    measure([{gs1, gs1_message(8), #{format => gs1}},
             {aim, gs1_message(8), #{format => {aim, 37}}},
             {eci, bytes(120), #{eci => 26}},
             {set_v10, bytes(500), #{structured => true, version => 10}},
             {set_v4, bytes(500), #{structured => true, version => 4}},
             {no_quiet_zone, bytes(500), #{quiet_zone_size => 0}}],
            20000).

%% Where the time of one encode goes: the plan of the message and its cut
%% into parts, against the picture of the symbol drawn from it.  The first is
%% work proportional to the data, the second to the area of the symbol.
stages(_Config) ->
    io:format("~n~s~n~s~n", [table_head(), lists:duplicate(86, $-)]),
    lists:foreach(
      fun({Name, Payload, Options}) ->
          Parse = fun() -> bar_qrcode:make_parts([{auto, Payload}],
                                                 bar_qrcode:parse_options(Options))
                  end,
          Full = fun() -> bar_qrcode:encode(Payload, Options) end,
          PartsMs = timed(Parse, ?RUNS),
          FullMs = timed(Full, ?RUNS),
          report(Name, Full(), PartsMs, FullMs, byte_size(Payload))
      end,
      [{v10, bytes(150), #{version => 10, ecc_level => l}},
       {v20, bytes(500), #{version => 20, ecc_level => l}},
       {v40, bytes(2900), #{version => 40, ecc_level => l}},
       {mixed_v40, mixed_text(120), #{version => 40, ecc_level => l}}]).

%%% ------------------------------------------------------------------
%%% The measurement
%%% ------------------------------------------------------------------

measure(Cases, LimitMs) ->
    Results = [run(Case, LimitMs) || Case <- Cases],
    io:format("~n~s~n~s~n", [table_head(), lists:duplicate(86, $-)]),
    [report(Name, Symbols, undefined, Ms, Payload)
     || {Name, Symbols, Ms, Payload} <- Results],
    ok.

run({Name, Payload, Options}, LimitMs) ->
    Encode = encode_fun(Options),
    Settings = plain_options(Options),
    Symbols = Encode(Payload, Settings),
    Ms = timed(fun() -> Encode(Payload, Settings) end, ?RUNS),
    %% The bound is a regression guard, not a promise: it says that the
    %% encoder of this machine, at this run, did not fall apart.
    if Ms > LimitMs ->
           ct:fail("~s: ~.1f ms, over the bound of ~p ms", [Name, Ms, LimitMs]);
       true ->
           ok
    end,
    {Name, Symbols, Ms, byte_size(Payload)}.

%% A case gives either the settings of a plain encode or the call to be
%% timed, which is the only way to time a message of named segments.
encode_fun(Options) when is_map(Options) -> fun bar_qrcode:encode/2;
encode_fun(Fun) when is_function(Fun, 2) -> Fun.

plain_options(Options) when is_map(Options) -> Options;
plain_options(Fun) when is_function(Fun, 2) -> #{}.

%% The mean of Runs runs, warmed up once: the first call pays for the loading
%% of the module, which is not the cost being measured.
timed(Fun, Runs) ->
    Fun(),
    {Micros, _} = timer:tc(lists, map, [fun(_) -> Fun() end, lists:seq(1, Runs)]),
    Micros / 1000 / Runs.

table_head() ->
    head("case", 18) ++ head("parts", 7) ++ head("ms", 10)
    ++ head("plan ms", 10) ++ head("encodes/s", 11) ++ head("size", 10)
    ++ "payload".

report(Name, Symbols, PlanMs, Ms, PayloadBytes) ->
    io:format("~s~s~s~s~s~s~s~n",
              [head(atom_to_list(Name), 18),
               head(integer_to_list(length(Symbols)), 7),
               head(io_lib:format("~.2f", [Ms]), 10),
               head(plan_text(PlanMs), 10),
               head(io_lib:format("~B", [round(1000 / Ms)]), 11),
               head(sizes(Symbols), 10),
               integer_to_list(PayloadBytes) ++ " bytes"]).

%% A measure table times the whole encode only, so it has no plan to show;
%% the stages table has both.
plan_text(undefined) -> "-";
plan_text(Ms) -> io_lib:format("~.2f", [Ms]).

%% The sizes of the symbols produced, as one column: the work of drawing a
%% picture grows with its side, and this is what tells a slow case from a big
%% symbol.
sizes(Symbols) ->
    lists:usort([integer_to_list(W) ++ "x" ++ integer_to_list(H)
                 || {W, H, _B} <- Symbols]).

head(S, N) -> S ++ lists:duplicate(max(0, N - length(S)), $\s).

bench_runs() ->
    case os:getenv("BENCH_RUNS") of
        false -> 5;
        S -> list_to_integer(S)
    end.

%%% ------------------------------------------------------------------
%%% The payloads
%%% ------------------------------------------------------------------

bytes(N) -> binary:copy(<<"qr">>, N div 2).

mixed_text(N) ->
    iolist_to_binary([io_lib:format("~s~B-", [lists:duplicate(7, $A), I])
                      || I <- lists:seq(1, N)]).

%% The GS separator stands after a field of variable length when a field
%% follows it, so the last field of the message takes none.
gs1_message(Fields) ->
    iolist_to_binary([<<"0104012345600003">>, <<"17261231">>]
                     ++ [<<"10ABC123", 16#1D>> || _ <- lists:seq(1, Fields - 1)]
                     ++ [<<"21XY7">>]).
