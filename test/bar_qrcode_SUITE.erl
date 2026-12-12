-module(bar_qrcode_SUITE).

%% Tests for the QR coder (bar_qrcode).
%%
%% The recovery codes are produced by the external `rs' application; its
%% behaviour is checked against vectors taken from outside this project
%% (qrcode_rs_reference.hrl).  The rest covers the symbology: version and
%% level selection, quiet zone, finder patterns and the rendered PNG.

-export([all/0, suite/0,
         init_per_suite/1, end_per_suite/1,
         init_per_testcase/2, end_per_testcase/2]).

-export([version_selection/1,
         oversized_data/1,
         invalid_options/1,
         quiet_zone_is_blank/1,
         finder_patterns/1,
         mask_patterns/1,
         mask_application/1,
         rs_reference_vectors/1,
         png_output/1]).

-include_lib("stdlib/include/assert.hrl").

%% Default quiet zone of bar_qrcode, in modules.
-define(QUIET_ZONE, 4).

%% {PayloadSize, EccLevel, ExpectedVersion}: byte capacities from
%% ISO/IEC 18004, byte mode.
-define(CAPACITY_BOUNDARIES,
        [{17, l, 1}, {18, l, 2},
         {14, m, 1}, {15, m, 2},
         {11, q, 1}, {12, q, 2},
         {7, h, 1}, {8, h, 2},
         {32, l, 2}, {33, l, 3},
         {26, m, 2}, {27, m, 3},
         {1273, h, 40}]).

-include("qrcode_rs_reference.hrl").
-include("qrcode_mask_reference.hrl").

%% 7x7 finder pattern: dark border ring, light ring, dark 3x3 core.
finder_row(0) -> [1, 1, 1, 1, 1, 1, 1];
finder_row(1) -> [1, 0, 0, 0, 0, 0, 1];
finder_row(2) -> [1, 0, 1, 1, 1, 0, 1];
finder_row(3) -> [1, 0, 1, 1, 1, 0, 1];
finder_row(4) -> [1, 0, 1, 1, 1, 0, 1];
finder_row(5) -> [1, 0, 0, 0, 0, 0, 1];
finder_row(6) -> [1, 1, 1, 1, 1, 1, 1].

all() ->
    [version_selection,
     oversized_data,
     invalid_options,
     quiet_zone_is_blank,
     finder_patterns,
     mask_patterns,
     mask_application,
     rs_reference_vectors,
     png_output].

suite() ->
    [].

init_per_suite(Config) ->
    {ok, _} = application:ensure_all_started(barcode),
    Config.

end_per_suite(_Config) ->
    ok.

init_per_testcase(_Case, Config) ->
    Config.

end_per_testcase(_Case, _Config) ->
    ok.

%%%===================================================================
%%% Test cases
%%%===================================================================

%% A wrong version means wrong recovery coding even if the picture looks fine,
%% so the capacities of the standard are checked through the image size.
version_selection(_Config) ->
    lists:foreach(
      fun({Bytes, Level, Version}) ->
              Payload = binary:copy(<<"a">>, Bytes),
              {W, H, _Bitmap} = bar_qrcode:encode(Payload, #{ecc_level => Level}),
              Expected = 21 + 4 * (Version - 1) + 2 * 4,
              ?assertEqual({Expected, Expected}, {W, H},
                           [{comment, io_lib:format("~p bytes at level ~p should use "
                                                     "version ~p", [Bytes, Level, Version])}])
      end, ?CAPACITY_BOUNDARIES).

%% Data that does not fit any version must fail, not emit a truncated symbol.
oversized_data(_Config) ->
    Payload = binary:copy(<<"a">>, 1274),
    ?assertException(error, {qrcode, {too_much_data, h}},
                     bar_qrcode:encode(Payload, #{ecc_level => h})).

%% A wrong or an unknown option has to be reported, not replaced by a
%% default: a silent default would produce a symbol the caller did not ask
%% for.
invalid_options(_Config) ->
    lists:foreach(
      fun(Options) ->
              ?assertException(error, {qrcode, {invalid_option, _Key, _Value}},
                               bar_qrcode:encode(<<"1">>, Options))
      end,
      [#{ecc_level => x}, #{ecc_level => <<"m">>}, #{quiet_zone_size => -1},
       #{quiet_zone_size => 2.5}, #{quiet_zone_size => <<"4">>},
       #{ecl_level => h}, #{mode => byte}]).

quiet_zone_is_blank(_Config) ->
    lists:foreach(
      fun(QZ) ->
              {W, _H, Bitmap} = bar_qrcode:encode(<<"Hello, world!">>,
                                                  #{quiet_zone_size => QZ}),
              Edge = lists:seq(0, QZ - 1) ++ lists:seq(W - QZ, W - 1),
              lists:foreach(
                fun(R) ->
                        lists:foreach(
                          fun(C) ->
                                  ?assertEqual(0, module_value(R, C, W, Bitmap),
                                               [{comment, io_lib:format("module ~p,~p of the "
                                                                         "quiet zone is dark",
                                                                        [R, C])}])
                          end, Edge)
                end, Edge)
      end, [1, 4, 8]).

finder_patterns(_Config) ->
    {W, _H, Bitmap} = bar_qrcode:encode(<<"Hello, world!">>, #{}),
    lists:foreach(
      fun({Top, Left}) ->
              lists:foreach(
                fun(DR) ->
                        lists:foreach(
                          fun(DC) ->
                                  ?assertEqual(lists:nth(DC + 1, finder_row(DR)),
                                               module_value(Top + DR, Left + DC, W, Bitmap),
                                               [{comment, io_lib:format("finder at ~p,~p",
                                                                        [Top, Left])}])
                        end, lists:seq(0, 6))
                end, lists:seq(0, 6))
      end, [{4, 4}, {4, W - 11}, {W - 11, 4}]).

%% Golden vectors of the eight mask patterns (see qrcode_mask_reference.hrl):
%% nothing here recomputes the standard, the grids are simply compared with
%% what bar_qrcode produces.
mask_patterns(_Config) ->
    lists:foreach(
      fun({MaskType, Rows}) ->
              Grid = bar_qrcode:generate_mask(?MASK_DIM, MaskType),
              ?assertEqual(?MASK_DIM, length(Grid),
                           [{comment, io_lib:format("mask ~p must be ~p rows",
                                                    [MaskType, ?MASK_DIM])}]),
              ?assertEqual([vector_row(R) || R <- Rows], Grid,
                           [{comment, io_lib:format("grid of mask ~p", [MaskType])}])
      end, ?QRCODE_MASK_VECTORS).

%% generate_masks/2 returns the candidates in the order of their numbers, and
%% candidate N is the original matrix with mask N applied: on an all-light
%% matrix the candidate is exactly the pattern of mask N.
mask_application(_Config) ->
    Light = [[0 || _Col <- lists:seq(0, ?MASK_DIM - 1)]
             || _Row <- lists:seq(0, ?MASK_DIM - 1)],
    Candidates = bar_qrcode:generate_masks(?MASK_DIM, Light),
    ?assertEqual(8, length(Candidates)),
    lists:foreach(
      fun({MaskType, Rows}) ->
              ?assertEqual([vector_row(R) || R <- Rows], lists:nth(MaskType + 1, Candidates),
                           [{comment, io_lib:format("candidate number of mask ~p", [MaskType])}])
      end, ?QRCODE_MASK_VECTORS).

%% One row of a golden vector unpacked into module values, leftmost bit first.
vector_row(Row) ->
    [(Row bsr (20 - Col)) band 1 || Col <- lists:seq(0, ?MASK_DIM - 1)].

%% The recovery-code generator is checked against vectors that come from
%% outside this project: qrencode-produced QR matrices and vectors computed
%% straight from the definition of the QR Reed-Solomon code.
rs_reference_vectors(_Config) ->
    lists:foreach(
      fun({Data, NSym, Expected}) ->
              Got = rs:parity(Data, NSym),
              ?assertEqual(byte_size(Expected), byte_size(Got),
                           [{comment, io_lib:format("~p symbols wanted, got ~p",
                                                    [NSym, byte_size(Got)])}]),
              ?assertEqual(Expected, Got,
                           [{comment, io_lib:format("data ~p bytes, ~p symbols",
                                                    [byte_size(Data), NSym])}])
      end, ?QRCODE_RS_VECTORS).

%% The public entry point still has to produce a valid PNG of the right size.
png_output(_Config) ->
    PNG = barcode:encode_to_png(qrcode, <<"Hello, world!">>),
    <<137, 80, 78, 71, 13, 10, 26, 10, _:32, "IHDR", Width:32, Height:32, _/binary>> = PNG,
    ?assertEqual({29, 29}, {Height, Width}).

%%%===================================================================
%%% Helpers
%%%===================================================================

%% Module value (1 = dark) at row Row, column Col of a W-modules wide bitmap.
module_value(Row, Col, W, Bitmap) ->
    Index = Row * W + Col,
    <<_:Index, V:1, _/bitstring>> = Bitmap,
    V.
