-module(interl_2_of_5_decor_SUITE).

%% The painting of an interleaved 2 of 5 symbol: the size of the picture a
%% scale and a bar height give, the bars themselves, the digits written under
%% them, and the reason a setting that makes no sense is refused.

-include_lib("stdlib/include/assert.hrl").

-export([all/0, suite/0,
         init_per_suite/1, end_per_suite/1,
         init_per_testcase/2, end_per_testcase/2]).

-export([picture_size/1,
         the_bars_are_the_symbol/1,
         the_text_stands_under_the_bars/1,
         invalid_option/1,
         invalid_symbol/1]).

-spec all() -> [atom()].
all() -> [picture_size,
          the_bars_are_the_symbol,
          the_text_stands_under_the_bars,
          invalid_option,
          invalid_symbol].

-spec suite() -> [[]].
suite() -> [].

-spec init_per_suite([tuple()]) -> [tuple()].
init_per_suite(Config) -> Config.

-spec end_per_suite([tuple()]) -> term().
end_per_suite(_Config) -> ok.

-spec init_per_testcase(atom(), [tuple()]) -> [tuple()].
init_per_testcase(_Case, Config) -> Config.

-spec end_per_testcase(atom(), [tuple()]) -> term().
end_per_testcase(_Case, _Config) -> ok.

%%%===================================================================
%%% Test cases
%%%===================================================================

%% Without the text the picture is the row of the symbol, scaled: as wide as
%% its modules say, as tall as the bar height asks.
picture_size(_Config) ->
    #{width := Width, height := _, bitmap := _, info := _} = interl_2_of_5:encode(<<"12345">>),
    Scale = 3,
    {ImageWidth, ImageHeight, Samples} =
        paint(#{scale => Scale, bar_height => 20}),
    ?assertEqual(Width * Scale, ImageWidth),
    ?assertEqual(20 * Scale, ImageHeight),
    ?assertEqual(ImageWidth * ImageHeight * 3, byte_size(Samples)).

%% Every module of the row becomes a block of `Scale' pixels of its color, in
%% the order of the row.
the_bars_are_the_symbol(_Config) ->
    #{width := Width, height := _, bitmap := Bitmap, info := _} = interl_2_of_5:encode(<<"12345">>),
    Scale = 3,
    {ImageWidth, ImageHeight, Samples} =
        paint(#{scale => Scale, bar_height => 20,
                foreground => {10, 20, 30}, background => {200, 210, 220}}),
    Expected = lists:append(
                 [lists:duplicate(Scale, if Bit =:= 1 -> <<10, 20, 30>>;
                                           true -> <<200, 210, 220>>
                                        end)
                  || <<Bit:1>> <= Bitmap]),
    Row = binary:copy(iolist_to_binary(Expected), ImageHeight),
    ?assertEqual(Row, Samples),
    ?assertEqual(Width * Scale, ImageWidth).

%% With the text asked for the picture grows by the digits and the band that
%% keeps them off the bars; the bars themselves stay where they were, and the
%% digits stand under the bars, not under the quiet zone.
the_text_stands_under_the_bars(_Config) ->
    #{width := Width, height := _, bitmap := Bitmap, info := _} = interl_2_of_5:encode(<<"12345">>),
    Scale = 4,
    {ImageWidth, PlainHeight, Plain} =
        paint(#{scale => Scale, bar_height => 20}),
    {_, TextHeight, Samples} =
        paint(#{scale => Scale, bar_height => 20, hri => true}),
    ?assertEqual(Width * Scale, ImageWidth),
    ?assert(TextHeight > PlainHeight),
    ?assertEqual(binary:part(Plain, 0, PlainHeight * ImageWidth * 3),
                 binary:part(Samples, 0, PlainHeight * ImageWidth * 3)),
    %% the band of one module below the body keeps the digits off the bars
    ?assertEqual(binary:copy(<<255, 255, 255>>, ImageWidth),
                 row(Samples, ImageWidth, PlainHeight)),
    Dark = dark_columns(Samples, ImageWidth, PlainHeight + 2 * Scale, TextHeight),
    ?assert(Dark =/= []),
    %% the ink of the digits stays between the first and the last dark module
    Bits = [Bit || <<Bit:1>> <= Bitmap],
    First = hd([I || {I, 1} <- lists:zip(lists:seq(0, Width - 1), Bits)]),
    Last = lists:last([I || {I, 1} <- lists:zip(lists:seq(0, Width - 1), Bits)]),
    ?assertEqual([], [X || X <- Dark, X < First * Scale orelse X > (Last + 1) * Scale]).

%% A setting that makes no sense is refused with a name.
invalid_option(_Config) ->
    ?assertException(error, {invalid_option, scale, 0},
                     paint(#{scale => 0})),
    ?assertException(error, {invalid_option, hri, yes},
                     paint(#{hri => yes})),
    ?assertException(error, {invalid_option, colors, black},
                     paint(#{colors => black})).

%% A symbol is the map the coder answers with; the old tuple shape, or a
%% picture without the map of what the coder settled on, is refused.
invalid_symbol(_Config) ->
    #{width := Width, height := Height, bitmap := Bitmap, info := Info} =
        interl_2_of_5:encode(<<"1234567890">>),
    lists:foreach(fun(Bad) ->
        ?assertError({invalid_symbol, _}, interl_2_of_5_decor:paint(Bad, #{}))
    end, [{Width, Height, Bitmap, Info},
          #{width => Width, height => Height, bitmap => Bitmap},
          #{width => Width, height => 2, bitmap => Bitmap, info => Info}]).

%%%===================================================================
%%% The helpers
%%%===================================================================

-spec paint(map()) -> {pos_integer(), pos_integer(), binary()}.
paint(Options) ->
    interl_2_of_5_decor:paint(interl_2_of_5:encode(<<"12345">>), Options).

-spec row(binary(), pos_integer(), non_neg_integer()) -> binary().
row(Samples, RowSize, Y) ->
    binary:part(Samples, Y * RowSize * 3, RowSize * 3).

%% The x of every dark pixel between two rows of the picture.
-spec dark_columns(binary(), pos_integer(), non_neg_integer(),
                   non_neg_integer()) -> [non_neg_integer()].
dark_columns(Samples, RowSize, From, To) ->
    lists:usort(lists:append(
      [[X || X <- lists:seq(0, RowSize - 1),
             dark(binary:part(Samples, (Y * RowSize + X) * 3, 3))]
       || Y <- lists:seq(From, To - 1)])).

-spec dark(binary()) -> boolean().
dark(<<R, G, B>>) ->
    R < 128 andalso G < 128 andalso B < 128.
