-module(std_2_of_5_decor_SUITE).

%% The painting of a standard 2 of 5 symbol: the size of the picture a scale
%% and a bar height give, the bars themselves, and the digits written under
%% them.

-include_lib("stdlib/include/assert.hrl").

-export([all/0, suite/0,
         init_per_suite/1, end_per_suite/1,
         init_per_testcase/2, end_per_testcase/2]).

-export([picture_size/1,
         the_bars_are_the_symbol/1,
         the_text_stands_under_the_bars/1]).

-spec all() -> [atom()].
all() -> [picture_size,
          the_bars_are_the_symbol,
          the_text_stands_under_the_bars].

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
    #{width := Width, height := _, bitmap := _, info := _} = std_2_of_5:encode(<<"1234">>),
    Scale = 3,
    {ImageWidth, ImageHeight, Samples} = paint(#{scale => Scale, bar_height => 20}),
    ?assertEqual(Width * Scale, ImageWidth),
    ?assertEqual(20 * Scale, ImageHeight),
    ?assertEqual(ImageWidth * ImageHeight * 3, byte_size(Samples)).

%% Every module of the row becomes a block of `Scale' pixels of its color, and
%% the body repeats that row as many times as the bar height asks.
the_bars_are_the_symbol(_Config) ->
    #{width := _, height := _, bitmap := Bitmap, info := _} = std_2_of_5:encode(<<"1234">>),
    Scale = 3,
    {_, ImageHeight, Samples} =
        paint(#{scale => Scale, bar_height => 20,
                foreground => {10, 20, 30}, background => {200, 210, 220}}),
    One = iolist_to_binary(
            [lists:duplicate(Scale, if Bit =:= 1 -> <<10, 20, 30>>;
                                      true -> <<200, 210, 220>>
                                   end)
             || <<Bit:1>> <= Bitmap]),
    ?assertEqual(binary:copy(One, ImageHeight), Samples).

%% With the text asked for the picture grows by the digits and the band that
%% keeps them off the bars; the bars stay where they were, and the ink of the
%% digits stays between the first and the last dark module of the row.
the_text_stands_under_the_bars(_Config) ->
    #{width := Width, height := _, bitmap := Bitmap, info := _} = std_2_of_5:encode(<<"1234">>),
    Scale = 4,
    {ImageWidth, PlainHeight, Plain} = paint(#{scale => Scale, bar_height => 20}),
    {_, TextHeight, Samples} = paint(#{scale => Scale, bar_height => 20, hri => true}),
    ?assertEqual(Width * Scale, ImageWidth),
    ?assert(TextHeight > PlainHeight),
    ?assertEqual(Plain, binary:part(Samples, 0, PlainHeight * ImageWidth * 3)),
    ?assertEqual(binary:copy(<<255, 255, 255>>, ImageWidth),
                 binary:part(Samples, PlainHeight * ImageWidth * 3, ImageWidth * 3)),
    Bits = [Bit || <<Bit:1>> <= Bitmap],
    DarkModules = [I || {I, 1} <- lists:zip(lists:seq(0, Width - 1), Bits)],
    Ink = [X || Y <- lists:seq(PlainHeight + 2 * Scale, TextHeight - 1),
                X <- lists:seq(0, ImageWidth - 1),
                binary:at(Samples, (Y * ImageWidth + X) * 3) < 128],
    ?assert(Ink =/= []),
    ?assertEqual([], [X || X <- Ink,
                          X < hd(DarkModules) * Scale orelse
                          X > (lists:last(DarkModules) + 1) * Scale]).

%%%===================================================================
%%% The helpers
%%%===================================================================

-spec paint(map()) -> {pos_integer(), pos_integer(), binary()}.
paint(Options) ->
    std_2_of_5_decor:paint(std_2_of_5:encode(<<"1234">>), Options).
