-module(ean_5_decor_SUITE).

%% The layout of the human readable text of a five-digit add-on symbol: the
%% digits are written above the bars, one over each symbol character, and the
%% bars themselves are the bars of the symbol, unchanged.

-include_lib("stdlib/include/assert.hrl").

-export([all/0, suite/0,
         init_per_suite/1, end_per_suite/1,
         init_per_testcase/2, end_per_testcase/2]).

-export([picture_size/1,
         the_text_sits_above_the_bars/1,
         each_digit_stands_over_its_character/1]).

-spec all() -> [atom()].
all() -> [picture_size,
          the_text_sits_above_the_bars,
          each_digit_stands_over_its_character].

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

%% Without the text the picture is the symbol, scaled: 59 modules wide, the
%% body tall.  With it, the picture grows by the digits and the band that
%% keeps them off the bars.
picture_size(_Config) ->
    Scale = 4,
    {_, PlainHeight, _} = paint(#{scale => Scale, hri => false}),
    ?assertEqual(60 * Scale, PlainHeight),
    {ImageWidth, ImageHeight, Samples} = paint(#{scale => Scale}),
    ?assertEqual(59 * Scale, ImageWidth),
    ?assert(ImageHeight > PlainHeight),
    ?assertEqual(ImageWidth * ImageHeight * 3, byte_size(Samples)).

%% The bars are the last rows of the picture and are exactly the picture
%% without the text; the rows above them carry the digits.
the_text_sits_above_the_bars(_Config) ->
    Scale = 4,
    {ImageWidth, ImageHeight, Samples} = paint(#{scale => Scale}),
    {_, PlainHeight, Plain} = paint(#{scale => Scale, hri => false}),
    FirstBarRow = ImageHeight - PlainHeight,
    ?assertEqual(binary:part(Plain, 0, PlainHeight * ImageWidth * 3),
                 binary:part(Samples, FirstBarRow * ImageWidth * 3,
                             PlainHeight * ImageWidth * 3)),
    %% the row one module above the bars is the band that keeps the digits
    %% off them: light, while the row above it already carries ink
    ?assertEqual(binary:copy(<<255, 255, 255>>, ImageWidth),
                 row(Samples, ImageWidth, FirstBarRow - Scale)),
    ?assert(different(Samples, Plain, ImageWidth, FirstBarRow - Scale - Scale)).

%% The five digits stand over the five symbol characters: the first begins at
%% module 11, each next nine modules further on, each seven modules wide.  The
%% ink of a digit stays inside the seven of its character, and the delineators
%% between the characters stay light.
each_digit_stands_over_its_character(_Config) ->
    TextX = text_pixels(),
    ?assert(TextX =/= []),
    Segments = [{11, 17}, {20, 26}, {29, 35}, {38, 44}, {47, 53}],
    ?assertEqual([], [X || X <- TextX,
                           not lists:any(fun({A, B}) ->
                                                 X div 4 >= A andalso X div 4 =< B
                                         end, Segments)]),
    Delineator = lists:seq(18, 19) ++ lists:seq(27, 28) ++
                 lists:seq(36, 37) ++ lists:seq(45, 46),
    ?assertEqual([], [X || X <- TextX, lists:member(X div 4, Delineator)]),
    [?assert(lists:any(fun(X) -> X div 4 >= A andalso X div 4 =< B end, TextX))
     || {A, B} <- Segments].

%%% ===================================================================
%%% The helpers
%%% ===================================================================

-spec paint(map()) -> {pos_integer(), pos_integer(), binary()}.
paint(Options) ->
    ean_5_decor:paint(ean_5:encode(<<"86104">>), Options).

%% The x of every pixel the text adds to the picture.
-spec text_pixels() -> [non_neg_integer()].
text_pixels() ->
    Scale = 4,
    {ImageWidth, WithTextHeight, WithText} = paint(#{scale => Scale}),
    {_, PlainHeight, Plain} = paint(#{scale => Scale, hri => false}),
    Dark = fun(<<R, G, B>>) -> R < 128 andalso G < 128 andalso B < 128 end,
    At = fun(Samples, Y, X) -> Dark(binary:part(Samples, (Y * ImageWidth + X) * 3, 3)) end,
    lists:usort(lists:append(
        [[X || X <- lists:seq(0, ImageWidth - 1),
               At(WithText, Y, X), not At(Plain, Y, X)]
         || Y <- lists:seq(0, WithTextHeight - PlainHeight - 1)])).

-spec row(binary(), pos_integer(), non_neg_integer()) -> binary().
row(Samples, RowSize, Y) ->
    binary:part(Samples, Y * RowSize * 3, RowSize * 3).

-spec different(binary(), binary(), pos_integer(), non_neg_integer()) -> boolean().
different(Samples, Plain, RowSize, Y) ->
    row(Samples, RowSize, Y) =/= row(Plain, RowSize, Y).
