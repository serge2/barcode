-module(ean_decor_SUITE).

%% The contract of the painting engine: the picture it answers with is the
%% symbol it was painted from, scaled and colored, with the guards reaching
%% below the body and the digits written under the body, inside the band the
%% guards reach into.  The pixels are checked through the grid they stand
%% for, not through a reference image.

-include_lib("stdlib/include/assert.hrl").

-export([all/0, suite/0,
         init_per_suite/1, end_per_suite/1,
         init_per_testcase/2, end_per_testcase/2]).

-export([picture_size/1,
         the_guards_reach_below_the_body/1,
         nothing_is_painted_in_the_guards_zone/1,
         the_text_starts_below_the_body/1,
         the_colors_are_the_ones_named/1,
         invalid_option/1,
         invalid_symbol/1,
         invalid_split/1]).

-spec all() -> [atom()].
all() -> [picture_size,
          the_guards_reach_below_the_body,
          nothing_is_painted_in_the_guards_zone,
          the_text_starts_below_the_body,
          the_colors_are_the_ones_named,
          invalid_option,
          invalid_symbol,
          invalid_split].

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

%%% ===================================================================
%%% The contract
%%% ===================================================================

%% The picture is the symbol scaled: the width is the modules times the
%% scale, the height is the body plus the guards, and the text, when it is
%% taller than the guards reach, makes the picture grow to fit it.
picture_size(_Config) ->
    #{width := Width, height := 2, bitmap := _, info := _} = symbol(),
    Scale = 4,
    {ImageWidth, ImageHeight, Samples} = paint(#{scale => Scale}),
    ?assertEqual(Width * Scale, ImageWidth),
    %% The body plus the guards at least; the text may reach further down.
    ?assert(ImageHeight >= (60 + 5) * Scale),
    ?assertEqual(ImageWidth * ImageHeight * 3, byte_size(Samples)),
    %% Without the text the picture is exactly the body plus the guards.
    {_, PlainHeight, _} = paint(#{scale => Scale, hri => false}),
    ?assertEqual((60 + 5) * Scale, PlainHeight).

%% The guards reach below the body: in the guard zone the foreground is
%% exactly where the second row of the bitmap marks a guard *and* the body
%% carries a bar, so the extension keeps the bars and spaces of the guards.
the_guards_reach_below_the_body(_Config) ->
    Scale = 3,
    #{width := Width, height := 2, bitmap := Bitmap, info := _} = symbol(),
    <<Body:Width/bitstring, Guards:Width/bitstring>> = Bitmap,
    Dark = fun(Row, X) ->
        case Row of
            <<_:X/bitstring, 1:1, _/bitstring>> -> true;
            _ -> false
        end
    end,
    GuardBars = length([1 || X <- lists:seq(0, Width - 1),
                            Dark(Body, X), Dark(Guards, X)]),
    {ImageWidth, _ImageHeight, Samples} = paint(#{scale => Scale}),
    GuardRow = 60 * Scale + 1,
    ?assertEqual(GuardBars * Scale, dark_pixels(Samples, ImageWidth, GuardRow)).

%% The guards zone carries the guards and nothing else: every column that is
%% not a guard stays light below the body, data bars included.
nothing_is_painted_in_the_guards_zone(_Config) ->
    Scale = 3,
    #{width := Width, height := 2, bitmap := Bitmap, info := _} = symbol(),
    <<Body:Width/bitstring, Guards:Width/bitstring>> = Bitmap,
    {ImageWidth, _ImageHeight, Samples} = paint(#{scale => Scale}),
    GuardRow = 60 * Scale + 1,
    Dark = fun(Row, X) ->
        case Row of
            <<_:X/bitstring, 1:1, _/bitstring>> -> true;
            _ -> false
        end
    end,
    DataOnly = [X || X <- lists:seq(0, Width - 1),
                     Dark(Body, X), not Dark(Guards, X)],
    ?assert(DataOnly =/= []),
    [?assertEqual({255, 255, 255},
                  pixel(Samples, ImageWidth, X * Scale, GuardRow))
     || X <- DataOnly],
    %% The quiet zone before the start guard is light in the guards zone.
    ?assertEqual({255, 255, 255}, pixel(Samples, ImageWidth, 0, GuardRow)),
    ?assertEqual({255, 255, 255}, pixel(Samples, ImageWidth, 9 * Scale, GuardRow)).

%% The text starts below the body, not below the guards: the rows from the
%% body down to the gap carry no text, the row one module below the body
%% does.  The gap is the engine's own, one module wide (GS1 5.2.5), and it
%% grows with the scale.
the_text_starts_below_the_body(_Config) ->
    Scale = 3,
    {ImageWidth, _ImageHeight, Samples} = paint(#{scale => Scale}),
    {_, _, Plain} = paint(#{scale => Scale, hri => false}),
    BarHeight = 60 * Scale,
    %% The first guard rows and the gap rows carry no text.
    [?assertEqual(row(Plain, ImageWidth, Y), row(Samples, ImageWidth, Y))
     || Y <- lists:seq(BarHeight, BarHeight + Scale - 1)],
    %% The text starts at the row the gap ends.
    ?assert(different(Samples, Plain, ImageWidth, BarHeight + Scale)).

%% The colors are the ones the caller named, in the bars and in the text.
the_colors_are_the_ones_named(_Config) ->
    Scale = 3,
    Foreground = {16, 76, 128},
    Background = {247, 243, 235},
    {ImageWidth, _ImageHeight, Samples} =
        paint(#{scale => Scale, foreground => Foreground, background => Background}),
    %% The start guard begins at module 11 (after the quiet zone of eleven
    %% modules): its first module is a bar, the next a space.
    ?assertEqual(Foreground, pixel(Samples, ImageWidth, 11 * Scale, 0)),
    ?assertEqual(Background, pixel(Samples, ImageWidth, 12 * Scale, 0)).

%% A setting the decorator does not know, or a value it does not take, is
%% said out loud instead of being passed over.  The gap between the bars and
%% the text is no longer a setting at all: the engine keeps it at one module.
invalid_option(_Config) ->
    lists:foreach(fun(Options) ->
        ?assertError({invalid_option, _, _}, paint(Options))
    end, [#{scale => 0}, #{scale => 65}, #{shape => circle}, #{gap => 4},
          #{background => {300, 0, 0}}, #{foreground => {16, 76}}]).

%% A symbol is the map the coder answers with; anything else — the old tuple
%% shape, or a picture without the map of what the coder settled on — is said
%% out loud rather than guessed at.
invalid_symbol(_Config) ->
    #{width := Width, height := Height, bitmap := Bitmap, info := Info} = symbol(),
    lists:foreach(fun(Bad) ->
        ?assertError({invalid_symbol, _}, ean_13_decor:paint(Bad, #{}))
    end, [{Width, Height, Bitmap, Info},
          #{width => Width, height => Height, bitmap => Bitmap},
          #{width => Width, height => 3, bitmap => Bitmap, info => Info}]).

%% A split that does not account for every digit of the text is refused.
invalid_split(_Config) ->
    ?assertError({invalid_split, _, _},
                 ean_decor:paint(symbol(), #{},
                                 #{left_out => 2, left => 6, right => 6, right_out => 0})),
    ?assertError({invalid_split, _, _},
                 ean_decor:paint(symbol(), #{},
                                 #{left_out => 1, left => 5, right => 6, right_out => 0})).

%%% ===================================================================
%%% The helpers
%%% ===================================================================

-spec symbol() -> ean_decor:symbol().
symbol() ->
    ean_13:encode(<<"400638133393">>).

-spec paint(map()) -> {pos_integer(), pos_integer(), binary()}.
paint(Options) ->
    ean_13_decor:paint(symbol(), Options).

-spec pixel(binary(), pos_integer(), non_neg_integer(), non_neg_integer()) ->
        {0..255, 0..255, 0..255}.
pixel(Samples, RowSize, X, Y) ->
    Skip = (Y * RowSize + X) * 3,
    <<_:Skip/binary, R, G, B, _/binary>> = Samples,
    {R, G, B}.

-spec dark_pixels(binary(), pos_integer(), non_neg_integer()) -> non_neg_integer().
dark_pixels(Samples, RowSize, Y) ->
    Row = binary:part(Samples, Y * RowSize * 3, RowSize * 3),
    length([1 || <<R, G, B>> <= Row, R < 128]).

%% One row of the picture as a binary of pixels.
-spec row(binary(), pos_integer(), non_neg_integer()) -> binary().
row(Samples, RowSize, Y) ->
    binary:part(Samples, Y * RowSize * 3, RowSize * 3).

%% Whether two pictures differ in one row.
-spec different(binary(), binary(), pos_integer(), non_neg_integer()) -> boolean().
different(Samples, Plain, RowSize, Y) ->
    row(Samples, RowSize, Y) =/= row(Plain, RowSize, Y).