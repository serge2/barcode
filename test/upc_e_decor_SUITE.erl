-module(upc_e_decor_SUITE).

%% The layout of the UPC-E human readable text: the digit of the number
%% system — the zero the symbology carries in implicit form — sits outside the
%% symbol to the left, the check digit outside to the right, and the six
%% digits of the symbol stand under the bars, three to each hand of its
%% middle.  A UPC-E symbol has no center guard, so the two halves are cut at
%% the middle module of the bars (GS1 5.2.5.3, GOST ISO/IEC 15420-2009
%% 4.2.3.4.1).

-include_lib("stdlib/include/assert.hrl").

-export([all/0, suite/0,
         init_per_suite/1, end_per_suite/1,
         init_per_testcase/2, end_per_testcase/2]).

-export([the_first_and_last_digits_sit_outside_the_guards/1,
         the_outside_digits_stand_five_modules_from_the_guards/1,
         the_digits_fill_the_two_halves/1,
         the_symbol_has_no_center_guard/1,
         the_digits_keep_clear_of_the_columns_that_reach_down/1]).

-spec all() -> [atom()].
all() -> [the_first_and_last_digits_sit_outside_the_guards,
          the_outside_digits_stand_five_modules_from_the_guards,
          the_digits_fill_the_two_halves,
          the_symbol_has_no_center_guard,
          the_digits_keep_clear_of_the_columns_that_reach_down].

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
%%% The layout
%%% ===================================================================

%% The digit of the number system sits in the quiet zone before the start
%% guard (modules 0..8, pixels 0..35 at scale 4) and the check digit in the
%% quiet zone after the stop guard (modules 60..68, pixels 240..275).
the_first_and_last_digits_sit_outside_the_guards(_Config) ->
    TextX = text_pixels(),
    ?assert(lists:any(fun(X) -> X < 36 end, TextX)),
    ?assert(lists:any(fun(X) -> X >= 240 end, TextX)).

%% The standard places the right-hand side of the first digit five module
%% widths to the left of the leftmost guard bar and the left-hand side of the
%% last digit five module widths to the right of the rightmost one (GS1
%% 5.2.5).  At scale 4 the start guard opens at module 9 and the special
%% guard closes at module 59, so the cell of the first digit is pixels 0..15
%% and that of the check digit begins at pixel 260; the band between a cell
%% and the guard next to it carries no ink.
the_outside_digits_stand_five_modules_from_the_guards(_Config) ->
    TextX = text_pixels(),
    ?assert(lists:any(fun(X) -> X >= 0 andalso X < 16 end, TextX)),
    ?assertEqual([], [X || X <- TextX, X >= 16 andalso X < 36]),
    ?assert(lists:any(fun(X) -> X >= 260 andalso X < 276 end, TextX)),
    ?assertEqual([], [X || X <- TextX, X >= 240 andalso X < 260]).

%% The three digits of the left half fill the space between the start guard
%% and the middle of the bars (pixels 56..120), the three of the right half
%% the space between the middle and the stop guard (pixels 148..215).  The
%% band around the middle module carries no ink: it is where the center guard
%% of the other symbologies of the family would stand.
the_digits_fill_the_two_halves(_Config) ->
    TextX = text_pixels(),
    ?assert(lists:any(fun(X) -> X >= 56 andalso X < 121 end, TextX)),
    ?assert(lists:any(fun(X) -> X >= 140 andalso X < 216 end, TextX)),
    ?assertEqual([], [X || X <- TextX, X >= 121 andalso X < 140]).

%% The second row of the bitmap marks the start guard of three modules and
%% the special guard of six, and nothing between them: the body of a UPC-E
%% symbol is a row of data bars only, and the decorator draws no center
%% guard, although every other symbology of the family has one.
the_symbol_has_no_center_guard(_Config) ->
    #{width := Width, bitmap := Bitmap} = upc_e:encode(<<"012345000058">>),
    <<_:Width/bitstring, Guards:Width/bitstring>> = Bitmap,
    Down = [M || {M, 1} <- lists:zip(lists:seq(0, Width - 1),
                                     [B || <<B:1>> <= Guards])],
    ?assertEqual(lists:seq(9, 11) ++ lists:seq(54, 59), Down).

%% No digit stands on a column that reaches down beside the text.  The two
%% guards are such columns, and the segment of a half ends where they begin.
the_digits_keep_clear_of_the_columns_that_reach_down(_Config) ->
    #{width := Width, bitmap := Bitmap} = upc_e:encode(<<"012345000058">>),
    <<_:Width/bitstring, Guards:Width/bitstring>> = Bitmap,
    Scale = 4,
    Down = [M || {M, 1} <- lists:zip(lists:seq(0, Width - 1),
                                     [B || <<B:1>> <= Guards])],
    TextX = text_pixels(),
    ?assert(TextX =/= []),
    ?assertEqual([], [X || X <- TextX, lists:member(X div Scale, Down)]).

%%% ===================================================================
%%% The helpers
%%% ===================================================================

%% The x of every pixel the text adds to the picture: the picture with the
%% text minus the picture without it, over the whole band of the text.  The
%% digits are antialiased, so a single row can catch a thin stroke only as a
%% light pixel; every row of the band is looked at instead.
-spec text_pixels() -> [non_neg_integer()].
text_pixels() ->
    Symbol = upc_e:encode(<<"012345000058">>),
    Scale = 4,
    {ImageWidth, WithTextHeight, WithText} = upc_e_decor:paint(Symbol, #{scale => Scale}),
    {_, WithoutTextHeight, WithoutText} = upc_e_decor:paint(Symbol, #{scale => Scale, hri => false}),
    Dark = fun(<<R, G, B>>) -> R < 128 andalso G < 128 andalso B < 128 end,
    At = fun(Samples, Y, X) -> Dark(binary:part(Samples, (Y * ImageWidth + X) * 3, 3)) end,
    FirstRow = 60 * Scale + 4,
    LastRow = min(WithTextHeight, WithoutTextHeight) - 1,
    lists:usort(lists:append(
        [[X || X <- lists:seq(0, ImageWidth - 1),
               At(WithText, Y, X), not At(WithoutText, Y, X)]
         || Y <- lists:seq(FirstRow, LastRow)])).
