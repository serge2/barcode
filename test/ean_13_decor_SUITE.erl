-module(ean_13_decor_SUITE).

%% The layout of the EAN-13 human readable text: the first digit sits outside
%% the symbol, to the left of the start guard; the six digits of the left
%% half sit between the start and the center guards; the six digits of the
%% right half — the check digit included — between the center and the stop
%% guards; nothing is written to the right of the stop guard.
%% (https://en.wikipedia.org/wiki/International_Article_Number)

-include_lib("stdlib/include/assert.hrl").

-export([all/0, suite/0,
         init_per_suite/1, end_per_suite/1,
         init_per_testcase/2, end_per_testcase/2]).

-export([the_first_digit_sits_left_of_the_start_guard/1,
         the_digits_fill_the_two_halves/1,
         nothing_is_written_over_the_center_guard/1]).

-spec all() -> [atom()].
all() -> [the_first_digit_sits_left_of_the_start_guard,
          the_digits_fill_the_two_halves,
          nothing_is_written_over_the_center_guard].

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

%% The first digit sits in the quiet zone before the start guard, which
%% begins at module 10: at scale 4 the quiet zone is the pixels 0..39.
the_first_digit_sits_left_of_the_start_guard(_Config) ->
    TextX = text_pixels(),
    ?assert(lists:any(fun(X) -> X < 40 end, TextX)),
    %% The digit is centered in the quiet zone, not at its edge.
    ?assert(lists:any(fun(X) -> X >= 15 end, TextX)).

%% The six digits of the left half fill the space between the start and the
%% center guards (modules 13..54), the six of the right half the space
%% between the center and the stop guards (modules 60..101).
the_digits_fill_the_two_halves(_Config) ->
    TextX = text_pixels(),
    ?assert(lists:any(fun(X) -> X >= 52 andalso X < 220 end, TextX)),
    ?assert(lists:any(fun(X) -> X >= 240 andalso X < 408 end, TextX)),
    %% The last digit sits in the last cell of the right half.  The digits
    %% keep a margin from the guards, so the cell ends two modules (eight
    %% pixels) before the stop guard at pixel 408.
    ?assert(lists:any(fun(X) -> X >= 380 andalso X < 400 end, TextX)).

%% Nothing is written over the center guard (modules 55..59) nor to the
%% right of the stop guard (modules 105..114).
nothing_is_written_over_the_center_guard(_Config) ->
    TextX = text_pixels(),
    ?assertEqual([], [X || X <- TextX, X >= 220 andalso X < 240]),
    ?assertEqual([], [X || X <- TextX, X >= 420]).

%%% ===================================================================
%%% The helpers
%%% ===================================================================

%% The x of every pixel the text adds to the picture: the picture with the
%% text minus the picture without it, over the whole band of the text.  The
%% digits are antialiased, so a single row can catch a thin stroke only as a
%% light pixel; every row of the band is looked at instead.  The text makes
%% the picture with it taller, so only the rows both pictures have are
%% compared.
-spec text_pixels() -> [non_neg_integer()].
text_pixels() ->
    Symbol = ean_13:encode(<<"400638133393">>),
    Scale = 4,
    {ImageWidth, WithTextHeight, WithText} = ean_13_decor:paint(Symbol, #{scale => Scale}),
    {_, WithoutTextHeight, WithoutText} = ean_13_decor:paint(Symbol, #{scale => Scale, hri => false}),
    Dark = fun(<<R, G, B>>) -> R < 128 andalso G < 128 andalso B < 128 end,
    At = fun(Samples, Y, X) -> Dark(binary:part(Samples, (Y * ImageWidth + X) * 3, 3)) end,
    FirstRow = 60 * Scale + 4,
    LastRow = min(WithTextHeight, WithoutTextHeight) - 1,
    lists:usort(lists:append(
        [[X || X <- lists:seq(0, ImageWidth - 1),
               At(WithText, Y, X), not At(WithoutText, Y, X)]
         || Y <- lists:seq(FirstRow, LastRow)])).