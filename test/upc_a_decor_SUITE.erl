-module(upc_a_decor_SUITE).

%% The layout of the UPC-A human readable text: the first digit sits outside
%% the symbol, to the left of the start guard, and the check digit, the
%% twelfth, outside on the right, to the right of the stop guard; the five
%% digits of the left half sit between the start and the center guards, the
%% five of the right half between the center and the stop guards.
%% (https://en.wikipedia.org/wiki/Universal_Product_Code)

-include_lib("stdlib/include/assert.hrl").

-export([all/0, suite/0,
         init_per_suite/1, end_per_suite/1,
         init_per_testcase/2, end_per_testcase/2]).

-export([the_first_and_last_digits_sit_outside_the_guards/1,
         the_digits_fill_the_two_halves/1]).

-spec all() -> [atom()].
all() -> [the_first_and_last_digits_sit_outside_the_guards,
          the_digits_fill_the_two_halves].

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

%% The first digit sits in the quiet zone before the start guard (modules
%% 0..9, pixels 0..39 at scale 4) and the check digit in the quiet zone
%% after the stop guard (modules 105..114, pixels 420..459).
the_first_and_last_digits_sit_outside_the_guards(_Config) ->
    TextX = text_pixels(),
    ?assert(lists:any(fun(X) -> X < 40 end, TextX)),
    %% The check digit sits centered in the quiet zone after the stop guard
    %% (modules 105..114, pixels 420..459): its cell is the middle of it.
    ?assert(lists:any(fun(X) -> X >= 435 andalso X < 445 end, TextX)).

%% The five digits of the left half fill the space between the start and the
%% center guards (modules 13..54), the five of the right half the space
%% between the center and the stop guards (modules 60..101).
the_digits_fill_the_two_halves(_Config) ->
    TextX = text_pixels(),
    ?assert(lists:any(fun(X) -> X >= 52 andalso X < 220 end, TextX)),
    ?assert(lists:any(fun(X) -> X >= 240 andalso X < 408 end, TextX)),
    ?assertEqual([], [X || X <- TextX, X >= 220 andalso X < 240]).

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
    Symbol = upc_a:encode(<<"12345678901">>),
    Scale = 4,
    {ImageWidth, WithTextHeight, WithText} = upc_a_decor:paint(Symbol, #{scale => Scale}),
    {_, WithoutTextHeight, WithoutText} = upc_a_decor:paint(Symbol, #{scale => Scale, hri => false}),
    Dark = fun(<<R, G, B>>) -> R < 128 andalso G < 128 andalso B < 128 end,
    At = fun(Samples, Y, X) -> Dark(binary:part(Samples, (Y * ImageWidth + X) * 3, 3)) end,
    FirstRow = 60 * Scale + 4,
    LastRow = min(WithTextHeight, WithoutTextHeight) - 1,
    lists:usort(lists:append(
        [[X || X <- lists:seq(0, ImageWidth - 1),
               At(WithText, Y, X), not At(WithoutText, Y, X)]
         || Y <- lists:seq(FirstRow, LastRow)])).