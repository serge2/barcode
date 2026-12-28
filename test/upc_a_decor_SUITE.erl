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
         the_outside_digits_stand_five_modules_from_the_guards/1,
         the_digits_fill_the_two_halves/1,
         the_bars_of_the_first_and_last_digits_reach_down/1,
         the_digits_keep_clear_of_the_columns_that_reach_down/1]).

-spec all() -> [atom()].
all() -> [the_first_and_last_digits_sit_outside_the_guards,
          the_outside_digits_stand_five_modules_from_the_guards,
          the_digits_fill_the_two_halves,
          the_bars_of_the_first_and_last_digits_reach_down,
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

%% The first digit sits in the quiet zone before the start guard (modules
%% 0..8, pixels 0..35 at scale 4) and the check digit in the quiet zone
%% after the stop guard (modules 104..112, pixels 416..451).
the_first_and_last_digits_sit_outside_the_guards(_Config) ->
    TextX = text_pixels(),
    ?assert(lists:any(fun(X) -> X < 36 end, TextX)),
    ?assert(lists:any(fun(X) -> X >= 416 end, TextX)).

%% The standard places the right-hand side of the first digit five module
%% widths to the left of the leftmost guard bar, and the left-hand side of the
%% last digit five module widths to the right of the rightmost one (GS1
%% 5.2.5).  At scale 4 the start guard opens at module 9 and the stop guard
%% closes at module 103, so the first digit ends at pixel 16 and the check
%% digit begins at pixel 436; the band between them and the guards carries no
%% ink.  One size serves every digit of the symbol, so the room the offsets
%% leave — four modules — is the width of all of them, which is the most the
%% standard asks the outside digits not to exceed.
the_outside_digits_stand_five_modules_from_the_guards(_Config) ->
    TextX = text_pixels(),
    %% The cell of the first digit is pixels 0..15, that of the check digit
    %% 436..451; the ink of a digit sits inside its cell, not at its edge.
    ?assert(lists:any(fun(X) -> X >= 0 andalso X < 16 end, TextX)),
    ?assertEqual([], [X || X <- TextX, X >= 16 andalso X < 36]),
    ?assert(lists:any(fun(X) -> X >= 436 andalso X < 452 end, TextX)),
    ?assertEqual([], [X || X <- TextX, X >= 416 andalso X < 436]).

%% The five digits of the left half fill the space between the start and the
%% center guards (modules 12..53), the five of the right half the space
%% between the center and the stop guards (modules 59..100).
the_digits_fill_the_two_halves(_Config) ->
    TextX = text_pixels(),
    ?assert(lists:any(fun(X) -> X >= 52 andalso X < 220 end, TextX)),
    ?assert(lists:any(fun(X) -> X >= 240 andalso X < 408 end, TextX)),
    ?assertEqual([], [X || X <- TextX, X >= 220 andalso X < 240]).

%% The bars of the first and of the last digit reach below the body the way
%% the guards do (GS1 General Specifications 5.2.3.2), while the data bars of
%% the two halves stop at the body.  The decorator reads the second row of the
%% bitmap without assuming it holds only the three guards: the guards are the
%% run the symbol opens with, the run it closes with and the run over the
%% middle module, so the extra columns marked by the coder are painted down
%% too.
the_bars_of_the_first_and_last_digits_reach_down(_Config) ->
    Symbol = upc_a:encode(<<"12345678901">>),
    #{width := Width, height := 2, bitmap := Bitmap, info := _} = Symbol,
    <<Body:Width/bitstring, Guards:Width/bitstring>> = Bitmap,
    Scale = 4,
    {ImageWidth, _ImageHeight, Samples} =
        upc_a_decor:paint(Symbol, #{scale => Scale, hri => false}),
    Bit = fun(Row, Module) ->
        case Row of
            <<_:Module/bitstring, 1:1, _/bitstring>> -> true;
            _ -> false
        end
    end,
    Dark = fun(Y, X) ->
        case binary:part(Samples, (Y * ImageWidth + X) * 3, 3) of
            <<R, _, _>> -> R < 128;
            _ -> false
        end
    end,
    %% The three guards of the symbology: start 9..11, center 54..58, stop
    %% 101..103.  Everything the second row marks besides them is a bar of
    %% the first or of the last digit.
    GuardsModules = lists:seq(9, 11) ++ lists:seq(54, 58) ++ lists:seq(101, 103),
    Extended = [M || M <- lists:seq(0, Width - 1),
                     Bit(Guards, M), not lists:member(M, GuardsModules)],
    ?assert(Extended =/= []),
    GuardRow = 60 * Scale + 1,
    [?assert(Dark(GuardRow, M * Scale)) || M <- Extended],
    %% A bar of the body that is not a guard stops at the body.
    DataOnly = [M || M <- lists:seq(0, Width - 1), Bit(Body, M), not Bit(Guards, M)],
    ?assert(DataOnly =/= []),
    [?assert(not Dark(GuardRow, M * Scale)) || M <- DataOnly].

%% No digit stands on a column that reaches down beside the text: neither one
%% of the three guards nor one of the bars of the first and the last digit,
%% which a UPC-A symbol marks in the second row as well.  The segment of a
%% half ends where those columns begin, so the ink of the digits never falls
%% on them.
the_digits_keep_clear_of_the_columns_that_reach_down(_Config) ->
    #{width := Width, height := 2, bitmap := Bitmap, info := _} = upc_a:encode(<<"12345678901">>),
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