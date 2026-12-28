-module(upc_a_SUITE).

%% The contract of one coder, UPC-A: the shape of the symbol it reports for
%% a text it takes, the picture its bitmap can be turned into, and the reason
%% it answers with for a text it does not take.  How the bars of the symbol
%% are laid out is the business of the tables of the symbology and is not
%% repeated here.

-include_lib("stdlib/include/assert.hrl").

-export([all/0, suite/0,
         init_per_suite/1, end_per_suite/1,
         init_per_testcase/2, end_per_testcase/2]).

-export([symbol_shape/1,
         png_of_the_symbol/1,
         the_guard_row_of_the_first_and_last_digits/1,
         incorrect_text/1]).

-spec all() -> [atom()].
all() -> [symbol_shape,
          png_of_the_symbol,
          the_guard_row_of_the_first_and_last_digits,
          incorrect_text].

-spec suite() -> [[]].
suite() -> [].

-spec init_per_suite([tuple()]) -> [tuple()].
init_per_suite(Config) ->
    Config.

-spec end_per_suite([tuple()]) -> term().
end_per_suite(_Config) ->
    ok.

-spec init_per_testcase(atom(), [tuple()]) -> [tuple()].
init_per_testcase(_Case, Config) ->
    Config.

-spec end_per_testcase(atom(), [tuple()]) -> [tuple()].
end_per_testcase(_Case, _Config) ->
    ok.

%%%===================================================================
%%% Test cases
%%%===================================================================

%% The shape the coder reports is the shape of the symbol it made, and the
%% bitmap is exactly as wide and as tall as that shape says.  The numbers
%% below are the ones the symbology gives, not the ones read back from the
%% coder, so a change of a module table shows up here as a failure.
symbol_shape(_Config) ->
    lists:foreach(
      fun({Text, Width, Height}) ->
              #{width := ReportedWidth, height := ReportedHeight, bitmap := Bitmap, info := _} = upc_a:encode(Text),
              ?assertEqual({Width, Height}, {ReportedWidth, ReportedHeight}),
              ?assertEqual(Width * Height, bit_size(Bitmap))
      end,
      accepted()).

%% The bitmap of the symbol is the input of the PNG writer, which is told the
%% same shape and writes it into the header of the file.
png_of_the_symbol(_Config) ->
    lists:foreach(
      fun({Text, Width, Height}) ->
              #{width := W, height := H, bitmap := Bitmap, info := _} = upc_a:encode(Text),
              Png = png:bitmap_to_png(W, H, Bitmap, grayscale, 1),
              ?assertEqual(<<137, 80, 78, 71, 13, 10, 26, 10>>,
                           binary:part(Png, 0, 8)),
              ?assertEqual(<<"IHDR">>, binary:part(Png, 12, 4)),
              ?assertMatch(<<Width:32, Height:32, 1:8, 0:8>>,
                           binary:part(Png, 16, 10))
      end,
      accepted()).

%% A text the symbology does not take is refused: the coder does not quietly
%% encode something that looks like the code but says something else.  Here
%% eleven digits are expected, ten were given.
incorrect_text(_Config) ->
    ?assertException(error, incorrect_text, upc_a:encode(<<"0001234567">>)).

%%%===================================================================
%%% The guard row
%%%===================================================================

%% The second row of the bitmap marks the columns the decorator draws longer
%% than the data bars.  UPC-A is the one symbology of the family where the
%% bars of the first and the last digit reach down too, beside the digits of
%% the human readable text that stand under them (GS1 General Specifications
%% 5.2.3.2).  The numbers below are the modules of the symbol, the quiet zone
%% of nine modules on each hand included: the start guard, the dark modules of
%% the first digit, the
%% center guard, the dark modules of the check digit, the stop guard.
%% A data bar of either half, a module of the quiet zone and a space inside a
%% guard are not marked.
the_guard_row_of_the_first_and_last_digits(_Config) ->
    ?assertEqual([9,10,11, 15,16,18, 54,55,56,57,58, 94,95,97,98, 101,102,103],
                 guard_modules(<<"03600029145">>)),
    %% The check digit of all zeros is zero too, whose right-hand code word
    %% 1110010 puts its bars elsewhere: the row follows the digits, it is not
    %% a constant of the symbology.
    ?assertEqual([9,10,11, 15,16,18, 54,55,56,57,58, 94,95,96,99, 101,102,103],
                 guard_modules(<<"00000000000">>)),
    Marked = guard_modules(<<"03600029145">>),
    %% Module 30 is a bar of the body of the left half, module 13 a space
    %% inside the first digit, module 0 a module of the quiet zone.
    [?assertEqual(false, lists:member(M, Marked)) || M <- [30, 13, 0]].

%% The modules the second row of a coded symbol marks.
-spec guard_modules(binary()) -> [non_neg_integer()].
guard_modules(Text) ->
    #{width := Width, height := 2, bitmap := Bitmap, info := _} = upc_a:encode(Text),
    <<_:Width/bitstring, Guards:Width/bitstring>> = Bitmap,
    [I || {I, 1} <- lists:zip(lists:seq(0, Width - 1),
                              [B || <<B:1>> <= Guards])].

%%%===================================================================
%%% The texts of this coder
%%%===================================================================

%% {Text, Width, Height}.
accepted() ->
    [{<<"00012345678">>, 113, 2}].
