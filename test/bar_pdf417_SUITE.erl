-module(bar_pdf417_SUITE).

%% The contract of one coder, PDF417: the shape of the symbol it reports for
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
         incorrect_text/1]).

-spec all() -> [atom()].
all() -> [symbol_shape,
          png_of_the_symbol,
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
              {ReportedWidth, ReportedHeight, Bitmap} = bar_pdf417:encode(Text, #{}),
              ?assertEqual({Width, Height}, {ReportedWidth, ReportedHeight}),
              ?assertEqual(Width * Height, bit_size(Bitmap))
      end,
      accepted()).

%% The bitmap of the symbol is the input of the PNG writer, which is told the
%% same shape and writes it into the header of the file.
png_of_the_symbol(_Config) ->
    lists:foreach(
      fun({Text, Width, Height}) ->
              {W, H, Bitmap} = bar_pdf417:encode(Text, #{}),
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
%% the text is beyond the capacity of the symbology.
incorrect_text(_Config) ->
    ?assertException(error, incorrect_text, bar_pdf417:encode(binary:copy(<<"Hello, world!">>, 200), #{})).

%%%===================================================================
%%% The texts of this coder
%%%===================================================================

%% {Text, Width, Height}.
%% "Hello" takes 3 columns: 10 quiet + 17 start + (3 + 2) * 17 + 18 stop +
%% 10 quiet = 140 modules wide.  Its 4 rows of 5 modules stand between two
%% quiet zones of 10 modules each (5.8.3), which makes 4 * 5 + 2 * 10 = 40.
accepted() ->
    [{<<"Hello">>, 140, 40}].
