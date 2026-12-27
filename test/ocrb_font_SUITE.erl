-module(ocrb_font_SUITE).

%% The face the decorators draw the human readable text with: the digits the
%% standards ask for, and the printable characters of Latin-1 a code 128 may
%% carry.  The strip in priv/ is the only source of the face, so what the
%% library promises about it is checked against the strip itself.

-include_lib("stdlib/include/assert.hrl").

-export([all/0, suite/0,
         init_per_suite/1, end_per_suite/1,
         init_per_testcase/2, end_per_testcase/2]).

-export([the_digits_come_first/1,
         the_printable_latin_1_has_a_glyph/1,
         the_glyphs_stand_on_one_baseline/1,
         no_glyph_touches_the_edges_of_its_cell/1,
         the_masters_hold_every_glyph/1]).

-spec all() -> [atom()].
all() -> [the_digits_come_first,
          the_printable_latin_1_has_a_glyph,
          the_glyphs_stand_on_one_baseline,
          no_glyph_touches_the_edges_of_its_cell,
          the_masters_hold_every_glyph].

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

%% The ten digits are the first cells of the strip, where the EAN decorators
%% have always found them.
the_digits_come_first(_Config) ->
    ?assertEqual(lists:seq($0, $9), lists:sublist(ocrb_font:glyph_order(), 10)),
    lists:foreach(
      fun(D) ->
              ?assertEqual({ok, D - $0}, ocrb_font:index(D))
      end,
      lists:seq($0, $9)).

%% Every printable character of Latin-1 has a glyph, the two spaces among them
%% as empty cells; only the soft hyphen, which carries no ink of its own, is
%% left out — and a control character has nothing.
the_printable_latin_1_has_a_glyph(_Config) ->
    lists:foreach(
      fun(C) ->
              ?assertNotEqual(error, ocrb_font:index(C))
      end,
      lists:seq(16#20, 16#7E) ++ [C || C <- lists:seq(16#A0, 16#FF), C =/= 16#AD]),
    ?assertEqual(error, ocrb_font:index(16#AD)),
    ?assertEqual(error, ocrb_font:index($\n)),
    ?assertEqual(error, ocrb_font:index(16#7F)),
    ?assertEqual(error, ocrb_font:index(16#9F)).

%% The digits of an EAN stand on the baseline of the cell and fill it as they
%% always did; a letter with a descender reaches below it, and the height of a
%% line of text follows the band its glyphs cover, not the whole cell.
the_glyphs_stand_on_one_baseline(_Config) ->
    {ok, {DigitTop, DigitBottom}} = ocrb_font:ink($0),
    ?assertEqual(64, DigitBottom - DigitTop),
    {ok, {_, CapitalBottom}} = ocrb_font:ink($H),
    ?assertEqual(DigitBottom, CapitalBottom),
    {ok, {_, DescenderBottom}} = ocrb_font:ink($p),
    ?assert(DescenderBottom > DigitBottom),
    {ok, {SpaceTop, SpaceBottom}} = ocrb_font:ink(16#20),
    ?assertEqual(SpaceTop, SpaceBottom),
    %% an accent reaches above the digits, and the cell has room for it
    {ok, {AccentTop, _}} = ocrb_font:ink(16#C0),
    ?assert(AccentTop < DigitTop).

%% Nothing of the face is flush against the top or the bottom of the strip: a
%% glyph taller than the cell would be cut, and the cut would show as ink on
%% the very first or the very last row.
no_glyph_touches_the_edges_of_its_cell(_Config) ->
    lists:foreach(
      fun(C) ->
              {ok, {Top, Bottom}} = ocrb_font:ink(C),
              ?assert(Top =:= Bottom orelse (Top > 0 andalso Bottom < ocrb_font:cell_h()))
      end,
      ocrb_font:glyph_order()).

%% The masters binary carries a cell for every character of the order, so an
%% index never reads past its end.
the_masters_hold_every_glyph(_Config) ->
    Cell = ocrb_font:cell_w() * ocrb_font:cell_h(),
    ?assertEqual(length(ocrb_font:glyph_order()) * Cell,
                 byte_size(ocrb_font:masters())),
    ?assertEqual(Cell, byte_size(binary:part(ocrb_font:masters(),
                                             199 * Cell, Cell))),
    %% a cell is not empty, and its coverage stays inside 0..255
    Cell0 = binary:part(ocrb_font:masters(), 0, Cell),
    ?assert(lists:any(fun(P) -> P > 0 end, binary_to_list(Cell0))).
