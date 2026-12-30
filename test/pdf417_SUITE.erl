-module(pdf417_SUITE).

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
         incorrect_text/1,
         incorrect_segment/1,
         compaction_modes/1,
         byte_eci/1,
         structured_set/1,
         macro_block/1,
         macro_optional_fields/1,
         structured_size_required/1,
         structured_piece_order/1,
         ecc_level_of_the_symbol/1,
         matrix_and_level_errors/1,
         row_height_and_quiet_zone/1,
         row_indicators/1,
         compact_rows/1,
         defaults_of_encode_1/1,
         invalid_option/1]).

-spec all() -> [atom()].
all() -> [symbol_shape,
          png_of_the_symbol,
          incorrect_text,
          incorrect_segment,
          compaction_modes,
          byte_eci,
          structured_set,
          macro_block,
          macro_optional_fields,
          structured_size_required,
          structured_piece_order,
          ecc_level_of_the_symbol,
          matrix_and_level_errors,
          row_height_and_quiet_zone,
          row_indicators,
          compact_rows,
          defaults_of_encode_1,
          invalid_option].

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
      fun({Text, Options, Width, Height}) ->
              [Symbol] = pdf417:encode(Text, Options),
              #{width := ReportedWidth, height := ReportedHeight, bitmap := Bitmap, info := _} = Symbol,
              ?assertEqual({Width, Height}, {ReportedWidth, ReportedHeight}),
              ?assertEqual(Width * Height, bit_size(Bitmap))
      end,
      accepted()).

%% The bitmap of the symbol is the input of the PNG writer, which is told the
%% same shape and writes it into the header of the file.
png_of_the_symbol(_Config) ->
    lists:foreach(
      fun({Text, Options, _Width, _Height}) ->
              [Symbol] = pdf417:encode(Text, Options),
              #{width := W, height := H, bitmap := Bitmap, info := _} = Symbol,
              Png = png:bitmap_to_png(W, H, Bitmap, grayscale, 1),
              ?assertEqual(<<137, 80, 78, 71, 13, 10, 26, 10>>,
                           binary:part(Png, 0, 8)),
              ?assertEqual(<<"IHDR">>, binary:part(Png, 12, 4)),
              ?assertMatch(<<W:32, H:32, 1:8, 0:8>>,
                           binary:part(Png, 16, 10))
      end,
      accepted()).

%% A text the symbology does not take is refused: the coder does not quietly
%% encode something that looks like the code but says something else.  Here
%% the text is beyond the capacity of the symbology: no matrix of 4.5 d)
%% holds its data, whatever the level.
incorrect_text(_Config) ->
    ?assertException(error, {too_much_data, _},
                     pdf417:encode(binary:copy(<<"Hello, world!">>, 200), #{})).

%% A segment of data the named mode cannot carry is refused too: the coder
%% does not quietly slip it into another mode instead.
incorrect_segment(_Config) ->
    lists:foreach(
      fun(Segment) ->
              ?assertException(error, {incorrect_segment, _},
                               pdf417:encode([Segment], #{}))
      end,
      [{digit, <<"12a">>}, {digit, <<"1 2">>}, {text, <<"ab\x00c">>}]).

%% The codewords a list of segments becomes.  The values below are read off
%% the tables of the standard, not off the coder.
compaction_modes(_Config) ->
    %% 5.4.2, table 6: "PDF417" is the worked example of the standard.
    ?assertEqual([453, 178, 121, 239],
                 pdf417:segments_to_codewords([<<"PDF417">>])),
    %% `auto' names the choice a bare binary already asks for: the coder picks
    %% the mode itself, so the two requests ask for the same codewords.
    ?assertEqual(pdf417:segments_to_codewords([<<"PDF417">>]),
                 pdf417:segments_to_codewords([{auto, <<"PDF417">>}])),
    ?assertEqual(pdf417:segments_to_codewords([<<"12345">>, <<"AB">>]),
                 pdf417:segments_to_codewords([{auto, <<"12345">>},
                                                   {auto, <<"AB">>}])),
    %% 5.4.4: the digit mode is latched by 902, the digits of a group of at
    %% most 44 carry a leading 1 and become base 900.
    ?assertEqual([902, 211, 358, 354, 304, 269, 753, 190],
                 pdf417:segments_to_codewords([{digit, <<"12345678901234567890">>}])),
    %% A group of two digits is 112, and the text mode has to be latched back
    %% by 900: A and B are 0 and 1 of the alpha submode, 0*30 + 1 = 1.
    ?assertEqual([902, 112, 900, 1],
                 pdf417:segments_to_codewords([{digit, <<"12">>}, {text, <<"AB">>}])),
    %% 5.4.3.1: one byte in the text mode is the shift 913 and the byte
    %% itself; six bytes are the latch 924 and five base 900 codewords.
    ?assertEqual([913, 65],
                 pdf417:segments_to_codewords([{byte, <<"A">>}])),
    ?assertEqual([924, 163, 179, 507, 603, 522],
                 pdf417:segments_to_codewords([{byte, <<"abcdef">>}])),
    %% Bytes that are not a multiple of six go under the latch 901, one
    %% codeword each, and the digit mode is latched again after them.
    ?assertEqual([1, 89, 901, 0, 1, 2, 902, 222, 199],
                 pdf417:segments_to_codewords(
                   [{text, <<"ABC">>}, {byte, <<0, 1, 2>>}, {digit, <<"99999">>}])).

%% The extended channel interpretation of 5.5: a byte piece may name the
%% interpretation its bytes carry, and the sequence of table 8 stands right
%% after the latch of the byte mode, where 5.5.3.2 allows it.  The numbers of
%% the example of 5.5.3.1 and the two borders of the three forms of the table
%% are the ones the standard itself gives.
byte_eci(_Config) ->
    %% 900..810899: 926, the number div 900 - 1 and the number mod 900.
    ?assertEqual([901, 926, 14, 79, 65],
                 pdf417:segments_to_codewords([{byte, 13579, <<"A">>}])),
    ?assertEqual([901, 926, 899, 899, 121],
                 pdf417:segments_to_codewords([{byte, 810899, <<"y">>}])),
    %% 0..899: 927 and the number itself.
    ?assertEqual([901, 927, 3, 97, 98],
                 pdf417:segments_to_codewords([{byte, 3, <<"ab">>}])),
    ?assertEqual([901, 927, 899, 121],
                 pdf417:segments_to_codewords([{byte, 899, <<"y">>}])),
    %% 810900..811799: 925 and the number without its first 810900.
    ?assertEqual([901, 925, 0, 121],
                 pdf417:segments_to_codewords([{byte, 810900, <<"y">>}])),
    ?assertEqual([901, 925, 899, 121],
                 pdf417:segments_to_codewords([{byte, 811799, <<"y">>}])),
    %% The interpretation does not change the byte mode itself: the same six
    %% bytes under the latch 924, only the sequence is inserted after it.
    ?assertEqual([924, 927, 5, 163, 179, 507, 603, 522],
                 pdf417:segments_to_codewords([{byte, 5, <<"abcdef">>}])),
    %% A number outside the range of table 8 is refused, and a single byte
    %% keeps the latch instead of the shift 913, which has no room for the
    %% interpretation.
    ?assertError({incorrect_segment, {byte, -1, <<"A">>}},
                 pdf417:segments_to_codewords([{byte, -1, <<"A">>}])),
    ?assertError({incorrect_segment, {byte, 811800, <<"A">>}},
                 pdf417:segments_to_codewords([{byte, 811800, <<"A">>}])).

%% A message too big for one symbol comes back as a set of them, and every
%% symbol of the set is a symbol of its own: the shape it reports matches the
%% bitmap it carries.
structured_set(_Config) ->
    Text = binary:copy(<<"The quick brown fox jumps over the lazy dog. ">>, 120),
    Symbols = pdf417:encode([{byte, Text}],
                                 #{structured => true, rows => 30, columns => 30}),
    ?assert(length(Symbols) > 1),
    lists:foreach(fun(#{width := Width, height := Height, bitmap := Bitmap, info := _}) ->
                          ?assertEqual(Width * Height, bit_size(Bitmap))
                  end,
                  Symbols),
    %% Every symbol of the set is cut to the matrix that was asked for.  The
    %% matrix is pinned, so the automatic level is the strongest one that
    %% fits: level 8 here, and twelve symbols rather than six at level 5.
    ?assertEqual(lists:duplicate(12, {599, 170}),
                 [{maps:get(width, S), maps:get(height, S)} || S <- Symbols]),
    ?assertEqual(Symbols,
                 pdf417:encode([{byte, Text}],
                                   #{structured => true, rows => 30, columns => 30,
                                     ecc_level => 8})),
    %% A message that fits into one symbol still comes back as a set of one.
    ?assertEqual(1, length(pdf417:encode([<<"Hello">>],
                                             #{structured => true, rows => 6, columns => 4}))),
    %% A message with nothing to carry opens one symbol of the set as well,
    %% just as it does outside a set; the cut has nothing to cut.
    lists:foreach(
      fun(Message) ->
              ?assertEqual(1, length(pdf417:encode(Message,
                                                      #{structured => true,
                                                        rows => 10, columns => 5})))
      end,
      [<<>>, [<<>>], [{text, <<>>}], [{digit, <<>>}]]),
    %% A level the caller named is kept, and the same message at a weaker
    %% level takes fewer symbols.  For this 10×10 matrix the strongest level
    %% that fits is 5, so the automatic and explicit level-5 sets coincide.
    Long = binary:copy(<<"x">>, 1000),
    Count = fun(Extra) ->
                    length(pdf417:encode([Long],
                                             maps:merge(#{structured => true,
                                                          rows => 10, columns => 10},
                                                        Extra)))
            end,
    ?assertEqual(Count(#{ecc_level => 5}), Count(#{})),
    ?assert(Count(#{ecc_level => 0}) < Count(#{ecc_level => 5})),
    ?assert(Count(#{ecc_level => 2}) < Count(#{})).

%% A set is not built without the matrix it is cut to: both numbers are
%% asked for, and a number outside the ranges of 4.5 d) is refused.
%% The pieces of the message keep their order inside the symbol that carries
%% them: the cut splits the message, it does not shuffle it.
structured_piece_order(_Config) ->
    Pieces = [{{text, <<"HELLO">>}, 5}, {{digit, <<"12345">>}, 3},
              {{byte, <<"tail">>}, 4}],
    ?assertEqual([[{text, <<"HELLO">>}, {digit, <<"12345">>}, {byte, <<"tail">>}]],
                 pdf417:pack_pieces(Pieces, 12, 12, {10, 5})),
    %% Several symbols: the first one has the narrower room of a set, and the
    %% pieces of every symbol keep their order.
    ?assertEqual([[{text, <<"HELLO">>}, {digit, <<"12345">>}], [{byte, <<"tail">>}]],
                 pdf417:pack_pieces(Pieces, 8, 8, {10, 5})),
    ?assertEqual([[{text, <<"HELLO">>}], [{digit, <<"12345">>}], [{byte, <<"tail">>}]],
                 pdf417:pack_pieces(Pieces, 5, 5, {10, 5})),
    %% A piece wider than a whole symbol is refused: the grouping would
    %% otherwise take an empty symbol and start over on the same pieces.
    ?assertError({too_small_matrix, {10, 5}},
                 pdf417:pack_pieces([{{text, <<"HELLO">>}, 6}], 5, 5, {10, 5})).


structured_size_required(_Config) ->
    lists:foreach(
      fun(Options) ->
              ?assertError({missing_option, _},
                           pdf417:encode([<<"Hello">>], Options#{structured => true}))
      end,
      [#{}, #{rows => 3}, #{columns => 3}]),
    %% The options are a map; a list where a map was asked for names its own
    %% shape instead of the badmap of maps:fold.
    ?assertError({invalid_options, []}, pdf417:encode([<<"Hello">>], [])),
    lists:foreach(
      fun(Options) ->
              ?assertError({invalid_option, _, _}, pdf417:encode([<<"Hello">>], Options))
      end,
      [#{rows => 2, columns => 3}, #{rows => 91, columns => 3},
       #{rows => 3, columns => 0}, #{rows => 3, columns => 31}]),
    %% A matrix too small for the data of the set is said so.
    ?assertError({too_small_matrix, {3, 3}},
                 pdf417:encode([{byte, binary:copy(<<"x">>, 100)}],
                                   #{structured => true, rows => 3, columns => 3})),
    %% A matrix whose room holds a codeword or two, but not the smallest
    %% piece the message can be cut into — one character — is too small as
    %% well.  It used to be asked to cut a character in two and never
    %% finished doing it, so the answer has to come back as an error.
    ?assertError({too_small_matrix, {4, 4}},
                 pdf417:encode(<<"Compact PDF417 in a set.">>,
                                  #{structured => true, rows => 4, columns => 4})),
    %% Every matrix of the range answers, either with a set or with a reason;
    %% none of them keeps the caller waiting forever.
    lists:foreach(
      fun(#{rows := _, columns := _} = Options) ->
              try pdf417:encode(<<"Compact PDF417 in a set.">>,
                                Options#{structured => true}) of
                  Symbols when is_list(Symbols) -> ok
              catch
                  _Class:_Reason -> ok
              end
      end,
      [#{rows => R, columns => C}
       || R <- [3, 4, 5, 6], C <- [1, 2, 3, 4, 5]]).

%% The level a single symbol is cut at and the matrix that holds it.  With a
%% free matrix annex E.1 chooses the level from the data size; with both
%% sides pinned the strongest level that fits is kept.  A level the caller
%% pinned is always kept, and the matrix grows with it.
ecc_level_of_the_symbol(_Config) ->
    %% "Hello" is 3 codewords of data, the descriptor makes 4 of them.  Level
    %% 0 costs 2 codewords of correction, so 6 codewords in all, and 3 rows
    %% of 2 columns is the smallest matrix of 4.5 d) that holds them.
    ?assertEqual({123, 35}, shape(<<"Hello">>, #{ecc_level => 0})),
    %% Level 2 costs 8 codewords, so 12 in all: 3 rows of 4 columns.
    ?assertEqual({157, 35}, shape(<<"Hello">>, #{ecc_level => 2})),
    %% Level 5 costs 64 codewords, so 68 in all: 4 rows of 17 columns, the
    %% smallest matrix of that area.
    ?assertEqual({378, 40}, shape(<<"Hello">>, #{ecc_level => 5})),
    %% Level 6 costs 128 codewords, so 132 in all: 11 rows of 12 columns.
    ?assertEqual({293, 75}, shape(<<"Hello">>, #{ecc_level => 6})),
    %% Level 7 costs 256 codewords, so 260 in all: 13 rows of 20 columns.
    ?assertEqual({429, 85}, shape(<<"Hello">>, #{ecc_level => 7})),
    %% Level 8, the strongest of 5.7.1, costs 512 codewords, so 516 in all:
    %% 43 rows of 12 columns.
    ?assertEqual({293, 235}, shape(<<"Hello">>, #{ecc_level => 8})),
    %% With both the level and the matrix left free, E.1 chooses level 2 for
    %% these 3 data codewords.
    ?assertEqual({157, 35}, shape(<<"Hello">>, #{})),
    ?assertEqual(pdf417:encode(<<"Hello">>, #{ecc_level => 2}),
                 pdf417:encode(<<"Hello">>, #{})),
    %% A fully pinned matrix is kept as it is, and the automatic level is the
    %% strongest that fits.  A 10×10 matrix holds level 5 for "Hello".
    ?assertEqual({140, 40}, shape(<<"Hello">>, #{rows => 4, columns => 3})),
    ?assertEqual(pdf417:encode(<<"Hello">>,
                                   #{rows => 10, columns => 10, ecc_level => 5}),
                 pdf417:encode(<<"Hello">>, #{rows => 10, columns => 10})),
    %% If only one side is pinned the matrix is not fully known, so E.1 still
    %% chooses level 2 and the other side is selected afterwards.
    ?assertEqual({140, 40}, shape(<<"Hello">>, #{columns => 3})),
    ?assertEqual({140, 40}, shape(<<"Hello">>, #{rows => 4})),
    ?assertEqual(pdf417:encode(<<"Hello">>, #{columns => 3, ecc_level => 2}),
                 pdf417:encode(<<"Hello">>, #{columns => 3})),
    %% The boundaries of annex E.1, table E.1.  Two text characters make one
    %% data codeword, so these requests have exactly the stated data size.
    lists:foreach(fun({DataSize, Level}) ->
                          Data = [{text, binary:copy(<<"A">>, 2 * DataSize)}],
                          ?assertEqual(pdf417:encode(Data, #{ecc_level => Level}),
                                       pdf417:encode(Data, #{}))
                  end,
                  [{40, 2}, {41, 3}, {160, 3},
                   {161, 4}, {320, 4}, {321, 5}]).

%% A matrix that cannot hold the symbol is said out loud, and so is a level
%% the coder cannot build.
matrix_and_level_errors(_Config) ->
    %% The data of 100 bytes does not fit into 9 modules at any level.
    ?assertError({too_small_matrix, {3, 3}},
                 pdf417:encode([{byte, binary:copy(<<"x">>, 100)}],
                                   #{rows => 3, columns => 3})),
    %% The same matrix is big enough for the data of "Hello" but not for the
    %% correction of level 3, which costs 16 codewords.
    ?assertError({too_much_ecc, {3, {3, 3}}},
                 pdf417:encode(<<"Hello">>,
                                   #{rows => 3, columns => 3, ecc_level => 3})),
    %% 4.5 d) 3): a symbol is at most 928 codewords, and 90 rows of 30
    %% columns are 2700 of them.
    ?assertError({too_big_matrix, {90, 30}},
                 pdf417:encode(<<"Hello">>, #{rows => 90, columns => 30})),
    %% 5.7.1: the levels go up to 8, whose correction costs 512 codewords,
    %% and a matrix that small cannot hold them.
    ?assertError({too_much_ecc, {8, {10, 10}}},
                 pdf417:encode(<<"Hello">>,
                                   #{rows => 10, columns => 10, ecc_level => 8})),
    %% A level outside the levels of 5.7.1 is not an option at all.
    lists:foreach(fun(Level) ->
                          ?assertError({invalid_option, ecc_level, Level},
                                       pdf417:encode(<<"Hello">>,
                                                         #{ecc_level => Level}))
                  end,
                  [-1, 9, high]).

%% The height of a row and the quiet zone, 5.8.2 and 5.8.3.  A row is 17
%% modules of the start sign, 17 modules of every codeword of the row — the
%% data ones and the two indicators — and 18 modules of the stop sign, with
%% the quiet zone on both hands; the height is the height of a row times the
%% number of the rows, with the same zone above and below.  5.8.2 asks for a
%% row of at least three modules, 5.8.3 for a zone of at least two.
row_height_and_quiet_zone(_Config) ->
    Shape = fun(RowHeight, Zone) ->
                    [#{width := W, height := H, bitmap := Bitmap}] = pdf417:encode(
                                         <<"Hello">>,
                                         #{rows => 3, columns => 3,
                                           row_height => RowHeight,
                                           quiet_zone => Zone}),
                    ?assertEqual(W * H, bit_size(Bitmap)),
                    {W, H}
            end,
    % The defaults of the coder: a row five modules tall, ten of the zone.
    ?assertEqual({140, 35}, Shape(5, 10)),
    % The smallest row of 5.8.2 and the smallest zone of 5.8.3.
    ?assertEqual({124, 13}, Shape(3, 2)),
    % A taller row makes the symbol taller by the rows it adds, and does not
    % touch its width; a wider zone grows both.
    ?assertEqual({140, 170}, Shape(50, 10)),
    ?assertEqual({180, 75}, Shape(5, 30)),
    % Below the two minimums the option is refused.
    ?assertError({invalid_option, row_height, 2},
                 pdf417:encode(<<"Hello">>, #{row_height => 2})),
    ?assertError({invalid_option, quiet_zone, 1},
                 pdf417:encode(<<"Hello">>, #{quiet_zone => 1})),
    ?assertError({invalid_option, compact, yes},
                 pdf417:encode(<<"Hello">>, #{compact => yes})).

%% The optional fields of the control block, H.1.  Every field opens with 923
%% and the designator of its own, and carries its data in the compaction the
%% table names for it: the text mode for the name of the file and for a
%% sender that is a name, the digit mode for a sender of digits, for the time
%% and for the checksum.  The example of H.4 asks for the sender "CEN BE".
macro_optional_fields(_Config) ->
    Segments = [{text, <<"ABC">>}],
    ?assertEqual([], pdf417:macro_fields(Segments, #{})),
    ?assertEqual([923, 0, 158, 334],
                 pdf417:macro_fields(Segments, #{macro_file_name => <<"FILE">>})),
    ?assertEqual([923, 3, 64, 416, 34],
                 pdf417:macro_fields(Segments, #{macro_sender => <<"CEN BE">>})),
    %% A sender of digits stays in the digit mode of the table, and the time
    %% of H.1 is a number of that mode too.
    ?assertEqual([923, 3, 1, 223],
                 pdf417:macro_fields(Segments, #{macro_sender => <<"123">>})),
    ?assertEqual([923, 2, 124, 745],
                 pdf417:macro_fields(Segments, #{macro_timestamp => 12345})),
    %% The checksum of H.1 is the CRC-16 of the whole message, two codewords
    %% of the digit mode.
    ?assertEqual([923, 6, 156, 782],
                 pdf417:macro_fields(Segments, #{macro_checksum => true})),
    %% The fields follow one another in the order of their designators, and
    %% H.2.4 keeps the terminator of the last symbol at the very end, after
    %% them all.
    ?assertEqual([923, 0, 158, 334, 923, 2, 124, 745, 923, 3, 64, 416, 34,
                  923, 4, 64, 416, 34, 923, 6, 156, 782],
                 pdf417:macro_fields(
                   Segments,
                   #{macro_file_name => <<"FILE">>, macro_timestamp => 12345,
                     macro_sender => <<"CEN BE">>, macro_addressee => <<"CEN BE">>,
                     macro_checksum => true})),
    ?assertEqual([928, 111, 103, 17, 53, 923, 1, 111, 104, 923, 3, 64, 416, 34, 922],
                 pdf417:macro_block(3, true, [17, 53],
                                        [923, 1, 111, 104, 923, 3, 64, 416, 34])),
    %% An option that is not a text, not a number of the right kind, is an
    %% invalid option.
    ?assertError({invalid_option, macro_sender, 3},
                 pdf417:encode(<<"Hello">>, #{macro_sender => 3})),
    ?assertError({invalid_option, macro_timestamp, <<"now">>},
                 pdf417:encode(<<"Hello">>, #{macro_timestamp => <<"now">>})).

%% The row indicators of 5.11.3: the two codewords that stand next to the
%% start and the stop sign of every row carry the number of the row, the
%% number of rows and of columns and the error correction level.  The numbers
%% below are the formulas of 5.11.3.1 and 5.11.3.2 for a symbol of 43 rows of
%% 12 columns at level 8 — the strongest level of table 9.
row_indicators(_Config) ->
    Rows = 43, Columns = 12, Level = 8,
    % (r - 1) div 3 = 14 and (r - 1) rem 3 = 0, so the level of the symbol is
    % the number 8 * 3 = 24 of the formulas.
    ?assertEqual({14, 11}, indicators(0, 1, Columns, Rows, Level)),
    ?assertEqual({24, 14}, indicators(1, 2, Columns, Rows, Level)),
    ?assertEqual({11, 24}, indicators(2, 3, Columns, Rows, Level)),
    % the fourth row starts the second group of three rows, and its indicators
    % are 30 higher than those of the first one.
    ?assertEqual({44, 41}, indicators(0, 4, Columns, Rows, Level)),
    % the largest symbol of 4.5 d) at the strongest level: the field of the
    % level stays below the 30 of the row number, and the whole codeword stays
    % below the 929 of the alphabet.
    ?assertEqual({899, 896}, indicators(2, 90, 30, 90, Level)).

indicators(Cluster, RowNumber, Columns, Rows, Level) ->
    [Left | Rest] = pdf417:add_row_indicators(Cluster, RowNumber, [0],
                                                  Columns, Rows, Level, false),
    {Left, lists:last(Rest)}.

%% Annex G: a compact symbol leaves the right indicator out of every row and
%% cuts the stop sign to the bar of one module that opens it.  The left
%% indicator stays, so the row still names the matrix and the level, and the
%% row of a compact symbol is the row of an ordinary one with 34 modules
%% taken off its right hand — the 17 of the indicator and the 17 left of the
%% stop sign.
compact_rows(_Config) ->
    Text = <<"Hello, compact PDF417!">>,
    Plain = hd(pdf417:encode(Text)),
    Compact = hd(pdf417:encode(Text, #{compact => true})),
    #{info := #{rows := Rows, columns := Columns} = PlainInfo} = Plain,
    #{info := CompactInfo} = Compact,
    ?assertEqual(maps:get(rows, PlainInfo), maps:get(rows, CompactInfo)),
    ?assertEqual(maps:get(columns, PlainInfo), maps:get(columns, CompactInfo)),
    ?assertEqual(maps:get(ecc_level, PlainInfo), maps:get(ecc_level, CompactInfo)),
    ?assertEqual(false, maps:get(compact, PlainInfo)),
    ?assertEqual(true, maps:get(compact, CompactInfo)),
    ?assertEqual(34, maps:get(width, Plain) - maps:get(width, Compact)),
    ?assertEqual(maps:get(height, Plain), maps:get(height, Compact)),
    % a row of a compact symbol ends with the single dark module of the stop
    % sign, and the quiet zone behind it is the one that was asked for.
    #{quiet_zone := Quiet} = CompactInfo,
    #{width := Width, bitmap := Bitmap} = Compact,
    RowHeight = maps:get(row_height, CompactInfo),
    % the middle row of the symbol: the quiet zone above it, then half of a
    % row of modules, then the start sign and the words of the row
    Before = (Quiet + RowHeight div 2) * Width + Quiet + 17 + (Columns + 1) * 17,
    <<_:Before, Stop:1/bitstring, Silence:Quiet/bitstring, _/bitstring>> = Bitmap,
    ?assertEqual(<<1:1>>, Stop),
    ?assertEqual(Quiet, bit_size(Silence)),
    % and the row keeps its left indicator: the formulas of 5.11 give the
    % same number as for an ordinary symbol, with nothing behind the data.
    [Left | Data] = pdf417:add_row_indicators(0, 1, [0], Columns, Rows,
                                              maps:get(ecc_level, CompactInfo), true),
    ?assertEqual(30 * 0 + (Rows - 1) div 3, Left),
    ?assertEqual([0], Data).

%% The control block of a macro symbol, read off the example of H.4: the
%% marker 928, the index of the segment in the digit mode (the first segment
%% is 00000, that is 111 and 100), the identity of the file as two codewords
%% of base 900, the tag 923 with the designator 1 of the number of segments
%% and that number in the digit mode again.  The block of the last symbol of
%% the set closes with the terminator 922.
macro_block(_Config) ->
    ?assertEqual([928, 111, 100, 17, 53, 923, 1, 111, 104],
                 pdf417:macro_control_block(0, 4, false, [17, 53])),
    ?assertEqual([928, 111, 103, 17, 53, 923, 1, 111, 104, 922],
                 pdf417:macro_control_block(3, 4, true, [17, 53])).

%% encode/1 asks the same question with no settings at all: every one of
%% them takes its default, the same answer as the empty map gives.
defaults_of_encode_1(_Config) ->
    ?assertEqual(pdf417:encode(<<"Hello, world!">>, #{}),
                 pdf417:encode(<<"Hello, world!">>)),
    ?assertEqual(pdf417:encode([{digit, <<"1234567890">>}], #{}),
                 pdf417:encode([{digit, <<"1234567890">>}])).

%% An option the coder does not know, or a value it does not take, is said
%% out loud instead of being passed over.
invalid_option(_Config) ->
    lists:foreach(fun(Options) ->
                          ?assertError({invalid_option, _, _},
                                       pdf417:encode([<<"Hello">>], Options))
                  end,
                  [#{structured => yes}, #{quiet_zone_size => 4}]).

%%===================================================================
%%% The texts of this coder
%%%===================================================================

%% {Text, Options, Width, Height}.
%% The width of a symbol of C columns is 10 quiet + 17 start + (C + 2) * 17
%% codewords of the row + 18 stop + 10 quiet modules, its height is 5 modules
%% per row between two quiet zones of 10 modules each (5.8.3).
%% "Hello" is 3 codewords of data, and with the level pinned at 2 the symbol
%% holds 8 codewords of correction: 12 codewords in all, which 3 rows of 4
%% columns hold.
accepted() ->
    [{<<"Hello">>, #{ecc_level => 2}, 157, 35},
     %% With nothing pinned E.1 chooses level 2 for the 3 data codewords,
     %% so this is the same 3×4 matrix as in the explicit-level case.
     {<<"Hello">>, #{}, 157, 35}].

%% The size of the symbol the coder reports, in modules.
shape(Text, Options) ->
    [#{width := Width, height := Height} | _] = pdf417:encode(Text, Options),
    {Width, Height}.
