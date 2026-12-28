-module(qrcode_SUITE).

%% Tests for the QR coder (qrcode).
%%
%% The recovery codes are produced by the external `rs' application; its
%% behaviour is checked against vectors taken from outside this project
%% (qrcode_rs_reference.hrl).  The rest covers the symbology: version and
%% level selection, quiet zone, finder patterns and the rendered PNG.

-export([all/0, suite/0,
         init_per_suite/1, end_per_suite/1,
         init_per_testcase/2, end_per_testcase/2]).

-export([version_selection/1,
         defaults_of_encode_1/1,
         oversized_data/1,
         mode_capacity/1,
         cci_widths/1,
         segment_errors/1,
         auto_mode_switch/1,
         symbol_info/1,
         data_codewords/1,
         invalid_options/1,
         quiet_zone_is_blank/1,
         finder_patterns/1,
         mask_application/1,
         penalty_rule3/1,
         rs_reference_vectors/1,
         png_output/1,
         structured_set_is_split/1,
         structured_header_of_a_part/1,
         structured_parity/1,
         structured_errors/1,
         structured_single_is_a_set/1,
         gs1_first_position/1,
         gs1_of_every_part/1,
         gs1_costs_four_bits/1,
         format_switch/1,
         fnc1_not_a_segment/1,
         gs1_golden_example/1,
         gs1_separator_becomes_data/1,
         gs1_percent_escaping/1,
         gs1_split_keeps_separators/1,
         gs1_parity_counts_separators/1,
         aim_header/1,
         eci_default_is_quiet/1,
         eci_names_the_interpretation/1,
         eci_switches_mid_stream/1,
         eci_costs_bits/1,
         nul_bytes_are_data/1,
         empty_message_is_a_symbol/1,
         decoded_text_round_trip/1]).

-include_lib("stdlib/include/assert.hrl").

%% Default quiet zone of qrcode, in modules.
-define(QUIET_ZONE, 4).

%% {PayloadSize, EccLevel, ExpectedVersion}: byte capacities from
%% ISO/IEC 18004, byte mode.
-define(CAPACITY_BOUNDARIES,
        [{17, l, 1}, {18, l, 2},
         {14, m, 1}, {15, m, 2},
         {11, q, 1}, {12, q, 2},
         {7, h, 1}, {8, h, 2},
         {32, l, 2}, {33, l, 3},
         {26, m, 2}, {27, m, 3},
         {1273, h, 40}]).

%% {Mode, EccLevel, LastFitting, FirstOverflow}: the capacities of
%% ISO/IEC 18004 Table 7, the capacities of 7.4.10.
-define(MODE_CAPACITY_BOUNDARIES,
        [{numeric, l, 41, 42}, {numeric, m, 34, 35},
         {numeric, q, 27, 28}, {numeric, h, 17, 18},
         {alphanumeric, l, 25, 26}, {alphanumeric, m, 20, 21},
         {alphanumeric, q, 16, 17}, {alphanumeric, h, 10, 11}]).

-include("qrcode_rs_reference.hrl").
-include("qrcode_segment_reference.hrl").
-include("qrcode_mask_reference.hrl").

%% 7x7 finder pattern: dark border ring, light ring, dark 3x3 core.
finder_row(0) -> [1, 1, 1, 1, 1, 1, 1];
finder_row(1) -> [1, 0, 0, 0, 0, 0, 1];
finder_row(2) -> [1, 0, 1, 1, 1, 0, 1];
finder_row(3) -> [1, 0, 1, 1, 1, 0, 1];
finder_row(4) -> [1, 0, 1, 1, 1, 0, 1];
finder_row(5) -> [1, 0, 0, 0, 0, 0, 1];
finder_row(6) -> [1, 1, 1, 1, 1, 1, 1].

all() ->
    [defaults_of_encode_1,
     version_selection,
     oversized_data,
     mode_capacity,
     cci_widths,
     segment_errors,
     auto_mode_switch,
     symbol_info,
     data_codewords,
     invalid_options,
     quiet_zone_is_blank,
     finder_patterns,
     mask_application,
     penalty_rule3,
     rs_reference_vectors,
     png_output,
     structured_set_is_split,
     structured_header_of_a_part,
     structured_parity,
     structured_errors,
     structured_single_is_a_set,
     gs1_first_position,
     gs1_of_every_part,
     gs1_costs_four_bits,
     format_switch,
     fnc1_not_a_segment,
     gs1_golden_example,
     gs1_separator_becomes_data,
     gs1_percent_escaping,
     gs1_split_keeps_separators,
     gs1_parity_counts_separators,
     aim_header,
     eci_default_is_quiet,
     eci_names_the_interpretation,
     eci_switches_mid_stream,
     eci_costs_bits,
     nul_bytes_are_data,
     empty_message_is_a_symbol,
     decoded_text_round_trip].

suite() ->
    [].

init_per_suite(Config) ->
    {ok, _} = application:ensure_all_started(barcode),
    Config.

end_per_suite(_Config) ->
    ok.

%% The coder answers with the list of the symbols a message is carried by.
%% A case that wants one symbol takes it out of that list here, so that the
%% cases below stay about the symbol and not about the shape of the answer.
-spec encode(binary(), map()) -> qrcode:symbol().
encode(Data, Options) ->
    [Symbol] = qrcode:encode(Data, Options),
    Symbol.

-spec encode_segments([tuple()], map()) -> qrcode:symbol().
encode_segments(Segments, Options) ->
    [Symbol] = qrcode:encode(Segments, Options),
    Symbol.

init_per_testcase(_Case, Config) ->
    Config.

end_per_testcase(_Case, _Config) ->
    ok.

%%%===================================================================
%%% Test cases
%%%===================================================================
%%%===================================================================
%%% Structured append (8.1, 8.2, 8.3)
%%%===================================================================

%% A message too big for one symbol becomes a set: more than one symbol, all
%% of them of the same size, and the data of the parts is the original
%% message cut into consecutive pieces.
structured_set_is_split(_Config) ->
    Data = binary:copy(<<"Hello, world! ">>, 60),
    Symbols = qrcode:encode(Data, #{structured => true, version => 4}),
    ?assert(length(Symbols) > 1),
    Sizes = sets:size(sets:from_list([{maps:get(width, S), maps:get(height, S)} || S <- Symbols])),
    ?assertEqual(1, Sizes),
    Parts = qrcode:make_parts([{auto, Data}],
                                  parse(#{structured => true, version => 4})),
    Reassembled = iolist_to_binary(
                    [[Datum || {_Mode, _Eci, Datum} <- maps:get(plan, Part)]
                     || Part <- Parts]),
    ?assertEqual(Data, Reassembled).

%% The header of a part (8.1, 8.2): the mode 0011, the position of the part, one
%% less than the number of the parts, and the parity byte.
structured_header_of_a_part(_Config) ->
    Data = binary:copy(<<"0123456789">>, 40),
    Parts = qrcode:make_parts([{auto, Data}],
                                  parse(#{structured => true, version => 4})),
    Total = length(Parts),
    ?assert(Total > 1),
    lists:foreach(
      fun({Position, Part}) ->
              ?assertMatch(<<2#0011:4, Position:4, Total1:4, _:8>>,
                           maps:get(header, Part)),
              <<_:4, _:4, Count:4, _:8>> = maps:get(header, Part),
              ?assertEqual(Total - 1, Count)
      end,
      lists:zip(lists:seq(0, Total - 1), Parts)).

%% The parity byte of a set is the XOR of the byte values of the input data,
%% taken before the data was cut into the parts, and the mode indicators, the
%% character count indicators, the terminator and the pad characters stand
%% outside of the sum.  The example the standard gives with the rule is the
%% digits "0123456789" and two Kanji characters, worth the Shift JIS values
%% 93FA and 967B, and the byte it names is 85; the same fourteen bytes given
%% to this coder as byte mode data have to give the same byte in every part.
structured_parity(_Config) ->
    Data = <<"0123456789", 16#93, 16#FA, 16#96, 16#7B>>,
    Parts = qrcode:make_parts([{auto, Data}],
                                  parse(#{structured => true, version => 1})),
    ?assert(length(Parts) > 1),
    lists:foreach(
      fun(Part) ->
              <<_:12, PartParity:8>> = maps:get(header, Part),
              ?assertEqual(16#85, PartParity)
      end,
      Parts).

%% Structured append needs a pinned version and says so when the message
%% needs more parts than a set can number.
structured_errors(_Config) ->
    ?assertException(error, {invalid_option, version, undefined},
                     qrcode:encode(<<"small">>, #{structured => true})),
    ?assertException(error, {too_much_data, 4, l},
                     qrcode:encode(binary:copy(<<"x">>, 4000),
                                       #{structured => true, version => 4})).

%% A message that fits into one symbol is a set of one when the caller asked
%% for a set: the field of 8.2 counts the symbols of a set from one, so a
%% single part is a legal set and says so with its header — position 0 of a
%% set of one — instead of quietly becoming a plain symbol.
structured_single_is_a_set(_Config) ->
    Data = <<"small">>,
    Parts = qrcode:make_parts([{auto, Data}],
                                  parse(#{structured => true, version => 4})),
    ?assertEqual(1, length(Parts)),
    [Part] = Parts,
    ?assertMatch(<<2#0011:4, 0:4, 0:4, _:8>>, maps:get(header, Part)),
    %% and it is not the symbol the same text gives without the setting
    Plain = qrcode:encode(Data, #{version => 4}),
    ?assertNotEqual(Plain, qrcode:encode(Data, #{structured => true,
                                                     version => 4})).

%% The mode of 7.4.8: the format of the message stands at the head of the
%% data of every symbol of the set and is 0101 for GS1.  Like the header of a
%% set it is not a segment of the message, so the setting is what puts it
%% there, and it belongs to every symbol.
gs1_first_position(_Config) ->
    [Part] = qrcode:make_parts([{auto, <<"HELLO WORLD">>}],
                                   parse(#{format => gs1})),
    ?assertEqual(<<2#0101:4>>, maps:get(header, Part)),
    ?assertEqual([{alphanumeric, 3, <<"HELLO WORLD">>}], maps:get(plan, Part)),
    [Plain] = qrcode:make_parts([{auto, <<"HELLO WORLD">>}], parse(#{})),
    ?assertEqual(<<>>, maps:get(header, Plain)).

%% Every symbol of a set names the format in its own header: the header says
%% what the symbol holds, and a reader meeting one symbol of the set has to
%% see it.
gs1_of_every_part(_Config) ->
    Parts = qrcode:make_parts([{auto, binary:copy(<<"a quick brown fox">>, 8)}],
                                  parse(#{format => gs1, structured => true,
                                         version => 2})),
    ?assert(length(Parts) > 1),
    lists:foreach(fun(Part) ->
                          ?assertMatch(<<_:20, 2#0101:4>>,
                                       maps:get(header, Part))
                  end,
                  Parts).

%% The format marker is paid for out of the data of every symbol.
gs1_costs_four_bits(_Config) ->
    Data = [{auto, <<"a quick brown fox jumps over the lazy dog">>}],
    Plain = hd(qrcode:make_parts(Data, parse(#{structured => true, version => 2}))),
    With = hd(qrcode:make_parts(Data, parse(#{format => gs1, structured => true,
                                                  version => 2}))),
    ?assertEqual(maps:get(data_bits, Plain) - 4, maps:get(data_bits, With)).

%% The settings are switches, and a wrong value is refused.
format_switch(_Config) ->
    ?assertException(error, {invalid_option, format, yes}, parse(#{format => yes})),
    ?assertException(error, {invalid_option, format, {aim, 200}},
                     parse(#{format => {aim, 200}})),
    ?assertException(error, {invalid_option, format, {aim, hello}},
                     parse(#{format => {aim, hello}})),
    ?assertException(error, {invalid_option, eci, -1}, parse(#{eci => -1})),
    ?assertException(error, {invalid_option, eci, 16777216}, parse(#{eci => 16777216})),
    ?assertException(error, {invalid_option, eci, <<"9">>}, parse(#{eci => <<"9">>})).

%% The list of requests carries pieces of data only: a GS1 or AIM message
%% comes in as the blob the format divides at its GS characters, and the
%% separator is the work of the coder, not a request.  A marker shaped like
%% a segment is refused.
fnc1_not_a_segment(_Config) ->
    ?assertException(error, {invalid_request, {fnc1, <<>>}},
                     encode_segments([{fnc1, <<>>}, {numeric, <<"1234">>}], #{})).

%% The bit sequence of the standard's example 7.4.8.2: a GTIN of 29 digits,
%% a separator, and a batch of 10 characters of alphanumeric mode.  The
%% separator is the percent of 7.4.8.2, the first character of the segment
%% that follows the variable-length field; the pairs of the alphanumeric
%% segment are packed 11 bits to two characters, the digits 10 bits to three.
gs1_golden_example(_Config) ->
    Requests = [{numeric, <<"01049123451234591597033130128">>}, fnc1,
                {alphanumeric, <<"10ABC123">>}],
    [Part] = qrcode:make_parts(Requests, parse(#{format => gs1,
                                                     version => 2,
                                                     ecc_level => l})),
    ?assertEqual(<<2#0101:4>>, maps:get(header, Part)),
    ?assertEqual(<<2#0101:4,
                   2#0001:4, 29:10,
                   10:10, 491:10, 234:10, 512:10, 345:10,
                   915:10, 970:10, 331:10, 301:10, 28:7,
                   2#0010:4, 9:9,
                   1711:11, 10:11, 507:11, 47:11, 3:6,
                   0:4>>,
                 symbol_bits(Part, 2)).

%% A separator of a GS1 message (11.3) is not a mode indicator: the coder
%% folds it into the data of 7.4.8.2 — the percent of the alphanumeric mode,
%% the GS byte of the byte mode — and the plan that comes out is segments
%% only.  A segment carries the separator when it can, the one before it
%% otherwise, and one with no carrier at all stands alone.  The lists below
%% are the ones the blob path builds — a formatted message comes in divided
%% at its GS characters — so the fold is checked on the marker list the
%% coder itself produces.
gs1_separator_becomes_data(_Config) ->
    %% Two numeric segments cannot carry a marker: the separator stands alone.
    [Alone] = qrcode:make_parts([{numeric, <<"12">>}, fnc1, {numeric, <<"34">>}],
                                    parse(#{format => gs1})),
    ?assertEqual([{numeric, 3, <<"12">>},
                  {alphanumeric, 3, <<"%">>},
                  {numeric, 3, <<"34">>}],
                 maps:get(plan, Alone)),
    %% A byte segment carries it as the GS byte, in front of its data.
    [Bytes] = qrcode:make_parts([{byte, <<"AB">>}, fnc1, {byte, <<"CD">>}],
                                    parse(#{format => gs1})),
    ?assertEqual([{byte, 3, <<"AB">>}, {byte, 3, <<16#1D, "CD">>}],
                 maps:get(plan, Bytes)),
    %% An alphanumeric segment carries it as the percent, in front of its
    %% data — the example the standard gives.
    [Fwd] = qrcode:make_parts([{numeric, <<"1">>}, fnc1, {alphanumeric, <<"AB">>}],
                                  parse(#{format => gs1})),
    ?assertEqual([{numeric, 3, <<"1">>}, {alphanumeric, 3, <<"%AB">>}],
                 maps:get(plan, Fwd)),
    %% When the segment after cannot carry it, the one before does.
    [Back] = qrcode:make_parts([{alphanumeric, <<"AB">>}, fnc1, {numeric, <<"1">>}],
                                   parse(#{format => gs1})),
    ?assertEqual([{alphanumeric, 3, <<"AB%">>}, {numeric, 3, <<"1">>}],
                 maps:get(plan, Back)).

%% While a format is on, a percent in the data of an alphanumeric segment is
%% read as a separator, so the coder doubles it (7.4.8.2); without a format a
%% percent is an ordinary character of Table 5.  A byte segment is not
%% affected: its separator is the GS byte, a percent stays a data byte.
gs1_percent_escaping(_Config) ->
    [Part] = qrcode:make_parts([{alphanumeric, <<"A%B">>}], parse(#{format => gs1})),
    ?assertEqual([{alphanumeric, 3, <<"A%%B">>}], maps:get(plan, Part)),
    [Plain] = qrcode:make_parts([{alphanumeric, <<"A%B">>}], parse(#{})),
    ?assertEqual([{alphanumeric, 3, <<"A%B">>}], maps:get(plan, Plain)),
    [Byte] = qrcode:make_parts([{byte, <<"A%B">>}], parse(#{format => gs1})),
    ?assertEqual([{byte, 3, <<"A%B">>}], maps:get(plan, Byte)),
    [Mixed] = qrcode:make_parts([{byte, <<"A%B">>}, fnc1, {byte, <<"C">>}],
                                    parse(#{format => gs1})),
    ?assertEqual([{byte, 3, <<"A%B">>}, {byte, 3, <<16#1D, "C">>}], maps:get(plan, Mixed)).

%% A message with separators that does not fit into one symbol is cut into a
%% set (8.1): the separators have become data, so they survive the cut like
%% any other data, and read as one stream the parts are the message again.
gs1_split_keeps_separators(_Config) ->
    Field = <<"0102030405060708091011121314151617181920">>,
    Requests = lists:join(fnc1, lists:duplicate(8, {numeric, Field})),
    Parts = qrcode:make_parts(Requests, parse(#{format => gs1,
                                                    structured => true,
                                                    version => 4})),
    ?assert(length(Parts) > 1),
    %% The separators stand between the numeric fields as the percent data of
    %% 7.4.8.2, and a segment may be cut at a character boundary, but nothing
    %% is lost; four fields of one class fold into one segment, percent and
    %% all.
    ?assertEqual(iolist_to_binary(lists:join(<<"%">>, lists:duplicate(8, Field))),
                 iolist_to_binary(lists:flatten(
                   [[Chunk || {_Mode, _Eci, Chunk} <- maps:get(plan, Part)]
                    || Part <- Parts]))).

%% The parity byte of a set counts every separator as the GS byte it stands
%% for (8.3, and 7.4.8.2 for the byte itself): four copies of one field XOR
%% to nothing, and three separators leave the GS byte alone.
gs1_parity_counts_separators(_Config) ->
    Field = <<"0102030405060708091011121314151617181920">>,
    Requests = lists:join(fnc1, lists:duplicate(4, {numeric, Field})),
    Parts = qrcode:make_parts(Requests, parse(#{format => gs1,
                                                    structured => true,
                                                    version => 1})),
    ?assert(length(Parts) > 1),
    lists:foreach(fun(Part) ->
                          <<_:12, Parity:8, _:4>> = maps:get(header, Part),
                          ?assertEqual(16#1D, Parity)
                  end,
                  Parts).

%% The second position of 7.4.8.3 names an AIM application specification:
%% the mode indicator 1001 and the application indicator byte behind it — a
%% number by its value, a letter by its ASCII value plus 100.  The separators
%% of an AIM message are folded into data as in GS1.
aim_header(_Config) ->
    [Number] = qrcode:make_parts([{auto, <<"AB12">>}], parse(#{format => {aim, 37}})),
    ?assertEqual(<<2#1001:4, 37:8>>, maps:get(header, Number)),
    [Letter] = qrcode:make_parts([{auto, <<"AB12">>}], parse(#{format => {aim, $a}})),
    ?assertEqual(<<2#1001:4, 197:8>>, maps:get(header, Letter)),
    [Part] = qrcode:make_parts([{numeric, <<"12">>}, fnc1, {numeric, <<"34">>}],
                                   parse(#{format => {aim, 37}})),
    ?assertEqual([{numeric, 3, <<"12">>},
                  {alphanumeric, 3, <<"%">>},
                  {numeric, 3, <<"34">>}],
                 maps:get(plan, Part)).

%% The interpretation of the byte data (7.4.2): the default of QR is ECI 3,
%% ISO/IEC 8859-1, and byte data under it needs no header — the stream starts
%% with the mode indicator of the segment.
eci_default_is_quiet(_Config) ->
    [Part] = qrcode:make_parts([{byte, <<"AB">>}], parse(#{})),
    ?assertEqual([{byte, 3, <<"AB">>}], maps:get(plan, Part)),
    ?assertEqual(<<2#0100:4, 2:8, $A:8, $B:8, 0:4>>,
                 plan_to_bits(maps:get(plan, Part), 1,
                              maps:get(data_bits, Part))).

%% An ECI number names the interpretation of the byte data: the header 0111
%% stands in front of the segment that needs it, and the designation is 8, 16
%% or 24 bits wide, marked by its leading bits (7.4.2.2, Table 4).  The
%% default interpretation is named again when the data returns to it.
eci_names_the_interpretation(_Config) ->
    ?assertEqual(<<2#0100:4, 1:8, $A:8, 0:4>>, eci_bits(3)),
    lists:foreach(
      fun({Eci, Designation}) ->
              ?assertEqual(<<2#0111:4, Designation/bitstring, 2#0100:4, 1:8, $A:8, 0:4>>,
                           eci_bits(Eci),
                           [{comment, io_lib:format("ECI ~p", [Eci])}])
      end,
      [{9, <<0:1, 9:7>>}, {127, <<0:1, 127:7>>},
       {128, <<2:2, 128:14>>}, {16383, <<2:2, 16383:14>>},
       {16384, <<6:3, 16384:21>>}, {16777215, <<6:3, 16777215:21>>}]).

%% The interpretation in effect lasts until the next ECI header: a switch
%% inside the stream stands in front of the segment that needs it, and the
%% segments of the other modes neither switch nor are switched.
eci_switches_mid_stream(_Config) ->
    Requests = [{byte, 9, <<"A">>}, {numeric, <<"1">>}, {byte, 3, <<"B">>}],
    Part = hd(qrcode:make_parts(Requests, parse(#{}))),
    #{version := Version, data_bits := DataBits} = Part,
    ?assertEqual(<<2#0111:4, 0:1, 9:7,
                   2#0100:4, 1:8, $A:8,
                   2#0001:4, 1:10, 1:4,
                   2#0111:4, 0:1, 3:7,
                   2#0100:4, 1:8, $B:8,
                   0:4>>,
                 plan_to_bits(maps:get(plan, Part), Version, DataBits)).

%% The ECI header is paid for out of the data: byte data that fits version 1
%% at level l needs version 2 with an ECI header of 12 bits in front.
eci_costs_bits(_Config) ->
    Data = binary:copy(<<16#80>>, 17),
    #{width := W, height := _H, bitmap := _B, info := _} = encode(Data, #{ecc_level => l}),
    ?assertEqual({29, 29}, {W, _H}),
    #{width := W2, height := _H2, bitmap := _B2, info := _} = encode(Data, #{ecc_level => l, eci => 9}),
    ?assertEqual({33, 33}, {W2, _H2}).

%% A byte of zero is data like any other (7.4.5): the byte mode packs the
%% bytes of the segment as they are, so a zero stands in the codewords of the
%% symbol and is not the end of the message.  A reader that stops at the first
%% zero reads its own way, not the standard's.
nul_bytes_are_data(_Config) ->
    Data = <<0, 1, 0, 255>>,
    Part = hd(qrcode:make_parts([{auto, Data}],
                                    parse(#{version => 1, ecc_level => l}))),
    ?assertEqual([{byte, 3, Data}], maps:get(plan, Part)),
    ?assertEqual(<<2#0100:4, 4:8, 0:8, 1:8, 0:8, 255:8, 0:4>>,
                 plan_to_bits(maps:get(plan, Part), 1, maps:get(data_bits, Part))).

%% A message of no data at all is still a message: the data of a symbol is
%% then the terminator of 7.4.7 alone, and a reader reads it back as an empty
%% text.  An empty list of segments is not a message of no data but no message
%% at all, and is refused.
empty_message_is_a_symbol(_Config) ->
    [Part] = qrcode:make_parts([{auto, <<>>}], parse(#{version => 1,
                                                           ecc_level => l})),
    ?assertEqual([], maps:get(plan, Part)),
    ?assertEqual(<<0:4>>, plan_to_bits(maps:get(plan, Part), 1,
                                       maps:get(data_bits, Part))),
    #{width := W, height := _H, bitmap := _B, info := _} = encode(<<>>, #{version => 1, ecc_level => l}),
    ?assertEqual({29, 29}, {W, _H}),
    ?assertEqual({invalid_requests, []}, reason(fun() -> encode_segments([], #{}) end)).

%% What a reader hands back for a GS1 message is its fields divided by the GS
%% character, and the coder takes them back in that form: a blob with GS
%% separators under a format is the message itself.  An empty element is an
%% error; without a format a raw GS is data like any other.
decoded_text_round_trip(_Config) ->
    Options = #{format => gs1},
    ?assertEqual(encode_segments([{auto, <<"AB">>}, fnc1, {auto, <<"CD">>}], Options),
                 encode(<<"AB", 16#1D, "CD">>, Options)),
    ?assertEqual({invalid_request, empty_gs1_field},
                 reason(fun() -> encode(<<16#1D>>, Options) end)),
    ?assertEqual({invalid_request, empty_gs1_field},
                 reason(fun() -> encode(<<"AB", 16#1D>>, Options) end)),
    [Plain] = qrcode:make_parts([{auto, <<"AB", 16#1D, "CD">>}], parse(#{})),
    ?assertEqual([{byte, 3, <<"AB", 16#1D, "CD">>}], maps:get(plan, Plain)).

%% The options as the coder itself parses them: the tests above look inside
%% the parts, which the public entry point does not hand out.
parse(Options) ->
    qrcode:parse_options(Options).

plan_to_bits(Plan, Version, DataBits) ->
    qrcode:plan_to_bits(Plan, Version, DataBits).

%% The header of a part and the bits of its plan: the data stream of one
%% symbol as the coder writes it, terminator included.
symbol_bits(Part, Version) ->
    <<(maps:get(header, Part))/bitstring,
      (plan_to_bits(maps:get(plan, Part), Version,
                    maps:get(data_bits, Part)))/bitstring>>.

%% The bits of one byte segment under an ECI number, terminator included.
eci_bits(Eci) ->
    Part = hd(qrcode:make_parts([{byte, <<"A">>}], parse(#{eci => Eci}))),
    plan_to_bits(maps:get(plan, Part), maps:get(version, Part),
                 maps:get(data_bits, Part)).



%% encode/1 asks the same question with no settings at all: every setting
%% takes its default, which is what the empty map gives.
defaults_of_encode_1(_Config) ->
    ?assertEqual(qrcode:encode(<<"Hello, world!">>, #{}),
                 qrcode:encode(<<"Hello, world!">>)),
    ?assertEqual(qrcode:encode([{numeric, <<"4006381333931">>}], #{}),
                 qrcode:encode([{numeric, <<"4006381333931">>}])).

%% A wrong version means wrong recovery coding even if the picture looks fine,
%% so the capacities of the standard are checked through the image size.
version_selection(_Config) ->
    lists:foreach(
      fun({Bytes, Level, Version}) ->
              Payload = binary:copy(<<"a">>, Bytes),
              #{width := W, height := H, bitmap := _Bitmap, info := _} = encode(Payload, #{ecc_level => Level}),
              Expected = 21 + 4 * (Version - 1) + 2 * 4,
              ?assertEqual({Expected, Expected}, {W, H},
                           [{comment, io_lib:format("~p bytes at level ~p should use "
                                                     "version ~p", [Bytes, Level, Version])}])
      end, ?CAPACITY_BOUNDARIES).

%% Data that does not fit any version must fail, not emit a truncated symbol.
oversized_data(_Config) ->
    Payload = binary:copy(<<"a">>, 1274),
    ?assertException(error, {too_much_data, h},
                     encode(Payload, #{ecc_level => h})).

%% A wrong or an unknown option has to be reported, not replaced by a
%% default: a silent default would produce a symbol the caller did not ask
%% for.
invalid_options(_Config) ->
    lists:foreach(
      fun(Options) ->
              ?assertException(error, {invalid_option, _Key, _Value},
                               encode(<<"1">>, Options))
      end,
      [#{ecc_level => x}, #{ecc_level => <<"m">>}, #{quiet_zone => -1},
       #{quiet_zone => 2.5}, #{quiet_zone => <<"4">>},
       #{ecl_level => h}, #{mode => byte},
       #{version => 0}, #{version => 41}, #{version => <<"1">>},
       #{version => 1.5}]).


%% 5.4: the version and the level of the symbol.  A pinned version is never
%% raised: either the payload fits at the requested level, or the data is too
%% much.  Without a level the strongest one that still fits is chosen.

version_option(_Config) ->
    Digits = fun(N) -> binary:copy(<<"1">>, N) end,
    Width = fun(Payload, Options) ->
                    #{width := W, height := _H, bitmap := _B, info := _} = encode(Payload, Options),
                    W
            end,
    %% No version: the smallest one that fits, at level h by default.
    ?assertEqual(29, Width(Digits(90), #{})),                    % v5 at h
    ?assertEqual(33, Width(Digits(90), #{ecc_level => l})),      % v3 at l
    %% The version is pinned, the level is chosen as strong as possible.
    ?assertEqual(29, Width(Digits(33), #{version => 1})),        % 33 digits fit v1 at l
    ?assertEqual(29, Width(Digits(41), #{version => 1})),        % the capacity of v1 at l
    ?assertEqual(45, Width(Digits(42), #{version => 5})),        % v5, no level asked
    %% The version is pinned together with a level: no silent raise.
    ?assertEqual({too_much_data, 1, h},
                 reason(fun() -> encode(Digits(33), #{version => 1,
                                                                ecc_level => h}) end)),
    %% Not even the weakest level of the pinned version takes the payload.
    ?assertEqual({too_much_data, 2, l},
                 reason(fun() -> encode(Digits(78), #{version => 2}) end)).

quiet_zone_is_blank(_Config) ->
    lists:foreach(
      fun(QZ) ->
              #{width := W, height := _H, bitmap := Bitmap, info := _} = encode(<<"Hello, world!">>,
                                                  #{quiet_zone => QZ}),
              Edge = lists:seq(0, QZ - 1) ++ lists:seq(W - QZ, W - 1),
              lists:foreach(
                fun(R) ->
                        lists:foreach(
                          fun(C) ->
                                  ?assertEqual(0, module_value(R, C, W, Bitmap),
                                               [{comment, io_lib:format("module ~p,~p of the "
                                                                         "quiet zone is dark",
                                                                        [R, C])}])
                          end, Edge)
                end, Edge)
      end, [1, 4, 8]).

finder_patterns(_Config) ->
    #{width := W, height := _H, bitmap := Bitmap, info := _} = encode(<<"Hello, world!">>, #{}),
    lists:foreach(
      fun({Top, Left}) ->
              lists:foreach(
                fun(DR) ->
                        lists:foreach(
                          fun(DC) ->
                                  ?assertEqual(lists:nth(DC + 1, finder_row(DR)),
                                               module_value(Top + DR, Left + DC, W, Bitmap),
                                               [{comment, io_lib:format("finder at ~p,~p",
                                                                        [Top, Left])}])
                        end, lists:seq(0, 6))
                end, lists:seq(0, 6))
      end, [{4, 4}, {4, W - 11}, {W - 11, 4}]).

%% Golden vectors of the eight mask patterns (see qrcode_mask_reference.hrl):
%% nothing here recomputes the standard, the grids are simply compared with
%% what qrcode produces.  The check goes through mask_and_overlay/6, the
%% only place where the mask formulas live: on an all-light matrix with no
%% patterns to overlay its candidate of mask N is exactly the grid of mask N.
mask_application(_Config) ->
    Light = [[0 || _Col <- lists:seq(0, ?MASK_DIM - 1)]
             || _Row <- lists:seq(0, ?MASK_DIM - 1)],
    lists:foreach(
      fun({MaskType, Rows}) ->
              {_, _, _, Candidate} = qrcode:mask_and_overlay(MaskType, Light, <<>>, <<>>, <<>>, 0),
              ?assertEqual([vector_row(R) || R <- Rows], Candidate,
                           [{comment, io_lib:format("candidate number of mask ~p", [MaskType])}])
      end, ?QRCODE_MASK_VECTORS).

%% Rule 3 counts the finder pattern 1:1:3:1:1 only when four light modules
%% or the end of the line stand to one of its sides (Table 11).
penalty_rule3(_Config) ->
    P40 = 40,
    %% The plain pattern with four light modules before it.
    ?assertEqual(P40, qrcode:rule3_runs(
                         [{0, 4}, {1, 1}, {0, 1}, {1, 3}, {0, 1}, {1, 1}], 0)),
    %% The same pattern touching dark on both sides does not count.
    ?assertEqual(0, qrcode:rule3_runs(
                      [{1, 1}, {0, 1}, {1, 1}, {0, 1}, {1, 3}, {0, 1}, {1, 1}, {0, 1}, {1, 1}], 0)),
    %% The end of the line is the quiet zone of the symbol: a pattern at
    %% either edge counts.
    ?assertEqual(P40, qrcode:rule3_runs(
                         [{1, 1}, {0, 1}, {1, 3}, {0, 1}, {1, 1}, {0, 1}, {1, 1}], 0)),
    ?assertEqual(P40, qrcode:rule3_runs(
                         [{1, 1}, {0, 1}, {1, 1}, {0, 1}, {1, 1}, {0, 1}, {1, 3}, {0, 1}, {1, 1}], 0)),
    %% A longer bar of its own colour right at a side spoils that side, the
    %% other side may still carry the pattern.
    ?assertEqual(P40, qrcode:rule3_runs(
                         [{1, 3}, {0, 1}, {1, 3}, {0, 1}, {1, 1}, {0, 4}], 0)),
    %% The ratio scales: 2:2:6:2:2 with four light behind it.
    ?assertEqual(P40, qrcode:rule3_runs(
                         [{0, 4}, {1, 2}, {0, 2}, {1, 6}, {0, 2}, {1, 2}], 0)),
    %% Two patterns in one line count twice.
    ?assertEqual(2 * P40, qrcode:rule3_runs(
                             [{1, 1}, {0, 1}, {1, 3}, {0, 1}, {1, 1},
                              {0, 4}, {1, 1}, {0, 1}, {1, 3}, {0, 1}, {1, 1}], 0)).

%% One row of a golden vector unpacked into module values, leftmost bit first.
vector_row(Row) ->
    [(Row bsr (20 - Col)) band 1 || Col <- lists:seq(0, ?MASK_DIM - 1)].

%% The recovery-code generator is checked against vectors that come from
%% outside this project: qrencode-produced QR matrices and vectors computed
%% straight from the definition of the QR Reed-Solomon code.
rs_reference_vectors(_Config) ->
    lists:foreach(
      fun({Data, NSym, Expected}) ->
              Got = rs:parity(Data, NSym),
              ?assertEqual(byte_size(Expected), byte_size(Got),
                           [{comment, io_lib:format("~p symbols wanted, got ~p",
                                                    [NSym, byte_size(Got)])}]),
              ?assertEqual(Expected, Got,
                           [{comment, io_lib:format("data ~p bytes, ~p symbols",
                                                    [byte_size(Data), NSym])}])
      end, ?QRCODE_RS_VECTORS).

%% The bitmap of a symbol still has to paint a valid PNG of the right size.
%% The default recovery level is h, and 13 byte mode signs only fit version 2
%% at that level, hence a 25 modules wide symbol plus the quiet zone.
png_output(_Config) ->
    #{width := Width, height := Height, bitmap := Bitmap, info := _} = encode(<<"Hello, world!">>, #{}),
    PNG = png:bitmap_to_png(Width, Height, Bitmap, grayscale, 1),
    <<137, 80, 78, 71, 13, 10, 26, 10, _:32, "IHDR", Width:32, Height:32, _/binary>> = PNG,
    ?assertEqual({33, 33}, {Height, Width}).


%% The capacities of the numeric and of the alphanumeric mode are checked at
%% the version boundaries of Table 7 through the image size: a wrong
%% capacity selects another version and therefore another picture.
mode_capacity(_Config) ->
    lists:foreach(
      fun({Mode, Level, Count, Version}) ->
              Sign = sign_of(Mode),
              Payload = binary:copy(<<Sign>>, Count),
              #{width := W, height := _H, bitmap := _B, info := _} = encode_segments([{Mode, Payload}],
                                                       #{ecc_level => Level}),
              ?assertEqual(21 + 4 * (Version - 1) + 2 * ?QUIET_ZONE, W,
                           [{comment, io_lib:format("~p signs of ~p mode at level ~p must use "
                                                    "version ~p", [Count, Mode, Level, Version])}])
      end,
      [{Mode, Level, Fits, 1} || {Mode, Level, Fits, _} <- ?MODE_CAPACITY_BOUNDARIES] ++
      [{Mode, Level, Overflow, 2} || {Mode, Level, _, Overflow} <- ?MODE_CAPACITY_BOUNDARIES]).

%% Table 3 of 7.4.1: the character count indicator grows at versions 10 and
%% 27.  The
%% boundaries below only hold with the right width, a wider field would push
%% the payload into the next version, a narrower one would let it into the
%% previous one.
cci_widths(_Config) ->
    lists:foreach(
      fun({Mode, Count, Version}) ->
              Sign = sign_of(Mode),
              #{width := W, height := _H, bitmap := _B, info := _} = encode_segments(
                              [{Mode, binary:copy(<<Sign>>, Count)}],
                              #{ecc_level => l, quiet_zone => 0}),
              ?assertEqual(21 + 4 * (Version - 1), W,
                           [{comment, io_lib:format("~p signs of ~p mode at level l must use "
                                                    "version ~p", [Count, Mode, Version])}])
      end,
      [{numeric, 552, 9}, {numeric, 553, 10}, {numeric, 652, 10}, {numeric, 653, 11},
       {numeric, 3283, 26}, {numeric, 3284, 27}, {numeric, 3517, 27}, {numeric, 3518, 28},
       {alphanumeric, 335, 9}, {alphanumeric, 336, 10}, {alphanumeric, 395, 10},
       {alphanumeric, 396, 11}, {alphanumeric, 1990, 26}, {alphanumeric, 1991, 27},
       {alphanumeric, 2132, 27}, {alphanumeric, 2133, 28}]).

%% A sign that does not belong to the requested mode must be reported, not
%% silently re-encoded in another mode (the character sets of 7.4.3, 7.4.4).
segment_errors(_Config) ->
    ?assertEqual({invalid_data_for_mode, numeric, 2},
                 reason(fun() -> encode_segments([{numeric, <<"12a4">>}],
                                                            #{ecc_level => m}) end)),
    ?assertEqual({invalid_data_for_mode, alphanumeric, 0},
                 reason(fun() -> encode_segments([{alphanumeric, <<"hello">>}],
                                                            #{ecc_level => m}) end)),
    ?assertEqual({invalid_request, {unknown, <<"x">>}},
                 reason(fun() -> encode_segments([{unknown, <<"x">>}],
                                                            #{ecc_level => m}) end)).

%% In the automatic mode the boundaries between the character classes are
%% chosen so that the symbol is not larger than one built from an explicit
%% plan, and the mixed data is really split into several segments.
auto_mode_switch(_Config) ->
    Payload = <<"AB1234567890AB1234567890AB1234567890!">>,
    Auto = encode(Payload, #{ecc_level => m}),
    #{width := W} = Auto,
    Plan = plan_of(Payload, m),
    ?assertEqual(3, length(Plan),
                 [{comment, "the payload must be split into several segments"}]),
    ?assertEqual({alphanumeric, 3, <<"AB1234567890AB1234567890AB">>}, hd(Plan)),
    ?assertEqual(21 + 4 * (2 - 1) + 2 * ?QUIET_ZONE, W),   % version 2
    Explicit = encode_segments(Plan, #{ecc_level => m}),
    ?assertEqual(maps:with([width, height, bitmap], Auto),
                 maps:with([width, height, bitmap], Explicit)).

%% The coder reports what it settled on: the version and the level the
%% message was fitted into, the sizes of the symbol with and without its
%% quiet zone, and the number of modules the recovery coding of that level
%% brings back.  The last is what a logo or any other damage lives within,
%% and the standard's own numbers for a version 1 symbol say it: level L
%% has one block of 26 total and 19 data codewords, whose seven check words
%% correct three codewords of eight modules each; level H has one block of
%% 26 total and 9 data, whose seventeen check words correct eight.
symbol_info(_Config) ->
    #{info := #{version := 1, ecc_level := l, size := Size, modules := 21,
                quiet_zone := ?QUIET_ZONE, recovery := Low}} =
        encode(<<"x">>, #{version => 1, ecc_level => l}),
    ?assertEqual(21 + 2 * ?QUIET_ZONE, Size),
    ?assertEqual(24, Low),
    #{width := _, height := _, bitmap := _, info := #{ecc_level := h, recovery := High}} =
        encode(<<"x">>, #{version => 1, ecc_level => h}),
    ?assertEqual(64, High),
    ?assert(High > Low),
    %% A bigger version of the same level has more to give away.
    #{width := _, height := _, bitmap := _, info := #{version := 10, recovery := Bigger}} =
        encode(binary:copy(<<"x">>, 100), #{version => 10, ecc_level => h}),
    ?assert(Bigger > High).

%% The data codewords are compared with the vectors of
%% qrcode_segment_reference.hrl, which follow 7.4.9 and 7.4.10: the
%% terminator, the zero bits up to the codeword boundary and only then the
%% pad codewords.  A payload whose stream ends on a boundary must not be
%% followed by a zero codeword.
data_codewords(_Config) ->
    lists:foreach(
      fun({Mode, Level, Data, Version, Codewords}) ->
              {GotVersion, Got} = data_codewords(Mode, Level, Data),
              ?assertEqual(Version, GotVersion,
                           [{comment, io_lib:format("version of ~p at level ~p", [Data, Level])}]),
              ?assertEqual(Codewords, Got,
                           [{comment, io_lib:format("data codewords of ~p mode ~p at level ~p",
                                                    [Mode, Data, Level])}])
      end, ?QRCODE_SEGMENT_VECTORS).

%%%===================================================================
%%% Helpers
%%%===================================================================

%% A payload of N signs of Mode: the digits of 7.4.3 for numeric, a Table 5
%% sign for the alphanumeric mode.
sign_of(numeric) -> $1;
sign_of(alphanumeric) -> $A.

%% {Version, [Codeword]} of the data before the recovery coding.
data_codewords(Mode, Level, Data) ->
    #{version := Version, max_bits := MaxBits, plan := Plan} =
                qrcode:analyze_data([{Mode, Data}], parse(#{}), Level),
    {Version,
     binary_to_list(qrcode:pad_to_capacity(
                       qrcode:plan_to_bits(Plan, Version, MaxBits), MaxBits))}.

%% The reason of the error raised by the call.
reason(F) ->
    try F()
    catch error:Reason -> Reason
    end.

%% The segments the automatic mode has chosen.
plan_of(Data, Level) ->
        #{plan := Plan} = qrcode:analyze_data([{auto, Data}], parse(#{}), Level),
    Plan.

%% Module value (1 = dark) at row Row, column Col of a W-modules wide bitmap.
module_value(Row, Col, W, Bitmap) ->
    Index = Row * W + Col,
    <<_:Index, V:1, _/bitstring>> = Bitmap,
    V.
