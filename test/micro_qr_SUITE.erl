-module(micro_qr_SUITE).

%% The contract of the coder: what it settles on for a text, and what the
%% picture it answers with holds.  The picture is read back the way a
%% reader reads it — the format information, the mask, the zigzag of the
%% codewords — because that is the only promise the symbology makes: a
%% symbol drawn by this coder must give its text back.

-include_lib("stdlib/include/assert.hrl").

-export([all/0, suite/0,
         init_per_suite/1, end_per_suite/1,
         init_per_testcase/2, end_per_testcase/2]).

-export([the_symbol_is_a_map/1,
         the_quiet_zone_is_two_modules/1,
         the_smallest_version_holds_the_text/1,
         the_level_is_the_strongest_of_the_version/1,
         the_level_can_be_asked_for/1,
         the_narrowest_mode_is_chosen/1,
         the_finder_pattern_stands_in_the_corner/1,
         the_timing_patterns_run_along_the_edges/1,
         the_format_information_names_the_symbol/1,
         the_text_reads_back/1,
         the_square_block_holds_four_modules/1,
         the_four_bit_word_of_a_pad_is_light/1,
         the_room_left_of_a_full_symbol_takes_a_pad_word/1,
         too_much_data/1,
         an_unusable_level/1,
         invalid_option/1,
         incorrect_text/1]).

-spec all() -> [atom()].
all() -> [the_symbol_is_a_map,
          the_quiet_zone_is_two_modules,
          the_smallest_version_holds_the_text,
          the_level_is_the_strongest_of_the_version,
          the_level_can_be_asked_for,
          the_narrowest_mode_is_chosen,
          the_finder_pattern_stands_in_the_corner,
          the_timing_patterns_run_along_the_edges,
          the_format_information_names_the_symbol,
          the_text_reads_back,
          the_square_block_holds_four_modules,
          the_four_bit_word_of_a_pad_is_light,
          the_room_left_of_a_full_symbol_takes_a_pad_word,
          too_much_data,
          an_unusable_level,
          invalid_option,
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

-spec end_per_testcase(atom(), [tuple()]) -> term().
end_per_testcase(_Case, _Config) ->
    ok.

%%% ===================================================================
%%% The shape of the answer
%%% ===================================================================

the_symbol_is_a_map(_Config) ->
    Symbol = micro_qr:encode(<<"12345">>),
    ?assert(is_map(Symbol)),
    #{width := Width, height := Height, bitmap := Bitmap, info := Info} = Symbol,
    ?assertEqual(Width, Height),
    ?assertEqual(Width * Height, bit_size(Bitmap)),
    ?assert(is_map(Info)),
    #{version := m1, ecc_level := none, mask := Mask, modules := 11,
      quiet_zone := 2, size := Width, recovery := Recovery} = Info,
    ?assert(Mask >= 0 andalso Mask =< 3),
    ?assertEqual(8, Recovery).

the_quiet_zone_is_two_modules(_Config) ->
    #{width := Plain} = micro_qr:encode(<<"12345">>),
    ?assertEqual(11 + 2 * 2, Plain),
    #{width := Wide, info := Info} = micro_qr:encode(<<"12345">>, #{quiet_zone => 4}),
    ?assertEqual(11 + 2 * 4, Wide),
    ?assertEqual(4, maps:get(quiet_zone, Info)).

%%% ===================================================================
%%% What the coder settles on
%%% ===================================================================

the_smallest_version_holds_the_text(_Config) ->
    %% The capacities of table 9 in the mode the text falls into: five digits
    %% close version M1, eight digits need M2, twelve need M3.
    lists:foreach(fun({Text, Version}) ->
        #{info := Info} = micro_qr:encode(Text),
        ?assertEqual(Version, maps:get(version, Info))
    end, [{<<"12345">>, m1}, {<<"01234567">>, m2}, {<<"123456789012">>, m3}]).

the_level_is_the_strongest_of_the_version(_Config) ->
    %% M1 has no level at all, M2 and M3 stop at M, M4 reaches Q.
    lists:foreach(fun({Text, {Version, Level}}) ->
        #{info := Info} = micro_qr:encode(Text),
        ?assertEqual({Version, Level}, {maps:get(version, Info), maps:get(ecc_level, Info)})
    end, [{<<"1">>, {m1, none}},
          {<<"01234567">>, {m2, m}},
          {<<"123456789012">>, {m3, m}},
          {<<"12345678901234567890123456789">>, {m4, m}}]).

the_level_can_be_asked_for(_Config) ->
    lists:foreach(fun(Level) ->
        #{info := Info} = micro_qr:encode(<<"01234567">>, #{ecc_level => Level}),
        ?assertEqual(Level, maps:get(ecc_level, Info))
    end, [l, m]),
    #{info := Info} = micro_qr:encode(<<"12345">>, #{version => m1}),
    ?assertEqual(m1, maps:get(version, Info)),
    #{info := Info2} = micro_qr:encode(<<"1">>, #{version => m4, ecc_level => q}),
    ?assertEqual({m4, q}, {maps:get(version, Info2), maps:get(ecc_level, Info2)}).

the_narrowest_mode_is_chosen(_Config) ->
    %% The mode is not named in the answer, but it is what decides the size:
    %% the same eleven characters are eleven bytes, seven alphanumeric ones
    %% and cannot be digits at all.
    ?assertEqual(m3, version_of(<<"Micro QR!">>)),
    ?assertEqual(m3, version_of(<<"HELLO WORLD">>)),
    ?assertEqual(m1, version_of(<<"12345">>)).

version_of(Text) ->
    maps:get(version, maps:get(info, micro_qr:encode(Text))).

%%% ===================================================================
%%% The modules of the symbology
%%% ===================================================================

the_finder_pattern_stands_in_the_corner(_Config) ->
    Grid = grid(micro_qr:encode(<<"12345">>)),
    ?assertEqual([1, 1, 1, 1, 1, 1, 1], row(Grid, 0, 0, 7)),
    ?assertEqual([1, 0, 0, 0, 0, 0, 1], row(Grid, 1, 0, 7)),
    ?assertEqual([1, 0, 1, 1, 1, 0, 1], row(Grid, 2, 0, 7)),
    %% The light separator between the finder and the coding area, 6.3.4.
    ?assertEqual(lists:duplicate(8, 0), row(Grid, 7, 0, 8)),
    ?assertEqual(lists:duplicate(7, 0), column(Grid, 7, 0, 7)).

the_timing_patterns_run_along_the_edges(_Config) ->
    #{info := #{modules := Modules}} = micro_qr:encode(<<"123456789012345678901234567890">>),
    Grid = grid(micro_qr:encode(<<"123456789012345678901234567890">>)),
    ?assertEqual(17, Modules),
    %% The top row is the finder, its light separator, and the timing
    %% pattern from there to the right edge; the left column is the same
    %% turned over (6.3.5).
    ?assertEqual([1, 1, 1, 1, 1, 1, 1, 0, 1, 0, 1, 0, 1, 0, 1, 0, 1],
                 row(Grid, 0, 0, Modules)),
    ?assertEqual([1, 1, 1, 1, 1, 1, 1, 0, 1, 0, 1, 0, 1, 0, 1, 0, 1],
                 column(Grid, 0, 0, Modules)).

the_format_information_names_the_symbol(_Config) ->
    lists:foreach(fun(Text) ->
        Symbol = micro_qr:encode(Text),
        #{info := Info} = Symbol,
        Grid = grid(Symbol),
        Bits = format_bits(Grid),
        %% The fifteen bits are the number of the symbol, the pointer to the
        %% mask and the ten correction bits of the BCH code, all of them
        %% covered by the fixed mask of 7.9.2.
        Value = lists:foldl(fun(Bit, Acc) -> Acc * 2 + Bit end, 0, Bits),
        Data = Value bxor 2#100010001000101,
        ?assertEqual(0, remainder(Data)),
        Number = Data bsr 10 bsr 2,
        Mask = (Data bsr 10) band 3,
        ?assertEqual(Mask, maps:get(mask, Info)),
        ?assertEqual(symbol_number(maps:get(version, Info), maps:get(ecc_level, Info)),
                     Number)
    end, [<<"1">>, <<"12345">>, <<"01234567">>, <<"HELLO WORLD">>, <<"abc">>]).

symbol_number(m1, none) -> 0;
symbol_number(m2, l) -> 1;
symbol_number(m2, m) -> 2;
symbol_number(m3, l) -> 3;
symbol_number(m3, m) -> 4;
symbol_number(m4, l) -> 5;
symbol_number(m4, m) -> 6;
symbol_number(m4, q) -> 7.

%%% ===================================================================
%%% The symbol read back
%%% ===================================================================

the_text_reads_back(_Config) ->
    Texts = [<<"1">>, <<"12345">>, <<"01234567">>, <<"123456789012">>,
             <<"A">>, <<"AB12">>, <<"$1,00">>, <<"HELLO WORLD">>, <<"Micro QR">>,
             <<"12345678901234567890123456789">>,
             <<"a">>, <<"abc def">>],
    lists:foreach(fun(Text) ->
        ?assertEqual(Text, read(micro_qr:encode(Text)))
    end, Texts),
    %% The same texts once more, with the version and the level named.
    lists:foreach(fun({Text, Options}) ->
        ?assertEqual(Text, read(micro_qr:encode(Text, Options)))
    end, [{<<"12345">>, #{version => m1}},
          {<<"1">>, #{version => m4, ecc_level => q}},
          {<<"01234567">>, #{version => m4, ecc_level => l}},
          {<<"HELLO WORLD">>, #{ecc_level => l}},
          {<<"Micro QR">>, #{ecc_level => l}},
          {<<"Micro QR">>, #{version => m4, ecc_level => q}},
          {<<"Micro QR!">>, #{version => m4, ecc_level => q}},
          {<<"abcdefghi">>, #{version => m4, ecc_level => q}}]).

the_square_block_holds_four_modules(_Config) ->
    %% Three of the eight symbols place one codeword in a square of 2 x 2
    %% modules rather than the usual two columns of four (7.7.3), so those
    %% symbols hold four modules less than eight per codeword: M1 gives 36
    %% places to its five words and M3 132 to its seventeen, while M2 and
    %% M4 keep the plain count.
    lists:foreach(fun({Modules, Words, Places}) ->
        Positions = [{X, Y} || {X, Y} <- zigzag(Modules),
                               not function_module(X, Y, Modules)],
        ?assertEqual(Places, length(Positions)),
        ?assertEqual(Words * 8 - Places, case Modules of
                                             11 -> 4; 15 -> 4; _ -> 0
                                         end)
    end, [{11, 5, 36}, {13, 10, 80}, {15, 17, 132}, {17, 24, 192}]),
    lists:foreach(fun(Text) ->
        ?assertEqual(Text, read(micro_qr:encode(Text)))
    end, [<<"12345">>, <<"01234567">>, <<"123456789012">>]).

%% Where the padding reaches the four-bit word of the square block, that word
%% reads as zeros rather than as the half of a pad codeword (7.4.10).
the_four_bit_word_of_a_pad_is_light(_Config) ->
    lists:foreach(fun({Text, Version, Level, Square}) ->
        Symbol = micro_qr:encode(Text, #{version => Version, ecc_level => Level}),
        #{info := #{modules := Modules}} = Symbol,
        {_, Rows} = Grid = grid(Symbol),
        Data = (lists:foldl(fun(Bit, Acc) -> Acc * 2 + Bit end, 0, format_bits(Grid)))
               bxor 2#100010001000101,
        Mask = (Data bsr 10) band 3,
        Words = codewords(Rows, Modules, Mask, Version, Level),
        ?assertEqual(0, lists:nth(Square, Words))
    end, [{<<"HELLO WORLD">>, m3, l, 11}, {<<"12">>, m1, none, 3}]).


%% Where the terminator does not fit and the room left is a whole codeword,
%% 7.4.10 asks for the pad pattern rather than for zeros: the message does not
%% fill the capacity of the version, so a codeword of 11101100 closes it.  Some
%% readers expect zeros here and refuse such a symbol; the standard does not.
the_room_left_of_a_full_symbol_takes_a_pad_word(_Config) ->
    lists:foreach(fun({Text, Version, Level, Word}) ->
        Symbol = micro_qr:encode(Text, #{version => Version, ecc_level => Level}),
        #{info := #{modules := Modules}} = Symbol,
        {_, Rows} = Grid = grid(Symbol),
        Data = (lists:foldl(fun(Bit, Acc) -> Acc * 2 + Bit end, 0, format_bits(Grid)))
               bxor 2#100010001000101,
        Mask = (Data bsr 10) band 3,
        Words = codewords(Rows, Modules, Mask, Version, Level),
        ?assertEqual(16#EC, lists:nth(Word, Words))
    end, [{<<"Micro QR">>, m4, q, 10}]).


%%% ===================================================================
%%% The errors
%%% ===================================================================

too_much_data(_Config) ->
    ?assertError({too_much_data, m4, auto}, micro_qr:encode(<<"123456789012345678901234567890123456789012345678901">>)),
    ?assertError({too_much_data, m1, auto}, micro_qr:encode(<<"1234567">>, #{version => m1})),
    ?assertError({too_much_data, m2, m}, micro_qr:encode(<<"123456789012">>,
                                                         #{version => m2, ecc_level => m})).

an_unusable_level(_Config) ->
    %% Version M1 has no level, and no version but M4 reaches Q.
    ?assertError({too_much_data, m1, l}, micro_qr:encode(<<"1">>, #{version => m1, ecc_level => l})),
    ?assertError({too_much_data, m2, q}, micro_qr:encode(<<"1">>, #{version => m2, ecc_level => q})),
    ?assertError({too_much_data, m4, q}, micro_qr:encode(<<"123456789012345678901234567890123456789012345678901">>,
                                                         #{ecc_level => q})).

invalid_option(_Config) ->
    lists:foreach(fun(Options) ->
        ?assertError({invalid_option, _, _}, micro_qr:encode(<<"12345">>, Options))
    end, [#{version => m5}, #{ecc_level => h}, #{quiet_zone => 1},
          #{quiet_zone => -1}, #{quiet_zone => 2.5}, #{mask => 1},
          #{scale => 2}]),
    ?assertError({invalid_options, _}, micro_qr:encode(<<"12345">>, [#{quiet_zone => 4}])).

incorrect_text(_Config) ->
    ?assertError(incorrect_text, micro_qr:encode(<<>>)),
    ?assertError(incorrect_text, micro_qr:encode("12345")).

%%% ===================================================================
%%% The reader the tests answer with
%%% ===================================================================

%% The rows of the modules of a symbol, without its quiet zone: the row
%% number first, so that a test can name a row of the symbology by it.
-spec grid(micro_qr:symbol()) -> {pos_integer(), [tuple()]}.
grid(#{bitmap := Bitmap, info := #{size := Size, modules := Modules,
                                   quiet_zone := Quiet}}) ->
    Bits = [B || <<B:1>> <= Bitmap],
    {Modules, [list_to_tuple(lists:sublist(lists:nthtail((Quiet + Y) * Size + Quiet, Bits),
                                           Modules))
               || Y <- lists:seq(0, Modules - 1)]}.

row({Modules, Rows}, Y, From, To) ->
    [element(X + 1, lists:nth(Y + 1, Rows)) || X <- lists:seq(From, To - 1),
     X < Modules].

column({Modules, Rows}, X, From, To) ->
    [element(X + 1, lists:nth(Y + 1, Rows)) || Y <- lists:seq(From, To - 1),
     Y < Modules].

%% The fifteen modules of the format information, from the most significant
%% bit to the least (7.9.2, figure 25).
format_bits({_, Rows}) ->
    [element(X + 1, lists:nth(9, Rows)) || X <- lists:seq(1, 8)] ++
    [element(9, lists:nth(Y + 1, Rows)) || Y <- lists:seq(7, 1, -1)].

remainder(Value) ->
    remainder(Value, 4).

remainder(Value, Step) when Step < 0 ->
    Value;
remainder(Value, Step) ->
    case Value band (1 bsl (10 + Step)) of
        0 -> remainder(Value, Step - 1);
        _ -> remainder(Value bxor (2#10100110111 bsl Step), Step - 1)
    end.

%% The text of a symbol, read the way a reader reads it.
-spec read(micro_qr:symbol()) -> binary().
read(Symbol) ->
    #{info := #{modules := Modules}} = Symbol,
    {_, Rows} = Grid = grid(Symbol),
    Value = lists:foldl(fun(Bit, Acc) -> Acc * 2 + Bit end, 0, format_bits(Grid)),
    Data = Value bxor 2#100010001000101,
    Number = Data bsr 12,
    Mask = (Data bsr 10) band 3,
    {Version, Level} = level_of(Number),
    Words = codewords(Rows, Modules, Mask, Version, Level),
    Bits = << <<(Word):8>> || Word <- Words >>,
    decode_stream(Version, Level, Bits).

level_of(0) -> {m1, none};
level_of(1) -> {m2, l};
level_of(2) -> {m2, m};
level_of(3) -> {m3, l};
level_of(4) -> {m3, m};
level_of(5) -> {m4, l};
level_of(6) -> {m4, m};
level_of(7) -> {m4, q}.

%% The codewords of the symbol in the order they stand: the columns two
%% modules wide, from the lower right corner, with the functional patterns
%% left out and the mask taken off.
codewords(Rows, Modules, Mask, Version, Level) ->
    Positions = [{X, Y} || {X, Y} <- zigzag(Modules),
                           not function_module(X, Y, Modules)],
    Bits = [element(X + 1, lists:nth(Y + 1, Rows)) bxor mask_bit(Mask, Y, X)
            || {X, Y} <- Positions],
    words(Bits, square_block(Version, Level), 1, [], 0).

words([], _Square, _Number, Acc, _Some) ->
    lists:reverse(Acc);
words(Bits, Square, Number, Acc, Some) ->
    Width = case Number of
                Square -> 4;
                _ -> 8
            end,
    {Take, Rest} = lists:split(min(Width, length(Bits)), Bits),
    Value = case Width =:= 4 andalso length(Take) =:= 4 of
                true -> lists:foldl(fun(B, A) -> A * 2 + B end, 0, Take) * 16;
                false -> lists:foldl(fun(B, A) -> A * 2 + B end, 0, Take)
            end,
    case length(Take) of
        N when N > 0 -> words(Rest, Square, Number + 1, [Value | Acc], Some + N);
        0 -> lists:reverse(Acc)
    end.

square_block(m1, none) -> 3;
square_block(m3, l) -> 11;
square_block(m3, m) -> 9;
square_block(_, _) -> undefined.

function_module(X, Y, _Modules) ->
    (X =< 7 andalso Y =< 7) orelse Y =:= 0 orelse X =:= 0 orelse
    (Y =:= 8 andalso X >= 1 andalso X =< 8) orelse
    (X =:= 8 andalso Y >= 1 andalso Y =< 7).

zigzag(Modules) ->
    lists:flatmap(fun({X, Up}) -> pair(Modules, X, Up) end,
                  pairs(Modules, Modules - 1, true, [])).

pairs(_Modules, X, _Up, Acc) when X < 1 ->
    lists:reverse(Acc);
pairs(Modules, X, Up, Acc) ->
    pairs(Modules, X - 2, not Up, [{X, Up} | Acc]).

pair(Modules, X, true) ->
    [{C, Y} || Y <- lists:seq(Modules - 1, 0, -1), C <- [X, X - 1]];
pair(Modules, X, false) ->
    [{C, Y} || Y <- lists:seq(0, Modules - 1), C <- [X, X - 1]].

mask_bit(0, I, _J) -> bool2int(I rem 2 =:= 0);
mask_bit(1, I, J) -> bool2int(((I div 2) + (J div 3)) rem 2 =:= 0);
mask_bit(2, I, J) -> bool2int(((I * J) rem 2 + (I * J) rem 3) rem 2 =:= 0);
mask_bit(3, I, J) -> bool2int((((I + J) rem 2) + ((I * J) rem 3)) rem 2 =:= 0).

bool2int(true) -> 1;
bool2int(false) -> 0.

%% The stream of the data codewords: the indicator of the mode where the
%% version has one, the count of the characters, and the characters.
decode_stream(m1, _Level, Bits) ->
    %% Version M1 has no indicator of the mode: its data is numeric, and the
    %% stream opens with the count of the digits.
    <<Length:3, Payload/bitstring>> = Bits,
    decode_numeric(Payload, Length);
decode_stream(Version, _Level, Bits) ->
    Indicator = case Version of
                    m2 -> 1;
                    m3 -> 2;
                    m4 -> 3
                end,
    <<Mode:Indicator, Rest/bitstring>> = Bits,
    Count = count_bits(Mode, Version),
    <<Length:Count, Payload/bitstring>> = Rest,
    case Mode of
        0 -> decode_numeric(Payload, Length);
        1 -> decode_alphanumeric(Payload, Length);
        2 -> <<Bytes:Length/binary-unit:8, _/bitstring>> = Payload,
            Bytes
    end.

count_bits(0, m2) -> 4;
count_bits(0, m3) -> 5;
count_bits(0, m4) -> 6;
count_bits(1, m2) -> 3;
count_bits(1, m3) -> 4;
count_bits(1, m4) -> 5;
count_bits(2, m3) -> 4;
count_bits(2, m4) -> 5.

decode_numeric(Bits, Length) ->
    list_to_binary(numeric_digits(Bits, Length)).

numeric_digits(_Bits, 0) ->
    [];
numeric_digits(Bits, Length) when Length >= 3 ->
    <<Value:10, Rest/bitstring>> = Bits,
    three(Value) ++ numeric_digits(Rest, Length - 3);
numeric_digits(Bits, 2) ->
    <<Value:7, _/bitstring>> = Bits,
    two(Value);
numeric_digits(Bits, 1) ->
    <<Value:4, _/bitstring>> = Bits,
    integer_to_list(Value).

three(Value) ->
    [$0 + Value div 100, $0 + (Value div 10) rem 10, $0 + Value rem 10].

two(Value) ->
    [$0 + Value div 10, $0 + Value rem 10].

decode_alphanumeric(Bits, Length) ->
    characters(Bits, Length, []).

characters(_Bits, 0, Acc) ->
    list_to_binary(lists:reverse(Acc));
characters(Bits, Length, Acc) when Length >= 2 ->
    <<Value:11, Rest/bitstring>> = Bits,
    characters(Rest, Length - 2,
               [alphanumeric_char(Value rem 45), alphanumeric_char(Value div 45) | Acc]);
characters(Bits, 1, Acc) ->
    <<Value:6, _/bitstring>> = Bits,
    characters(<<>>, 0, [alphanumeric_char(Value) | Acc]).

alphanumeric_char(Value) when Value < 10 -> $0 + Value;
alphanumeric_char(Value) when Value < 36 -> $A + Value - 10;
alphanumeric_char(36) -> $ ;
alphanumeric_char(37) -> $$;
alphanumeric_char(38) -> $%;
alphanumeric_char(39) -> $*;
alphanumeric_char(40) -> $+;
alphanumeric_char(41) -> $-;
alphanumeric_char(42) -> $.;
alphanumeric_char(43) -> $/;
alphanumeric_char(44) -> $:.
