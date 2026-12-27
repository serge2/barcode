-module(code128).

-export([
         encode/1,
         encode/2
        ]).

% https://en.wikipedia.org/wiki/Code_128
-define(CHARSET_A, " !\"#$%&'()*+,-./0123456789:;<=>?@ABCDEFGHIJKLMNOPQRSTUVWXYZ[\\]^_"++
                [0,1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19,20,21,22,23,24,25,26,27,28,29,30,31]).
%% Set B reads the printable ASCII, DEL included: its 96 values are 32..127.
-define(CHARSET_B, " !\"#$%&'()*+,-./0123456789:;<=>?@ABCDEFGHIJKLMNOPQRSTUVWXYZ[\\]^_`abcdefghijklmnopqrstuvwxyz{|}~"++
                [127]).
-define(CHARSET_C, "0123456789").
-define(VALUE,
        {
         2#11011001100, 2#11001101100, 2#11001100110, 2#10010011000, 2#10010001100,     % 0 - 4
         2#10001001100, 2#10011001000, 2#10011000100, 2#10001100100, 2#11001001000,     % 5 - 9
         2#11001000100, 2#11000100100, 2#10110011100, 2#10011011100, 2#10011001110,     % 10 - 14
         2#10111001100, 2#10011101100, 2#10011100110, 2#11001110010, 2#11001011100,     % 15 - 19
         2#11001001110, 2#11011100100, 2#11001110100, 2#11101101110, 2#11101001100,     % 20 - 24
         2#11100101100, 2#11100100110, 2#11101100100, 2#11100110100, 2#11100110010,     % 25 - 29
         2#11011011000, 2#11011000110, 2#11000110110, 2#10100011000, 2#10001011000,     % 30 - 34
         2#10001000110, 2#10110001000, 2#10001101000, 2#10001100010, 2#11010001000,     % 35 - 39
         2#11000101000, 2#11000100010, 2#10110111000, 2#10110001110, 2#10001101110,     % 40 - 44
         2#10111011000, 2#10111000110, 2#10001110110, 2#11101110110, 2#11010001110,     % 45 - 49
         2#11000101110, 2#11011101000, 2#11011100010, 2#11011101110, 2#11101011000,     % 50 - 54
         2#11101000110, 2#11100010110, 2#11101101000, 2#11101100010, 2#11100011010,     % 55 - 59
         2#11101111010, 2#11001000010, 2#11110001010, 2#10100110000, 2#10100001100,     % 60 - 64
         2#10010110000, 2#10010000110, 2#10000101100, 2#10000100110, 2#10110010000,     % 65 - 69
         2#10110000100, 2#10011010000, 2#10011000010, 2#10000110100, 2#10000110010,     % 70 - 74
         2#11000010010, 2#11001010000, 2#11110111010, 2#11000010100, 2#10001111010,     % 75 - 79
         2#10100111100, 2#10010111100, 2#10010011110, 2#10111100100, 2#10011110100,     % 80 - 84
         2#10011110010, 2#11110100100, 2#11110010100, 2#11110010010, 2#11011011110,     % 85 - 89
         2#11011110110, 2#11110110110, 2#10101111000, 2#10100011110, 2#10001011110,     % 90 - 94
         2#10111101000, 2#10111100010, 2#11110101000, 2#11110100010, 2#10111011110,     % 95 - 99
         2#10111101110, 2#11101011110, 2#11110101110                                    % 100 - 102
        }).

-define(VALUE_CODE_A, 101).
%% FNC4 is the symbol that lifts the data character which follows it into the
%% upper half of Latin-1: the character is read as the code set reads it and
%% 128 is added to it.  It takes the value the switch to the other code set
%% would have had — the one value of 100 and 101 which the set it is read in
%% does not already use for a switch: 101 in set A, where 100 is Code B, and
%% 100 in set B, where 101 is Code A.
-define(VALUE_FNC4_A, 101).
-define(VALUE_FNC4_B, 100).
-define(VALUE_CODE_B, 100).
-define(VALUE_CODE_C, 99).
%% Shift moves the single character which follows it into the other code set,
%% A into B or B into A, and the set of the text stays as it was (4.3.4.1 b).
-define(VALUE_SHIFT, 98).
%% FNC1 is the reserved character of the formats: the first character after the
%% start belongs to GS1, the second one to AIM, and from the third position on
%% it divides the fields of a message and is reported back as GS (appendix B).
-define(VALUE_FNC1, 102).
-define(GS, 29).
-define(VALUE_START_A, 103).
-define(VALUE_START_B, 104).
-define(VALUE_START_C, 105).

-define(CODE_A, <<2#11101011110:11>>).
-define(CODE_B, <<2#10111101110:11>>).
-define(CODE_C, <<2#10111011110:11>>).
-define(START_A, <<2#11010000100:11>>).
-define(START_B, <<2#11010010000:11>>).
-define(START_C, <<2#11010011100:11>>).
-define(STOP, <<2#1100011101011:13>>).

-define(MODE_A, 1).
-define(MODE_B, 2).
-define(MODE_C, 3).

-define(QUIET_ZONE_SIZE, 10).

%% The coder answers with one row of modules and the text it encoded; the
%% height, the colors and the human readable text are the business of
%% `code128_decor'.  The bytes of the text are read as ISO/IEC 8859-1 — the
%% Latin-1 code points, not UTF-8 — because that is the character set the
%% symbology reaches: the code sets carry the 128 characters of ASCII, and
%% FNC4 lifts the character which follows it into the upper half of Latin-1.
%% The whole of that half is reachable, 128..255, as the symbology says (4.1 a)
%% 2), 4.3.4.2 d) of GOST ISO/IEC 15417-2013): set A lifts 128..223 this way,
%% set B the 160..255 of appendix F.  So every byte of a binary is a character
%% of the symbology, and only a text which is not a binary, or an empty one,
%% is refused — the symbology has no symbol for no characters (4.2 c).
-spec encode(Text) -> {Width, Height, BarCodeBitmap, Info} | no_return() when
  Text :: binary(), Width :: pos_integer(),
  Height :: pos_integer(), BarCodeBitmap :: bitstring(), Info :: map().
encode(Text) when not is_binary(Text) ->
    error(incorrect_text);
encode(Text) ->
    encode(Text, #{}).

%% The settings of the coder.  `format' says which format the message follows
%% and, with it, which character the symbol carries after the start: `gs1' is
%% the format of GS1, where FNC1 holds the first position of the message
%% (appendix B, B.1), `{aim, Indicator}' is the format of AIM Global, where
%% FNC1 holds the second position and the indicator before it tells the
%% application apart (B.2).  A message of a format may carry GS between its
%% fields: the coder puts FNC1 in its place, and the decoder reports FNC1 back
%% as GS again (B.3).  `quiet_zone_size' is the width of the free band on each
%% hand, which the symbology gives as ten modules (4.4.2).
-spec encode(Text, Options) -> {Width, Height, BarCodeBitmap, Info} | no_return() when
  Text :: binary(), Options :: map(), Width :: pos_integer(),
  Height :: pos_integer(), BarCodeBitmap :: bitstring(), Info :: map().
encode(Text, _Options) when not is_binary(Text) ->
    error(incorrect_text);
encode(Text, Options) ->
    O = parse_options(Options),
    {Chars, TextOfSymbol, Modifier} = message(Text, maps:get(format, O)),
    Chars =/= [] orelse error(incorrect_text),
    Mode = choose_start_mode(Chars),
    Start = start_code(Mode),
    StartValue = start_value(Mode),
    Bitstring = loop(Mode, Chars, [StartValue], Start),
    Row = add_quiet_zone(Bitstring, maps:get(quiet_zone_size, O)),
    Width = bit_size(Row),
    Info = #{text => TextOfSymbol,
             symbology_identifier => "]C" ++ Modifier},
    {Width, 1, Row, Info}.

%%% ===================================================================
%%% The message and its format
%%% ===================================================================
%% The characters of the symbol, the text the decoder will report, and the
%% modifier of the identifier of the symbology (appendix C, table C.1).
message(Text, none) ->
    {binary_to_list(Text), Text, "0"};
message(Text, gs1) ->
    Fields = split_fields(Text),
    lists:all(fun(Field) -> Field =/= <<>> end, Fields)
        andalso Fields =/= []
        orelse error({invalid_message, empty_field}),
    is_ascii(Text) orelse error({invalid_character, high_byte(Text)}),
    {[fnc1 | join_fields(Fields)], Text, "1"};
message(Text, {aim, Indicator}) ->
    is_indicator(Indicator) orelse error({invalid_indicator, Indicator}),
    {binary_to_list(Indicator) ++ [fnc1 | binary_to_list(Text)],
     <<Indicator/binary, Text/binary>>, "2"}.

%% The message of GS1 is made of the characters of ISO/IEC 646: the format
%% reserves the extension symbol FNC4, which is the only way the symbology
%% reaches the upper half of Latin-1, and does not let an application use it.
%% A message of the AIM format stays a plain code 128, its indicator only
%% naming the application, and reaches the whole of Latin-1 as any other one.
is_ascii(Text) -> high_byte(Text) =:= 0.

high_byte(Text) ->
    case lists:dropwhile(fun(Byte) -> Byte < 128 end, binary_to_list(Text)) of
        [] -> 0;
        [Byte | _] -> Byte
    end.

%% The fields of a message of a format, divided by GS.
split_fields(Text) -> binary:split(Text, <<?GS>>, [global]).

%% Between the fields stands FNC1, which is what the symbology says of the
%% third and the following positions of the message (B.3).
join_fields([Field]) -> binary_to_list(Field);
join_fields([Field | Rest]) -> binary_to_list(Field) ++ [fnc1 | join_fields(Rest)].

%% B.2 names the characters the indicator may be made of: two digits, which
%% set C carries as one symbol, or one letter of either register.
is_indicator(<<C1, C2>>) when C1 >= $0, C1 =< $9, C2 >= $0, C2 =< $9 -> true;
is_indicator(<<C>>) when C >= $A, C =< $Z -> true;
is_indicator(<<C>>) when C >= $a, C =< $z -> true;
is_indicator(_Indicator) -> false.


%% FNC1 of the format: the character of the reserved position and the
%% separator of the fields, whichever of them it is here.
loop(Mode, [fnc1 | Rest], Values, BinAcc) ->
    Fnc1 = translate(?VALUE_FNC1),
    loop(Mode, Rest, [?VALUE_FNC1 | Values], <<BinAcc/bits, Fnc1:11>>);

loop(Mode, [Ch | Rest] = Chars, Values, BinAcc) when Mode == ?MODE_A; Mode == ?MODE_B->
    case is_mode_c_optimal(Chars) of
        true ->
            CodeSet = code_set(?MODE_C),
            Value = code_set_value(?MODE_C),
            loop(?MODE_C, Chars, [Value | Values], <<BinAcc/bits, CodeSet/bits>>);
        _ ->
            case high_value(Ch, Mode) of
                {ok, Fnc4Value, Value} ->
                    Run = high_run(Chars, Mode),
                    After = lists:nthtail(length(Run) - 1, Rest),
                    case length(Run) >= latch_need(After) of
                        true ->
                            {Bits, Vals} = latch(Run, Fnc4Value, After),
                            loop(Mode, After, Vals ++ Values, <<BinAcc/bits, Bits/bits>>);
                        false ->
                            loop(Mode, Rest, [Value, Fnc4Value | Values],
                                 <<BinAcc/bits, (translate(Fnc4Value)):11, (translate(Value)):11>>)
                    end;
                error ->
                    case value(Ch, mode_charset(Mode)) of
                        {ok, Value} ->
                            Code = translate(Value),
                            loop(Mode, Rest, [Value | Values], <<BinAcc/bits, Code:11>>);
                        error ->
                            switch_mode(Mode, Chars, Values, BinAcc)
                    end
            end
    end;

loop(?MODE_C, [Ch1, Ch2 | Rest] = Chars, Values, BinAcc) ->
    case {value(Ch1, ?CHARSET_C), value(Ch2, ?CHARSET_C)} of
        {{ok, Value1}, {ok, Value2}} ->
            Value = Value1 * 10 + Value2,
            Code = translate(Value),
            loop(?MODE_C, Rest, [Value | Values], <<BinAcc/bits, Code:11>>);
        _ ->
            switch_mode(?MODE_C, Chars, Values, BinAcc)
    end;

loop(?MODE_C, [_] = Chars, Values, BinAcc) ->
    switch_mode(?MODE_C, Chars, Values, BinAcc);

loop(_, [], Values, BinAcc) ->
    CheckSum = calc_check_sum(lists:reverse(Values)),
    CheckSumCode = translate(CheckSum),
    <<BinAcc/bits, CheckSumCode:11, ?STOP/bits>>.



%% The code set the symbol starts in.  A text opening on a character of the
%% upper half of Latin-1 opens in the set which reaches it: set B reads the
%% 160..255 of appendix F, set A the controls 128..159, which set B does not
%% read at all.  Of the two remaining rules of appendix E, 1 a) and b) give set
%% C to a text of two digits or to one opening on four digits or more; of the
%% two sets left, the one which reads more of the leading characters is taken,
%% set B at an equal number, since it reads the printable characters the text
%% is usually made of.
%% The indicator of the AIM format stands before FNC1 and is two digits, which
%% set C carries as one symbol, or one letter, which it does not.
choose_start_mode([C1, C2, fnc1 | _]) when C1 >= $0, C1 =< $9, C2 >= $0, C2 =< $9 ->
    ?MODE_C;
choose_start_mode([Ch | _]) when Ch >= 160 -> ?MODE_B;
choose_start_mode([Ch | _]) when Ch >= 128 -> ?MODE_A;
choose_start_mode(Chars) ->
    Length = length(Chars),
    DigitsNum = calc_chars(Chars, ?CHARSET_C),
    if DigitsNum == 2 andalso Length == 2 -> ?MODE_C;
       DigitsNum >= 4 -> ?MODE_C;
       true -> pick_mode(Chars)
    end.

%% The set to read a text with, once set C is out of the question.
pick_mode(Chars) ->
    ModACharsNum = calc_chars(Chars, ?CHARSET_A),
    ModBCharsNum = calc_chars(Chars, ?CHARSET_B),
    if ModBCharsNum >= ModACharsNum -> ?MODE_B; true -> ?MODE_A end.


choose_next_mode(?MODE_A, _Chars) -> ?MODE_B;
choose_next_mode(?MODE_B, _Chars) -> ?MODE_A;
choose_next_mode(?MODE_C, Chars) -> pick_mode(Chars).


%% The pair of symbols which lifts a character into the upper half of Latin-1:
%% FNC4 and the data character the current code set reads 128 lower.  The
%% value of that character is the place it has in the table of the set, so a
%% set which does not read it at all answers with `error' and the character is
%% left to the other one: set A reads the 128..223 this way, set B the whole
%% 160..255 of appendix F.
-spec high_value(non_neg_integer(), pos_integer()) ->
        {ok, pos_integer(), non_neg_integer()} | error.
high_value(Ch, Mode) when Ch >= 128, Ch =< 255 ->
    case value(Ch - 128, mode_charset(Mode)) of
        {ok, Value} -> {ok, fnc4_value(Mode), Value};
        error -> error
    end;
high_value(_Ch, _Mode) ->
    error.

fnc4_value(?MODE_A) -> ?VALUE_FNC4_A;
fnc4_value(?MODE_B) -> ?VALUE_FNC4_B.

%% A run of characters of the upper half can be lifted one by one, FNC4 before
%% every one of them, or once for all of them: the symbology says that two FNC4
%% in a row add 128 to the value of every following character until the next
%% pair of them or the end of the symbol (4.3.4.2 d)).  The pair is worth its
%% price only when the run is long enough to pay for it — three characters at
%% the end of the text, where nothing closes the latch, five in the middle,
%% where the closing pair has to stand as well.
high_run(Chars, Mode) -> high_run(Chars, Mode, []).
high_run([Ch | Rest], Mode, Acc) when is_integer(Ch) ->
    case value(Ch - 128, mode_charset(Mode)) of
        {ok, Value} -> high_run(Rest, Mode, [Value | Acc]);
        error -> lists:reverse(Acc)
    end;
high_run(_Chars, _Mode, Acc) -> lists:reverse(Acc).

latch_need([]) -> 3;
latch_need(_Chars) -> 5.

%% The latched run: the pair which opens it, the characters the set reads 128
%% lower, and the pair which closes it when the text goes on.
latch(Run, Fnc4Value, []) ->
    {latch_bits(Run, Fnc4Value, false),
     lists:reverse(Run) ++ [Fnc4Value, Fnc4Value]};
latch(Run, Fnc4Value, _Rest) ->
    {latch_bits(Run, Fnc4Value, true),
     [Fnc4Value, Fnc4Value] ++ lists:reverse(Run) ++ [Fnc4Value, Fnc4Value]}.

latch_bits(Run, Fnc4Value, Closed) ->
    Fnc4 = translate(Fnc4Value),
    Opened = <<Fnc4:11, Fnc4:11>>,
    Bits = lists:foldl(fun(Value, Acc) ->
                              <<Acc/bits, (translate(Value)):11>>
                      end, Opened, Run),
    case Closed of
        true -> <<Bits/bits, Fnc4:11, Fnc4:11>>;
        false -> Bits
    end.

%% The symbol which moves the text to another code set: either the switch of
%% the set, which stands for the rest of the text, or Shift, which moves the
%% single character after it and leaves the set the text was in (4.3.4.1 b).
%% Shift is the cheaper of the two when the character following the moved one
%% is read by the set the text stays in — the switch would have to be paid
%% back, which is what the rules of appendix E, 4 a) and 5 a), count.
switch_mode(Mode, [Ch | Rest] = Chars, Values, BinAcc) when Mode == ?MODE_A;
                                                            Mode == ?MODE_B ->
    NextMode = choose_next_mode(Mode, Chars),
    case {value(Ch, mode_charset(NextMode)), stays_in(Mode, Rest)} of
        {{ok, Value}, true} ->
            Shift = translate(?VALUE_SHIFT),
            loop(Mode, Rest, [Value, ?VALUE_SHIFT | Values],
                 <<BinAcc/bits, Shift:11, (translate(Value)):11>>);
        _ ->
            CodeSet = code_set(NextMode),
            Value = code_set_value(NextMode),
            loop(NextMode, Chars, [Value | Values], <<BinAcc/bits, CodeSet/bits>>)
    end;

switch_mode(Mode, Chars, Values, BinAcc) ->
    NextMode = choose_next_mode(Mode, Chars),
    CodeSet = code_set(NextMode),
    Value = code_set_value(NextMode),
    loop(NextMode, Chars, [Value | Values], <<BinAcc/bits, CodeSet/bits>>).

%% Whether the rest of the text is read by the set the text is in: its first
%% character, taken as it is or lifted by FNC4.
stays_in(_Mode, []) -> false;
stays_in(Mode, [Ch | _]) ->
    value(Ch, mode_charset(Mode)) =/= error orelse high_value(Ch, Mode) =/= error.

-spec is_mode_c_optimal(Chars :: list(integer())) -> boolean().
%% A run of digits is worth set C from four of them on, as the rules of
%% appendix E of the symbology say: an even run is opened by the switch to set
%% C standing before its first digit, an odd run by the switch standing after
%% the first digit, that digit being read by the set the text is in.  The odd
%% run needs no special step here: the first digit is left to the current set,
%% and the run which follows it is even and is caught on the next turn.
is_mode_c_optimal(Chars) ->
    case calc_chars(Chars, ?CHARSET_C) of
        N when N >= 4, N rem 2 == 0 -> true;
        _ -> false
    end.


calc_chars(Chars, CharSet) ->
    calc_chars(Chars, CharSet, 0).

calc_chars([Ch | Chars], CharSet, Acc) ->
    case is_member(Ch, CharSet) of
        true -> calc_chars(Chars, CharSet, Acc + 1);
        _ -> Acc
    end;
calc_chars([], _CharSet, Acc) -> Acc.

start_code(?MODE_A) -> ?START_A;
start_code(?MODE_B) -> ?START_B;
start_code(?MODE_C) -> ?START_C.

code_set(?MODE_A) -> ?CODE_A;
code_set(?MODE_B) -> ?CODE_B;
code_set(?MODE_C) -> ?CODE_C.

start_value(?MODE_A) -> ?VALUE_START_A;
start_value(?MODE_B) -> ?VALUE_START_B;
start_value(?MODE_C) -> ?VALUE_START_C.

code_set_value(?MODE_A) -> ?VALUE_CODE_A;
code_set_value(?MODE_B) -> ?VALUE_CODE_B;
code_set_value(?MODE_C) -> ?VALUE_CODE_C.

mode_charset(?MODE_A) -> ?CHARSET_A;
mode_charset(?MODE_B) -> ?CHARSET_B.


calc_check_sum([StartValue | Values]) ->
    {_, Sum} = lists:foldl(fun(Value, {I, Sum}) ->
                                  {I + 1, Sum + I * Value}
                           end, {1, StartValue}, Values),
    Sum rem 103.



-spec value(Char :: integer(), CharSet :: list(integer())) -> {ok, Value :: non_neg_integer()} | error.
value(Char, CharSet) ->
    value(Char, CharSet, 0).

value(Char, [Ch | Rest], Pos) ->
    if Char == Ch -> {ok, Pos};
       true -> value(Char, Rest, Pos + 1)
    end;
value(_Char, [], _Pos) -> error.


-spec translate(Value :: integer()) -> BitCode :: non_neg_integer().
translate(Value) ->
    element(Value + 1, ?VALUE).

-spec is_member(Char :: integer(), CharSet :: list(integer())) -> boolean().
is_member(Char, CharSet) ->
    lists:member(Char, CharSet).

options() ->
    #{format => none, quiet_zone_size => ?QUIET_ZONE_SIZE}.

parse_options(Options) ->
    maps:fold(fun check_option/3, options(), Options).

check_option(format, none, Acc) ->
    Acc#{format => none};
check_option(format, gs1, Acc) ->
    Acc#{format => gs1};
check_option(format, {aim, Indicator}, Acc) when is_binary(Indicator) ->
    Acc#{format => {aim, Indicator}};
%% The free band on each hand is a setting, but the symbology gives its least
%% width: ten modules of the narrowest bar (4.4.2).
check_option(quiet_zone_size, Size, Acc) when is_integer(Size), Size >= ?QUIET_ZONE_SIZE ->
    Acc#{quiet_zone_size => Size};
check_option(Option, _Value, _Acc) ->
    error({invalid_option, Option}).


-spec add_quiet_zone(bitstring(), non_neg_integer()) -> bitstring().
add_quiet_zone(BarCodeData, QuietZoneSize) ->
    <<0:QuietZoneSize, BarCodeData/bits, 0:QuietZoneSize>>.

