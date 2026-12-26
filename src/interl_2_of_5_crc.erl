-module(interl_2_of_5_crc).

-export([
         encode/1
        ]).

-define(CHARSET, "0123456789").
-define(SCHEMA,
        {
         [n,n,w,w,n],             % n = 1bit w = 3bit
         [w,n,n,n,w],
         [n,w,n,n,w],
         [w,w,n,n,n],
         [n,n,w,n,w],
         [w,n,w,n,n],
         [n,w,w,n,n],
         [n,n,n,w,w],
         [w,n,n,w,n],
         [n,w,n,w,n]
        }).
-define(START_SCHEMA, [n,n,n,n]).
-define(STOP_SCHEMA,  [w,n,n]).

%% The quiet zone of the symbology, in modules, on each hand of the bars.
-define(QUIET_ZONE_SIZE, 10).

%% The coder answers with one row of modules, the text it encoded with the
%% check digit appended, and the height is left to `interl_2_of_5_crc_decor'.
-spec encode(Text) -> {Width, Height, BarCodeBitmap, Info} | no_return() when
  Text :: binary(), Width :: pos_integer(),
  Height :: pos_integer(), BarCodeBitmap :: bitstring(), Info :: map().
encode(Text) ->
    Chars = string:to_graphemes(Text),
    length(Chars) >= 1 orelse error(incorrect_text),
    lists:all(fun(Ch) -> is_member(Ch, ?CHARSET) end, Chars) orelse error(incorrect_text),
    PadChars = if length(Chars) rem 2 == 1 -> Chars;
                  true -> [$0 | Chars]
               end,
    Bitstring = loop(PadChars, [], gen_code(?START_SCHEMA)),
    Width = bit_size(Bitstring),
    {Width, 1, Bitstring, #{text => text_with_check(Chars)}}.

loop([Ch1, Ch2 | Rest], Values, BinAcc) ->
    Value1 = value(Ch1, ?CHARSET),
    Value2 = value(Ch2, ?CHARSET),
    Schema1 = translate(Value1),
    Schema2 = translate(Value2),
    CodeBits = gen_code(merge_schemas(Schema1, Schema2)),
    loop(Rest, [Value2, Value1 | Values], <<BinAcc/bits, CodeBits/bits>>);

loop([Ch1] = _Chars, Values, BinAcc) ->
    Value1 = value(Ch1, ?CHARSET),
    NewValues = [Value1 | Values],
    CheckSum = calc_check_sum(NewValues),
    Schema1 = translate(Value1),
    Schema2 = translate(CheckSum),
    CodeBits = gen_code(merge_schemas(Schema1, Schema2)),
    add_quiet_zone(<<BinAcc/bits, CodeBits/bits, (gen_code(?STOP_SCHEMA))/bits>>, ?QUIET_ZONE_SIZE).


merge_schemas(Schema1, Schema2) ->
    lists:foldr(fun({W1, W2}, Acc) -> [W1, W2| Acc] end, [], lists:zip(Schema1, Schema2)).

gen_code(Schema) ->
    {_, Code} = lists:foldl(fun(W, {BitType, CodeAcc}) ->
                                   {1 - BitType, <<CodeAcc/bits, (gen(BitType, W))/bits>>}
                            end, {1, <<>>}, Schema), % Allways begins with black (1)
    Code.

gen(0, n) -> <<0:1>>;
gen(0, w) -> <<2#000:3>>;
gen(1, n) -> <<1:1>>;
gen(1, w) -> <<2#111:3>>.


%% The digits the bars carry, repeated for the human readable text: the text
%% padded as the bars are, closed by the check digit drawn from them.  The
%% check is drawn from the digits in the order the pairs of the symbology
%% hand them over, the last pair first, which is what `loop/3' collects.
-spec text_with_check(list(char())) -> binary().
text_with_check(Chars) ->
    Padded = if length(Chars) rem 2 == 1 -> Chars;
                true -> [$0 | Chars]
             end,
    Check = calc_check_sum([value(C, ?CHARSET) || C <- lists:reverse(Padded)]),
    <<(list_to_binary(Padded))/bits, (integer_to_binary(Check))/bits>>.


-spec calc_check_sum(Values :: list(non_neg_integer())) -> CheckSum :: non_neg_integer().
calc_check_sum(Values) ->
    {_, Sum} = lists:foldl(fun(Value, {Odd, Sum}) ->
                                  {not Odd, Sum + if Odd -> Value * 3; true -> Value end}
                           end, {true, 0}, Values),
    (10 - Sum rem 10) rem 10.

-spec value(Char :: integer(), CharSet :: list(integer())) -> Value :: non_neg_integer().
value(Char, CharSet) ->
    value(Char, CharSet, 0).

value(Char, [Ch | Rest], Pos) ->
    if Char == Ch -> Pos;
       true -> value(Char, Rest, Pos + 1)
    end.

-spec translate(Value :: non_neg_integer()) -> list(n|w).
translate(Value) ->
    element(Value + 1, ?SCHEMA).

-spec is_member(Char :: integer(), CharSet :: list(integer())) -> boolean().
is_member(Char, CharSet) ->
    lists:member(Char, CharSet).

-spec add_quiet_zone(bitstring(), non_neg_integer()) -> bitstring().
add_quiet_zone(BarCodeData, QuietZoneSize) ->
    <<0:QuietZoneSize, BarCodeData/bits, 0:QuietZoneSize>>.
