-module(check_digit).

%% The check digit of the GS1 family, the modulo 10 of GS1 General
%% Specifications 7.9.  The weights 3 and 1 alternate along the digits, the
%% weight 3 falling on the last data digit, which is the digit standing next
%% to the check digit in the printed number.  The same arithmetic closes an
%% EAN-13, a UPC-A and an ITF-14, only the number of digits differs.

-export([compute/1, valid/1]).

%% The check digit that closes a list of digit values written left to right.
-spec compute([0 .. 9]) -> 0 .. 9 | no_return().
compute(Values) ->
    Sum = lists:foldl(fun({Weight, Value}, Acc) -> Weight * Value + Acc end,
                      0,
                      lists:zip(weights(length(Values)), Values)),
    (10 - Sum rem 10) rem 10.

%% Whether the last digit of a list of digit values is the check digit of the
%% ones before it.
-spec valid([0 .. 9]) -> boolean() | no_return().
valid(Values) ->
    {Data, [Check]} = lists:split(length(Values) - 1, Values),
    compute(Data) =:= Check.

%% The weight of every digit: 3 for the last one, then 1, 3, 1 again.  With
%% an even number of digits the first one carries 1, with an odd number it
%% carries 3.
-spec weights(pos_integer()) -> [1 | 3].
weights(N) ->
    [case (N - I) rem 2 of
         0 -> 3;
         1 -> 1
     end || I <- lists:seq(1, N)].
