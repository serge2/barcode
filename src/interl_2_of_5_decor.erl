-module(interl_2_of_5_decor).

%% The decorator of an interleaved 2 of 5 symbol: it paints the single row of
%% modules the coder answers with, larger and in the colors a caller asks for,
%% and writes the encoded digits under the bars when asked.  The painting
%% itself is the business of `itf_decor'.

-export([
         paint/2
        ]).


-spec paint(itf_decor:symbol(), map()) -> {pos_integer(), pos_integer(), binary()} | no_return().
paint(Symbol, Options) ->
    itf_decor:paint(Symbol, Options).
