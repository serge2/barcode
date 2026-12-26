-module(interl_2_of_5_crc_decor).

%% The decorator of an interleaved 2 of 5 symbol carrying a check digit: it
%% paints the single row of modules the coder answers with, larger and in the
%% colors a caller asks for,
%% with the encoded digits — the check digit included — under the bars when
%% asked.  The painting
%% itself is the business of `itf_decor'.

-export([
         paint/2
        ]).


-spec paint(ean_decor:symbol(), map()) -> {pos_integer(), pos_integer(), binary()} | no_return().
paint(Symbol, Options) ->
    itf_decor:paint(Symbol, Options).
