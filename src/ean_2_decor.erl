-module(ean_2_decor).

%% The decorator of a two-digit add-on symbol.  The standard writes the human
%% readable digits of an add-on above its bars, with their upper edges level
%% with the upper edges of the bars of the main symbol and one digit over each
%% symbol character (GS1 5.2.5); the painting engine of `ean_decor' does that,
%% and this module only says where the two characters of the add-on sit — the
%% first begins after the quiet zone and the guard pattern, at module 11, and
%% the next stands nine modules further on.

-export([
         paint/2
        ]).


-spec paint(ean_decor:symbol(), map()) -> {pos_integer(), pos_integer(), binary()} | no_return().
paint(Symbol, Options) ->
    ean_decor:paint_above(Symbol, Options, #{first => 11, step => 9, digits => 2}).
