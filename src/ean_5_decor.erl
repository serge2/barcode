-module(ean_5_decor).

%% The decorator of a five-digit add-on symbol.  As in its two-digit cousin,
%% the standard writes the human readable digits above the bars, one over each
%% symbol character (GS1 5.2.5); the first character of the add-on begins after
%% the quiet zone and the guard pattern, at module 11, and each next stands
%% nine modules further on.

-export([
         paint/2
        ]).


-spec paint(ean_decor:symbol(), map()) -> {pos_integer(), pos_integer(), binary()} | no_return().
paint(Symbol, Options) ->
    ean_decor:paint_above(Symbol, Options, #{first => 11, step => 9, digits => 5}).
