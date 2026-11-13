%% Hawser.Bytes on the BEAM. An Erlang float is never NaN or infinite, so
%% those bit patterns do not match `/float` and come back as Nothing.
-module(hawser_bytes@foreign).
-export([float64ToBytes/1, float64FromBytesImpl/3]).

float64ToBytes(Value) ->
    array:from_list(binary_to_list(<<Value:64/float>>)).

float64FromBytesImpl(Just, Nothing, Bytes) ->
    case list_to_binary(array:to_list(Bytes)) of
        <<Value:64/float>> -> Just(Value);
        _ -> Nothing
    end.
