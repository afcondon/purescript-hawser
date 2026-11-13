%% Hawser.Bytes on the BEAM. An Erlang float is never NaN or infinite, so
%% those bit patterns do not match `/float` and come back as Nothing.
-module(hawser_bytes@foreign).
-export([float64ToBytes/1, float64FromBytesImpl/3, float32ToBytes/1, float32FromBytesImpl/3,
         int64ToBytes/1, int64FromBytesImpl/3, utf8ToBytes/1, utf8FromBytesImpl/3]).

float64ToBytes(Value) ->
    array:from_list(binary_to_list(<<Value:64/float>>)).

float64FromBytesImpl(Just, Nothing, Bytes) ->
    case list_to_binary(array:to_list(Bytes)) of
        <<Value:64/float>> -> Just(Value);
        _ -> Nothing
    end.

float32ToBytes(Value) ->
    array:from_list(binary_to_list(<<Value:32/float>>)).

float32FromBytesImpl(Just, Nothing, Bytes) ->
    case list_to_binary(array:to_list(Bytes)) of
        <<Value:32/float>> -> Just(Value);
        _ -> Nothing
    end.

int64ToBytes(Value) ->
    array:from_list(binary_to_list(<<(trunc(Value)):64/signed>>)).

%% 2^53 is 9007199254740992: past it a float cannot hold every integer.
int64FromBytesImpl(Just, Nothing, Bytes) ->
    case list_to_binary(array:to_list(Bytes)) of
        <<Value:64/signed>> when Value < 9007199254740992, Value > -9007199254740992 ->
            Just(float(Value));
        _ -> Nothing
    end.

%% A purerl String is a UTF-8 binary.
utf8ToBytes(Text) ->
    array:from_list(binary_to_list(Text)).

utf8FromBytesImpl(Just, Nothing, Bytes) ->
    Binary = list_to_binary(array:to_list(Bytes)),
    case unicode:characters_to_binary(Binary, utf8, utf8) of
        Binary -> Just(Binary);
        _ -> Nothing
    end.
