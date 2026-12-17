%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2018-2024 Marc Worrell
%% @doc JSON with records and 'undefined'/'null' mapping.
%% @end

%% Copyright 2018-2024 Marc Worrell
%%
%% Licensed under the Apache License, Version 2.0 (the "License");
%% you may not use this file except in compliance with the License.
%% You may obtain a copy of the License at
%%
%%     http://www.apache.org/licenses/LICENSE-2.0
%%
%% Unless required by applicable law or agreed to in writing, software
%% distributed under the License is distributed on an "AS IS" BASIS,
%% WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
%% See the License for the specific language governing permissions and
%% limitations under the License.

-module(jsxrecord).

-author('Marc Worrell <marc@worrell.nl>').

-export([
    encode/1,
    decode/1,
    decode/2,

    load_records/1,
    record_defs/0
]).

-type record_name() :: atom() | binary().
-type record_policy() :: boolean() | [record_name()] | {exclude, [record_name()]}.
-export_type([record_policy/0]).

-define(RECORD_TYPE, <<"_type">>).
-define(IS_PROPLIST_KEY(X), is_binary(X) orelse is_atom(X) orelse is_integer(X)).

-include_lib("kernel/include/logger.hrl").

%%====================================================================
%% API
%%====================================================================

-spec encode( term() ) -> binary().
encode(Source) ->
    iolist_to_binary(encode_json(Source)).

-spec decode( binary() | undefined ) -> term().
decode(undefined) ->
    undefined;
decode(Bin) when is_binary(Bin) ->
    decode(Bin, #{}).

%% @doc Decode JSON with optional control over automatic conversions.
%% A list of names allows only those records. {exclude, Names} removes
%% names from the application policy. Both policies also cover '_tuple'.
%% Defaults preserve decode/1 behavior. Use codecs => [], records => false,
%% null => null to retain JSON strings, objects and null values unchanged.
-spec decode(binary() | undefined, #{
    codecs => [timestamp | datetime],
    records => record_policy(),
    null => term()
}) -> term().
decode(undefined, Options) when is_map(Options) ->
    undefined;
decode(Bin, Options) when is_binary(Bin), is_map(Options) ->
    decode_json(Bin, Options).

%% @doc Load all record definitions.
-spec record_defs() -> map().
record_defs() ->
    try jsxrecord_defs:defs()
    catch _:_ ->
        _ = application:start(jsxrecord),
        {ok, Ms} = application:get_env(jsxrecord, record_modules),
        ok = do_load_records(Ms, #{}),
        jsxrecord_defs:defs()
    end.

-spec load_records( module() | list( module( )) ) -> ok.
load_records(Module) when is_atom(Module) ->
    load_records([ Module ]);
load_records(Modules) ->
    do_load_records(Modules, record_defs_int()).

%%====================================================================
%% Internal
%%====================================================================

%% @doc Load all record definitions.
-spec record_defs_int() -> map().
record_defs_int() ->
    try
        erlang:apply(jsxrecord_defs, defs, [])
    catch _:_ ->
        #{}
    end.

do_load_records(Modules, CurrRecordDefs) ->
    Records = lists:flatten( lists:map( fun(M) -> extract_records(M) end, Modules ) ),
    New = lists:foldl(
        fun({Name, Fs}, Acc) ->
            FsB = [ {atom_to_binary(F, utf8), Init} || {F,Init} <- Fs ],
            Acc#{
                atom_to_binary(Name, utf8) => FsB,
                Name => FsB
            }
        end,
        CurrRecordDefs,
        Records),
    compile_module(New).

encode_json(Term) ->
    Options = #{
        codecs => [ timestamp, datetime ],
        nulls => [undefined, null],
        skip_values => [],
        key_to_binary => fun key_to_binary/1,
        proplists => {true, fun is_proplist/1},
        encode_tuple => fun encode_tuple/2,
        encode_pid => fun encode_unknown/2,
        encode_port => fun encode_unknown/2,
        encode_reference => fun encode_unknown/2,
        encode_term => fun encode_unknown/2
    },
    euneus:encode_to_iodata(Term, Options).

decode_json(<<>>, _Options) -> undefined;
decode_json(B, Options) ->
    DecodeOptions = #{
        codecs => maps:get(codecs, Options, [timestamp, datetime]),
        null => maps:get(null, Options, undefined)
    },
    RecordOptions = case maps:get(records, Options, true) of
        false -> DecodeOptions;
        Policy ->
            Defs = decode_defs(Policy),
            Finish = fun(Acc, OldAcc) -> reconstitute_records(Acc, OldAcc, Defs) end,
            DecodeOptions#{object_finish => Finish}
    end,
    euneus:decode(B, RecordOptions).

%% Snapshot the registry once per document. Filtering only affects binary
%% wire names. The encoder continues to use all registered atom names.
decode_defs(Policy) ->
    Defs = (record_defs_int())#{<<"_tuple">> => tuple},
    Global = application:get_env(jsxrecord, decode_records, true),
    {Defs, filter_defs(Policy, filter_defs(Global, Defs))}.

filter_defs(true, Defs) -> Defs;
filter_defs(false, _) -> #{};
filter_defs({exclude, Names}, Defs) ->
    maps:without(lists:map(fun record_name/1, Names), Defs);
filter_defs(Names, Defs) when is_list(Names) ->
    maps:with(lists:map(fun record_name/1, Names), Defs).

record_name(Name) when is_atom(Name) -> atom_to_binary(Name, utf8);
record_name(Name) when is_binary(Name) -> Name.

key_to_binary(Bin) when is_binary(Bin) ->
    Bin;
key_to_binary(Atom) when is_atom(Atom) ->
    atom_to_binary(Atom, utf8);
key_to_binary(Int) when is_integer(Int) ->
    integer_to_binary(Int, 10).

%% Check every element to avoid dropping values from heterogeneous lists.
%% A registered single-field record is a two-tuple too, but belongs in an array.
is_proplist([{K, _} | _] = List) when ?IS_PROPLIST_KEY(K) ->
    Defs = record_defs(),
    lists:all(
        fun
            ({Key, _}) when is_atom(Key) ->
                case maps:find(Key, Defs) of
                    {ok, [_Field]} -> false;
                    _ -> true
                end;
            ({Key, _}) when is_binary(Key); is_integer(Key) ->
                true;
            (_) ->
                false
        end,
        List);
is_proplist(_List) ->
    false.

encode_tuple({struct, MochiJSON}, Opts) ->
    Map = mochijson_to_map(MochiJSON),
    euneus_encoder:encode_map(Map, Opts);
encode_tuple(R, _Opts) when is_tuple(R), is_atom(element(1, R)) ->
    T = element(1, R),
    case maps:find(T, record_defs()) of
        {ok, Def} ->
            TB = atom_to_binary(T, utf8),
            encode_json(expand_record_1(
                Def, 2, R, #{ ?RECORD_TYPE => TB }
            ));
        error ->
            encode_json(#{
                ?RECORD_TYPE => <<"_tuple">>,
                <<"_list">> => tuple_to_list(R)
            })
    end;
encode_tuple(T, _Opts) ->
    encode_json(#{
        ?RECORD_TYPE => <<"_tuple">>,
        <<"_list">> => tuple_to_list(T)
    }).

encode_unknown(Term, _State) ->
    ?LOG_WARNING(#{
        in => jsxrecord,
        text => <<"Error mapping value to JSON - replaced with 'null'">>,
        result => error,
        reason => json_token,
        token => Term
    }),
    <<"null">>.

reconstitute_records(Acc, OldAcc, {_, Allowed} = Defs) ->
    Map = maps:from_list(Acc),
    Value = case maps:get(?RECORD_TYPE, Map, undefined) of
        Type when is_binary(Type) ->
            case maps:find(Type, Allowed) of
                {ok, tuple} ->
                    case Map of
                        #{<<"_list">> := Elts} -> list_to_tuple(Elts);
                        _ -> Map
                    end;
                {ok, Fields} ->
                    Tag = binary_to_existing_atom(Type, utf8),
                    Values = [field_value(Map, F, Default, Defs) || {F, Default} <- Fields],
                    list_to_tuple([Tag | Values]);
                error ->
                    Map
            end;
        _ ->
            Map
    end,
    {Value, OldAcc}.

field_value(Map, Field, Default, {All, Allowed} = Defs) ->
    case maps:get(Field, Map, Default) of
        #{?RECORD_TYPE := Type} = V when is_list(Default), is_binary(Type) ->
            case maps:is_key(Type, All) andalso not maps:is_key(Type, Allowed) of
                true -> V;
                false -> make_proplist(V, Defs)
            end;
        V when is_map(V), is_list(Default) -> make_proplist(V, Defs);
        V -> V
    end.

make_proplist(Map, Defs) ->
    [{property_key(K, Defs), V} || {K, V} <- maps:to_list(Map)].

%% A property pair with an atom key can itself be a one-field record.
%% Keep the binary key when that record was excluded from decoding.
property_key(K, {All, Allowed}) when is_binary(K) ->
    case maps:find(K, All) of
        {ok, [_]} when not is_map_key(K, Allowed) -> K;
        _ ->
            try binary_to_existing_atom(K, utf8)
            catch error:badarg -> K
            end
    end;
property_key(K, _) -> K.

expand_record_1([ {F, _} | Fs ], N, R, Acc) ->
    Acc1 = Acc#{ F => element(N, R) },
    expand_record_1(Fs, N+1, R, Acc1);
expand_record_1([], _N, _R, Acc) ->
    Acc.

mochijson_to_map({struct, L}) ->
    maps:from_list([ mochijson_to_map(V) || V <- L ]);
mochijson_to_map({K, V}) ->
    {K, mochijson_to_map(V)};
mochijson_to_map(V) ->
    V.

%% @doc Compile the record defs to a module, for effictient caching of all definitions
-spec compile_module( map() ) -> ok.
compile_module( Defs ) ->
    {ok, Module, Bin} = compile(Defs),
    code:purge(Module),
    {module, _} = code:load_binary(Module, "jsxrecord_defs.erl", Bin),
    ok.

-spec compile( map() ) -> {ok, atom(), binary()}.
compile(Defs) ->
    ModuleAst = erl_syntax:attribute(erl_syntax:atom(module), [ erl_syntax:atom(jsxrecord_defs) ]),
    ExportAst = erl_syntax:attribute(
                    erl_syntax:atom(export),
                    [ erl_syntax:list([
                            erl_syntax:arity_qualifier(erl_syntax:atom(defs), erl_syntax:integer(0))
                        ])
                    ]),
    FunAst = erl_syntax:function(
            erl_syntax:atom(defs),
            [ erl_syntax:clause([], none, [ erl_syntax:abstract(Defs) ]) ]),
    Forms = [ erl_syntax:revert(X) || X <- [ ModuleAst, ExportAst, FunAst ] ],
    {ok, Module, Bin} = compile:forms(Forms, []),
    {ok, Module, Bin}.

-spec extract_records( module() ) -> list( {atom(), list(atom())} ).
extract_records(Module) ->
    case code:which(Module) of
        BeamFile when is_list(BeamFile) ->
            case beam_lib:chunks(BeamFile, [ abstract_code ]) of
                {ok, {_, [ {abstract_code, {_, AbstractCode }} ]} } ->
                    extract_records_abs(AbstractCode);
                _ ->
                    []
            end;

        _Other ->
            []
    end.

%% @doc Extract all record definitions from the abstract code
extract_records_abs( AbstractCode ) ->
   lists:filtermap(
        fun
            ({attribute, _Pos, record, {Name, Fields}}) ->
                {true, {Name, to_field_names(Fields)}};
            (_) ->
                false
        end,
        AbstractCode).

to_field_names(Fields) ->
    [ to_field_name(Field) || Field <- Fields ].

to_field_name({typed_record_field, RecField, _Type}) ->
    to_field_name(RecField);
to_field_name({record_field, _Line, {atom, _, FieldName}}) ->
    {FieldName, undefined};
to_field_name({record_field, _Line, {atom, _, FieldName}, InitExpr}) ->
    {FieldName, erl_syntax:concrete(InitExpr)}.
