%%%-------------------------------------------------------------------
%%% This file has been automatically generated - DO NOT EDIT!!!
%%%
%%% @copyright (C) 2025 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% This module implements od_error for 'od_error_atm_data_value_constraint_unverified'.
%%% @end
%%%-------------------------------------------------------------------
-module(od_error_atm_data_value_constraint_unverified).

-behaviour(od_error).

-include("errors.hrl").
-include("http/codes.hrl").


-type t() :: {error, #od_error{type :: ?MODULE}}.

-export_type([t/0]).

%% od_error callbacks
-export([to_json/1, from_json/1, to_http_code/1, to_errno/1]).


%%%===================================================================
%%% od_error callbacks
%%%===================================================================


-spec to_json(t()) -> json_utils:json_map().
to_json(?ERR_ATM_DATA_VALUE_CONSTRAINT_UNVERIFIED(ErrorCtx, Value, Type, ValueConstraints)) ->
    TypeJson = atm_data_type:type_to_json(Type),
    ValueConstraintsPrint = json_utils:encode(ValueConstraints),

    #{
        <<"id">> => ?ERR_ATM_DATA_VALUE_CONSTRAINT_UNVERIFIED_ID,
        <<"ctx">> => od_error:ctx_to_json(ErrorCtx),
        <<"details">> => #{
            <<"value">> => Value,
            <<"type">> => TypeJson,
            <<"valueConstraints">> => ValueConstraints
        },
        <<"description">> => od_error:format_description(
            "The value of type \"~ts\" does not meet the constraints: ~ts.",
            [TypeJson, ValueConstraintsPrint]
        )
    }.


-spec from_json(json_utils:json_map()) -> t().
from_json(OdErrorJson = #{<<"id">> := ?ERR_ATM_DATA_VALUE_CONSTRAINT_UNVERIFIED_ID}) ->
    ErrorCtxJson = maps:get(<<"ctx">>, OdErrorJson, #{}),
    ErrorCtx = od_error:ctx_from_json(ErrorCtxJson),

    DetailsJson = maps:get(<<"details">>, OdErrorJson),

    Value = maps:get(<<"value">>, DetailsJson),
    TypeJson = maps:get(<<"type">>, DetailsJson),
    Type = atm_data_type:type_from_json(TypeJson),
    ValueConstraints = maps:get(<<"valueConstraints">>, DetailsJson),

    ?ERR_ATM_DATA_VALUE_CONSTRAINT_UNVERIFIED(ErrorCtx, Value, Type, ValueConstraints).


-spec to_http_code(t()) -> ?HTTP_400_BAD_REQUEST.
to_http_code(_) ->
    ?HTTP_400_BAD_REQUEST.


-spec to_errno(t()) -> {true, od_error:errno()}.
to_errno(_) ->
    {true, ?EINVAL}.
