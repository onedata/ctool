%%%-------------------------------------------------------------------
%%% This file has been automatically generated - DO NOT EDIT!!!
%%%
%%% @copyright (C) 2025 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% This module implements od_error for 'od_error_atm_lambda_config_bad_value'.
%%% @end
%%%-------------------------------------------------------------------
-module(od_error_atm_lambda_config_bad_value).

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
to_json(?ERR_ATM_LAMBDA_CONFIG_BAD_VALUE(ErrorCtx, ParameterName, SpecificError)) ->
    SpecificErrorJson = errors:to_json(SpecificError),
    SpecificErrorPrint = maps:get(<<"description">>, SpecificErrorJson),

    #{
        <<"id">> => ?ERR_ATM_LAMBDA_CONFIG_BAD_VALUE_ID,
        <<"ctx">> => od_error:ctx_to_json(ErrorCtx),
        <<"details">> => #{
            <<"parameterName">> => ParameterName,
            <<"specificError">> => SpecificErrorJson
        },
        <<"description">> => od_error:format_description(
            "The lambda config parameter \"~ts\" has an invalid value: ~ts",
            [ParameterName, SpecificErrorPrint]
        )
    }.


-spec from_json(json_utils:json_map()) -> t().
from_json(OdErrorJson = #{<<"id">> := ?ERR_ATM_LAMBDA_CONFIG_BAD_VALUE_ID}) ->
    ErrorCtxJson = maps:get(<<"ctx">>, OdErrorJson, #{}),
    ErrorCtx = od_error:ctx_from_json(ErrorCtxJson),

    DetailsJson = maps:get(<<"details">>, OdErrorJson),

    ParameterName = maps:get(<<"parameterName">>, DetailsJson),
    SpecificErrorJson = maps:get(<<"specificError">>, DetailsJson),
    SpecificError = errors:from_json(SpecificErrorJson),

    ?ERR_ATM_LAMBDA_CONFIG_BAD_VALUE(ErrorCtx, ParameterName, SpecificError).


-spec to_http_code(t()) -> ?HTTP_400_BAD_REQUEST.
to_http_code(_) ->
    ?HTTP_400_BAD_REQUEST.


-spec to_errno(t()) -> {true, od_error:errno()}.
to_errno(_) ->
    {true, ?EINVAL}.
