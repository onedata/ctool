%%%-------------------------------------------------------------------
%%% This file has been automatically generated - DO NOT EDIT!!!
%%%
%%% @copyright (C) 2025 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% This module implements od_error for 'od_error_atm_store_type_disallowed'.
%%% @end
%%%-------------------------------------------------------------------
-module(od_error_atm_store_type_disallowed).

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
to_json(?ERR_ATM_STORE_TYPE_DISALLOWED(ErrorCtx, AtmStoreSchemaId, Allowed)) ->
    AllowedJson = lists:map(fun automation:store_type_to_json/1, Allowed),
    AllowedPrint = od_error:format_csv(AllowedJson),

    #{
        <<"id">> => ?ERR_ATM_STORE_TYPE_DISALLOWED_ID,
        <<"ctx">> => od_error:ctx_to_json(ErrorCtx),
        <<"details">> => #{
            <<"atmStoreSchemaId">> => AtmStoreSchemaId,
            <<"allowed">> => AllowedJson
        },
        <<"description">> => od_error:format_description(
            "The type of the automation store \"~ts\" is not one of the allowed types: ~ts.",
            [AtmStoreSchemaId, AllowedPrint]
        )
    }.


-spec from_json(json_utils:json_map()) -> t().
from_json(OdErrorJson = #{<<"id">> := ?ERR_ATM_STORE_TYPE_DISALLOWED_ID}) ->
    ErrorCtxJson = maps:get(<<"ctx">>, OdErrorJson, #{}),
    ErrorCtx = od_error:ctx_from_json(ErrorCtxJson),

    DetailsJson = maps:get(<<"details">>, OdErrorJson),

    AtmStoreSchemaId = maps:get(<<"atmStoreSchemaId">>, DetailsJson),
    AllowedJson = maps:get(<<"allowed">>, DetailsJson),
    Allowed = lists:map(fun automation:store_type_from_json/1, AllowedJson),

    ?ERR_ATM_STORE_TYPE_DISALLOWED(ErrorCtx, AtmStoreSchemaId, Allowed).


-spec to_http_code(t()) -> ?HTTP_400_BAD_REQUEST.
to_http_code(_) ->
    ?HTTP_400_BAD_REQUEST.


-spec to_errno(t()) -> {true, od_error:errno()}.
to_errno(_) ->
    {true, ?EINVAL}.
