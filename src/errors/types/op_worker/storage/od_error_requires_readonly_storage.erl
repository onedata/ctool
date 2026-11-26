%%%-------------------------------------------------------------------
%%% This file has been automatically generated - DO NOT EDIT!!!
%%%
%%% @copyright (C) 2025 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% This module implements od_error for 'od_error_requires_readonly_storage'.
%%% @end
%%%-------------------------------------------------------------------
-module(od_error_requires_readonly_storage).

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
to_json(?ERR_REQUIRES_READONLY_STORAGE(ErrorCtx, StorageIdOrType)) ->
    #{
        <<"id">> => ?ERR_REQUIRES_READONLY_STORAGE_ID,
        <<"ctx">> => od_error:ctx_to_json(ErrorCtx),
        <<"details">> => #{
            <<"storageIdOrType">> => StorageIdOrType
        },
        <<"description">> => od_error:format_description(
            "The operation requires a readonly storage backend, and the storage backend \"~ts\" is not readonly.",
            [StorageIdOrType]
        )
    }.


-spec from_json(json_utils:json_map()) -> t().
from_json(OdErrorJson = #{<<"id">> := ?ERR_REQUIRES_READONLY_STORAGE_ID}) ->
    ErrorCtxJson = maps:get(<<"ctx">>, OdErrorJson, #{}),
    ErrorCtx = od_error:ctx_from_json(ErrorCtxJson),

    DetailsJson = maps:get(<<"details">>, OdErrorJson),

    StorageIdOrType = maps:get(<<"storageIdOrType">>, DetailsJson),

    ?ERR_REQUIRES_READONLY_STORAGE(ErrorCtx, StorageIdOrType).


-spec to_http_code(t()) -> ?HTTP_501_NOT_IMPLEMENTED.
to_http_code(_) ->
    ?HTTP_501_NOT_IMPLEMENTED.


-spec to_errno(t()) -> {true, od_error:errno()}.
to_errno(_) ->
    {true, ?ENOTSUP}.
