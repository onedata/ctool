%%%-------------------------------------------------------------------
%%% This file has been automatically generated - DO NOT EDIT!!!
%%%
%%% @copyright (C) 2025 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% This module implements od_error for 'od_error_cannot_remove_last_owner'.
%%% @end
%%%-------------------------------------------------------------------
-module(od_error_cannot_remove_last_owner).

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
to_json(?ERR_CANNOT_REMOVE_LAST_OWNER(ErrorCtx, EntityType, EntityId)) ->
    EntityTypeJson = erlang:atom_to_binary(EntityType, utf8),

    #{
        <<"id">> => ?ERR_CANNOT_REMOVE_LAST_OWNER_ID,
        <<"ctx">> => od_error:ctx_to_json(ErrorCtx),
        <<"details">> => #{
            <<"entityType">> => EntityTypeJson,
            <<"entityId">> => EntityId
        },
        <<"description">> => <<"Cannot remove the last owner.">>,
        <<"hint">> => <<"Assign another owner first; any direct or effective member user can become an owner.">>
    }.


-spec from_json(json_utils:json_map()) -> t().
from_json(OdErrorJson = #{<<"id">> := ?ERR_CANNOT_REMOVE_LAST_OWNER_ID}) ->
    ErrorCtxJson = maps:get(<<"ctx">>, OdErrorJson, #{}),
    ErrorCtx = od_error:ctx_from_json(ErrorCtxJson),

    DetailsJson = maps:get(<<"details">>, OdErrorJson),

    EntityTypeJson = maps:get(<<"entityType">>, DetailsJson),
    EntityType = erlang:binary_to_existing_atom(EntityTypeJson, utf8),
    EntityId = maps:get(<<"entityId">>, DetailsJson),

    ?ERR_CANNOT_REMOVE_LAST_OWNER(ErrorCtx, EntityType, EntityId).


-spec to_http_code(t()) -> ?HTTP_409_CONFLICT.
to_http_code(_) ->
    ?HTTP_409_CONFLICT.


-spec to_errno(t()) -> {true, od_error:errno()}.
to_errno(_) ->
    {true, ?EPERM}.
