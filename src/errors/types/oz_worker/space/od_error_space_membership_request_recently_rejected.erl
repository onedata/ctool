%%%-------------------------------------------------------------------
%%% This file has been automatically generated - DO NOT EDIT!!!
%%%
%%% @copyright (C) 2025 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% This module implements od_error for 'od_error_space_membership_request_recently_rejected'.
%%% @end
%%%-------------------------------------------------------------------
-module(od_error_space_membership_request_recently_rejected).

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
to_json(?ERR_SPACE_MEMBERSHIP_REQUEST_RECENTLY_REJECTED(ErrorCtx, SpaceId, NextRequestAllowedAt)) ->
    #{
        <<"id">> => ?ERR_SPACE_MEMBERSHIP_REQUEST_RECENTLY_REJECTED_ID,
        <<"ctx">> => od_error:ctx_to_json(ErrorCtx),
        <<"details">> => #{
            <<"spaceId">> => SpaceId,
            <<"nextRequestAllowedAt">> => NextRequestAllowedAt
        },
        <<"description">> => od_error:format_description(
            "Cannot submit another membership request to space \"~ts\" before ~ts, because the previous one was rejected.",
            [SpaceId, NextRequestAllowedAt]
        )
    }.


-spec from_json(json_utils:json_map()) -> t().
from_json(OdErrorJson = #{<<"id">> := ?ERR_SPACE_MEMBERSHIP_REQUEST_RECENTLY_REJECTED_ID}) ->
    ErrorCtxJson = maps:get(<<"ctx">>, OdErrorJson, #{}),
    ErrorCtx = od_error:ctx_from_json(ErrorCtxJson),

    DetailsJson = maps:get(<<"details">>, OdErrorJson),

    SpaceId = maps:get(<<"spaceId">>, DetailsJson),
    NextRequestAllowedAt = maps:get(<<"nextRequestAllowedAt">>, DetailsJson),

    ?ERR_SPACE_MEMBERSHIP_REQUEST_RECENTLY_REJECTED(ErrorCtx, SpaceId, NextRequestAllowedAt).


-spec to_http_code(t()) -> ?HTTP_409_CONFLICT.
to_http_code(_) ->
    ?HTTP_409_CONFLICT.


-spec to_errno(t()) -> {true, od_error:errno()}.
to_errno(_) ->
    {true, ?EPERM}.
