%%%-------------------------------------------------------------------
%%% This file has been automatically generated - DO NOT EDIT!!!
%%%
%%% @copyright (C) 2025 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% This module implements od_error for 'od_error_space_membership_reminder_too_soon'.
%%% @end
%%%-------------------------------------------------------------------
-module(od_error_space_membership_reminder_too_soon).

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
to_json(?ERR_SPACE_MEMBERSHIP_REMINDER_TOO_SOON(ErrorCtx, SpaceId, ReminderAllowedAt)) ->
    #{
        <<"id">> => ?ERR_SPACE_MEMBERSHIP_REMINDER_TOO_SOON_ID,
        <<"ctx">> => od_error:ctx_to_json(ErrorCtx),
        <<"details">> => #{
            <<"spaceId">> => SpaceId,
            <<"reminderAllowedAt">> => ReminderAllowedAt
        },
        <<"description">> => od_error:format_description(
            "Cannot send a reminder about the membership request to space \"~ts\" before ~ts.",
            [SpaceId, ReminderAllowedAt]
        )
    }.


-spec from_json(json_utils:json_map()) -> t().
from_json(OdErrorJson = #{<<"id">> := ?ERR_SPACE_MEMBERSHIP_REMINDER_TOO_SOON_ID}) ->
    ErrorCtxJson = maps:get(<<"ctx">>, OdErrorJson, #{}),
    ErrorCtx = od_error:ctx_from_json(ErrorCtxJson),

    DetailsJson = maps:get(<<"details">>, OdErrorJson),

    SpaceId = maps:get(<<"spaceId">>, DetailsJson),
    ReminderAllowedAt = maps:get(<<"reminderAllowedAt">>, DetailsJson),

    ?ERR_SPACE_MEMBERSHIP_REMINDER_TOO_SOON(ErrorCtx, SpaceId, ReminderAllowedAt).


-spec to_http_code(t()) -> ?HTTP_409_CONFLICT.
to_http_code(_) ->
    ?HTTP_409_CONFLICT.


-spec to_errno(t()) -> {true, od_error:errno()}.
to_errno(_) ->
    {true, ?EPERM}.
