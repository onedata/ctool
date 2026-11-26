%%%-------------------------------------------------------------------
%%% This file has been automatically generated - DO NOT EDIT!!!
%%%
%%% @copyright (C) 2025 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% This module implements od_error for 'od_error_quota_exceeded'.
%%% @end
%%%-------------------------------------------------------------------
-module(od_error_quota_exceeded).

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
to_json(?ERR_QUOTA_EXCEEDED(ErrorCtx)) ->
    #{
        <<"id">> => ?ERR_QUOTA_EXCEEDED_ID,
        <<"ctx">> => od_error:ctx_to_json(ErrorCtx),
        <<"description">> => <<"Space's storage quota has been exceeded.">>,
        <<"hint">> => <<"Free up storage in the space, or ask for a larger support of the space.">>
    }.


-spec from_json(json_utils:json_map()) -> t().
from_json(OdErrorJson = #{<<"id">> := ?ERR_QUOTA_EXCEEDED_ID}) ->
    ErrorCtxJson = maps:get(<<"ctx">>, OdErrorJson, #{}),
    ErrorCtx = od_error:ctx_from_json(ErrorCtxJson),
    ?ERR_QUOTA_EXCEEDED(ErrorCtx).


-spec to_http_code(t()) -> ?HTTP_507_INSUFFICIENT_STORAGE.
to_http_code(_) ->
    ?HTTP_507_INSUFFICIENT_STORAGE.


-spec to_errno(t()) -> {true, od_error:errno()}.
to_errno(_) ->
    {true, ?ENOSPC}.
