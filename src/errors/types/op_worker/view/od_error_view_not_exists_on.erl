%%%-------------------------------------------------------------------
%%% This file has been automatically generated - DO NOT EDIT!!!
%%%
%%% @copyright (C) 2025 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% This module implements od_error for 'od_error_view_not_exists_on'.
%%% @end
%%%-------------------------------------------------------------------
-module(od_error_view_not_exists_on).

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
to_json(?ERR_VIEW_NOT_EXISTS_ON(ErrorCtx, ProviderId)) ->
    #{
        <<"id">> => ?ERR_VIEW_NOT_EXISTS_ON_ID,
        <<"ctx">> => od_error:ctx_to_json(ErrorCtx),
        <<"details">> => #{
            <<"providerId">> => ProviderId
        },
        <<"description">> => od_error:format_description(
            "Specified database view does not exist on provider \"~ts\".",
            [ProviderId]
        ),
        <<"hint">> => <<"Choose a Oneprovider on which the view exists.">>
    }.


-spec from_json(json_utils:json_map()) -> t().
from_json(OdErrorJson = #{<<"id">> := ?ERR_VIEW_NOT_EXISTS_ON_ID}) ->
    ErrorCtxJson = maps:get(<<"ctx">>, OdErrorJson, #{}),
    ErrorCtx = od_error:ctx_from_json(ErrorCtxJson),

    DetailsJson = maps:get(<<"details">>, OdErrorJson),

    ProviderId = maps:get(<<"providerId">>, DetailsJson),

    ?ERR_VIEW_NOT_EXISTS_ON(ErrorCtx, ProviderId).


-spec to_http_code(t()) -> ?HTTP_404_NOT_FOUND.
to_http_code(_) ->
    ?HTTP_404_NOT_FOUND.


-spec to_errno(t()) -> {true, od_error:errno()}.
to_errno(_) ->
    {true, ?ENOENT}.
