%%%-------------------------------------------------------------------
%%% This file has been automatically generated - DO NOT EDIT!!!
%%%
%%% @copyright (C) 2025 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% This module implements od_error for 'od_error_external_service_operation_failed'.
%%% @end
%%%-------------------------------------------------------------------
-module(od_error_external_service_operation_failed).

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
to_json(?ERR_EXTERNAL_SERVICE_OPERATION_FAILED(ErrorCtx, ServiceName)) ->
    #{
        <<"id">> => ?ERR_EXTERNAL_SERVICE_OPERATION_FAILED_ID,
        <<"ctx">> => od_error:ctx_to_json(ErrorCtx),
        <<"details">> => #{
            <<"serviceName">> => ServiceName
        },
        <<"description">> => od_error:format_description(
            "The external service \"~ts\" could not complete the operation.",
            [ServiceName]
        ),
        <<"hint">> => <<"Retry the request later, and contact the site's administrators if it keeps failing.">>
    }.


-spec from_json(json_utils:json_map()) -> t().
from_json(OdErrorJson = #{<<"id">> := ?ERR_EXTERNAL_SERVICE_OPERATION_FAILED_ID}) ->
    ErrorCtxJson = maps:get(<<"ctx">>, OdErrorJson, #{}),
    ErrorCtx = od_error:ctx_from_json(ErrorCtxJson),

    DetailsJson = maps:get(<<"details">>, OdErrorJson),

    ServiceName = maps:get(<<"serviceName">>, DetailsJson),

    ?ERR_EXTERNAL_SERVICE_OPERATION_FAILED(ErrorCtx, ServiceName).


-spec to_http_code(t()) -> ?HTTP_503_SERVICE_UNAVAILABLE.
to_http_code(_) ->
    ?HTTP_503_SERVICE_UNAVAILABLE.


-spec to_errno(t()) -> {true, od_error:errno()}.
to_errno(_) ->
    {true, ?EAGAIN}.
