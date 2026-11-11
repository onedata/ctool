%%%-------------------------------------------------------------------
%%% This file has been automatically generated - DO NOT EDIT!!!
%%%
%%% @copyright (C) 2025 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% Errors to be used across all Onedata products.
%%% @end
%%%-------------------------------------------------------------------
-module(errors).

-include("errors.hrl").
-include("http/codes.hrl").
-include("logging.hrl").

%% API
-export([
    is_known_error/1,
    is_posix_code/1,
    posix_codes/0,

    to_json/1,
    from_json/1,
    to_http_code/1,
    to_errno/1
]).

-type errno() :: od_error:errno().

-type error() ::
    od_error:error() |
    % unrecognized is a special error and as such does not have its own module
    {error, #od_error{type :: od_error_unrecognized_error}}.

-type as_json() :: json_utils:json_map().

-export_type([errno/0, error/0, as_json/0]).


%%%===================================================================
%%% API
%%%===================================================================


-spec is_known_error(term()) -> boolean().
% TODO VFS-12637 - remove below case after below errors are generated in new format
is_known_error(?ERROR_ALREADY_EXISTS) -> true;
is_known_error(?ERROR_NOT_FOUND) -> true;
is_known_error(?ERROR_NOT_SUPPORTED) -> true;
is_known_error(?ERROR_TIMEOUT) -> true;
is_known_error(?ERR) -> true;
is_known_error(_) -> false.


-spec is_posix_code(term()) -> boolean().
is_posix_code(?E2BIG) -> true;
is_posix_code(?EACCES) -> true;
is_posix_code(?EADDRINUSE) -> true;
is_posix_code(?EADDRNOTAVAIL) -> true;
is_posix_code(?EADV) -> true;
is_posix_code(?EAFNOSUPPORT) -> true;
is_posix_code(?EAGAIN) -> true;
is_posix_code(?EALREADY) -> true;
is_posix_code(?EBADE) -> true;
is_posix_code(?EBADF) -> true;
is_posix_code(?EBADFD) -> true;
is_posix_code(?EBADMSG) -> true;
is_posix_code(?EBADR) -> true;
is_posix_code(?EBADRQC) -> true;
is_posix_code(?EBADSLT) -> true;
is_posix_code(?EBFONT) -> true;
is_posix_code(?EBUSY) -> true;
is_posix_code(?ECANCELED) -> true;
is_posix_code(?ECHILD) -> true;
is_posix_code(?ECHRNG) -> true;
is_posix_code(?ECOMM) -> true;
is_posix_code(?ECONNABORTED) -> true;
is_posix_code(?ECONNREFUSED) -> true;
is_posix_code(?ECONNRESET) -> true;
is_posix_code(?EDEADLK) -> true;
is_posix_code(?EDESTADDRREQ) -> true;
is_posix_code(?EDOM) -> true;
is_posix_code(?EDOTDOT) -> true;
is_posix_code(?EDQUOT) -> true;
is_posix_code(?EEXIST) -> true;
is_posix_code(?EFAULT) -> true;
is_posix_code(?EFBIG) -> true;
is_posix_code(?EHOSTDOWN) -> true;
is_posix_code(?EHOSTUNREACH) -> true;
is_posix_code(?EHWPOISON) -> true;
is_posix_code(?EIDRM) -> true;
is_posix_code(?EILSEQ) -> true;
is_posix_code(?EINPROGRESS) -> true;
is_posix_code(?EINTR) -> true;
is_posix_code(?EINVAL) -> true;
is_posix_code(?EIO) -> true;
is_posix_code(?EISCONN) -> true;
is_posix_code(?EISDIR) -> true;
is_posix_code(?EISNAM) -> true;
is_posix_code(?EKEYEXPIRED) -> true;
is_posix_code(?EKEYREJECTED) -> true;
is_posix_code(?EKEYREVOKED) -> true;
is_posix_code(?EL2HLT) -> true;
is_posix_code(?EL2NSYNC) -> true;
is_posix_code(?EL3HLT) -> true;
is_posix_code(?EL3RST) -> true;
is_posix_code(?ELIBACC) -> true;
is_posix_code(?ELIBBAD) -> true;
is_posix_code(?ELIBEXEC) -> true;
is_posix_code(?ELIBMAX) -> true;
is_posix_code(?ELIBSCN) -> true;
is_posix_code(?ELNRNG) -> true;
is_posix_code(?ELOOP) -> true;
is_posix_code(?EMEDIUMTYPE) -> true;
is_posix_code(?EMFILE) -> true;
is_posix_code(?EMLINK) -> true;
is_posix_code(?EMSGSIZE) -> true;
is_posix_code(?EMULTIHOP) -> true;
is_posix_code(?ENAMETOOLONG) -> true;
is_posix_code(?ENAVAIL) -> true;
is_posix_code(?ENETDOWN) -> true;
is_posix_code(?ENETRESET) -> true;
is_posix_code(?ENETUNREACH) -> true;
is_posix_code(?ENFILE) -> true;
is_posix_code(?ENOANO) -> true;
is_posix_code(?ENOBUFS) -> true;
is_posix_code(?ENOCSI) -> true;
is_posix_code(?ENODATA) -> true;
is_posix_code(?ENODEV) -> true;
is_posix_code(?ENOENT) -> true;
is_posix_code(?ENOEXEC) -> true;
is_posix_code(?ENOKEY) -> true;
is_posix_code(?ENOLCK) -> true;
is_posix_code(?ENOLINK) -> true;
is_posix_code(?ENOMEDIUM) -> true;
is_posix_code(?ENOMEM) -> true;
is_posix_code(?ENOMSG) -> true;
is_posix_code(?ENONET) -> true;
is_posix_code(?ENOPKG) -> true;
is_posix_code(?ENOPROTOOPT) -> true;
is_posix_code(?ENOSPC) -> true;
is_posix_code(?ENOSR) -> true;
is_posix_code(?ENOSTR) -> true;
is_posix_code(?ENOSYS) -> true;
is_posix_code(?ENOTBLK) -> true;
is_posix_code(?ENOTCONN) -> true;
is_posix_code(?ENOTDIR) -> true;
is_posix_code(?ENOTEMPTY) -> true;
is_posix_code(?ENOTNAM) -> true;
is_posix_code(?ENOTRECOVERABLE) -> true;
is_posix_code(?ENOTSOCK) -> true;
is_posix_code(?ENOTSUP) -> true;
is_posix_code(?ENOTTY) -> true;
is_posix_code(?ENOTUNIQ) -> true;
is_posix_code(?ENXIO) -> true;
is_posix_code(?EOPNOTSUPP) -> true;
is_posix_code(?EOVERFLOW) -> true;
is_posix_code(?EOWNERDEAD) -> true;
is_posix_code(?EPERM) -> true;
is_posix_code(?EPFNOSUPPORT) -> true;
is_posix_code(?EPIPE) -> true;
is_posix_code(?EPROTO) -> true;
is_posix_code(?EPROTONOSUPPORT) -> true;
is_posix_code(?EPROTOTYPE) -> true;
is_posix_code(?ERANGE) -> true;
is_posix_code(?EREMCHG) -> true;
is_posix_code(?EREMOTE) -> true;
is_posix_code(?EREMOTEIO) -> true;
is_posix_code(?ERESTART) -> true;
is_posix_code(?ERFKILL) -> true;
is_posix_code(?EROFS) -> true;
is_posix_code(?ESHUTDOWN) -> true;
is_posix_code(?ESOCKTNOSUPPORT) -> true;
is_posix_code(?ESPIPE) -> true;
is_posix_code(?ESRCH) -> true;
is_posix_code(?ESRMNT) -> true;
is_posix_code(?ESTALE) -> true;
is_posix_code(?ESTRPIPE) -> true;
is_posix_code(?ETIME) -> true;
is_posix_code(?ETIMEDOUT) -> true;
is_posix_code(?ETOOMANYREFS) -> true;
is_posix_code(?ETXTBSY) -> true;
is_posix_code(?EUCLEAN) -> true;
is_posix_code(?EUNATCH) -> true;
is_posix_code(?EUSERS) -> true;
is_posix_code(?EWOULDBLOCK) -> true;
is_posix_code(?EXDEV) -> true;
is_posix_code(?EXFULL) -> true;
is_posix_code(_) -> false.


-spec posix_codes() -> [errno()].
posix_codes() -> [
    ?E2BIG,
    ?EACCES,
    ?EADDRINUSE,
    ?EADDRNOTAVAIL,
    ?EADV,
    ?EAFNOSUPPORT,
    ?EAGAIN,
    ?EALREADY,
    ?EBADE,
    ?EBADF,
    ?EBADFD,
    ?EBADMSG,
    ?EBADR,
    ?EBADRQC,
    ?EBADSLT,
    ?EBFONT,
    ?EBUSY,
    ?ECANCELED,
    ?ECHILD,
    ?ECHRNG,
    ?ECOMM,
    ?ECONNABORTED,
    ?ECONNREFUSED,
    ?ECONNRESET,
    ?EDEADLK,
    ?EDESTADDRREQ,
    ?EDOM,
    ?EDOTDOT,
    ?EDQUOT,
    ?EEXIST,
    ?EFAULT,
    ?EFBIG,
    ?EHOSTDOWN,
    ?EHOSTUNREACH,
    ?EHWPOISON,
    ?EIDRM,
    ?EILSEQ,
    ?EINPROGRESS,
    ?EINTR,
    ?EINVAL,
    ?EIO,
    ?EISCONN,
    ?EISDIR,
    ?EISNAM,
    ?EKEYEXPIRED,
    ?EKEYREJECTED,
    ?EKEYREVOKED,
    ?EL2HLT,
    ?EL2NSYNC,
    ?EL3HLT,
    ?EL3RST,
    ?ELIBACC,
    ?ELIBBAD,
    ?ELIBEXEC,
    ?ELIBMAX,
    ?ELIBSCN,
    ?ELNRNG,
    ?ELOOP,
    ?EMEDIUMTYPE,
    ?EMFILE,
    ?EMLINK,
    ?EMSGSIZE,
    ?EMULTIHOP,
    ?ENAMETOOLONG,
    ?ENAVAIL,
    ?ENETDOWN,
    ?ENETRESET,
    ?ENETUNREACH,
    ?ENFILE,
    ?ENOANO,
    ?ENOBUFS,
    ?ENOCSI,
    ?ENODATA,
    ?ENODEV,
    ?ENOENT,
    ?ENOEXEC,
    ?ENOKEY,
    ?ENOLCK,
    ?ENOLINK,
    ?ENOMEDIUM,
    ?ENOMEM,
    ?ENOMSG,
    ?ENONET,
    ?ENOPKG,
    ?ENOPROTOOPT,
    ?ENOSPC,
    ?ENOSR,
    ?ENOSTR,
    ?ENOSYS,
    ?ENOTBLK,
    ?ENOTCONN,
    ?ENOTDIR,
    ?ENOTEMPTY,
    ?ENOTNAM,
    ?ENOTRECOVERABLE,
    ?ENOTSOCK,
    ?ENOTSUP,
    ?ENOTTY,
    ?ENOTUNIQ,
    ?ENXIO,
    ?EOPNOTSUPP,
    ?EOVERFLOW,
    ?EOWNERDEAD,
    ?EPERM,
    ?EPFNOSUPPORT,
    ?EPIPE,
    ?EPROTO,
    ?EPROTONOSUPPORT,
    ?EPROTOTYPE,
    ?ERANGE,
    ?EREMCHG,
    ?EREMOTE,
    ?EREMOTEIO,
    ?ERESTART,
    ?ERFKILL,
    ?EROFS,
    ?ESHUTDOWN,
    ?ESOCKTNOSUPPORT,
    ?ESPIPE,
    ?ESRCH,
    ?ESRMNT,
    ?ESTALE,
    ?ESTRPIPE,
    ?ETIME,
    ?ETIMEDOUT,
    ?ETOOMANYREFS,
    ?ETXTBSY,
    ?EUCLEAN,
    ?EUNATCH,
    ?EUSERS,
    ?EWOULDBLOCK,
    ?EXDEV,
    ?EXFULL
].


-spec to_json
    (undefined) -> null;
    (error()) -> json_utils:json_map().
to_json(undefined) ->
    null;

to_json(?ERR_UNRECOGNIZED_ERROR(ErrorAsJson)) ->
    % Carries errors that have not been recognized upon decoding.
    case maps:is_key(<<"description">>, ErrorAsJson) of
        true ->
            ErrorAsJson;
        false ->
            ErrorAsJson#{<<"description">> => <<"No description (unknown error).">>}
    end;

to_json(Error = ?ERR(Type)) ->
    Type:to_json(Error);

% TODO VFS-12637 - remove below cases after below errors are generated in new format
to_json(Error = ?ERROR_ALREADY_EXISTS) ->
    od_error_already_exists:to_json(Error);

to_json(Error = ?ERROR_NOT_FOUND) ->
    od_error_not_found:to_json(Error);

to_json(Error = ?ERROR_NOT_SUPPORTED) ->
    od_error_not_supported:to_json(Error);

to_json(Error = ?ERROR_TIMEOUT) ->
    od_error_timeout:to_json(Error);

to_json(OtherError) ->
    % Wildcard to catch all errors that might be returned by the application logic, but does
    % not match any error defined in this module. Inability to translate is treated as an
    % unexpected exception (an ?ERR_INTERNAL_SERVER_ERROR(ErrorRef) is returned).
    ReturnedError = ?catch_exceptions(error({cannot_translate_error, OtherError})),
    to_json(ReturnedError).


-spec from_json
    (null) -> undefined;
    (json_utils:json_map()) -> error().
from_json(null) ->
    undefined;

from_json(ErrorJson) ->
    try
        ErrorId = maps:get(<<"id">>, ErrorJson),
        ErrorType = maps:get(ErrorId, ?ERROR_ID_TO_TYPE_MAPPING),
        ErrorType:from_json(ErrorJson)
    catch _:_ ->
        ?ERR_UNRECOGNIZED_ERROR(?err_ctx(), ErrorJson)
    end.


-spec to_http_code(error()) -> od_error:http_code().
to_http_code(?ERR_UNRECOGNIZED_ERROR(_)) -> 
    ?HTTP_500_INTERNAL_SERVER_ERROR;

% TODO VFS-12637 - remove below cases after below errors are generated in new format
to_http_code(Error = ?ERROR_ALREADY_EXISTS) ->
    od_error_already_exists:to_http_code(Error);

to_http_code(Error = ?ERROR_NOT_FOUND) ->
    od_error_not_found:to_http_code(Error);

to_http_code(Error = ?ERROR_NOT_SUPPORTED) ->
    od_error_not_supported:to_http_code(Error);

to_http_code(Error = ?ERROR_TIMEOUT) ->
    od_error_timeout:to_http_code(Error);

to_http_code(Error = ?ERR(Type)) ->
    Type:to_http_code(Error);

to_http_code(_) ->
    % An error that to_json/1 turns into an ?ERR_INTERNAL_SERVER_ERROR(ErrorRef); it is
    % logged there, under the reference that the response carries.
    ?HTTP_500_INTERNAL_SERVER_ERROR.


-spec to_errno(error()) -> false | {true, errno()}.
to_errno(?ERR_UNRECOGNIZED_ERROR(_)) ->
    % An error that only a newer peer knows rarely passes when retried
    {true, ?EIO};

% TODO VFS-12637 - remove below cases after below errors are generated in new format
to_errno(Error = ?ERROR_ALREADY_EXISTS) ->
    od_error_already_exists:to_errno(Error);

to_errno(Error = ?ERROR_NOT_FOUND) ->
    od_error_not_found:to_errno(Error);

to_errno(Error = ?ERROR_NOT_SUPPORTED) ->
    od_error_not_supported:to_errno(Error);

to_errno(Error = ?ERROR_TIMEOUT) ->
    od_error_timeout:to_errno(Error);

to_errno(Error = ?ERR(Type)) ->
    Type:to_errno(Error);

to_errno(_) ->
    % The errno of the ?ERR_INTERNAL_SERVER_ERROR that to_json/1 turns the error into
    {true, ?EAGAIN}.
