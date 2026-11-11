%%%-------------------------------------------------------------------
%%% This file has been automatically generated - DO NOT EDIT!!!
%%%
%%% @copyright (C) 2026 Onedata (onedata.org)
%%% This software is released under the MIT license
%%% cited in 'LICENSE.txt'.
%%% @end
%%%-------------------------------------------------------------------
%%% @doc
%%% Macros for POSIX error codes. Their type is od_error:errno().
%%% @end
%%%-------------------------------------------------------------------

-ifndef(ERRNO_HRL).
-define(ERRNO_HRL, 1).

% success status - not an error code (see errors:is_posix_code/1)
-define(OK, ok).

-define(E2BIG, e2big).
-define(EACCES, eacces).
-define(EADDRINUSE, eaddrinuse).
-define(EADDRNOTAVAIL, eaddrnotavail).
-define(EADV, eadv).
-define(EAFNOSUPPORT, eafnosupport).
-define(EAGAIN, eagain).
-define(EALREADY, ealready).
-define(EBADE, ebade).
-define(EBADF, ebadf).
-define(EBADFD, ebadfd).
-define(EBADMSG, ebadmsg).
-define(EBADR, ebadr).
-define(EBADRQC, ebadrqc).
-define(EBADSLT, ebadslt).
-define(EBFONT, ebfont).
-define(EBUSY, ebusy).
-define(ECANCELED, ecanceled).
-define(ECHILD, echild).
-define(ECHRNG, echrng).
-define(ECOMM, ecomm).
-define(ECONNABORTED, econnaborted).
-define(ECONNREFUSED, econnrefused).
-define(ECONNRESET, econnreset).
-define(EDEADLK, edeadlk).
-define(EDESTADDRREQ, edestaddrreq).
-define(EDOM, edom).
-define(EDOTDOT, edotdot).
-define(EDQUOT, edquot).
-define(EEXIST, eexist).
-define(EFAULT, efault).
-define(EFBIG, efbig).
-define(EHOSTDOWN, ehostdown).
-define(EHOSTUNREACH, ehostunreach).
-define(EHWPOISON, ehwpoison).
-define(EIDRM, eidrm).
-define(EILSEQ, eilseq).
-define(EINPROGRESS, einprogress).
-define(EINTR, eintr).
-define(EINVAL, einval).
-define(EIO, eio).
-define(EISCONN, eisconn).
-define(EISDIR, eisdir).
-define(EISNAM, eisnam).
-define(EKEYEXPIRED, ekeyexpired).
-define(EKEYREJECTED, ekeyrejected).
-define(EKEYREVOKED, ekeyrevoked).
-define(EL2HLT, el2hlt).
-define(EL2NSYNC, el2nsync).
-define(EL3HLT, el3hlt).
-define(EL3RST, el3rst).
-define(ELIBACC, elibacc).
-define(ELIBBAD, elibbad).
-define(ELIBEXEC, elibexec).
-define(ELIBMAX, elibmax).
-define(ELIBSCN, elibscn).
-define(ELNRNG, elnrng).
-define(ELOOP, eloop).
-define(EMEDIUMTYPE, emediumtype).
-define(EMFILE, emfile).
-define(EMLINK, emlink).
-define(EMSGSIZE, emsgsize).
-define(EMULTIHOP, emultihop).
-define(ENAMETOOLONG, enametoolong).
-define(ENAVAIL, enavail).
-define(ENETDOWN, enetdown).
-define(ENETRESET, enetreset).
-define(ENETUNREACH, enetunreach).
-define(ENFILE, enfile).
-define(ENOANO, enoano).
-define(ENOBUFS, enobufs).
-define(ENOCSI, enocsi).
-define(ENODATA, enodata).
-define(ENODEV, enodev).
-define(ENOENT, enoent).
-define(ENOEXEC, enoexec).
-define(ENOKEY, enokey).
-define(ENOLCK, enolck).
-define(ENOLINK, enolink).
-define(ENOMEDIUM, enomedium).
-define(ENOMEM, enomem).
-define(ENOMSG, enomsg).
-define(ENONET, enonet).
-define(ENOPKG, enopkg).
-define(ENOPROTOOPT, enoprotoopt).
-define(ENOSPC, enospc).
-define(ENOSR, enosr).
-define(ENOSTR, enostr).
-define(ENOSYS, enosys).
-define(ENOTBLK, enotblk).
-define(ENOTCONN, enotconn).
-define(ENOTDIR, enotdir).
-define(ENOTEMPTY, enotempty).
-define(ENOTNAM, enotnam).
-define(ENOTRECOVERABLE, enotrecoverable).
-define(ENOTSOCK, enotsock).
-define(ENOTSUP, enotsup).
-define(ENOTTY, enotty).
-define(ENOTUNIQ, enotuniq).
-define(ENXIO, enxio).
-define(EOPNOTSUPP, eopnotsupp).
-define(EOVERFLOW, eoverflow).
-define(EOWNERDEAD, eownerdead).
-define(EPERM, eperm).
-define(EPFNOSUPPORT, epfnosupport).
-define(EPIPE, epipe).
-define(EPROTO, eproto).
-define(EPROTONOSUPPORT, eprotonosupport).
-define(EPROTOTYPE, eprototype).
-define(ERANGE, erange).
-define(EREMCHG, eremchg).
-define(EREMOTE, eremote).
-define(EREMOTEIO, eremoteio).
-define(ERESTART, erestart).
-define(ERFKILL, erfkill).
-define(EROFS, erofs).
-define(ESHUTDOWN, eshutdown).
-define(ESOCKTNOSUPPORT, esocktnosupport).
-define(ESPIPE, espipe).
-define(ESRCH, esrch).
-define(ESRMNT, esrmnt).
-define(ESTALE, estale).
-define(ESTRPIPE, estrpipe).
-define(ETIME, etime).
-define(ETIMEDOUT, etimedout).
-define(ETOOMANYREFS, etoomanyrefs).
-define(ETXTBSY, etxtbsy).
-define(EUCLEAN, euclean).
-define(EUNATCH, eunatch).
-define(EUSERS, eusers).
-define(EWOULDBLOCK, ewouldblock).
-define(EXDEV, exdev).
-define(EXFULL, exfull).

-define(ENOATTR, ?ENODATA).

-endif.
