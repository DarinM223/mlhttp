signature OPENSSL =
sig
  type ctx
  type ssl

  exception Error of string

  val sslFiletypePem: int
  val maxRecordSize: int

  (* SSL_get_error results. *)
  val errorNone: int
  val errorSsl: int
  val errorWantRead: int
  val errorWantWrite: int
  val errorSyscall: int
  val errorZeroReturn: int

  datatype method = Server | Client

  datatype verify = NoVerify | VerifyPeer | VerifyPeerOrFail

  type contextOptions =
    { method: method
    , certificate: string option
    , privateKey: string option
    , caFile: string option
    , verify: verify
    }

  val newContext: contextOptions -> ctx
  val freeContext: ctx -> unit

  val newConnection: ctx -> ssl
  val setFd: ssl * int -> unit
  val accept: ssl -> unit
  val connect: ssl -> unit
  val read: ssl * Word8ArraySlice.slice -> int
  val writeVec: ssl * Word8VectorSlice.slice -> int
  val writeArr: ssl * Word8ArraySlice.slice -> int
  val shutdown: ssl -> unit
  val free: ssl -> unit
end
