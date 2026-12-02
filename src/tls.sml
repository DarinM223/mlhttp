functor TlsFn(OpenSSL: OPENSSL) =
struct
  structure TlsTransport =
  struct
    type 'a sock = OpenSSL.ssl

    fun recvArr (ssl, slice) = OpenSSL.read (ssl, slice)
    fun sendVec (ssl, slice) = OpenSSL.writeVec (ssl, slice)
    fun sendArr (ssl, slice) = OpenSSL.writeArr (ssl, slice)
    fun close ssl = OpenSSL.shutdown ssl
  end

  structure Tls =
  struct
    fun socketFd (socket: ('a, 'b) Socket.sock) =
      case Posix.FileSys.iodToFD (Socket.ioDesc socket) of
        SOME fd => SysWord.toIntX (Posix.FileSys.fdToWord fd)
      | NONE => raise Fail "Tls.socketFd: socket has no file descriptor"

    fun accept (context, socket) =
      let
        val ssl = OpenSSL.newConnection context
      in
        (OpenSSL.setFd (ssl, socketFd socket); OpenSSL.accept ssl; ssl)
        handle e => (OpenSSL.free ssl; raise e)
      end

    fun connect (context, socket) =
      let
        val ssl = OpenSSL.newConnection context
      in
        (OpenSSL.setFd (ssl, socketFd socket); OpenSSL.connect ssl; ssl)
        handle e => (OpenSSL.free ssl; raise e)
      end

    fun close (ssl, socket) =
      (OpenSSL.shutdown ssl; OpenSSL.free ssl; Socket.close socket)
  end

  structure TlsServer =
  struct
    structure Server = TransportServerFn(TlsTransport)
    open Server

    fun initTls (context, socket) =
      init (Tls.accept (context, socket))
  end
end
