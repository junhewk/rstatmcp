#ifndef RSTATMCP_TRANSPORT_H
#define RSTATMCP_TRANSPORT_H

#ifdef _WIN32
#ifndef _WIN32_WINNT
#define _WIN32_WINNT 0x0600
#endif
#ifndef WIN32_LEAN_AND_MEAN
#define WIN32_LEAN_AND_MEAN
#endif
#ifndef NOMINMAX
#define NOMINMAX
#endif
#include <winsock2.h>
#include <windows.h>
#else
#include <arpa/inet.h>
#include <fcntl.h>
#include <poll.h>
#include <sys/socket.h>
#include <time.h>
#include <unistd.h>
#endif

#include <algorithm>
#include <cerrno>
#include <cstdint>
#include <limits>
#include <stdexcept>
#include <string>
#include <utility>

namespace rstatmcp {

using Milliseconds = std::int64_t;
constexpr Milliseconds start_timeout = 45000;
constexpr Milliseconds reply_timeout = 54000;
constexpr std::size_t line_limit = 256 * 1024;
constexpr std::size_t request_limit = line_limit + 1024;
constexpr std::size_t answer_limit = 1024 * 1024;
constexpr std::size_t record_limit = 1024;

#ifdef _WIN32
using SocketId = SOCKET;
using PollFd = WSAPOLLFD;
using SocketLength = int;
constexpr SocketId invalid_socket = INVALID_SOCKET;
inline void close_socket(SocketId fd) { closesocket(fd); }
inline int socket_error() { return WSAGetLastError(); }
inline bool interrupted(int error) { return error == WSAEINTR; }
inline bool would_block(int error) { return error == WSAEWOULDBLOCK; }
inline int poll_sockets(PollFd* fds, std::size_t size, int timeout) {
  return WSAPoll(fds, static_cast<ULONG>(size), timeout);
}
inline Milliseconds now_ms() { return static_cast<Milliseconds>(GetTickCount64()); }
inline double process_id() { return GetCurrentProcessId(); }
#else
using SocketId = int;
using PollFd = pollfd;
using SocketLength = socklen_t;
constexpr SocketId invalid_socket = -1;
inline void close_socket(SocketId fd) { close(fd); }
inline int socket_error() { return errno; }
inline bool interrupted(int error) { return error == EINTR; }
inline bool would_block(int error) { return error == EAGAIN || error == EWOULDBLOCK; }
inline int poll_sockets(PollFd* fds, std::size_t size, int timeout) {
  return poll(fds, static_cast<nfds_t>(size), timeout);
}
inline Milliseconds now_ms() {
  timespec stamp{};
  clock_gettime(CLOCK_MONOTONIC, &stamp);
  return static_cast<Milliseconds>(stamp.tv_sec) * 1000 + stamp.tv_nsec / 1000000;
}
inline double process_id() { return getpid(); }
#endif

class Network {
 public:
  Network() {
#ifdef _WIN32
    WSADATA data;
    if (WSAStartup(MAKEWORD(2, 2), &data)) throw std::runtime_error("Could not initialize Winsock.");
#endif
  }
  ~Network() {
#ifdef _WIN32
    WSACleanup();
#endif
  }
  Network(const Network&) = delete;
  Network& operator=(const Network&) = delete;
};

class Socket {
 public:
  explicit Socket(SocketId fd = invalid_socket) : fd_(fd) {}
  ~Socket() { reset(); }
  Socket(Socket&& other) noexcept : fd_(std::exchange(other.fd_, invalid_socket)) {}
  Socket& operator=(Socket&& other) noexcept {
    reset();
    fd_ = std::exchange(other.fd_, invalid_socket);
    return *this;
  }
  SocketId get() const { return fd_; }
  explicit operator bool() const { return fd_ != invalid_socket; }
  void reset() {
    if (*this) close_socket(std::exchange(fd_, invalid_socket));
  }

 private:
  SocketId fd_;
};

inline bool prepare_socket(SocketId fd) {
#ifdef _WIN32
  unsigned long enabled = 1;
  return ioctlsocket(fd, FIONBIO, &enabled) == 0 &&
         SetHandleInformation(reinterpret_cast<HANDLE>(fd), HANDLE_FLAG_INHERIT, 0);
#else
#ifdef SO_NOSIGPIPE
  int enabled = 1;
  if (setsockopt(fd, SOL_SOCKET, SO_NOSIGPIPE, &enabled, sizeof(enabled)) != 0) return false;
#endif
  return fcntl(fd, F_SETFD, FD_CLOEXEC) == 0 && fcntl(fd, F_SETFL, O_NONBLOCK) == 0;
#endif
}

inline Socket open_socket(int type) {
  Socket fd(socket(AF_INET, type, 0));
  if (!fd || !prepare_socket(fd.get())) return Socket();
  return fd;
}

inline sockaddr_in loopback(int port) {
  sockaddr_in address{};
  address.sin_family = AF_INET;
  address.sin_addr.s_addr = htonl(INADDR_LOOPBACK);
  address.sin_port = htons(static_cast<unsigned short>(port));
  return address;
}

inline sockaddr_in bound_address(SocketId fd) {
  sockaddr_in address{};
  SocketLength size = sizeof(address);
  if (getsockname(fd, reinterpret_cast<sockaddr*>(&address), &size) != 0) {
    throw std::runtime_error("Could not read the socket address.");
  }
  return address;
}

inline Socket bind_loopback(int type) {
  Socket fd = open_socket(type);
  const auto address = loopback(0);
  if (!fd || bind(fd.get(), reinterpret_cast<const sockaddr*>(&address), sizeof(address)) != 0) {
    throw std::runtime_error("Could not bind a loopback socket.");
  }
  return fd;
}

inline int poll_timeout(Milliseconds deadline) {
  const auto remaining = std::clamp<Milliseconds>(deadline - now_ms(), 0,
                                                   std::numeric_limits<int>::max());
  return static_cast<int>(remaining);
}

inline bool ready(SocketId fd, short events, Milliseconds deadline) {
  PollFd handle{fd, events, 0};
  while (now_ms() < deadline) {
    const int result = poll_sockets(&handle, 1, poll_timeout(deadline));
    if (result > 0) return (handle.revents & (events | POLLHUP)) != 0;
    if (result == 0 || !interrupted(socket_error())) return false;
  }
  return false;
}

inline Socket connect_loopback(int port, Milliseconds deadline) {
  Socket fd = open_socket(SOCK_STREAM);
  if (!fd) return Socket();
  const auto address = loopback(port);
  if (connect(fd.get(), reinterpret_cast<const sockaddr*>(&address), sizeof(address)) == 0) return fd;
  const int error = socket_error();
#ifdef _WIN32
  if (error != WSAEWOULDBLOCK) return Socket();
#else
  if (error != EINPROGRESS && error != EINTR) return Socket();
#endif
  if (!ready(fd.get(), POLLOUT, deadline)) return Socket();
  int status = 0;
  SocketLength size = sizeof(status);
  if (getsockopt(fd.get(), SOL_SOCKET, SO_ERROR, reinterpret_cast<char*>(&status), &size) != 0 ||
      status != 0) return Socket();
  return fd;
}

inline int send_bytes(SocketId fd, const char* bytes, std::size_t size) {
#ifdef MSG_NOSIGNAL
  constexpr int flags = MSG_NOSIGNAL;
#else
  constexpr int flags = 0;
#endif
  return static_cast<int>(send(fd, bytes, static_cast<int>(size), flags));
}

inline bool send_all(SocketId fd, const std::string& bytes, Milliseconds deadline) {
  std::size_t sent = 0;
  while (sent < bytes.size() && now_ms() < deadline) {
    const int count = send_bytes(fd, bytes.data() + sent, bytes.size() - sent);
    if (count > 0) {
      sent += count;
    } else if (count == 0 || (!interrupted(socket_error()) &&
              !(would_block(socket_error()) && ready(fd, POLLOUT, deadline)))) {
      return false;
    }
  }
  return sent == bytes.size();
}

// The caller can reuse the buffer for the reply after reading the start acknowledgement.
inline bool read_line(SocketId fd, std::string& buffer, std::size_t limit, Milliseconds deadline,
                      std::string& line) {
  while (now_ms() < deadline) {
    const auto end = buffer.find('\n');
    if (end != std::string::npos) {
      if (end > limit) return false;
      line = buffer.substr(0, end);
      buffer.erase(0, end + 1);
      return true;
    }
    if (buffer.size() > limit || !ready(fd, POLLIN, deadline)) return false;
    char bytes[8192];
    const int count = static_cast<int>(recv(fd, bytes, sizeof(bytes), 0));
    if (count > 0) {
      buffer.append(bytes, count);
    } else if (count == 0 || !(would_block(socket_error()) || interrupted(socket_error()))) {
      return false;
    }
  }
  return false;
}

}  // namespace rstatmcp
#endif
