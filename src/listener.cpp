#include "transport.h"
#include "protocol.h"

#include <Rcpp.h>
#include <later_api.h>
#include <R_ext/Rdynload.h>
#include <R_ext/Visibility.h>

#include <atomic>
#include <deque>
#include <memory>
#include <mutex>
#include <thread>
#include <vector>

#ifndef _WIN32
#include <sys/file.h>
#endif

namespace rstatmcp {
namespace {

enum class Phase { waiting, started, finished, cancelled };

struct Call {
  SocketId fd;
  Milliseconds claim_by;
  Milliseconds reply_by;
  std::string request;
  Phase phase = Phase::waiting;
  std::string answer;
};

struct Client {
  Socket socket;
  Milliseconds expires;
  std::string input;
  std::string output;
  std::size_t sent = 0;
  std::shared_ptr<Call> call;
  bool acknowledged = false;
  bool answered = false;
};

class Listener : public std::enable_shared_from_this<Listener> {
 public:
  Listener(std::string token, int loop, Rcpp::Function callback)
      : token_(std::move(token)), loop_(loop), callback_(std::move(callback)),
        listener_(bind_loopback(SOCK_STREAM)), wake_read_(bind_loopback(SOCK_DGRAM)),
        wake_write_(open_socket(SOCK_DGRAM)) {
    auto address = bound_address(wake_read_.get());
    if (!wake_write_ || listen(listener_.get(), 16) != 0 ||
        connect(wake_write_.get(), reinterpret_cast<const sockaddr*>(&address), sizeof(address)) != 0) {
      throw std::runtime_error("Could not start the loopback listener.");
    }
    address = bound_address(wake_write_.get());
    if (connect(wake_read_.get(), reinterpret_cast<const sockaddr*>(&address), sizeof(address)) != 0) {
      throw std::runtime_error("Could not connect the listener wakeup socket.");
    }
  }

  ~Listener() { stop(); }

  int port() const { return ntohs(bound_address(listener_.get()).sin_port); }
  void start() { thread_ = std::thread([this] { serve(); }); }
  void stop() {
    stopping_.store(true);
    wake();
    if (thread_.joinable()) thread_.join();
  }
  bool running() const { return !stopping_.load(); }

 private:
  const std::string token_;
  const int loop_;
  const Rcpp::Function callback_;
  const double pid_ = process_id();
  Network network_;
  Socket listener_;
  Socket wake_read_;
  Socket wake_write_;
  std::thread thread_;
  std::atomic<bool> stopping_{false};
  std::mutex mutex_;
  std::deque<std::shared_ptr<Call>> waiting_;
  std::shared_ptr<Call> active_;
  bool scheduled_ = false;
  bool retired_ = false;

  void wake() { send_bytes(wake_write_.get(), "w", 1); }

  // Both the claim and cancellation are serialized with the socket's owner.
  static bool client_waiting(SocketId fd) {
    char byte;
    return recv(fd, &byte, 1, MSG_PEEK) < 0 && would_block(socket_error());
  }

  static void dispatch(void* context) {
    auto* listener = static_cast<Listener*>(context);
    if (listener->pid_ == process_id()) listener->run_on_main();
  }

  void schedule() {
    if (scheduled_) return;
    scheduled_ = true;
    later::later(dispatch, this, 0, loop_);
  }

  void schedule_next() {
    std::lock_guard<std::mutex> guard(mutex_);
    if (stopping_.load() || active_ || waiting_.empty()) return;
    active_ = std::move(waiting_.front());
    waiting_.pop_front();
    schedule();
  }

  void run_on_main() {
    // R code may detach the package from inside this callback.
    auto self = shared_from_this();
    std::shared_ptr<Call> call;
    {
      std::lock_guard<std::mutex> guard(mutex_);
      scheduled_ = false;
      if (!retired_) {
        call = active_;
        if (stopping_.load() || !call || call->phase != Phase::waiting) return;
        if (now_ms() >= call->claim_by || !client_waiting(call->fd)) {
          call->phase = Phase::cancelled;
          wake();
          return;
        }
        call->phase = Phase::started;
      }
    }
    wake();
    if (!call) {
      // An authenticated replacement is announced on the R main thread.
      try { callback_(R_NilValue, 0); } catch (...) {}
      return;
    }

    std::string answer;
    try {
      Rcpp::CharacterVector request(1);
      SET_STRING_ELT(request, 0, Rf_mkCharLenCE(call->request.data(), call->request.size(), CE_UTF8));
      const double remaining = (call->reply_by - now_ms()) / 1000.0;
      if (remaining > 0) {
        Rcpp::CharacterVector result(callback_(request, remaining));
        if (result.size() == 1 && STRING_ELT(result, 0) != NA_STRING) {
          answer = Rf_translateCharUTF8(STRING_ELT(result, 0));
        }
      }
    } catch (...) {}

    {
      std::lock_guard<std::mutex> guard(mutex_);
      if (call->phase == Phase::started) {
        call->phase = Phase::finished;
        if (answer.size() <= answer_limit) call->answer = std::move(answer);
      }
      active_.reset();
    }
    wake();
  }

  void close_client(Client& client) {
    if (auto call = std::move(client.call)) {
      std::lock_guard<std::mutex> guard(mutex_);
      if (active_ == call) {
        // A running R callback still owns the slot after its peer disconnects.
        if (call->phase != Phase::started) active_.reset();
      } else if (call->phase == Phase::waiting) {
        waiting_.erase(std::remove(waiting_.begin(), waiting_.end(), call), waiting_.end());
      }
      call->phase = Phase::cancelled;
    }
    client.socket.reset();
  }

  void receive(Client& client) {
    char bytes[8192];
    const int count = static_cast<int>(recv(client.socket.get(), bytes, sizeof(bytes), 0));
    if (count <= 0) {
      if (count == 0 || !(would_block(socket_error()) || interrupted(socket_error()))) close_client(client);
      return;
    }
    if (client.call) return close_client(client);  // One request per connection.
    client.input.append(bytes, count);
    const auto end = client.input.find('\n');
    if (client.input.size() > request_limit + 1 || (end != std::string::npos && end + 1 != client.input.size())) {
      return close_client(client);
    }
    if (end == std::string::npos) return;
    client.input.pop_back();

    Document request;
    if (!parse(request, client.input) || !request.IsObject() ||
        string(field(request, "token")) != token_) return close_client(client);
    const auto& retire = field(request, "retire");
    if (retire.IsTrue()) {
      std::lock_guard<std::mutex> guard(mutex_);
      retired_ = true;
      stopping_.store(true);
      schedule();
      send_bytes(client.socket.get(), "retired\n", 8);
      return;
    }
    const auto& claim_by = field(request, "claim_by");
    const auto& reply_by = field(request, "reply_by");
    const auto now = now_ms();
    if (string(field(request, "name")).empty() || !claim_by.IsInt64() || !reply_by.IsInt64() ||
        claim_by.GetInt64() <= now || claim_by.GetInt64() > now + start_timeout ||
        reply_by.GetInt64() <= claim_by.GetInt64() || reply_by.GetInt64() > now + reply_timeout) {
      return close_client(client);
    }
    std::lock_guard<std::mutex> guard(mutex_);
    if (stopping_.load()) {
      client.socket.reset();
      return;
    }
    auto call = std::make_shared<Call>();
    call->fd = client.socket.get();
    call->claim_by = claim_by.GetInt64();
    call->reply_by = reply_by.GetInt64();
    call->request = std::move(client.input);
    waiting_.push_back(call);
    client.call = std::move(call);
  }

  void collect_reply(Client& client) {
    if (!client.call) return;
    bool cancel;
    {
      std::lock_guard<std::mutex> guard(mutex_);
      const auto& call = *client.call;
      cancel = call.phase == Phase::cancelled || (call.phase == Phase::finished && call.answer.empty());
      if (!cancel && !client.acknowledged && call.phase != Phase::waiting) {
        client.output = "start\n";
        client.acknowledged = true;
      }
      if (!cancel && !client.answered && call.phase == Phase::finished) {
        client.output += call.answer;
        client.output += '\n';
        client.answered = true;
      }
      client.expires = client.acknowledged ? call.reply_by : call.claim_by;
    }
    if (cancel) close_client(client);
  }

  void send_reply(Client& client) {
    const int count = send_bytes(client.socket.get(), client.output.data() + client.sent,
                                 client.output.size() - client.sent);
    if (count > 0) {
      client.sent += count;
      if (client.answered && client.sent == client.output.size()) close_client(client);
    } else if (count == 0 || !(would_block(socket_error()) || interrupted(socket_error()))) {
      close_client(client);
    }
  }

  void poll_clients(std::vector<Client>& clients) {
    std::vector<PollFd> handles{{wake_read_.get(), POLLIN, 0}, {listener_.get(), POLLIN, 0}};
    Milliseconds deadline = now_ms() + std::numeric_limits<int>::max();
    for (auto& client : clients) {
      short events = POLLIN;
      if (client.sent < client.output.size()) events |= POLLOUT;
      handles.push_back({client.socket.get(), events, 0});
      deadline = std::min(deadline, client.expires);
    }
    const int timeout = clients.empty() ? -1 : poll_timeout(deadline);
    if (poll_sockets(handles.data(), handles.size(), timeout) < 0) {
      if (interrupted(socket_error())) return;
      throw std::runtime_error("Polling the loopback listener failed.");
    }
    if (stopping_.load()) return;
    if (handles[0].revents & POLLIN) {
      char byte;
      while (recv(wake_read_.get(), &byte, 1, 0) > 0) {}
    }
    for (std::size_t index = 0; index < clients.size(); ++index) {
      auto& client = clients[index];
      const auto events = handles[index + 2].revents;
      if (events & (POLLERR | POLLHUP | POLLNVAL)) {
        close_client(client);
        continue;
      }
      if (events & POLLIN) receive(client);
      if (stopping_.load()) return;
      if (client.socket && (events & POLLOUT)) send_reply(client);
    }
    if (handles[1].revents & POLLIN) {
      Socket accepted(accept(listener_.get(), nullptr, nullptr));
      if (accepted && clients.size() < 16 && prepare_socket(accepted.get())) {
        clients.push_back({std::move(accepted), now_ms() + start_timeout, {}, {}, 0, {}, false, false});
      }
    }
  }

  void serve() noexcept {
    std::vector<Client> clients;
    try {
      while (!stopping_.load()) {
        for (auto& client : clients) {
          collect_reply(client);
          if (now_ms() >= client.expires) close_client(client);
        }
        clients.erase(std::remove_if(clients.begin(), clients.end(),
                                     [](const Client& client) { return !client.socket; }), clients.end());
        schedule_next();
        poll_clients(clients);
      }
    } catch (...) {
      stopping_.store(true);
    }
    for (auto& client : clients) close_client(client);
    listener_.reset();
  }
};

struct ListenerHandle {
  double pid = process_id();
  std::shared_ptr<Listener> listener;
};

ListenerHandle* owned_handle(SEXP handle) {
  auto* value = static_cast<ListenerHandle*>(R_ExternalPtrAddr(handle));
  return value && value->pid == process_id() ? value : nullptr;
}

// Serialize publishers and conditional removals without a second exchange file.
class RecordLock {
 public:
  RecordLock(const std::string& directory, const std::string& key) {
#ifdef _WIN32
    (void)directory;
    mutex_ = CreateMutexA(nullptr, FALSE, key.c_str());
    if (mutex_) {
      const auto status = WaitForSingleObject(mutex_, 3000);
      if (status == WAIT_OBJECT_0 || status == WAIT_ABANDONED) return;
      CloseHandle(mutex_);
    }
#else
    (void)key;
    fd_ = open(directory.c_str(), O_RDONLY | O_CLOEXEC | O_DIRECTORY);
    if (fd_ >= 0) {
      int status;
      do { status = flock(fd_, LOCK_EX); } while (status != 0 && errno == EINTR);
      if (status == 0) return;
      close(fd_);
    }
#endif
    throw std::runtime_error("Could not lock the session record directory.");
  }
  ~RecordLock() {
#ifdef _WIN32
    ReleaseMutex(mutex_);
    CloseHandle(mutex_);
#else
    close(fd_);
#endif
  }
  RecordLock(const RecordLock&) = delete;
  RecordLock& operator=(const RecordLock&) = delete;

 private:
#ifdef _WIN32
  HANDLE mutex_;
#else
  int fd_;
#endif
};

std::string utf8(SEXP value) {
  return Rf_translateCharUTF8(STRING_ELT(value, 0));
}

extern "C" SEXP listener_start(SEXP token, SEXP loop, SEXP callback) {
  BEGIN_RCPP
  auto handle = std::make_unique<ListenerHandle>();
  handle->listener = std::make_shared<Listener>(utf8(token), Rcpp::as<int>(loop), Rcpp::Function(callback));
  const auto port = handle->listener->port();
  Rcpp::XPtr<ListenerHandle> pointer(handle.get(), false);
  auto result = Rcpp::List::create(Rcpp::_["handle"] = pointer, Rcpp::_["port"] = port);
  handle->listener->start();
  handle.release();
  return result;
  END_RCPP
}

extern "C" SEXP listener_stop(SEXP pointer) {
  BEGIN_RCPP
  if (auto* handle = owned_handle(pointer)) handle->listener->stop();
  return R_NilValue;
  END_RCPP
}

extern "C" SEXP listener_release(SEXP pointer) {
  BEGIN_RCPP
  if (auto* handle = owned_handle(pointer)) {
    delete handle;
    R_ClearExternalPtr(pointer);
  }
  return R_NilValue;
  END_RCPP
}

extern "C" SEXP listener_running(SEXP pointer) {
  BEGIN_RCPP
  const auto* handle = owned_handle(pointer);
  return Rcpp::wrap(handle && handle->listener->running());
  END_RCPP
}

extern "C" SEXP listener_retire(SEXP port, SEXP token) {
  BEGIN_RCPP
  Network network;
  const auto deadline = now_ms() + 1000;
  auto socket = connect_loopback(Rcpp::as<int>(port), deadline);
  if (socket) {
    Document request(rapidjson::kObjectType);
    auto& allocator = request.GetAllocator();
    request.AddMember("token", string_value(utf8(token), allocator), allocator);
    request.AddMember("retire", true, allocator);
    if (send_all(socket.get(), json(request) + '\n', deadline)) {
      std::string buffer;
      std::string reply;
      read_line(socket.get(), buffer, 16, deadline, reply);
    }
  }
  return R_NilValue;
  END_RCPP
}

extern "C" SEXP with_record_lock(SEXP directory, SEXP key, SEXP callback) {
  BEGIN_RCPP
  const RecordLock lock(utf8(directory), utf8(key));
  return Rcpp::Function(callback)();
  END_RCPP
}

}  // namespace
}  // namespace rstatmcp

extern "C" void attribute_visible R_init_rstatmcp(DllInfo* dll) {
  using namespace rstatmcp;
  static const R_CallMethodDef methods[] = {
    {"listener_start", reinterpret_cast<DL_FUNC>(listener_start), 3},
    {"listener_stop", reinterpret_cast<DL_FUNC>(listener_stop), 1},
    {"listener_release", reinterpret_cast<DL_FUNC>(listener_release), 1},
    {"listener_running", reinterpret_cast<DL_FUNC>(listener_running), 1},
    {"listener_retire", reinterpret_cast<DL_FUNC>(listener_retire), 2},
    {"with_record_lock", reinterpret_cast<DL_FUNC>(with_record_lock), 3},
    {nullptr, nullptr, 0}
  };
  R_registerRoutines(dll, nullptr, methods, nullptr, nullptr);
  R_useDynamicSymbols(dll, FALSE);
  R_forceSymbols(dll, TRUE);
}
