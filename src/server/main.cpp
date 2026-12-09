#include "../transport.h"
#include "../protocol.h"

#include <cmath>
#include <cstdio>
#include <iostream>
#include <iterator>

#ifdef _WIN32
#include <fcntl.h>
#include <io.h>
#include <shellapi.h>
#else
#include <sys/stat.h>
#endif

namespace rstatmcp {
namespace {

using Path = std::basic_string<
#ifdef _WIN32
    wchar_t
#else
    char
#endif
    >;

std::string read_record(const Path& path, std::size_t limit) {
  std::string bytes(limit + 1, '\0');
#ifdef _WIN32
  const auto fd = CreateFileW(path.c_str(), GENERIC_READ, FILE_SHARE_READ | FILE_SHARE_DELETE | FILE_SHARE_WRITE,
                              nullptr, OPEN_EXISTING, FILE_FLAG_OPEN_REPARSE_POINT, nullptr);
  if (fd == INVALID_HANDLE_VALUE) return {};
  BY_HANDLE_FILE_INFORMATION info{};
  DWORD count = 0;
  const bool success = GetFileType(fd) == FILE_TYPE_DISK && GetFileInformationByHandle(fd, &info) &&
    !(info.dwFileAttributes & (FILE_ATTRIBUTE_DIRECTORY | FILE_ATTRIBUTE_REPARSE_POINT)) &&
    ReadFile(fd, bytes.data(), static_cast<DWORD>(bytes.size()), &count, nullptr);
  CloseHandle(fd);
  if (!success || count > limit) return {};
#else
  const int fd = open(path.c_str(), O_RDONLY | O_NONBLOCK | O_CLOEXEC | O_NOFOLLOW);
  if (fd < 0) return {};
  struct stat info{};
  const auto count = fstat(fd, &info) == 0 && S_ISREG(info.st_mode) ?
    read(fd, bytes.data(), bytes.size()) : -1;
  close(fd);
  if (count < 0 || static_cast<std::size_t>(count) > limit) return {};
#endif
  bytes.resize(static_cast<std::size_t>(count));
  return bytes;
}

Value tool_error(std::string_view message, Allocator& allocator) {
  Value text(rapidjson::kObjectType);
  text.AddMember("type", "text", allocator);
  text.AddMember("text", string_value(message, allocator), allocator);
  Value content(rapidjson::kArrayType);
  content.PushBack(text, allocator);
  Value result(rapidjson::kObjectType);
  result.AddMember("content", content, allocator);
  result.AddMember("isError", true, allocator);
  return result;
}

Value relay(const Value& params, const Path& record, const Value& catalog,
            Allocator& allocator) {
  const auto start = now_ms();
  const auto claim_by = start + start_timeout;
  const auto reply_by = start + reply_timeout;
  const auto no_session = string(field(catalog, "no_live_session"));
  const auto busy = string(field(catalog, "session_busy"));
  Document session;
  if (!parse(session, read_record(record, record_limit)) || !valid_port(field(session, "port")) ||
      !valid_token(string(field(session, "token"))) || !field(session, "pid").IsUint() ||
      field(session, "pid").GetUint() == 0) {
    return tool_error(no_session, allocator);
  }

  auto socket = connect_loopback(field(session, "port").GetInt(), claim_by);
  if (!socket) return tool_error(no_session, allocator);

  Document call(rapidjson::kObjectType);
  auto& call_memory = call.GetAllocator();
  call.AddMember("token", Value(field(session, "token"), call_memory), call_memory);
  call.AddMember("name", Value(field(params, "name"), call_memory), call_memory);
  call.AddMember("arguments", Value(field(params, "arguments"), call_memory), call_memory);
  call.AddMember("claim_by", claim_by, call_memory);
  call.AddMember("reply_by", reply_by, call_memory);
  const auto payload = json(call);
  std::string buffer;
  std::string line;
  Document result;
  if (payload.size() > request_limit || !send_all(socket.get(), payload + '\n', claim_by) ||
      !read_line(socket.get(), buffer, 16, claim_by, line) || line != "start" ||
      !read_line(socket.get(), buffer, answer_limit, reply_by, line) ||
      !parse(result, line) || !field(result, "content").IsArray()) {
    return tool_error(busy, allocator);
  }
  return Value(result, allocator);
}

bool valid_id(const Value& id) {
  if (id.IsString()) return true;
  if (!id.IsNumber()) return false;
  const auto number = id.GetDouble();
  return std::isfinite(number) && std::trunc(number) == number;
}

class Server {
 public:
  Server(const Path& catalog, Path record, std::string version)
      : record_(std::move(record)), version_(std::move(version)) {
    if (!parse(catalog_, read_record(catalog, 65536)) || !field(catalog_, "tools").IsArray()) {
      throw std::runtime_error("Could not read the MCP tool catalog.");
    }
  }

  void serve() const {
    std::string line;
    line.reserve(8192);
    bool oversized = false;
    for (int next = std::cin.get(); ; next = std::cin.get()) {
      if (next != '\n' && next != EOF) {
        if (line.size() == line_limit) oversized = true;
        if (!oversized) line.push_back(static_cast<char>(next));
        continue;
      }
      if (oversized) {
        write_error(Value(), -32700, "rpc_line_limit");
      } else if (line.find_first_not_of(" \t\r") != std::string::npos) {
        dispatch(line);
      }
      if (next == EOF || !std::cout) return;
      line.clear();
      oversized = false;
    }
  }

 private:
  Document catalog_;
  Path record_;
  std::string version_;

  static Document envelope(const Value& id) {
    Document reply(rapidjson::kObjectType);
    auto& allocator = reply.GetAllocator();
    reply.AddMember("jsonrpc", "2.0", allocator);
    reply.AddMember("id", Value(id, allocator), allocator);
    return reply;
  }

  static void write(const Value& reply) {
    std::cout << json(reply) << '\n' << std::flush;
  }

  void write_error(const Value& id, int code, const char* key) const {
    auto reply = envelope(id);
    auto& allocator = reply.GetAllocator();
    Value error(rapidjson::kObjectType);
    error.AddMember("code", code, allocator);
    error.AddMember("message", Value(field(catalog_, key), allocator), allocator);
    reply.AddMember("error", error, allocator);
    write(reply);
  }

  Value initialize(const Value& params, Allocator& allocator) const {
    constexpr std::string_view versions[] = {"2025-11-25", "2025-06-18", "2025-03-26", "2024-11-05"};
    auto protocol = string(field(params, "protocolVersion"));
    if (std::find(std::begin(versions), std::end(versions), protocol) == std::end(versions)) {
      protocol = versions[0];
    }
    Value info(rapidjson::kObjectType);
    info.AddMember("name", "rstatmcp", allocator);
    info.AddMember("version", string_value(version_, allocator), allocator);
    Value capabilities(rapidjson::kObjectType);
    capabilities.AddMember("tools", Value(rapidjson::kObjectType), allocator);
    std::string instructions;
    for (const char* key : {"instructions", "language_rule", "practice_rule", "pick_rule"}) {
      if (!instructions.empty()) instructions += ' ';
      instructions += string(field(catalog_, key));
    }
    Value result(rapidjson::kObjectType);
    result.AddMember("protocolVersion", string_value(protocol, allocator), allocator);
    result.AddMember("serverInfo", info, allocator);
    result.AddMember("capabilities", capabilities, allocator);
    result.AddMember("instructions", string_value(instructions, allocator), allocator);
    return result;
  }

  void dispatch(const std::string& line) const {
    Document request;
    if (!parse(request, line)) return write_error(Value(), -32700, "rpc_parse_error");
    const auto& id = field(request, "id");
    const auto& method = field(request, "method");
    if (!request.IsObject() || string(field(request, "jsonrpc")) != "2.0" || !method.IsString()) {
      const Value without_id;
      return write_error(valid_id(id) ? id : without_id, -32600, "rpc_invalid_request");
    }
    if (!request.HasMember("id")) return;
    if (!valid_id(id)) return write_error(Value(), -32600, "rpc_invalid_request");

    const auto& params = field(request, "params");
    const auto& tools = field(catalog_, "tools");
    auto reply = envelope(id);
    auto& allocator = reply.GetAllocator();
    Value result(rapidjson::kObjectType);
    const auto name = string(method);
    if (name == "initialize") {
      if (request.HasMember("params") && !params.IsObject()) {
        return write_error(id, -32602, "rpc_invalid_params");
      }
      result = initialize(params, allocator);
    } else if (name == "tools/list") {
      result.AddMember("tools", Value(tools, allocator), allocator);
    } else if (name == "tools/call") {
      const auto tool = string(field(params, "name"));
      const bool known = std::any_of(tools.Begin(), tools.End(), [tool](const Value& candidate) {
        return string(field(candidate, "name")) == tool;
      });
      if (tool.empty() || !known) return write_error(id, -32602, "rpc_unknown_tool");
      result = relay(params, record_, catalog_, allocator);
    } else if (name != "ping") {
      return write_error(id, -32601, "rpc_method_not_found");
    }
    reply.AddMember("result", result, allocator);
    write(reply);
  }
};

int run(const Path& catalog, const Path& record, std::string version) {
  try {
    Network network;
    std::ios::sync_with_stdio(false);
    std::cin.tie(nullptr);
    Server(catalog, record, std::move(version)).serve();
    return 0;
  } catch (const std::exception& error) {
    std::cerr << error.what() << '\n';
    return 1;
  }
}

}  // namespace
}  // namespace rstatmcp

#ifdef _WIN32
int main() {
  // main() would get paths in the ANSI code page, so read the Unicode command line.
  int argc = 0;
  wchar_t** argv = CommandLineToArgvW(GetCommandLineW(), &argc);
  if (argv == nullptr || argc != 4) return 1;
  if (_setmode(_fileno(stdin), _O_BINARY) < 0 || _setmode(_fileno(stdout), _O_BINARY) < 0) return 1;
  const std::wstring version(argv[3]);
  return rstatmcp::run(argv[1], argv[2], {version.begin(), version.end()});
}
#else
int main(int argc, char** argv) {
  if (argc != 4) return 1;
  return rstatmcp::run(argv[1], argv[2], argv[3]);
}
#endif
