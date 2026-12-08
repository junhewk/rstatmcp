#ifndef RSTATMCP_PROTOCOL_H
#define RSTATMCP_PROTOCOL_H

#include <rapidjson/document.h>
#include <rapidjson/stringbuffer.h>
#include <rapidjson/writer.h>
#include <string>
#include <string_view>

namespace rstatmcp {

using rapidjson::Document;
using rapidjson::Value;
using Allocator = Document::AllocatorType;

inline const Value& field(const Value& object, const char* key) {
  static const Value missing;
  if (object.IsObject()) {
    const auto found = object.FindMember(key);
    if (found != object.MemberEnd()) return found->value;
  }
  return missing;
}

inline std::string_view string(const Value& value) {
  return value.IsString() ? std::string_view(value.GetString(), value.GetStringLength()) :
                            std::string_view();
}

inline Value string_value(std::string_view value, Allocator& allocator) {
  return Value(value.empty() ? "" : value.data(), static_cast<rapidjson::SizeType>(value.size()), allocator);
}

// Limit the depth before handing parsed data to recursive JSON writers or to R.
inline bool within_depth(const Value& value, int levels) {
  if (!levels) return false;
  if (value.IsArray()) {
    for (const auto& item : value.GetArray()) if (!within_depth(item, levels - 1)) return false;
  } else if (value.IsObject()) {
    for (auto member = value.MemberBegin(); member != value.MemberEnd(); ++member) {
      if (!within_depth(member->value, levels - 1)) return false;
    }
  }
  return true;
}

inline bool parse(Document& document, const std::string& bytes) {
  if (bytes.find('\0') != std::string::npos) return false;
  document.Parse<rapidjson::kParseValidateEncodingFlag | rapidjson::kParseIterativeFlag |
                 rapidjson::kParseFullPrecisionFlag>(bytes.data(), bytes.size());
  return !document.HasParseError() && within_depth(document, 128);
}

inline std::string json(const Value& value) {
  rapidjson::StringBuffer buffer;
  rapidjson::Writer<rapidjson::StringBuffer> writer(buffer);
  value.Accept(writer);
  return {buffer.GetString(), buffer.GetSize()};
}

inline bool valid_token(std::string_view token) {
  return token.size() == 32 && token.find_first_not_of("0123456789abcdef") == std::string_view::npos;
}

inline bool valid_port(const Value& port) {
  return port.IsInt() && port.GetInt() >= 1 && port.GetInt() <= 65535;
}

}  // namespace rstatmcp
#endif
