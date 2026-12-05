#pragma once

// NOTE: make sure you include this file with
//  #define JAYSON_IMPL
// in at least one _source_ file

#include <array>
#include <concepts>
#include <format>
#include <functional>
#include <iomanip>
#include <list>
#include <map>
#include <set>
#include <span>
#include <sstream>
#include <stdexcept>
#include <string>
#include <string_view>
#include <tuple>
#include <type_traits>
#include <utility>
#include <variant>
#include <vector>

namespace jayson
{

template<typename T>
concept is_jayson_enum = requires {
  requires std::is_enum_v<typename T::tags>;

  requires std::convertible_to<
    decltype(T::deserialize),
    std::function<typename T::tags(std::string_view)>>;

  requires std::convertible_to<
    decltype(T::serialize),
    std::function<std::string_view(typename T::tags)>>;
};

template<typename T>
concept is_number
  = requires { requires std::integral<T> or std::floating_point<T>; };

struct nil {
};

class val;
using array    = std::vector<val>;
using obj      = std::map<std::string, val, std::less<>>;
using val_impl = std::variant<nil, double, bool, std::string, array, obj>;

struct val_typename_visitor {
  auto
  operator()(nil const& /*unused*/) const -> std::string_view
  { return "nil"; }
  auto
  operator()(double const& /*unused*/) const -> std::string_view
  { return "number"; }
  auto
  operator()(bool const& /*unused*/) const -> std::string_view
  { return "bool"; }
  auto
  operator()(std::string const& /*unused*/) const -> std::string_view
  { return "string"; }
  auto
  operator()(array const& /*unused*/) const -> std::string_view
  { return "array"; }
  auto
  operator()(obj const& /*unused*/) const -> std::string_view
  { return "object"; }
};

class val : public val_impl
{

  template<typename T>
  auto
  as_else() -> T
  {
    if (std::holds_alternative<T>(*this))
      return std::get<T>(this);
  }

public:
  using val_impl::variant;
  static auto parse(std::string_view) -> val;

  auto
  serialize(bool pretty = false) -> std::string;

  template<typename T>
  auto
  as() -> T&
  { return std::get<T>(*this); }

  template<typename T>
  auto
  as() const -> T const&
  { return std::get<T>(*this); }

  template<typename T>
  auto
  as_else(std::function<T()> or_else) -> T&
  {
    if (std::holds_alternative<T>(*this))
      return std::get<T>(*this);
    else
      *this = or_else();
    return this->as<T>();
  }

  template<typename T, typename EXCEPTION = std::runtime_error>
  auto
  as_else_throw(auto... to_throw) -> T&
  {
    if (std::holds_alternative<T>(*this))
      return std::get<T>(*this);
    else
      throw EXCEPTION(to_throw...);
  }

  template<typename T, typename EXCEPTION = std::runtime_error>
  auto
  as_else_throw(auto... to_throw) const -> T const&
  {
    if (std::holds_alternative<T>(*this))
      return std::get<T>(*this);
    else
      throw EXCEPTION(to_throw...);
  }
};

template<auto N>
struct comptime_str {
  constexpr comptime_str(char const (&str)[N])
  { std::copy(str, str + N - 1, data); }

  char data[N]{};

  constexpr
  operator std::string_view() const
  { return { data, data + N - 1 }; }
};

template<typename T>
struct member_ptr_destructure;

template<typename C, typename T>
struct member_ptr_destructure<T C::*> {
  using value_type = T;
};

template<typename C, typename T>
struct member_ptr_destructure<T C::* const> {
  using value_type = T;
};

template<typename T>
using member_ptr_destructure_t = typename member_ptr_destructure<T>::value_type;

template<comptime_str FIELD_NAME, auto FIELD_PTR, bool REQUIRED = true>
struct obj_field {
  using FIELD_TYPE = member_ptr_destructure_t<decltype(FIELD_PTR)>;

  static std::string_view constexpr name = FIELD_NAME;
  static auto constexpr ptr              = FIELD_PTR;
  static bool constexpr required         = REQUIRED;
};

template<typename T>
concept has_jayson_descriptor_fields = requires { typename T::jayson_fields; };
template<typename T>
concept is_jayson_explicitly_constructible = requires {
  T::jayson_explicitly_constructible;
  requires T::jayson_explicitly_constructible;
  // { T::jayson_explicitly_constructible == true } -> std::same_as<bool>;
};

struct type_consolidator {
  static auto consol(is_number auto) -> double;
  static auto consol(std::convertible_to<std::string_view> auto) -> std::string;
  static auto consol(has_jayson_descriptor_fields auto) -> obj;

  template<typename T>
  static auto consol(std::map<std::string, T>) -> obj;

  template<typename T>
  static auto consol(std::vector<T>) -> array;

  template<typename T>
  static auto consol(std::set<T>) -> array;

  template<typename T>
  static auto consol(std::list<T>) -> array;

  template<typename T, auto N>
  static auto consol(std::array<T, N>) -> array;

  template<typename... Ts>
  static auto consol(std::tuple<Ts...>) -> array;

  template<typename T>
  static auto consol(std::optional<T>) -> decltype(consol(T()));

  template<typename T>
    requires is_jayson_enum<T>
  static auto
  consol(T in) -> std::string;

  template<typename T>
  using get = decltype(consol(std::declval<T>()));
};

template<typename T>
struct array_size_destructure;

template<typename T, auto N>
struct array_size_destructure<std::array<T, N>> {
  static constexpr auto size = N;
};

template<typename T>
auto constexpr array_size_destructure_v = array_size_destructure<T>::size;

template<has_jayson_descriptor_fields T>
  requires(not is_jayson_explicitly_constructible<T>)
auto
deserialize(val const& from) -> T
{
  using fields = T::jayson_fields;

  if (not std::holds_alternative<obj>(from)) {
    throw std::runtime_error(std::format(
      "when attempting to deserialize a jayson value into a data structure, "
      "expected an object but found {}",
      std::visit(val_typename_visitor(), from)));
  }

  obj const& object = from.as<obj>();

  T out;

  std::apply(
    [&]<typename... Ts>(Ts&&... args) -> void {
      (
        [&]<typename FIELD>(FIELD) -> void {
          auto const from_field = object.find(Ts::name);

          if (from_field == object.end()
              or std::holds_alternative<nil>(from_field->second)) {
            if (FIELD::required) {
              throw std::runtime_error(
                std::format("unable to find required field {} in jayson object",
                            FIELD::name));
            }

            return;
          }

          out.*Ts::ptr
            = deserialize<typename FIELD::FIELD_TYPE>(from_field->second);
        }(std::forward<Ts>(args)),
        ...);
    },
    fields());

  return out;
}

template<has_jayson_descriptor_fields T>
  requires(is_jayson_explicitly_constructible<T>)
auto
deserialize(val const& from) -> T
{
  using fields = T::jayson_fields;

  if (not std::holds_alternative<obj>(from)) {
    throw std::runtime_error(std::format(
      "when attempting to deserialize a jayson value into a data structure, "
      "expected an object but found {}",
      std::visit(val_typename_visitor(), from)));
  }

  obj const& object = from.as<obj>();

  return std::apply(
    [&]<typename... Ts>(Ts&&... args) -> T {
      auto const fn = [&]<typename FIELD>(FIELD) -> typename FIELD::FIELD_TYPE {
        auto const from_field = object.find(FIELD::name);

        using out_type = typename FIELD::FIELD_TYPE;

        if (from_field == object.end()
            or std::holds_alternative<nil>(from_field->second)) {
          if constexpr (FIELD::required) {
            throw std::runtime_error(
              std::format("unable to find required field {} in jayson object",
                          FIELD::name));
          } else {
            return out_type();
          }
        }

        return deserialize<out_type>(from_field->second);
      };

      return T{ fn(std::forward<Ts>(args))... };
    },
    fields());
}

template<typename T>
  requires is_jayson_enum<T>
auto
deserialize(val const& from)
{
  if (not std::holds_alternative<std::string>(from)) {
    throw std::runtime_error(
      std::format("expected string while deserializing a jayson object into an "
                  "enum, found <{}>",
                  std::visit(val_typename_visitor(), from)));
  }

  return T::deserialize(from.as<std::string>());
}

template<is_number T>
auto
deserialize(val const& from) -> T
{
  if (not std::holds_alternative<double>(from)) {
    throw std::runtime_error(std::format(
      "expected number while deserializing a jayson object, found <{}>",
      std::visit(val_typename_visitor(), from)));
  }

  return static_cast<T>(from.as<double>());
}

template<typename T>
  requires std::same_as<T, decltype(std::optional{ std::declval<T>() })>
inline auto deserialize(val const& from) -> T
{
  using Tc = type_consolidator::get<typename T::value_type>;

  if (not std::holds_alternative<Tc>(from)) {
    throw std::runtime_error(
      std::format("expected {} while deserializing a jayson object, found <{}>",
                  val_typename_visitor()(Tc()),
                  std::visit(val_typename_visitor(), from)));
  }

  return from.as<Tc>();
}

template<typename T>
  requires std::same_as<T, std::string>
inline auto
deserialize(val const& from) -> T
{
  if (not std::holds_alternative<std::string>(from)) {
    throw std::runtime_error(std::format(
      "expected string while deserializing a jayson object, found <{}>",
      std::visit(val_typename_visitor(), from)));
  }

  return from.as<std::string>();
}

template<typename T>
  requires std::same_as<T, decltype(std::vector{ std::declval<T>() })>
inline auto deserialize(val const& from) -> T
{
  if (not std::holds_alternative<array>(from)) {
    throw std::runtime_error(
      std::format("expected an array while deserializing a jayson object into "
                  "a vector, found <{}>",
                  std::visit(val_typename_visitor(), from)));
  }

  auto const& arr = from.as<array>();
  T           out;
  using internal_type = T::value_type;

  for (auto const& t : arr) {
    if (not std::holds_alternative<type_consolidator::get<internal_type>>(t)) {
      throw std::runtime_error(std::format(
        "expected an {} while deserializing a jayson object, found <{}>",
        std::visit(val_typename_visitor(),
                   val(type_consolidator::get<internal_type>())),
        std::visit(val_typename_visitor(), t)));
    }

    out.push_back(deserialize<internal_type>(t));
  }

  return out;
}

template<typename T>
  requires std::same_as<T, decltype(std::set{ std::declval<T>() })>
inline auto deserialize(val const& from) -> T
{
  if (not std::holds_alternative<array>(from)) {
    throw std::runtime_error(
      std::format("expected an array while deserializing a jayson object into "
                  "a set, found <{}>",
                  std::visit(val_typename_visitor(), from)));
  }

  using internal_type = T::value_type;
  auto const& arr     = from.as<array>();
  T           out;

  for (auto const& t : arr) {
    if (not std::holds_alternative<type_consolidator::get<internal_type>>(t)) {
      throw std::runtime_error(std::format(
        "expected an {} while deserializing a jayson object, found <{}>",
        std::visit(val_typename_visitor(),
                   val(type_consolidator::get<internal_type>())),
        std::visit(val_typename_visitor(), t)));
    }

    out.insert(deserialize<internal_type>(t));
  }

  return out;
}

template<typename T>
  requires std::same_as<T, decltype(std::list{ std::declval<T>() })>
inline auto deserialize(val const& from) -> T
{
  if (not std::holds_alternative<array>(from)) {
    throw std::runtime_error(
      std::format("expected an array while deserializing a jayson object into "
                  "a list, found <{}>",
                  std::visit(val_typename_visitor(), from)));
  }

  using internal_type = T::value_type;
  auto const& arr     = from.as<array>();
  T           out;

  for (auto const& t : arr) {
    if (not std::holds_alternative<type_consolidator::get<internal_type>>(t)) {
      throw std::runtime_error(std::format(
        "expected an {} while deserializing a jayson object, found <{}>",
        std::visit(val_typename_visitor(),
                   val(type_consolidator::get<internal_type>())),
        std::visit(val_typename_visitor(), t)));
    }

    out.push_back(deserialize<internal_type>(t));
  }

  return out;
}

template<typename T>
  requires std::same_as<T, decltype(std::array{ std::declval<T>() })>
inline auto deserialize(val const& from) -> T
{
  if (not std::holds_alternative<array>(from)) {
    throw std::runtime_error(
      std::format("expected an array while deserializing a jayson object into "
                  "an array, found <{}>",
                  std::visit(val_typename_visitor(), from)));
  }

  using internal_type = T::value_type;
  auto const& arr     = from.as<array>();
  auto constexpr size = array_size_destructure_v<T>;
  T into;

  if (arr.size() != size)
    throw std::runtime_error("array size mismatch in jayson");

  for (auto i = 0; i < size; i++) {
    auto const& t = arr.at(i);

    if (not std::holds_alternative<type_consolidator::get<internal_type>>(t)) {
      throw std::runtime_error(std::format(
        "expected an {} while deserializing a jayson object, found <{}>",
        std::visit(val_typename_visitor(),
                   val(type_consolidator::get<internal_type>())),
        std::visit(val_typename_visitor(), t)));
    }

    into[i] = deserialize<internal_type>(t);
  }

  return into;
}

template<typename T>
  requires std::same_as<T, decltype(std::map{ std::declval<T>() })>
inline auto deserialize(val const& from) -> T
{
  if (not std::holds_alternative<obj>(from)) {
    throw std::runtime_error(
      std::format("expected an obj while deserializing a jayson object into a "
                  "map, found <{}>",
                  std::visit(val_typename_visitor(), from)));
  }

  auto const& arr = from.as<obj>();

  using T_casted = type_consolidator::get<T>;
  T out;

  for (auto const& [k, v] : arr) {
    if (not std::holds_alternative<T_casted>(v)) {
      throw std::runtime_error(
        std::format("expected an {} while deserializing a jayson object into a "
                    "found <{}>",
                    std::visit(val_typename_visitor(), val(T_casted())),
                    std::visit(val_typename_visitor(), from)));
    }

    out.insert_or_assign(k, T(v.as<T_casted>()));
  }

  return out;
}

template<typename T>
struct index_sequence_for_tuple;

template<typename... Ts>
struct index_sequence_for_tuple<std::tuple<Ts...>> {
  static auto constexpr value = std::index_sequence_for<Ts...>();
};

// requires std::same_as<T, decltype(std::tuple{ std::declval<T>() })>
template<typename T, std::size_t... Is>
inline auto
_deser_impl_tupl(val const& from, std::index_sequence<Is...>) -> T
{
  auto const& arr = from.as<array>();

  return std::tuple{ deserialize<std::tuple_element_t<Is, T>>(arr.at(Is))... };
}

template<typename T>
  requires std::same_as<T, decltype(std::tuple{ std::declval<T>() })>
inline auto deserialize(val const& from) -> T
{
  if (not std::holds_alternative<array>(from)) {
    throw std::runtime_error(
      std::format("expected an array while deserializing a jayson object into "
                  "a tuple, found <{}>",
                  std::visit(val_typename_visitor(), from)));
  }

  return _deser_impl_tupl<T>(from, index_sequence_for_tuple<T>::value);
}

template<typename T>
  requires(has_jayson_descriptor_fields<T>)
inline auto
serialize(T const& t) -> val;

template<typename T>
  requires(not has_jayson_descriptor_fields<T> and not is_jayson_enum<T>)
inline auto
serialize(T const& t) -> val;

template<typename... Ts>
inline auto
serialize(std::tuple<Ts...> const& t) -> val;

template<typename T>
  requires is_jayson_enum<T>
inline auto
serialize(T const& e) -> val
{ return val{ std::string{ T::serialize(e) } }; }

template<typename T>
inline auto
serialize(std::vector<T> const& t) -> val
{
  array out;
  for (auto const& v : t)
    out.emplace_back(serialize(v));
  return val(out);
}

template<typename T>
inline auto
serialize(std::set<T> const& t) -> val
{
  array out;
  for (auto const& v : t)
    out.emplace_back(serialize(v));
  return val(out);
}

template<typename T>
inline auto
serialize(std::list<T> const& t) -> val
{
  array out;
  for (auto const& v : t)
    out.emplace_back(serialize(v));
  return val(out);
}

template<typename T>
  requires(not has_jayson_descriptor_fields<T> and not is_jayson_enum<T>)
inline auto
serialize(T const& t) -> val
{ return val((type_consolidator::get<T>) (t)); }

template<typename T>
inline auto
serialize(std::optional<T> const& t)
{
  if (t)
    return serialize(*t);

  return val(nil());
}

template<typename... Ts>
inline auto
serialize(std::tuple<Ts...> const& t) -> val
{
  array out;
  std::apply(
    [&](auto const&... args) {
      (out.push_back(serialize(args)), ...);
    },
    t);
  return val(out);
}

template<typename T, auto N>
inline auto
serialize(std::array<T, N> const& t) -> val
{
  array out;
  for (auto const& v : t)
    out.push_back(serialize(v));
  return val(out);
}

template<typename T>
inline auto
serialize(std::map<std::string, T> const& map) -> val
{
  using T_casted = type_consolidator::get<T>;

  obj out;
  for (auto const& [k, v] : map)
    out.insert_or_assign(k, T_casted(v));
  return val(out);
}

template<typename T>
  requires(has_jayson_descriptor_fields<T>)
inline auto
serialize(T const& t) -> val
{
  obj out;

  std::apply(
    [&]<typename... FIELDS>(FIELDS&&...) -> void {
      (
        [&]<typename FIELD>() -> void {
          out.insert_or_assign(std::string(FIELD::name),
                               serialize(t.*FIELD::ptr));
        }.template operator()<FIELDS>(),
        ...);
    },
    typename T::jayson_fields());

  return val(out);
}

};

#ifdef JAYSON_IMPL
namespace jayson
{

class _jayson_impl
{

  enum class TokenType {
    LEXIBLE_EOF,

    String,
    Number,

    TrueLiteral,
    FalseLiteral,
  };

  struct Token {
    enum class Type {
      LeftBrace,
      RightBrace,
      LeftBracket,
      RightBracket,
      Colon,
      Comma,

      Number,
      String,
      True,
      False,
      Null,
    };

    Type                  m_type;
    std::span<char const> m_span;
  };

  [[gnu::always_inline]]
  static auto
  isspace(char const c) -> bool
  { return c == ' ' or c == '\n'; }

  [[gnu::always_inline]]
  static auto
  isdigit(char const c) -> bool
  { return c >= '0' and c <= '9'; }

  [[gnu::always_inline]]
  static auto
  isalpha(char const c) -> bool
  { return (c >= 'a' and c <= 'z') or (c >= 'A' and c <= 'Z'); }

  static auto
  tokenate(std::string_view src) -> std::vector<Token>
  {
    std::vector<Token> tokens;
    tokens.reserve(src.size() / 25);

    unsigned idx = 0;
    unsigned tmp = 0;

    auto const current_ptr = [&]() {
      return src.begin() + idx;
    };
    auto const next_ptr = [&]() {
      return src.begin() + (++idx);
    };

    auto skip_whitespace = [&] [[gnu::always_inline]]
                           () {
                             while (isspace(src[idx]))
                               idx++;
                           };

    auto lex_number = [&] {
      auto const leftside_begin = idx;
      if (src[idx] == '+' or src[idx] == '-') {
        idx++;

        if (not isdigit(src[idx]))
          throw std::runtime_error(
            "invalid tokens after + or - symbol in number");
      }

      while (isdigit(src[idx]))
        idx++;

      if (src[idx] == '.') {
        idx++;
        while (isdigit(src[idx]))
          idx++;
      }

      if (src[idx] == 'e') {
        idx++;
        while (isdigit(src[idx]))
          idx++;
      }

      return std::string_view{ &src[leftside_begin], current_ptr() };
    };

    while (idx < src.size()) {
      skip_whitespace();
      if (src[idx] == 0)
        break;

      switch (src[idx]) {
      case '{':
        tokens.push_back({
          .m_type = Token::Type::LeftBrace,
          .m_span = { current_ptr(), next_ptr() }
        });
        break;

      case '}':
        tokens.push_back({
          .m_type = Token::Type::RightBrace,
          .m_span = { current_ptr(), next_ptr() }
        });
        break;

      case '[':
        tokens.push_back({
          .m_type = Token::Type::LeftBracket,
          .m_span = { current_ptr(), next_ptr() }
        });
        break;

      case ']':
        tokens.push_back({
          .m_type = Token::Type::RightBracket,
          .m_span = { current_ptr(), next_ptr() }
        });
        break;

      case ':':
        tokens.push_back({
          .m_type = Token::Type::Colon,
          .m_span = { current_ptr(), next_ptr() }
        });
        break;

      case ',':
        tokens.push_back({
          .m_type = Token::Type::Comma,
          .m_span = { current_ptr(), next_ptr() }
        });
        break;

      case '"':
        tmp = ++idx;
        while (src[idx] != '"') {
          if (src[idx] == '\\' and src[idx + 1] == '\"')
            idx++;
          idx++;
        }
        tokens.push_back({
          .m_type = Token::Type::String,
          .m_span = { &src[tmp], current_ptr() }
        });
        idx++;
        break;

      default:
        {
          if (isdigit(src[idx]) or src[idx] == '-' or src[idx] == '+')
            tokens.push_back(
              { .m_type = Token::Type::Number, .m_span = lex_number() });
          else if (isalpha(src[idx])) {
            tmp = idx;
            while (idx < src.size() and isalpha(src[idx]))
              idx++;
            std::string_view view(&src[tmp], current_ptr());
            if (view == "true")
              tokens.push_back({ .m_type = Token::Type::True, .m_span = view });
            else if (view == "false") {
              tokens.push_back(
                { .m_type = Token::Type::False, .m_span = view });
            } else if (view == "null") {
              tokens.push_back({ .m_type = Token::Type::Null, .m_span = view });
            } else {
              goto err;
            }
          } else {
          err:
            std::string_view t{ &src[std::max<int>(idx - 10, 0)],
                                &src[std::min<int>(src.size(), idx + 10)] };
            throw std::runtime_error(
              std::format("unknown symbol found in lexer: {} {} : {}, near: {}",
                          idx,
                          (int) src[idx],
                          (char) src[idx],
                          t));
          }
        }
        break;
      }
    }

    return tokens;
  }

  static void
  debug_dump_token(auto const& token)
  {
    char const* s{};

    switch (token.m_type) {
    case Token::Type::LeftBrace   : s = "LeftBrace"; break;
    case Token::Type::RightBrace  : s = "RightBrace"; break;
    case Token::Type::LeftBracket : s = "LeftBracket"; break;
    case Token::Type::RightBracket: s = "RightBracket"; break;
    case Token::Type::Colon       : s = "Colon"; break;
    case Token::Type::Comma       : s = "Comma"; break;
    case Token::Type::Number      : s = "Number"; break;
    case Token::Type::String      : s = "String"; break;
    case Token::Type::True        : s = "True"; break;
    case Token::Type::False       : s = "False"; break;
    case Token::Type::Null        : s = "Null"; break;
    }
    printf("'%.*s': %s\n", (int) token.m_span.size(), token.m_span.data(), s);
  }

  static auto
  parse_object(std::span<Token const>& tok) -> val
  {
    obj vals;

    while (tok.front().m_type != Token::Type::RightBrace) {
      if (tok.front().m_type != Token::Type::String)
        throw std::runtime_error(
          "expected string as field name in json object");

      std::string_view name(tok.front().m_span);
      tok = tok.subspan(1);

      if (tok.front().m_type != Token::Type::Colon)
        throw std::runtime_error(
          "expected colon after field name in json object");
      tok = tok.subspan(1);

      vals.emplace(name, parse_extern(tok));

      if (tok.front().m_type == Token::Type::Comma)
        tok = tok.subspan(1);
    }
    tok = tok.subspan(1);

    return val{ std::in_place_type<obj>, vals };
  }

  static auto
  parse_array(std::span<Token const>& tok) -> val
  {
    std::vector<val> vals;

    while (tok.front().m_type != Token::Type::RightBracket) {
      vals.push_back(parse_extern(tok));
      if (tok.front().m_type == Token::Type::Comma)
        tok = tok.subspan(1);
    }

    // skip the right bracket
    tok = tok.subspan(1);
    return val{ std::in_place_type<std::vector<val>>, vals };
  }

  static auto
  parse_extern(std::span<Token const>& tok) -> val
  {
    auto const front = tok.front();
    tok              = tok.subspan(1);
    double d;

    switch (front.m_type) {
    case Token::Type::LeftBrace: return parse_object(tok);

    case Token::Type::LeftBracket: return parse_array(tok);

    case Token::Type::Number:
      std::from_chars(&*front.m_span.begin(), &*front.m_span.end(), d);
      return val(std::in_place_type<double>, d);

    case Token::Type::String:
      return val(std::in_place_type<std::string>,
                 std::string(front.m_span.begin(), front.m_span.end()));

    case Token::Type::False:
    case Token::Type::True:
      return val(std::in_place_type<bool>, front.m_type == Token::Type::True);

    case Token::Type::Null: return val(std::in_place_type<nil>);

    case Token::Type::RightBrace:
    case Token::Type::RightBracket:
    case Token::Type::Comma:
    case Token::Type::Colon:
      throw std::runtime_error(
        "unexpected symbol found while parsing json value");
    }

    std::unreachable();
  }

  struct dump_visitor {
    std::stringstream& m_ss;

    explicit dump_visitor(std::stringstream& str)
      : m_ss(str) {};

    void
    operator()(bool b)
    { m_ss << (b ? "true" : "false"); }

    void
    operator()(double d)
    {
      std::string str;
      str = std::to_string(d);
      m_ss << str;
    }

    void
    operator()(std::string const& str)
    { m_ss << '\"' << str << '\"'; }

    void
    operator()(nil const&)
    { m_ss << "null"; }

    void
    operator()(array const& arr)
    {
      std::stringstream ss_2;

      ss_2 << '[';
      for (unsigned i = 0; auto const& v : arr) {
        std::visit(dump_visitor(ss_2), v);
        if (i++ != arr.size() - 1)
          ss_2 << ',';
      }

      m_ss << ss_2.str() << ']';
    }

    void
    operator()(obj const& map)
    {
      std::stringstream ss_2;

      ss_2 << '{';
      for (unsigned i = 0; auto const& v : map) {
        ss_2 << '\"' << v.first << "\":";
        std::visit(dump_visitor(ss_2), v.second);
        if (i++ != map.size() - 1)
          ss_2 << ',';
      }

      m_ss << ss_2.str() << '}';
    }
  };

  struct pretty_dump_visitor : dump_visitor {
    int m_indent;

    using dump_visitor::operator();

    pretty_dump_visitor(std::stringstream& str, int indent)
      : dump_visitor(str)
      , m_indent(indent)
    {
    }

    [[nodiscard]]
    auto
    get_indent() const
    { return m_indent * 4; }

    void
    operator()(array const& arr)
    {
      std::stringstream ss_2;

      m_indent++;
      ss_2 << "[\n";
      for (unsigned i = 0; auto const& v : arr) {
        ss_2 << std::setw(get_indent()) << "";
        std::visit(pretty_dump_visitor(ss_2, m_indent), v);
        if (i++ != arr.size() - 1)
          ss_2 << ',';

        ss_2 << '\n';
      }
      m_indent--;

      m_ss << ss_2.str() << std::setw(get_indent()) << "" << ']';
    }

    void
    operator()(obj const& map)
    {
      std::stringstream ss_2;

      m_indent++;
      ss_2 << "{\n";
      for (unsigned i = 0; auto const& v : map) {
        ss_2 << std::setw(get_indent()) << "";
        ss_2 << '\"' << v.first << '\"' << ": ";
        std::visit(pretty_dump_visitor(ss_2, m_indent), v.second);
        if (i++ != map.size() - 1)
          ss_2 << ',';
        ss_2 << '\n';
      }
      m_indent--;

      m_ss << ss_2.str() << std::setw(get_indent()) << "" << '}';
    }
  };

  friend class val;
};

auto
val::parse(std::string_view src) -> val
{
  val val;

  std::vector<_jayson_impl::Token>     toks = _jayson_impl::tokenate(src);
  std::span<_jayson_impl::Token const> tok_span(toks);

  if (tok_span.size() == 0)
    return nil{};

  return _jayson_impl::parse_extern(tok_span);
}

auto
val::serialize(bool pretty) -> std::string
{
  std::stringstream ss;
  if (pretty)
    std::visit(_jayson_impl::pretty_dump_visitor(ss, 0), *this);
  else
    std::visit(_jayson_impl::dump_visitor(ss), *this);
  return ss.str();
}

};
#endif
