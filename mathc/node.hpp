#pragma once

#include <memory>
#include <string>
#include <string_view>
#include <utility>
#include <variant>

#include <number.hpp>
#include <hash.hpp>

namespace mathc
{

struct value;

struct constant;
struct symbol;
struct function_call;
struct exponentiation;
struct expression;

struct term;

// Nodes

struct exponentiation
{
    std::unique_ptr<value> base;
    std::unique_ptr<value> exponent;
};

struct constant
{
    number value{ number::from_int(0) };
};

struct symbol
{
    std::string value;
};

struct function_call
{
    std::string function_name;
    std::vector<value> arguments;
};

struct expression
{
    std::vector<term> terms;
};

struct term
{
    std::vector<value> factors;
};

struct value
{
    using impl = std::variant<exponentiation, constant, symbol, function_call, expression>;

    enum class negated { no, yes };
    enum class inverse { no, yes };

    negated is_negated{ negated::no };
    inverse is_inverse{ inverse::no };
    impl value;
};

// Utilities

template<typename T>
concept value_type = []<typename... Ts>(std::variant<Ts...>) {
    return (std::same_as<T, Ts> || ...);
}(value::impl{});

template<value_type T, typename... Args>
constexpr static inline value::impl make_value_impl(Args&&... args)
{
    return value::impl{ std::in_place_type_t<T>{}, std::forward<Args>(args)... };
}

template<value_type T, typename... Args>
constexpr static inline value make_value(value::negated negated, value::inverse inverse, Args&&... args)
{
    return value{ negated, inverse, value::impl{ std::in_place_type_t<T>{}, std::forward<Args>(args)... } };
}

template<value_type T, typename... Args>
constexpr static inline std::unique_ptr<value> make_unique_value(value::negated negated, value::inverse inverse, Args&&... args)
{
    return std::make_unique<value>(negated, inverse, value::impl{ std::in_place_type_t<T>{}, std::forward<Args>(args)... });
}

constexpr static inline value copy_value(const value&);
constexpr static inline function_call copy_function_call(const function_call&);
constexpr static inline expression copy_expression(const expression&);
constexpr static inline exponentiation copy_exponentiation(const exponentiation&);

constexpr static inline exponentiation copy_exponentiation(const exponentiation& e)
{
    exponentiation ret;
    ret.base = std::make_unique<value>(copy_value(*e.base));
    ret.exponent = std::make_unique<value>(copy_value(*e.exponent));

    return ret;
}

constexpr static struct
{
    constexpr static auto operator()(const exponentiation& exp) { return make_value_impl<exponentiation>(copy_exponentiation(exp)); }
    constexpr static auto operator()(const expression& exp) { return make_value_impl<expression>(copy_expression(exp)); }
    constexpr static auto operator()(const function_call& fn) { return make_value_impl<function_call>(copy_function_call(fn)); }
    constexpr static auto operator()(const symbol& op) { return make_value_impl<symbol>(op); }
    constexpr static auto operator()(const constant& op) { return make_value_impl<constant>(op); }
} copy_visitor{};

constexpr static inline auto copy_value_impl(const value::impl& n)
{
    return std::visit(copy_visitor, n);
}

constexpr static inline value copy_value(const value& v)
{
    value ret;
    ret.is_negated = v.is_negated;
    ret.is_inverse = v.is_inverse;
    ret.value = copy_value_impl(v.value);

    return ret;
}

constexpr static inline term copy_term(const term& t)
{
    term ret;
    ret.factors.reserve(t.factors.size());
    for(auto i = 0u; i < t.factors.size(); i++)
        ret.factors[i] = copy_value(t.factors[i]);

    return ret;
}

constexpr static inline expression copy_expression(const expression& exp)
{
    expression ret;
    ret.terms.reserve(exp.terms.size());
    for (const auto& t : exp.terms)
        ret.terms.emplace_back(copy_term(t));

    return ret;
}

constexpr static inline function_call copy_function_call(const function_call& op)
{
    function_call ret;
    ret.function_name = op.function_name;
    ret.arguments.reserve(op.arguments.size());
    for(const auto& argument_node : op.arguments)
        ret.arguments.emplace_back(copy_value(argument_node));

    return ret;
}

// Hashing

constexpr static std::size_t hash_value(const value& n);

constexpr static std::size_t hash_term_value(const term& t)
{
    std::size_t digest = 0;
    for(const auto& f : t.factors) {
        auto h = hash_value(f);
        h ^= (static_cast<hash_t>(f.is_negated == value::negated::yes) << 1)
           ^ (static_cast<hash_t>(f.is_inverse == value::inverse::yes) << 2);
        digest = (digest ^ (h << 4)) + h;
    }
    return digest;
}

constexpr static std::size_t hash_expr_value(const expression& c)
{
    std::size_t digest = 0;
    for(const auto& t : c.terms) {
        const auto h = hash_term_value(t);
        digest = (digest ^ (h << 4)) + h;
    }
    return digest;
}

constexpr static std::size_t hash_value_impl(const value& n)
{
    struct v
    {
        constexpr hash_t operator()(const expression& e) { return hash_expr_value(e); }
        constexpr hash_t operator()(const exponentiation& e)
        {
            return (hash_value(*e.base) ^ (hash_value(*e.exponent) << 4)) + hash_value(*e.exponent);
        }
        constexpr hash_t operator()(const function_call& e)
        {
            std::size_t digest = hash(std::string_view{ e.function_name });
            for(const auto& arg : e.arguments) {
                const auto h = hash_value(arg);
                digest = (digest ^ (h << 4)) + h;
            }
            return digest;
        }
        constexpr hash_t operator()(const constant& e)
        {
            return std::visit([&e](const auto& n2) {
                return (hash(n2) & 0xEFFFFFFF) | (static_cast<hash_t>(e.value.is_double()) << 31);
            }, e.value.impl);
        }
        constexpr hash_t operator()(const symbol& e)
        {
            return hash(std::string_view{ e.value });
        }
    };

    return std::visit(v{}, n.value);
}

template<>
constexpr hash_t hash<expression>(const expression& n) { return hash_expr_value(n); }

template<>
constexpr hash_t hash<term>(const term& n) { return hash_term_value(n); }

constexpr static hash_t hash_value(const value& v)
{
    auto h = hash_value_impl(v);
    h ^= (static_cast<std::size_t>(v.is_negated == value::negated::yes) << 1)
       ^ (static_cast<std::size_t>(v.is_inverse == value::inverse::yes) << 2);
    return h;
}

template<>
constexpr hash_t hash<value>(const value& n) { return hash_value(n); }

}
