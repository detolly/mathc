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

using namespace std::string_view_literals;

struct constant;
struct symbol;
struct function_call;
struct expression;
struct exponentiation;

struct term;
struct var;

using var_impl = std::variant<exponentiation, constant, symbol, function_call, expression>;

// Nodes

struct exponentiation
{
    std::unique_ptr<expression> base;
    std::unique_ptr<expression> exponent;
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
    std::vector<expression> arguments;
};

struct expression
{
    std::vector<term> terms;
};

struct term
{
    std::vector<var> factors;
};

struct var
{
    enum class negated
    {
        yes,
        no
    };

    enum class inverse
    {
        yes,
        no
    };

    negated is_negated{ negated::no };
    inverse is_inverse{ inverse::no };
    var_impl value;
};

// Utilities

template<typename T>
concept var_impl_type = []<typename... Ts>(std::variant<Ts...>) {
    return (std::same_as<T, Ts> || ...);
}(var_impl{});

template<var_impl_type T, typename... Args>
constexpr static inline var_impl make_var_impl(Args&&... args)
{
    return var_impl{ std::in_place_type_t<T>{}, std::forward<Args>(args)... };
}

template<var_impl_type T, typename... Args>
constexpr static inline var make_var(var::negated negated, var::inverse inverse, Args&&... args)
{
    return var{ negated, inverse, make_var_impl<T>(args...) };
}

template<var_impl_type T, typename... Args>
constexpr static inline std::unique_ptr<var> make_unique_var(var::negated negated, var::inverse inverse, Args&&... args)
{
    return std::make_unique<var>(negated, inverse, var_impl{ std::in_place_type_t<T>{}, std::forward<Args>(args)... });
}

constexpr static inline var_impl copy_var_impl(const auto& n);

constexpr static inline term copy_term(const term&);
constexpr static inline var copy_var(const var&);
constexpr static inline function_call copy_function_call(const function_call&);
constexpr static inline expression copy_expression(const expression&);
constexpr static inline exponentiation copy_exponentiation(const exponentiation&);

constexpr static inline exponentiation copy_exponentiation(const exponentiation& e)
{
    exponentiation ret;
    ret.base = std::make_unique<expression>(copy_expression(*e.base));
    ret.exponent = std::make_unique<expression>(copy_expression(*e.exponent));

    return ret;
}

constexpr static inline var copy_var(const var& v)
{
    var ret;
    ret.is_inverse = v.is_inverse;
    ret.is_negated = v.is_negated;
    ret.value = copy_var_impl(ret.value);

    return ret;
}

constexpr static inline term copy_term(const term& t)
{
    term ret;
    ret.factors.reserve(t.factors.size());
    for(const auto& v : t.factors)
        ret.factors.emplace_back(copy_var(v));

    return ret;
}

constexpr static inline expression copy_expression(const expression& exp)
{
    expression ret;
    ret.terms.resize(exp.terms.size());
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
        ret.arguments.emplace_back(copy_expression(argument_node));

    return ret;
}

constexpr static struct
{
    constexpr static auto operator()(const exponentiation& exp) { return make_var_impl<expression>(copy_exponentiation(exp)); }
    constexpr static auto operator()(const expression& exp) { return make_var_impl<expression>(copy_expression(exp)); }
    constexpr static auto operator()(const function_call& fn) { return make_var_impl<function_call>(copy_function_call(fn)); }
    constexpr static auto operator()(const symbol& op) { return make_var_impl<symbol>(op); }
    constexpr static auto operator()(const constant& op) { return make_var_impl<constant>(op); }
} copy_visitor{};

constexpr static inline var_impl copy_var_impl(const auto& n)
{
    return std::visit(copy_visitor, n);
}

template<> constexpr std::size_t hash<var_impl>(const var_impl& n);
constexpr static struct
{
    constexpr static std::size_t operator()(const exponentiation& c)
    {
        
    }

    constexpr static std::size_t operator()(const expression& c)
    {
        
    }

    constexpr static std::size_t operator()(const constant& c)
    {
        return std::visit([&c](const auto& n) {
            return (hash(n) & 0xEFFFFFFF) | (static_cast<std::size_t>(c.value.is_double()) << 31);
        }, c.value.impl);
    }

    constexpr static std::size_t operator()(const function_call& f)
    {
        std::size_t digest = hash(std::string_view{ f.function_name });
        for(const auto& n : f.arguments) {
            const auto h = hash(n);
            digest = (digest ^ (h << 4)) + h;
        }
        return digest;
    }

    constexpr static std::size_t operator()(const symbol& sym)
    {
        return hash(std::string_view{ sym.value });
    }
} node_hasher;

template<>
constexpr std::size_t hash<var_impl>(const var_impl& n)
{
    return std::visit(node_hasher, n);
}

}

