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
struct factor;

using var = std::variant<exponentiation, constant, symbol, function_call, expression>;

// Nodes

struct exponentiation
{
    std::unique_ptr<var> base;
    std::unique_ptr<var> exponent;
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
    std::vector<factor> factors;
};

struct factor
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
    var value;
};

// Utilities

template<typename T>
concept var_type = []<typename... Ts>(std::variant<Ts...>) {
    return (std::same_as<T, Ts> || ...);
}(var{});

template<var_type T, typename... Args>
constexpr static inline var make_var(Args&&... args)
{
    return var{ std::in_place_type_t<T>{}, std::forward<Args>(args)... };
}

template<typename... Var>
constexpr static inline term make_term(Var&&... vars)
{
    std::vector<factor> result;
    (result.emplace_back(std::forward<Var>(vars)), ...);
    return term{ std::move(result) };
}

constexpr static inline expression make_expression(term&& t)
{
    std::vector<term> ts;
    ts.emplace_back(std::move(t));
    return expression{ std::move(ts) };
}

constexpr static inline expression make_expression(factor&& v)
{
    std::vector<factor> vs;
    vs.emplace_back(std::move(v));
    return make_expression(term{ std::move(vs) });
}

constexpr static inline expression make_expression(var&& v)
{
    return make_expression(factor{ factor::negated::no, factor::inverse::no, std::move(v) });
}

template<var_type T, typename... Args>
constexpr static inline factor make_factor(factor::negated negated, factor::inverse inverse, Args&&... args)
{
    return factor{ negated, inverse, make_var<T>(args...) };
}

template<var_type T, typename... Args>
constexpr static inline std::unique_ptr<factor> make_unique_factor(factor::negated negated, factor::inverse inverse, Args&&... args)
{
    return std::make_unique<factor>(negated, inverse, var{ std::in_place_type_t<T>{}, std::forward<Args>(args)... });
}

constexpr static inline var copy_var(const auto& n);

constexpr static inline term copy_term(const term&);
constexpr static inline factor copy_factor(const factor&);
constexpr static inline function_call copy_function_call(const function_call&);
constexpr static inline expression copy_expression(const expression&);
constexpr static inline exponentiation copy_exponentiation(const exponentiation&);

constexpr static inline exponentiation copy_exponentiation(const exponentiation& e)
{
    exponentiation ret;
    ret.base = std::make_unique<var>(copy_var(*e.base));
    ret.exponent = std::make_unique<var>(copy_var(*e.exponent));

    return ret;
}

constexpr static inline factor copy_factor(const factor& v)
{
    factor ret;
    ret.is_inverse = v.is_inverse;
    ret.is_negated = v.is_negated;
    ret.value = copy_var(v.value);

    return ret;
}

constexpr static inline term copy_term(const term& t)
{
    term ret;
    ret.factors.reserve(t.factors.size());
    for(const auto& v : t.factors)
        ret.factors.emplace_back(copy_factor(v));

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
        ret.arguments.emplace_back(copy_expression(argument_node));

    return ret;
}

constexpr static struct
{
    constexpr static auto operator()(const exponentiation& exp) { return make_var<exponentiation>(copy_exponentiation(exp)); }
    constexpr static auto operator()(const expression& exp) { return make_var<expression>(copy_expression(exp)); }
    constexpr static auto operator()(const function_call& fn) { return make_var<function_call>(copy_function_call(fn)); }
    constexpr static auto operator()(const symbol& op) { return make_var<symbol>(op); }
    constexpr static auto operator()(const constant& op) { return make_var<constant>(op); }
} copy_visitor{};

constexpr static inline var copy_var(const auto& n)
{
    return std::visit(copy_visitor, n);
}


// Hashing

constexpr static std::size_t hash_var_value(const var& n);

constexpr static std::size_t hash_term_value(const term& t)
{
    std::size_t digest = 0;
    for(const auto& f : t.factors) {
        auto h = hash_var_value(f.value);
        h ^= (static_cast<std::size_t>(f.is_negated == factor::negated::yes) << 1)
           ^ (static_cast<std::size_t>(f.is_inverse == factor::inverse::yes) << 2);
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

constexpr static std::size_t hash_var_value(const var& n)
{
    return std::visit([](const auto& impl) -> std::size_t {
        using T = std::decay_t<decltype(impl)>;
        if constexpr (std::same_as<T, expression>)
            return hash_expr_value(impl);
        else if constexpr (std::same_as<T, exponentiation>)
            return (hash_var_value(*impl.base) ^ (hash_var_value(*impl.exponent) << 4))
                 + hash_var_value(*impl.exponent);
        else if constexpr (std::same_as<T, function_call>) {
            std::size_t digest = hash(std::string_view{ impl.function_name });
            for(const auto& arg : impl.arguments) {
                const auto h = hash_expr_value(arg);
                digest = (digest ^ (h << 4)) + h;
            }
            return digest;
        }
        else if constexpr (std::same_as<T, constant>)
            return std::visit([&impl](const auto& n) {
                return (hash(n) & 0xEFFFFFFF) | (static_cast<std::size_t>(impl.value.is_double()) << 31);
            }, impl.value.impl);
        else if constexpr (std::same_as<T, symbol>)
            return hash(std::string_view{ impl.value });
        else
            return 0;
    }, n);
}

template<>
constexpr hash_t hash<expression>(const expression& n) { return hash_expr_value(n); }

template<>
constexpr hash_t hash<term>(const term& n) { return hash_term_value(n); }

constexpr static hash_t hash_factor(const factor& v)
{
    auto h = hash_var_value(v.value);
    h ^= (static_cast<std::size_t>(v.is_negated == factor::negated::yes) << 1)
       ^ (static_cast<std::size_t>(v.is_inverse == factor::inverse::yes) << 2);
    return h;
}

template<>
constexpr hash_t hash<factor>(const factor& n) { return hash_factor(n); }

}
