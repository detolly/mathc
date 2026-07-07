#pragma once

#include <cassert>
#include <expected>
#include <memory>
#include <optional>
#include <utility>

#include <common.hpp>
#include <math.hpp>
#include <node.hpp>
#include <token.hpp>

namespace mathc
{

struct parse_error
{
    token tok;
    std::string error;
};

template<typename T>
using parse_result = std::expected<T, parse_error>;

template<typename R, typename... Args>
constexpr inline auto make_error(const token& tok, Args&&... args)
{
    return R{ std::unexpect_t{}, tok, std::forward<Args>(args)... };
}

struct [[nodiscard]] parser
{
    std::span<const token> tokens{};
    std::size_t index{ 0 };

    constexpr inline bool current_is(token_type t) const
    {
        return index < tokens.size() ? tokens[index].type == t : false;
    }

    constexpr inline const std::optional<std::reference_wrapper<const token>> current() const
    {
        return index < tokens.size() ?
                   std::make_optional(std::ref(tokens[index])) :
                   std::optional<std::reference_wrapper<const token>>{};
    }

    constexpr inline const std::optional<std::reference_wrapper<const token>> peek() const
    {
        return index + 1 < tokens.size() ?
                   std::make_optional(std::ref(tokens[index + 1])) :
                   std::optional<std::reference_wrapper<const token>>{};
    }

    constexpr inline bool consume() { return (index++) < tokens.size(); }

    constexpr parse_result<expression> parse();
    constexpr parse_result<expression> parse_expression();
    constexpr parse_result<term> parse_term();
    constexpr parse_result<value> parse_factor();
    constexpr parse_result<value> parse_var();

    constexpr parse_result<constant> parse_constant();
    constexpr parse_result<symbol> parse_symbol();
    constexpr parse_result<function_call> parse_function_call(const std::string& function_name);

    constexpr parse_result<expression> parse_paren_expression();

    constexpr static parse_result<expression> parse(const std::span<const token> tokens);

    template<token_type t, token_type... ts>
    constexpr inline std::tuple<bool, token_type> current_token_if_current_token_is_of_type()
    {
        const auto token_or = current();
        if (!token_or.has_value())
            return { false, token_type::null };

        const auto matches = token_or.value().get().type == t;
        if (matches)
            return { true, t };

        if constexpr (sizeof...(ts) == 0)
            return { false, token_type::null };
        else
            return current_token_if_current_token_is_of_type<ts...>();
    }

private:
    parser() = default;
};

// Implementation

constexpr inline parse_result<expression> parser::parse()
{
    return parse_expression();
}

// grammar:
// <constant> is builtin
// <symbol> is builtin
//
// <expr> = <term> { ('+'|'-') <term> }
// <term> = <factor> { ('*'|'/') <factor> } [<implicit_multiplication>]
// <implicit_multiplication> = [<number> | <paren_expression> | <symbol>]:<factor>
// <factor> = ['+'|'-'] <var> { ^ <var> }
// <var> = <constant> | <symbol> [<function_call>] | <paren_expression>
// <paren_expression> = '(' <expr> ')'
// <function_call> = '(' <expr> { ',' <expr> } ')' 

constexpr inline parse_result<expression> parser::parse_expression()
{
    std::vector<term> terms;

    {
        PROPAGATE_ERROR(t, parse_term());
        terms.emplace_back(std::move(t));
    }

    while(true) {
        const auto [found, type] = current_token_if_current_token_is_of_type<token_type::op_add, token_type::op_sub>();
        if (!found) break;

        assert(consume());
        PROPAGATE_ERROR(t, parse_term());
        if (type == token_type::op_sub && !t.factors.empty())
            t.factors[0].is_negated = value::negated::yes;
        terms.emplace_back(std::move(t));
    }

    return expression{ std::move(terms) };
}

constexpr inline parse_result<term> parser::parse_term()
{
    std::vector<value> factors;

    {
        PROPAGATE_ERROR(f, parse_factor());
        factors.emplace_back(std::move(f));
    }

    while(true) {
        const auto [found, type] = current_token_if_current_token_is_of_type<token_type::op_mul,
                                                    token_type::op_div>();
        if (!found) break;

        assert(consume());
        PROPAGATE_ERROR(f, parse_factor());
        if (type == token_type::op_div)
            f.is_inverse = value::inverse::yes;
        factors.emplace_back(std::move(f));
    }

    while(true) {
        const auto [implicit_multiplication_found, _] = current_token_if_current_token_is_of_type<token_type::number_literal,
                                                                         token_type::paren_open,
                                                                         token_type::alpha>();
        if (!implicit_multiplication_found) break;

        PROPAGATE_ERROR(f, parse_factor());
        factors.emplace_back(std::move(f));
    }

    return term{ std::move(factors) };
}

constexpr inline parse_result<value> parser::parse_factor()
{
    value::negated negated{ value::negated::no };
    if (const auto [found, type] = current_token_if_current_token_is_of_type<token_type::op_add, token_type::op_sub>(); found) {
        negated = (type == token_type::op_sub) ? value::negated::yes : value::negated::no;
        assert(consume());
    }

    PROPAGATE_ERROR(v, parse_var());

    while (true) {
        const auto [found, _] = current_token_if_current_token_is_of_type<token_type::op_exp>();
        if (!found) break;

        assert(consume());
        PROPAGATE_ERROR(exp_v, parse_var());

        v = make_value<exponentiation>(
            value::negated::no, value::inverse::no,
            std::make_unique<value>(std::move(v)),
            std::make_unique<value>(std::move(exp_v)));
    }

    return value{ negated, value::inverse::no, std::move(v.value) };
}

constexpr inline parse_result<expression> parser::parse_paren_expression()
{
    if (const auto [found, _] = current_token_if_current_token_is_of_type<token_type::paren_open>(); !found)
        return make_error<parse_result<expression>>(token{}, "Expected (");

    assert(consume());
    PROPAGATE_ERROR(expr, parse_expression());

    if (const auto [found, _] = current_token_if_current_token_is_of_type<token_type::paren_close>(); !found)
        return make_error<parse_result<expression>>(token{}, "Expected ).");

    assert(consume());
    return std::move(expr);
}

constexpr inline parse_result<value> parser::parse_var()
{
    if (const auto [constant_found, _] = current_token_if_current_token_is_of_type<token_type::number_literal>(); constant_found) {
        PROPAGATE_ERROR(c, parse_constant());
        return make_value<constant>(value::negated::no, value::inverse::no, std::move(c));
    }

    if (const auto [symbol_found, _] = current_token_if_current_token_is_of_type<token_type::alpha>(); symbol_found) {
        PROPAGATE_ERROR(sym, parse_symbol());
        const auto& name = sym.value;

        if (math::has_function(name)) {
            PROPAGATE_ERROR(fn, parse_function_call(name));
            return make_value<function_call>(value::negated::no, value::inverse::no, std::move(fn));
        }

        return make_value<symbol>(value::negated::no, value::inverse::no, std::move(sym));
    }

    if (const auto [paren_found, _] = current_token_if_current_token_is_of_type<token_type::paren_open>(); paren_found) {
        PROPAGATE_ERROR(expr, parse_paren_expression());
        return make_value<expression>(value::negated::no, value::inverse::no, std::move(expr));
    }

    return make_error<parse_result<value>>(token{}, "Unexpected token.");
}

constexpr inline parse_result<function_call> parser::parse_function_call(const std::string& function_name)
{
    if (const auto [paren_found, _] = current_token_if_current_token_is_of_type<token_type::paren_open>(); !paren_found)
        return make_error<parse_result<function_call>>(token{}, "Expected function call.");

    assert(consume());

    function_call fn{ function_name, {} };

    while(true) {
        PROPAGATE_ERROR(expr, parse_expression());
        fn.arguments.emplace_back(make_value<expression>(value::negated::no, value::inverse::no, std::move(expr)));

        if (const auto [close_token, type] =
            current_token_if_current_token_is_of_type<token_type::comma, token_type::paren_close>(); close_token) {
            if (type == token_type::comma) {
                assert(consume());
                continue;
            } else if (type == token_type::paren_close) {
                assert(consume());
                break;
            }
        }

        return make_error<parse_result<function_call>>(token{}, "Junk encountered while parsing function arguments.");
    }

    return fn;
}

constexpr inline parse_result<symbol> parser::parse_symbol()
{
    if (const auto [is_symbol, _] = current_token_if_current_token_is_of_type<token_type::alpha>(); !is_symbol)
        return make_error<parse_result<symbol>>(token{}, "Invalid symbol encountered. Expected alphanumeric.");

    const auto& token = current().value().get();
    assert(consume());

    return symbol{ token.value };
}

constexpr inline parse_result<constant> parser::parse_constant()
{
    if (const auto [is_number, _] = current_token_if_current_token_is_of_type<token_type::number_literal>(); !is_number)
        return make_error<parse_result<constant>>(token{}, "Not a number.");

    auto number = number::from_token(current().value().get());
    if (!number.has_value())
        return make_error<parse_result<constant>>(token{}, "Invalid number");

    assert(consume());
    return constant{ std::move(number.value()) };
}

constexpr inline parse_result<expression> parser::parse(const std::span<const token> tokens)
{
    if (tokens.size() == 0)
        return parse_result<expression>{ std::unexpect_t{}, token{}, "Empty input", };

    parser p;
    p.tokens = tokens;
    return p.parse();
}

}
