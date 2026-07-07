#pragma once

#include <print>
#include <variant>

#include <node.hpp>

namespace mathc
{

struct printer
{
    static void print(const mathc::expression& expr)
    {
        if (expr.terms.empty())
            return;

        bool first = true;
        for (const auto& t : expr.terms) {
            bool negated = !t.factors.empty() && t.factors[0].is_negated == value::negated::yes;
            if (!first) {
                if (negated)
                    std::print(stderr, "-");
                else
                    std::print(stderr, "+");
            } else if (negated) {
                std::print(stderr, "-");
            }

            print(t);
            first = false;
        }
    }

    static void print(const mathc::term& t)
    {
        bool first = true;
        for (const auto& f : t.factors) {
            if (!first) {
                if (f.is_inverse == value::inverse::yes)
                    std::print(stderr, "/");
                else
                    std::print(stderr, "*");
            }
            if (std::holds_alternative<expression>(f.value))
                std::print(stderr, "(");
            std::visit(printer{}, f.value);
            if (std::holds_alternative<expression>(f.value))
                std::print(stderr, ")");
            first = false;
        }
    }

    static void operator()(const mathc::constant& v) { std::print(stderr, "{}", v.value); }
    static void operator()(const mathc::symbol& v) { std::print(stderr, "{}", v.value); }

    static void operator()(const mathc::expression& expr) { print(expr); }

    static void operator()(const mathc::function_call& v)
    {
        std::print(stderr, "{}(", v.function_name);
        for (auto i = 0u; i < v.arguments.size(); i++) {
            std::visit(printer{}, v.arguments[i].value);
            if (i != v.arguments.size() - 1)
                std::print(stderr, ", ");
        }
        std::print(stderr, ")");
    }

    static void operator()(const mathc::exponentiation& v)
    {
        if (std::holds_alternative<expression>((*v.base).value))
            std::print(stderr, "(");
        std::visit(printer{}, (*v.base).value);
        if (std::holds_alternative<expression>((*v.base).value))
            std::print(stderr, ")");
        std::print(stderr, "^");
        if (std::holds_alternative<expression>((*v.exponent).value))
            std::print(stderr, "(");
        std::visit(printer{}, (*v.exponent).value);
        if (std::holds_alternative<expression>((*v.exponent).value))
            std::print(stderr, ")");
    }
};

inline static void print_tree(const mathc::expression& root_expr)
{
    printer::print(root_expr);
}

inline static void print_value(const mathc::value& v)
{
    std::visit(printer{}, v.value);
}

}
