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

// Indented tree printer

struct tree_printer
{
    static void print(const expression& expr)
    {
        print_expr(expr, 0);
    }

private:
    static void indent(int depth)
    {
        for (int i = 0; i < depth; i++)
            std::print(stderr, "  ");
    }

    static void print_expr(const expression& expr, int depth)
    {
        indent(depth);
        std::print(stderr, "Expression ({} term{})\n",
            expr.terms.size(), expr.terms.size() == 1 ? "" : "s");
        for (const auto& t : expr.terms)
            print_term(t, depth + 1);
    }

    static void print_term(const term& t, int depth)
    {
        indent(depth);
        std::print(stderr, "Term ({} factor{})\n",
            t.factors.size(), t.factors.size() == 1 ? "" : "s");
        for (const auto& f : t.factors)
            print_value(f, depth + 1);
    }

    static void print_value(const value& v, int depth)
    {
        indent(depth);
        std::print(stderr, "Value: neg={}, inv={}\n",
            v.is_negated == value::negated::yes ? "yes" : "no",
            v.is_inverse == value::inverse::yes ? "yes" : "no");
        std::visit([depth](const auto& impl) {
            print_impl(impl, depth + 1);
        }, v.value);
    }

    static void print_impl(const constant& c, int depth)
    {
        indent(depth);
        std::print(stderr, "Constant: {}\n", c.value);
    }

    static void print_impl(const symbol& s, int depth)
    {
        indent(depth);
        std::print(stderr, "Symbol: {}\n", s.value);
    }

    static void print_impl(const expression& e, int depth)
    {
        print_expr(e, depth);
    }

    static void print_impl(const function_call& fn, int depth)
    {
        indent(depth);
        std::print(stderr, "Function: {}\n", fn.function_name);
        for (size_t i = 0; i < fn.arguments.size(); i++) {
            indent(depth + 1);
            std::print(stderr, "Arg {}:\n", i);
            print_value(fn.arguments[i], depth + 2);
        }
    }

    static void print_impl(const exponentiation& e, int depth)
    {
        indent(depth);
        std::print(stderr, "Power:\n");
        indent(depth + 1);
        std::print(stderr, "Base:\n");
        print_value(*e.base, depth + 2);
        indent(depth + 1);
        std::print(stderr, "Exponent:\n");
        print_value(*e.exponent, depth + 2);
    }
};

}
