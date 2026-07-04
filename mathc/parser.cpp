#include <print>
#include <string_view>

#include <lexer.hpp>
#include <parser.hpp>
#include <print.hpp>

int main(int argc, const char* argv[])
{
    #pragma GCC diagnostic push
    #pragma GCC diagnostic ignored "-Wunsafe-buffer-usage"
    if (argc < 2) {
        std::println("Usage: {} {{expression}}", argv[0]);
        return 1;
    }
    const auto source = std::string_view{ argv[1] };
    #pragma GCC diagnostic pop

    const auto tokens = mathc::lexer::lex(source);

    auto root_expr_result = mathc::parser::parse(std::span{ tokens });
    if (!root_expr_result.has_value()) {
        const auto& error = root_expr_result.error();
        std::println(stderr, "{} | token: {} {}", error.error, error.tok.value, token_type_str(error.tok.type));
        return 1;
    }

    auto& root_expr = root_expr_result.value();
    print_tree(root_expr);
    std::puts("");

    return 0;
}
