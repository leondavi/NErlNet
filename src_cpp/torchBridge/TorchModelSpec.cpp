/*****************************************************
 * Authors: David Leon
 *
 * TorchModelSpec - implementation (see TorchModelSpec.h)
 *
 * A small hand written recursive descent parser: a cursor over the spec text
 * that tracks line / column for precise error messages.
 *
 * Copyright (c) 2021 Nerlnet
 *****************************************************/
#include "TorchModelSpec.h"

#include <cctype>
#include <sstream>

namespace nerlnet::torchbridge
{
namespace
{

std::string to_lower(std::string s)
{
    for (char &c : s)
    {
        c = static_cast<char>(std::tolower(static_cast<unsigned char>(c)));
    }
    return s;
}

std::string trim(const std::string &s)
{
    size_t b = 0, e = s.size();
    while (b < e && std::isspace(static_cast<unsigned char>(s[b]))) b++;
    while (e > b && std::isspace(static_cast<unsigned char>(s[e - 1]))) e--;
    return s.substr(b, e - b);
}

bool is_ident_start(char c) { return std::isalpha(static_cast<unsigned char>(c)) || c == '_'; }
bool is_ident_char(char c) { return std::isalnum(static_cast<unsigned char>(c)) || c == '_'; }

/// Cursor over the spec text with line / column tracking.
class SpecCursor
{
public:
    explicit SpecCursor(const std::string &text) : _text(text) {}

    bool at_end() const { return _pos >= _text.size(); }
    char peek() const { return at_end() ? '\0' : _text[_pos]; }
    size_t line() const { return _line; }
    size_t column() const { return _column; }

    char get()
    {
        const char c = _text[_pos++];
        if (c == '\n')
        {
            _line++;
            _column = 1;
        }
        else
        {
            _column++;
        }
        return c;
    }

    /// Skips whitespace and '#' comments.
    void skip_blank()
    {
        while (!at_end())
        {
            const char c = peek();
            if (std::isspace(static_cast<unsigned char>(c)))
            {
                get();
            }
            else if (c == '#')
            {
                while (!at_end() && peek() != '\n') get();
            }
            else
            {
                break;
            }
        }
    }

    [[noreturn]] void fail(const std::string &message) const { fail_at(_line, _column, message); }

    [[noreturn]] static void fail_at(size_t line, size_t column, const std::string &message)
    {
        std::ostringstream oss;
        oss << "model_spec: line " << line << ", column " << column << ": " << message;
        throw ModelSpecError(oss.str());
    }

    std::string describe_current() const
    {
        if (at_end()) return "end of spec";
        return std::string("'") + peek() + "'";
    }

    std::string read_ident()
    {
        std::string ident;
        while (!at_end() && is_ident_char(peek())) ident.push_back(get());
        return ident;
    }

private:
    const std::string &_text;
    size_t _pos{0};
    size_t _line{1};
    size_t _column{1};
};

/// arg := key '=' value
void parse_arg(SpecCursor &cur, LayerSpec &layer)
{
    cur.skip_blank();
    const size_t key_line = cur.line(), key_col = cur.column();
    if (!is_ident_start(cur.peek()))
    {
        cur.fail("expected a key (e.g. in=4) in " + layer.name + "(...), found " + cur.describe_current());
    }
    const std::string key = to_lower(cur.read_ident());
    cur.skip_blank();
    if (cur.peek() != '=')
    {
        cur.fail("expected '=' after key '" + key + "' of layer '" + layer.name + "', found " + cur.describe_current());
    }
    cur.get();
    cur.skip_blank();
    const size_t value_line = cur.line(), value_col = cur.column();
    std::string value;
    while (!cur.at_end())
    {
        const char c = cur.peek();
        if (c == ',' || c == ')' || c == ';' || c == '(' || c == '=' || c == '#' || c == '\n') break;
        value.push_back(cur.get());
    }
    value = trim(value);
    if (value.empty())
    {
        SpecCursor::fail_at(value_line, value_col, "missing value for key '" + key + "' of layer '" + layer.name + "'");
    }
    if (!layer.args.emplace(key, value).second)
    {
        SpecCursor::fail_at(key_line, key_col, "duplicate key '" + key + "' in layer '" + layer.name + "'");
    }
}

/// layer := name [ '(' args ')' ]
LayerSpec parse_layer(SpecCursor &cur, size_t index)
{
    LayerSpec layer;
    layer.index = index;
    layer.line = cur.line();
    layer.column = cur.column();
    if (!is_ident_start(cur.peek()))
    {
        cur.fail("expected a layer name (e.g. linear), found " + cur.describe_current());
    }
    layer.name = to_lower(cur.read_ident());
    cur.skip_blank();
    if (cur.peek() != '(')
    {
        return layer; // bare name, e.g. "relu"
    }
    cur.get(); // '('
    cur.skip_blank();
    if (cur.peek() == ')')
    {
        cur.get();
        return layer;
    }
    while (true)
    {
        parse_arg(cur, layer);
        cur.skip_blank();
        const char c = cur.peek();
        if (c == ',')
        {
            cur.get();
            continue;
        }
        if (c == ')')
        {
            cur.get();
            break;
        }
        cur.fail("expected ',' or ')' in layer '" + layer.name + "', found " + cur.describe_current());
    }
    return layer;
}

} // namespace

std::string LayerSpec::where() const
{
    std::ostringstream oss;
    oss << name << " (layer " << index << ", line " << line << ", column " << column << ")";
    return oss.str();
}

std::vector<LayerSpec> parse_model_spec(const std::string &spec)
{
    std::vector<LayerSpec> layers;
    SpecCursor cur(spec);
    cur.skip_blank();
    while (!cur.at_end())
    {
        if (cur.peek() == ';') // tolerate empty statements: "relu();;linear(...)"
        {
            cur.get();
            cur.skip_blank();
            continue;
        }
        layers.push_back(parse_layer(cur, layers.size()));
        const size_t end_line = cur.line();
        cur.skip_blank();
        if (cur.at_end()) break;
        if (cur.peek() != ';' && cur.line() > end_line && is_ident_start(cur.peek()))
        {
            continue; // a newline also separates layers (NerlDesigner multi-line specs)
        }
        if (cur.peek() != ';')
        {
            cur.fail("expected ';' between layers after '" + layers.back().name + "', found " + cur.describe_current());
        }
        cur.get();
        cur.skip_blank();
    }
    if (layers.empty())
    {
        throw ModelSpecError("model_spec: the spec is empty (expected e.g. \"linear(in=4,out=3); softmax()\")");
    }
    return layers;
}

std::vector<int64_t> parse_int_list(const std::string &value, const std::string &context)
{
    std::vector<int64_t> out;
    std::string token;
    auto flush = [&]() {
        const std::string t = trim(token);
        token.clear();
        if (t.empty())
        {
            throw ModelSpecError(context + ": malformed list '" + value + "' (expected e.g. 1x28x28)");
        }
        size_t used = 0;
        long long v = 0;
        try
        {
            v = std::stoll(t, &used);
        }
        catch (const std::exception &)
        {
            used = 0;
        }
        if (used != t.size())
        {
            throw ModelSpecError(context + ": '" + t + "' in '" + value + "' is not an integer");
        }
        out.push_back(static_cast<int64_t>(v));
    };
    for (char c : value)
    {
        if (c == 'x' || c == 'X' || c == ':' || c == '|')
        {
            flush();
        }
        else
        {
            token.push_back(c);
        }
    }
    flush();
    return out;
}

} // namespace nerlnet::torchbridge
