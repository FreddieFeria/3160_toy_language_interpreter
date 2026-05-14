// Define a simple language in which a program consist of assignment statements, and each variable is assumed to be of integer type.
// For simplicity, only operators that produce integer values are included. An assigment that starts with the keyword 'let' defines a single-assigment variable,
// where the expression on the right hand side may contain constants or previously defined single-assigment variable only.

#include <iostream>
#include <sstream>
#include <string>
#include <unordered_map>
#include <vector>
#include <stdexcept>
#include <cctype>

using namespace std;

//Token types
enum class TokenType {
	IDENTIFIER, LITERAL, PLUS, MINUS, STAR, LPAREN, RPAREN, EQUALS, SEMICOLON, LET, END_OF_FILE
};

struct Token {
	TokenType type;
	string text;
	int line;
};

// Lexer
class Lexer {
public:
	explicit Lexer(const string& src):
		src_(src), pos_(0), line_(1) {}
	vector<Token> tokenize() {
		vector<Token> tokens;
		while (true) {
			skipWhiteSpacesAndComments();
			if (pos_ >= src_.size()) {
				tokens.push_back({ TokenType::END_OF_FILE, "", line_ });
			}
			break;
		}
		char c = src_[pos_];
		if (isalpha(c) || c == '_') {
			tokens.push_back(readLiteral());
		}
		else if (isdigit(c)) {
			tokens.push_back(readLiteral());
		}
		else {
			Token tok;
			tok.line = line_;
			tok.text = string(1, c);
			switch (c) {
				case '+': tok.type = TokenType::PLUS;
					break;
				case '-': tok.type = TokenType::MINUS;
					break;
				case '*': tok.type = TokenType::STAR;
					break;
				case '(': tok.type = TokenType::LPAREN;
					break;
				case ')': tok.type = TokenType::RPAREN;
					break;
				case '=': tok.type = TokenType::EQUALS;
					break;
				case ';': tok.type = TokenType::SEMICOLON;
					break;
				default:
					throw runtime_error(
						"Line " + to_string(line_) + ": unexpected character '" + c + "'"
					);
					++pos_;
					tokens.push_back(tok);
			}
		}
		return tokens;
	}

private:
	const string& src_;
	size_t pos_;
	int line_;

	void skipWhiteSpacesAndComments() {
		while (pos_ < src_.size()) {
			char c = src_[pos_];
			if (c == '\n') { ++line_; ++pos_; }
			else if (isspace(c)) { ++pos_; }
			// single-line comment //
			else if (c == '/' && pos_ + 1 < src_.size() && src_[pos_ + 1] == '/') {
				while (pos_ < src_.size() && src_[pos_] != '\n') ++pos_;
			}
			else break;
		}
	}
	Token readIdentifierOrKeyword() {
		size_t start = pos_;
		int ln = line_;
		while (pos_ < src_.size() && (std::isalnum(src_[pos_]) || src_[pos_] == '_'))
			++pos_;
		std::string word = src_.substr(start, pos_ - start);
		TokenType type = (word == "let") ? TokenType::LET : TokenType::IDENTIFIER;
		return { type, word, ln };
	}

	Token readLiteral() {
		size_t start = pos_;
		int ln = line_;
		// grammar: 0 | NonZeroDigit Digit*
		if (src_[pos_] == '0') {
			++pos_;
			// leading zero only allowed as the literal "0"
			if (pos_ < src_.size() && std::isdigit(src_[pos_]))
				throw std::runtime_error(
					"Line " + std::to_string(ln) +
					": leading zeros are not allowed in literals");
		}
		else {
			while (pos_ < src_.size() && std::isdigit(src_[pos_])) ++pos_;
		}
		return { TokenType::LITERAL, src_.substr(start, pos_ - start), ln };
	}
};

//Variable store
enum class VarType { NORMAL, SINGLE_ASSIGNMENT };

struct VarInfo {
	VarType type = VarType::NORMAL;
	bool defined = false;
	long long value = 0;
};

// Parser
class Interpreter {
public:
    explicit Interpreter(const std::vector<Token>& tokens)
        : tokens_(tokens), pos_(0) {
    }

    void run() {
        parseProgram();
        printVariables();
    }

private:
    const std::vector<Token>& tokens_;
    size_t pos_;

    // Ordered list of variable names (for printing in definition order)
    std::vector<std::string> varOrder_;
    std::unordered_map<std::string, VarInfo> vars_;

    // Are we currently evaluating a `let` expression?
    bool inLetExpr_ = false;

    // ── token helpers ────────────────────────
    const Token& cur() const { return tokens_[pos_]; }

    const Token& consume(TokenType expected, const std::string& context = "") {
        if (cur().type != expected) {
            std::string msg = "Line " + std::to_string(cur().line) +
                ": syntax error";
            if (!context.empty()) msg += " (" + context + ")";
            msg += ": unexpected token '" + cur().text + "'";
            throw std::runtime_error(msg);
        }
        return tokens_[pos_++];
    }

    bool check(TokenType t) const { return cur().type == t; }

    bool match(TokenType t) {
        if (check(t)) { ++pos_; return true; }
        return false;
    }

    // ── grammar rules ────────────────────────

    // Program : Assignment*
    void parseProgram() {
        while (!check(TokenType::END_OF_FILE))
            parseAssignment();
    }

    // Assignment : Identifier = Exp ;
    //            | let Identifier = Exp ;
    void parseAssignment() {
        bool isLet = false;
        if (check(TokenType::LET)) {
            isLet = true;
            ++pos_;
        }

        Token idTok = consume(TokenType::IDENTIFIER, "expected identifier");
        consume(TokenType::EQUALS, "expected '='");

        inLetExpr_ = isLet;
        long long val = parseExp();
        inLetExpr_ = false;

        consume(TokenType::SEMICOLON, "expected ';'");

        const std::string& name = idTok.text;
        bool isNew = (vars_.find(name) == vars_.end());
        if (isNew) varOrder_.push_back(name);

        VarInfo& info = vars_[name];
        info.value = val;
        info.defined = true;
        info.type = isLet ? VarType::SINGLE_ASSIGNMENT : VarType::NORMAL;
    }

    // Exp : Exp + Term | Exp - Term | Term
    long long parseExp() {
        long long val = parseTerm();
        while (check(TokenType::PLUS) || check(TokenType::MINUS)) {
            if (match(TokenType::PLUS))
                val += parseTerm();
            else { match(TokenType::MINUS); val -= parseTerm(); }
        }
        return val;
    }

    // Term : Term * Fact | Fact
    long long parseTerm() {
        long long val = parseFact();
        while (check(TokenType::STAR)) {
            ++pos_;
            val *= parseFact();
        }
        return val;
    }

    // Fact : ( Exp ) | - Fact | + Fact | Literal | Identifier
    long long parseFact() {
        if (match(TokenType::LPAREN)) {
            long long val = parseExp();
            consume(TokenType::RPAREN, "expected ')'");
            return val;
        }
        if (check(TokenType::MINUS)) {
            ++pos_;
            return -parseFact();
        }
        if (check(TokenType::PLUS)) {
            ++pos_;
            return parseFact();
        }
        if (check(TokenType::LITERAL)) {
            long long val = std::stoll(cur().text);
            ++pos_;
            return val;
        }
        if (check(TokenType::IDENTIFIER)) {
            Token idTok = cur(); ++pos_;
            const std::string& name = idTok.text;

            auto it = vars_.find(name);

            // In a let expression, only single-assignment variables are allowed
            if (inLetExpr_) {
                if (it == vars_.end() || it->second.type != VarType::SINGLE_ASSIGNMENT) {
                    throw std::runtime_error(
                        "Line " + std::to_string(idTok.line) +
                        ": 'let' expression may only reference single-assignment "
                        "(let) variables, but '" + name + "' is not one");
                }
            }

            if (it == vars_.end() || !it->second.defined) {
                throw std::runtime_error(
                    "Line " + std::to_string(idTok.line) +
                    ": use of uninitialized variable '" + name + "'");
            }
            return it->second.value;
        }
        throw std::runtime_error(
            "Line " + std::to_string(cur().line) +
            ": syntax error: unexpected token '" + cur().text +
            "' in expression");
    }

    // ── output ───────────────────────────────
    void printVariables() const {
        for (const auto& name : varOrder_) {
            const VarInfo& info = vars_.at(name);
            std::cout << name << " = " << info.value;
            if (info.type == VarType::SINGLE_ASSIGNMENT)
                std::cout << "  [let]";
            std::cout << "\n";
        }
    }
};

// Main
int main() {

	cout << "Running interpreter: \n";
    ostringstream buf;
    string line;
    while (getline(cin, line))
        buf << line << "\n";

    string source = buf.str();
    try {
        Lexer lexer(source);
        vector<Token> tokens = lexer.tokenize();
        Interpreter interp(tokens);
        interp.run();
    }
    catch (const exception& e) {
        cerr << "Error: " << e.what() << "\n";
        return 1;
    }
    return 0;
}