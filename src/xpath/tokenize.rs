//! XPath 1.0 expression tokenizer.

use crate::{
    XMLVersion,
    xpath::{Axis, XPathCompileError},
};

#[derive(Debug, Clone, PartialEq)]
pub(super) enum Token<'a> {
    /// '('
    OpenParenthesis,
    /// ')'
    CloseParenthesis,
    /// '['
    OpenBracket,
    /// ']'
    CloseBracket,
    /// '.'
    Dot,
    /// '..'
    DoubleDots,
    /// '@'
    At,
    /// ','
    Comma,
    /// '::'
    DoubleColon,
    /// '/'
    Slash,
    /// '//'
    DoubleSlash,
    /// '|'
    Union,
    /// '+'
    Plus,
    /// '-'
    Minus,
    /// '='
    Equal,
    /// '!='
    NotEqual,
    /// '<'
    Less,
    /// '<='
    LessOrEqual,
    /// '>'
    Greater,
    /// '>='
    GreaterOrEqual,
    /// '*'
    Mul,
    /// NameTest ('*')
    AnyName,
    /// NameTest (NCName ':' '*')
    AnyLocalName(&'a str),
    /// NameTest (QName)
    QName(&'a str),
    /// NodeType
    NodeType(&'a str),
    /// FunctionName
    FunctionName(&'a str),
    /// AxisName
    AxisName(Axis),
    /// 'and'
    And,
    /// 'or'
    Or,
    /// 'mod'
    Mod,
    /// 'div'
    Div,
    /// Literal
    Literal(&'a str),
    /// Number
    Number(f64),
    /// VariableReference
    VariableReference(&'a str),
}

impl Token<'_> {
    fn is_operator(&self) -> bool {
        use Token::*;

        matches!(
            self,
            And | Or
                | Mod
                | Div
                | Mul
                | Slash
                | DoubleSlash
                | Union
                | Plus
                | Minus
                | Equal
                | NotEqual
                | Less
                | LessOrEqual
                | Greater
                | GreaterOrEqual
        )
    }
}

pub(super) fn tokenize(mut expr: &str) -> Result<Vec<Token<'_>>, XPathCompileError> {
    let mut ret = vec![];
    skip_whitespace(&mut expr);
    while !expr.is_empty() {
        pop_expr_token(&mut expr, &mut ret)?;
        skip_whitespace(&mut expr);
    }
    Ok(ret)
}

/// ```text
/// 3.7 Lexical Structure
/// When tokenizing, the longest possible token is always returned.
/// For readability, whitespace may be used in expressions even though not explicitly
/// allowed by the grammar: ExprWhitespace may be freely added within patterns before
/// or after any ExprToken.
/// The following special tokenization rules must be applied in the order specified to
/// disambiguate the ExprToken grammar:
///  - If there is a preceding token and the preceding token is not one of '@', '::',
///    '(', '[', ',' or an Operator, then a * must be recognized as a MultiplyOperator
///    and an NCName must be recognized as an OperatorName.
///  - If the character following an NCName (possibly after intervening ExprWhitespace)
///    is (, then the token must be recognized as a NodeType or a FunctionName.
///  - If the two characters following an NCName (possibly after intervening ExprWhitespace)
///    are '::', then the token must be recognized as an AxisName.
///  - Otherwise, the token must not be recognized as a MultiplyOperator, an OperatorName,
///    a NodeType, a FunctionName, or an AxisName.
/// ```
fn pop_expr_token<'a>(
    expr: &mut &'a str,
    ret: &mut Vec<Token<'a>>,
) -> Result<(), XPathCompileError> {
    macro_rules! skip_and_return {
        ($skip:literal, $token:expr) => {{
            *expr = &expr[$skip..];
            $token
        }};
    }
    let token = match *expr.as_bytes() {
        [b'(', ..] => skip_and_return!(1, Token::OpenParenthesis),
        [b')', ..] => skip_and_return!(1, Token::CloseParenthesis),
        [b'[', ..] => skip_and_return!(1, Token::OpenBracket),
        [b']', ..] => skip_and_return!(1, Token::CloseBracket),
        [b'.', b'.', ..] => skip_and_return!(2, Token::DoubleDots),
        [b'.', b'0'..=b'9', ..] => {
            let mut s = &expr[1..];
            parse_digits(&mut s)?;

            let len = expr.len() - s.len();
            let number = expr[..len]
                .parse::<f64>()
                .map_err(|_| XPathCompileError::UnknownError)?;
            *expr = s;
            Token::Number(number)
        }
        [b'.', ..] => skip_and_return!(1, Token::Dot),
        [b'@', ..] => skip_and_return!(1, Token::At),
        [b',', ..] => skip_and_return!(1, Token::Comma),
        [b':', b':', ..] => skip_and_return!(2, Token::DoubleColon),
        [b'/', b'/', ..] => skip_and_return!(2, Token::DoubleSlash),
        [b'/', ..] => skip_and_return!(1, Token::Slash),
        [b'|', ..] => skip_and_return!(1, Token::Union),
        [b'+', ..] => skip_and_return!(1, Token::Plus),
        [b'-', ..] => skip_and_return!(1, Token::Minus),
        [b'=', ..] => skip_and_return!(1, Token::Equal),
        [b'!', b'=', ..] => skip_and_return!(2, Token::NotEqual),
        [b'<', b'=', ..] => skip_and_return!(2, Token::LessOrEqual),
        [b'<', ..] => skip_and_return!(1, Token::Less),
        [b'>', b'=', ..] => skip_and_return!(2, Token::GreaterOrEqual),
        [b'>', ..] => skip_and_return!(1, Token::Greater),
        [b'$', ..] => {
            *expr = &expr[1..];
            let qname = parse_qname(expr)?;
            Token::VariableReference(qname)
        }
        [q @ (b'"' | b'\''), ..] => {
            *expr = &expr[1..];
            let (lit, rem) = expr
                .split_once(q as char)
                .ok_or(XPathCompileError::InvalidLiteral)?;
            *expr = rem;
            Token::Literal(lit)
        }
        [b'0'..=b'9', ..] => {
            let mut s = *expr;
            let mut digits = parse_digits(&mut s)?;
            if let Some(mut rem) = s.strip_prefix('.') {
                s = rem;
                if parse_digits(&mut rem).is_ok() {
                    let len = expr.len() - rem.len();
                    digits = &expr[..len];
                    s = rem;
                }
            }

            *expr = s;
            let number = digits
                .parse::<f64>()
                .map_err(|_| XPathCompileError::UnknownError)?;
            Token::Number(number)
        }
        [b'*', ..] => {
            // "If there is a preceding token and the preceding token is not one of '@', '::',
            // '(', '[', ',' or an Operator, then a * must be recognized as a MultiplyOperator
            // and an NCName must be recognized as an OperatorName."
            *expr = &expr[1..];
            if let Some(last) = ret.last()
                && !matches!(
                    last,
                    Token::At
                        | Token::DoubleColon
                        | Token::OpenParenthesis
                        | Token::OpenBracket
                        | Token::Comma
                )
                && !last.is_operator()
            {
                Token::Mul
            } else {
                Token::AnyName
            }
        }
        _ => {
            // NameTest(not '*'), NodeType, Operator(OperatorName), FunctionName, or AxisName

            let mut s = *expr;
            let ncname = parse_ncname(&mut s)?;
            if let Some(last) = ret.last()
                && !matches!(
                    last,
                    Token::At
                        | Token::DoubleColon
                        | Token::OpenParenthesis
                        | Token::OpenBracket
                        | Token::Comma
                )
                && !last.is_operator()
            {
                // Operator(OperatorName)
                *expr = s;
                match ncname {
                    "and" => Token::And,
                    "or" => Token::Or,
                    "mod" => Token::Mod,
                    "div" => Token::Div,
                    _ => return Err(XPathCompileError::InvalidOperator),
                }
            } else {
                skip_whitespace(&mut s);
                match *s.as_bytes() {
                    [b'(', ..] => {
                        // "If the character following an NCName (possibly after intervening
                        // ExprWhitespace) is (, then the token must be recognized as a NodeType
                        // or a FunctionName."
                        *expr = s;
                        if matches!(
                            ncname,
                            "comment" | "text" | "processing-instruction" | "node"
                        ) {
                            Token::NodeType(ncname)
                        } else {
                            Token::FunctionName(ncname)
                        }
                    }
                    [b':', b':', ..] => {
                        // "If the two characters following an NCName (possibly after intervening
                        // ExprWhitespace) are '::', then the token must be recognized as an AxisName."
                        *expr = s;
                        match ncname {
                            "ancestor" => Token::AxisName(Axis::Ancestor),
                            "ancestor-or-self" => Token::AxisName(Axis::AncestorOrSelf),
                            "attribute" => Token::AxisName(Axis::Attribute),
                            "child" => Token::AxisName(Axis::Child),
                            "descendant" => Token::AxisName(Axis::Descendant),
                            "descendant-or-self" => Token::AxisName(Axis::DescendantOrSelf),
                            "following" => Token::AxisName(Axis::Following),
                            "following-sibling" => Token::AxisName(Axis::FollowingSibling),
                            "namespace" => Token::AxisName(Axis::Namespace),
                            "parent" => Token::AxisName(Axis::Parent),
                            "preceding" => Token::AxisName(Axis::Preceding),
                            "preceding-sibling" => Token::AxisName(Axis::PrecedingSibling),
                            "self" => Token::AxisName(Axis::SelfNode),
                            _ => return Err(XPathCompileError::InvalidNodeTest),
                        }
                    }
                    _ => {
                        // NameTest (not '*')
                        // "Otherwise, the token must not be recognized as a MultiplyOperator,
                        // an OperatorName, a NodeType, a FunctionName, or an AxisName."

                        // Since NameTest must not contain any spaces (such as before or
                        // after the colon in QName), resume immediately after NCName.
                        s = &expr[ncname.len()..];
                        if let Some(mut s) = s.strip_prefix(':') {
                            if let Some(s) = s.strip_prefix('*') {
                                // any local name
                                *expr = s;
                                Token::AnyLocalName(ncname)
                            } else if parse_ncname(&mut s).is_ok() {
                                // prefixed QName
                                let len = expr.len() - s.len();
                                let (qname, rem) = expr.split_at(len);
                                *expr = rem;
                                Token::QName(qname)
                            } else {
                                // unprefixed QName (but collon follows, maybe error)
                                *expr = &expr[ncname.len()..];
                                Token::QName(ncname)
                            }
                        } else {
                            // Unprefixed QName
                            *expr = s;
                            Token::QName(ncname)
                        }
                    }
                }
            }
        }
    };
    ret.push(token);
    Ok(())
}

/// Try to parse NCName.
///
/// If successfully parsed, return NCName, otherwise return [`Err`].
fn parse_ncname<'a>(expr: &mut &'a str) -> Result<&'a str, XPathCompileError> {
    let version = XMLVersion::XML10;
    if !expr.starts_with(|c: char| c != ':' && version.is_name_start_char(c)) {
        return Err(XPathCompileError::InvalidNCName);
    }

    let pos = expr
        .find(|c: char| c == ':' || !version.is_name_char(c))
        .unwrap_or(expr.len());
    let (ncname, rem) = expr.split_at(pos);
    *expr = rem;
    Ok(ncname)
}

/// Try to parse QName.
///
/// If successfully parsed, return QName, otherwise return [`Err`].
fn parse_qname<'a>(expr: &mut &'a str) -> Result<&'a str, XPathCompileError> {
    let mut s = *expr;
    let ncname = parse_ncname(&mut s)?;
    let Some(mut rem) = s.strip_prefix(':') else {
        // unprefixed qualified name
        *expr = s;
        return Ok(ncname);
    };

    if parse_ncname(&mut rem).is_ok() {
        let len = expr.len() - rem.len();
        let (qname, rem) = expr.split_at(len);
        *expr = rem;
        Ok(qname)
    } else {
        // Treat a colon as following an unprefixed qualified name
        *expr = s;
        Ok(ncname)
    }
}

fn parse_digits<'a>(expr: &mut &'a str) -> Result<&'a str, XPathCompileError> {
    if expr.is_empty() || !expr.as_bytes()[0].is_ascii_digit() {
        return Err(XPathCompileError::InvalidNumber);
    }

    let pos = expr
        .bytes()
        .position(|b| !b.is_ascii_digit())
        .unwrap_or(expr.len());
    let (digits, rem) = expr.split_at(pos);
    *expr = rem;
    Ok(digits)
}

fn skip_whitespace(expr: &mut &str) {
    *expr = expr.trim_start_matches(|c| XMLVersion::XML10.is_whitespace(c));
}
