use std::sync::Arc;

use crate::xpath::{
    Axis, NodeTest, XPathCompileError, XPathContext, XPathExpression, XPathSyntaxTree,
    register_exslt_functions,
    tokenize::{Token, tokenize},
    xslt::register_xslt_functions,
};

/// Compile `xpath` as a XPath expression.
///
/// For one-time execution, using `evaluate_str` and its family is convenient.
/// However, when reusing the same expression multiple times, it is possible to
/// precompile the expression with this function.
pub fn compile(xpath: &str) -> Result<XPathExpression, XPathCompileError> {
    let token = tokenize(xpath)?;
    let mut token = token.as_slice();
    let mut tree = vec![];
    let root = parse_expr(&mut token, &mut tree)?;
    if !token.is_empty() {
        return Err(XPathCompileError::ExpressionNotTerminated);
    }

    // Optimization will not be implemented yet.
    // For now, the priority is correct operation over performance.

    let mut context = XPathContext::default();
    assert_eq!(context.size, 1);
    assert_eq!(context.position, 1);
    register_xslt_functions(&mut context.functions);
    register_exslt_functions(&mut context.functions);
    Ok(XPathExpression {
        root,
        tree,
        context,
    })
}

/// ```text
/// [1] LocationPath ::= RelativeLocationPath | AbsoluteLocationPath
/// ```
fn parse_location_path<'a>(
    xpath: &mut &[Token<'a>],
    tree: &mut Vec<XPathSyntaxTree>,
) -> Result<usize, XPathCompileError> {
    if matches!(xpath, [Token::Slash | Token::DoubleSlash, ..]) {
        parse_absolute_location_path(xpath, tree)
    } else {
        parse_relative_location_path(xpath, tree, true)
    }
}

/// ```text
/// [2]  AbsoluteLocationPath               ::= '/' RelativeLocationPath?
///                                             | AbbreviatedAbsoluteLocationPath
/// [10] AbbreviatedAbsoluteLocationPath    ::= '//' RelativeLocationPath
/// ```
fn parse_absolute_location_path<'a>(
    xpath: &mut &[Token<'a>],
    tree: &mut Vec<XPathSyntaxTree>,
) -> Result<usize, XPathCompileError> {
    let root = tree.len();
    tree.push(XPathSyntaxTree::LocationPathRoot);

    if let Some(rem) = xpath.strip_prefix(&[Token::Slash]) {
        *xpath = rem;
    } else if let Some(rem) = xpath.strip_prefix(&[Token::DoubleSlash]) {
        // '//' is equal to '/descendant-or-self::node()'

        *xpath = rem;

        let right = tree.len();
        tree.push(XPathSyntaxTree::Step {
            first: false,
            axis: Axis::DescendantOrSelf,
            node_test: Arc::new(NodeTest::Node),
            predicate: usize::MAX,
        });

        let left = tree.len();
        tree.push(XPathSyntaxTree::Slash(root, right));

        let right = parse_relative_location_path(xpath, tree, false)?;
        let new = XPathSyntaxTree::Slash(left, right);
        let ret = tree.len();
        tree.push(new);
        return Ok(ret);
    }

    // RelativeLocationPath may not appear, so we need to check if RelativeLocationPath starts.
    // RelativeLocationPath starts with Step,
    // and Step starts with AxisSpecifier, NodeTest or AbbreviatedStep ('.', '..').

    if !xpath.is_empty()
        && matches!(
            xpath[0],
            Token::Dot
                | Token::DoubleDots
                | Token::At
                | Token::AxisName(_)
                | Token::AnyName
                | Token::AnyLocalName(_)
                | Token::QName(_)
                | Token::NodeType(_)
        )
    {
        let right = parse_relative_location_path(xpath, tree, false)?;
        let new = XPathSyntaxTree::Slash(root, right);
        let ret = tree.len();
        tree.push(new);
        return Ok(ret);
    }

    Ok(root)
}

/// ```text
/// [3] RelativeLocationPath                ::= Step
///                                             | RelativeLocationPath '/' Step
///                                             | AbbreviatedRelativeLocationPath
/// [11] AbbreviatedRelativeLocationPath    ::= RelativeLocationPath '//' Step
/// ```
fn parse_relative_location_path<'a>(
    xpath: &mut &[Token<'a>],
    tree: &mut Vec<XPathSyntaxTree>,
    is_first_step: bool,
) -> Result<usize, XPathCompileError> {
    let mut left = parse_step(xpath, tree, is_first_step)?;
    while let [tok @ (Token::Slash | Token::DoubleSlash), ..] = *xpath {
        *xpath = &xpath[1..];
        let new = if matches!(tok, Token::DoubleSlash) {
            // '//' is equal to '/descendant-or-self::node()'

            let right = tree.len();
            tree.push(XPathSyntaxTree::Step {
                first: false,
                axis: Axis::DescendantOrSelf,
                node_test: Arc::new(NodeTest::Node),
                predicate: usize::MAX,
            });
            let new = XPathSyntaxTree::Slash(left, right);
            left = tree.len();
            tree.push(new);
            let right = parse_step(xpath, tree, false)?;
            XPathSyntaxTree::Slash(left, right)
        } else {
            let right = parse_step(xpath, tree, false)?;
            XPathSyntaxTree::Slash(left, right)
        };
        left = tree.len();
        tree.push(new);
    }
    Ok(left)
}

/// ```text
/// [4]  Step               ::= AxisSpecifier NodeTest Predicate* | AbbreviatedStep
/// [12] AbbreviatedStep    ::= '.' | '..'
/// ```
fn parse_step<'a>(
    xpath: &mut &[Token<'a>],
    tree: &mut Vec<XPathSyntaxTree>,
    is_first_step: bool,
) -> Result<usize, XPathCompileError> {
    // AbbreviatedStep
    if let Some(rem) = xpath.strip_prefix(&[Token::DoubleDots]) {
        *xpath = rem;
        let ret = tree.len();
        tree.push(XPathSyntaxTree::Step {
            first: is_first_step,
            axis: Axis::Parent,
            node_test: Arc::new(NodeTest::Node),
            predicate: usize::MAX,
        });
        return Ok(ret);
    } else if let Some(rem) = xpath.strip_prefix(&[Token::Dot]) {
        *xpath = rem;
        let ret = tree.len();
        tree.push(XPathSyntaxTree::Step {
            first: is_first_step,
            axis: Axis::SelfNode,
            node_test: Arc::new(NodeTest::Node),
            predicate: usize::MAX,
        });
        return Ok(ret);
    }

    // Step

    let axis = parse_axis_specifier(xpath)?;
    let node_test = parse_node_test(xpath)?;

    let mut prev = tree.len();
    let ret = prev;
    tree.push(XPathSyntaxTree::Step {
        first: is_first_step,
        axis,
        node_test: Arc::new(node_test),
        predicate: usize::MAX,
    });

    while xpath.starts_with(&[Token::OpenBracket]) {
        let expression = parse_predicate(xpath, tree)?;
        let new = XPathSyntaxTree::Predicate {
            expression,
            next: usize::MAX,
        };
        let nt = tree.len();
        match &mut tree[prev] {
            XPathSyntaxTree::Step { predicate, .. } => *predicate = nt,
            XPathSyntaxTree::Predicate { next, .. } => *next = nt,
            _ => {}
        }
        prev = nt;
        tree.push(new);
    }
    Ok(ret)
}

/// ```text
/// [5]  AxisSpecifier            ::= AxisName '::' | AbbreviatedAxisSpecifier
/// [6]  AxisName                 ::= 'ancestor'
///                                   | 'ancestor-or-self'
///                                   | 'attribute'
///                                   | 'child'
///                                   | 'descendant'
///                                   | 'descendant-or-self'
///                                   | 'following'
///                                   | 'following-sibling'
///                                   | 'namespace'
///                                   | 'parent'
///                                   | 'preceding'
///                                   | 'preceding-sibling'
///                                   | 'self'
/// [13] AbbreviatedAxisSpecifier ::= '@'?
/// ```
fn parse_axis_specifier<'a>(xpath: &mut &[Token<'a>]) -> Result<Axis, XPathCompileError> {
    match **xpath {
        [Token::AxisName(axis), Token::DoubleColon, ..] => {
            *xpath = &xpath[2..];
            Ok(axis)
        }
        [Token::At, ..] => {
            *xpath = &xpath[1..];
            Ok(Axis::Attribute)
        }
        _ => Ok(Axis::Child),
    }
}

/// ```text
/// [7] NodeTest    ::= NameTest
///                     | NodeType '(' ')'
///                     | 'processing-instruction' '(' Literal ')'
/// [37] NameTest   ::= '*'
///                     | NCName ':' '*'
///                     | QName
/// [38] NodeType   ::= 'comment'
///                     | 'text'
///                     | 'processing-instruction'
///                     | 'node'
/// ```
pub(super) fn parse_node_test<'a>(xpath: &mut &[Token<'a>]) -> Result<NodeTest, XPathCompileError> {
    if let Some(rem) = xpath.strip_prefix(&[Token::AnyName]) {
        *xpath = rem;
        Ok(NodeTest::Any)
    } else if let [Token::AnyLocalName(ns), ..] = **xpath {
        *xpath = &xpath[1..];
        Ok(NodeTest::AnyLocalName(ns.into()))
    } else if let [Token::QName(qname), ..] = **xpath {
        *xpath = &xpath[1..];
        Ok(NodeTest::QName(qname.into()))
    } else if let [Token::NodeType(node_type), ..] = **xpath {
        *xpath = xpath[1..]
            .strip_prefix(&[Token::OpenParenthesis])
            .ok_or(XPathCompileError::InvalidNodeTest)?;
        let ret = match node_type {
            "text" => NodeTest::Text,
            "comment" => NodeTest::Comment,
            "node" => NodeTest::Node,
            "processing-instruction" => {
                if let [Token::Literal(lit), ..] = **xpath {
                    *xpath = &xpath[1..];
                    NodeTest::ProcessingInstruction(Some(lit.into()))
                } else {
                    NodeTest::ProcessingInstruction(None)
                }
            }
            _ => return Err(XPathCompileError::InvalidNodeTest),
        };
        *xpath = xpath
            .strip_prefix(&[Token::CloseParenthesis])
            .ok_or(XPathCompileError::InvalidNodeTest)?;
        Ok(ret)
    } else {
        Err(XPathCompileError::InvalidNodeTest)
    }
}

/// ```text
/// [8] Predicate       ::= '[' PredicateExpr ']'
/// [9] PredicateExpr   ::= Expr
/// ```
pub(super) fn parse_predicate<'a>(
    xpath: &mut &[Token<'a>],
    tree: &mut Vec<XPathSyntaxTree>,
) -> Result<usize, XPathCompileError> {
    *xpath = xpath
        .strip_prefix(&[Token::OpenBracket])
        .ok_or(XPathCompileError::InvalidPredicate)?;
    let ret = parse_expr(xpath, tree)?;
    *xpath = xpath
        .strip_prefix(&[Token::CloseBracket])
        .ok_or(XPathCompileError::InvalidPredicate)?;
    Ok(ret)
}

/// ```text
/// [14] Expr ::= OrExpr
/// ```
fn parse_expr<'a>(
    xpath: &mut &[Token<'a>],
    tree: &mut Vec<XPathSyntaxTree>,
) -> Result<usize, XPathCompileError> {
    parse_or_expr(xpath, tree)
}

/// ```text
/// [15] PrimaryExpr ::= VariableReference
///                      | '(' Expr ')'
///                      | Literal
///                      | Number
///                      | FunctionCall
/// ```
fn parse_primary_expr<'a>(
    xpath: &mut &[Token<'a>],
    tree: &mut Vec<XPathSyntaxTree>,
) -> Result<usize, XPathCompileError> {
    if matches!(xpath, [Token::VariableReference(_), ..]) {
        parse_variable_reference(xpath, tree)
    } else if let Some(rem) = xpath.strip_prefix(&[Token::OpenParenthesis]) {
        *xpath = rem;
        let ret = parse_expr(xpath, tree)?;
        *xpath = xpath
            .strip_prefix(&[Token::CloseParenthesis])
            .ok_or(XPathCompileError::InvalidPrimaryExpr)?;
        Ok(ret)
    } else if let [Token::Literal(lit), ..] = **xpath {
        *xpath = &xpath[1..];
        tree.push(XPathSyntaxTree::Literal(lit.into()));
        Ok(tree.len() - 1)
    } else if let [Token::Number(number), ..] = **xpath {
        *xpath = &xpath[1..];
        tree.push(XPathSyntaxTree::Number(number));
        Ok(tree.len() - 1)
    } else {
        parse_function_call(xpath, tree)
    }
}

/// ```text
/// [16] FunctionCall ::= FunctionName '(' ( Argument ( ',' Argument )* )? ')'
/// ```
fn parse_function_call<'a>(
    xpath: &mut &[Token<'a>],
    tree: &mut Vec<XPathSyntaxTree>,
) -> Result<usize, XPathCompileError> {
    let [Token::FunctionName(name), ..] = **xpath else {
        return Err(XPathCompileError::InvalidFunctionCall);
    };
    *xpath = xpath[1..]
        .strip_prefix(&[Token::OpenParenthesis])
        .ok_or(XPathCompileError::InvalidFunctionCall)?;
    if let Some(rem) = xpath.strip_prefix(&[Token::CloseParenthesis]) {
        *xpath = rem;
        let ret = tree.len();
        tree.push(XPathSyntaxTree::FunctionCall {
            name: name.into(),
            arguments: vec![],
        });
        return Ok(ret);
    }

    let mut arguments = vec![parse_argument(xpath, tree)?];
    while let Some(rem) = xpath.strip_prefix(&[Token::Comma]) {
        *xpath = rem;
        arguments.push(parse_argument(xpath, tree)?);
    }

    *xpath = xpath
        .strip_prefix(&[Token::CloseParenthesis])
        .ok_or(XPathCompileError::InvalidFunctionCall)?;

    let ret = tree.len();
    tree.push(XPathSyntaxTree::FunctionCall {
        name: name.into(),
        arguments,
    });
    Ok(ret)
}

/// ```text
/// [17] Argument ::= Expr
/// ```
fn parse_argument<'a>(
    xpath: &mut &[Token<'a>],
    tree: &mut Vec<XPathSyntaxTree>,
) -> Result<usize, XPathCompileError> {
    parse_expr(xpath, tree)
}

/// ```text
/// [18] UnionExpr ::= PathExpr | UnionExpr '|' PathExpr
/// ```
fn parse_union_expr<'a>(
    xpath: &mut &[Token<'a>],
    tree: &mut Vec<XPathSyntaxTree>,
) -> Result<usize, XPathCompileError> {
    let mut left = parse_path_expr(xpath, tree)?;
    while let Some(rem) = xpath.strip_prefix(&[Token::Union]) {
        *xpath = rem;
        let right = parse_path_expr(xpath, tree)?;
        let new = XPathSyntaxTree::Union(left, right);
        left = tree.len();
        tree.push(new);
    }
    Ok(left)
}

/// ```text
/// [19] PathExpr ::= LocationPath
///                   | FilterExpr
///                   | FilterExpr '/' RelativeLocationPath
///                   | FilterExpr '//' RelativeLocationPath
/// ```
fn parse_path_expr<'a>(
    xpath: &mut &[Token<'a>],
    tree: &mut Vec<XPathSyntaxTree>,
) -> Result<usize, XPathCompileError> {
    let location_path = !xpath.is_empty()
        && !matches!(
            xpath[0],
            Token::VariableReference(_)
                | Token::OpenParenthesis
                | Token::Literal(_)
                | Token::Number(_)
                | Token::FunctionName(_),
        );
    if location_path {
        return parse_location_path(xpath, tree);
    }

    let left = parse_filter_expr(xpath, tree)?;
    if let Some(rem) = xpath.strip_prefix(&[Token::DoubleSlash]) {
        // '//' is equal to '/descendant-or-self::node()'
        *xpath = rem;
        let right = tree.len();
        tree.push(XPathSyntaxTree::Step {
            first: false,
            axis: Axis::DescendantOrSelf,
            node_test: Arc::new(NodeTest::Node),
            predicate: usize::MAX,
        });

        let root = tree.len();
        tree.push(XPathSyntaxTree::Slash(left, right));

        let right = parse_relative_location_path(xpath, tree, false)?;
        let new = XPathSyntaxTree::Slash(root, right);
        tree.push(new);
        Ok(tree.len() - 1)
    } else if let Some(rem) = xpath.strip_prefix(&[Token::Slash]) {
        *xpath = rem;
        let right = parse_relative_location_path(xpath, tree, false)?;
        let new = XPathSyntaxTree::Slash(left, right);
        tree.push(new);
        Ok(tree.len() - 1)
    } else {
        Ok(left)
    }
}

/// ```text
/// [20] FilterExpr ::= PrimaryExpr | FilterExpr Predicate
/// ```
fn parse_filter_expr<'a>(
    xpath: &mut &[Token<'a>],
    tree: &mut Vec<XPathSyntaxTree>,
) -> Result<usize, XPathCompileError> {
    let mut expression = parse_primary_expr(xpath, tree)?;

    while xpath.starts_with(&[Token::OpenBracket]) {
        let predicate = parse_predicate(xpath, tree)?;
        let new = XPathSyntaxTree::FilterExpr {
            expression,
            predicate,
        };
        expression = tree.len();
        tree.push(new);
    }
    Ok(expression)
}

/// ```text
/// [21] OrExpr ::= AndExpr | OrExpr 'or' AndExpr
/// ```
fn parse_or_expr<'a>(
    xpath: &mut &[Token<'a>],
    tree: &mut Vec<XPathSyntaxTree>,
) -> Result<usize, XPathCompileError> {
    let mut left = parse_and_expr(xpath, tree)?;
    while let Some(rem) = xpath.strip_prefix(&[Token::Or]) {
        *xpath = rem;
        let right = parse_and_expr(xpath, tree)?;
        let new = XPathSyntaxTree::Or(left, right);
        left = tree.len();
        tree.push(new);
    }
    Ok(left)
}

/// ```text
/// [22] AndExpr ::= EqualityExpr | AndExpr 'and' EqualityExpr
/// ```
fn parse_and_expr<'a>(
    xpath: &mut &[Token<'a>],
    tree: &mut Vec<XPathSyntaxTree>,
) -> Result<usize, XPathCompileError> {
    let mut left = parse_equality_expr(xpath, tree)?;
    while let Some(rem) = xpath.strip_prefix(&[Token::And]) {
        *xpath = rem;
        let right = parse_equality_expr(xpath, tree)?;
        let new = XPathSyntaxTree::And(left, right);
        left = tree.len();
        tree.push(new);
    }
    Ok(left)
}

/// ```text
/// [23] EqualityExpr ::= RelationalExpr
///                       | EqualityExpr '=' RelationalExpr
///                       | EqualityExpr '!=' RelationalExpr
/// ```
fn parse_equality_expr<'a>(
    xpath: &mut &[Token<'a>],
    tree: &mut Vec<XPathSyntaxTree>,
) -> Result<usize, XPathCompileError> {
    let mut left = parse_relation_expr(xpath, tree)?;
    loop {
        let new = if let Some(rem) = xpath.strip_prefix(&[Token::Equal]) {
            *xpath = rem;
            let right = parse_relation_expr(xpath, tree)?;
            XPathSyntaxTree::Equal(left, right)
        } else if let Some(rem) = xpath.strip_prefix(&[Token::NotEqual]) {
            *xpath = rem;
            let right = parse_relation_expr(xpath, tree)?;
            XPathSyntaxTree::NotEqual(left, right)
        } else {
            break;
        };
        left = tree.len();
        tree.push(new);
    }
    Ok(left)
}

/// ```text
/// [24] RelationalExpr ::= AdditiveExpr
///                         | RelationalExpr '<' AdditiveExpr
///                         | RelationalExpr '>' AdditiveExpr
///                         | RelationalExpr '<=' AdditiveExpr
///                         | RelationalExpr '>=' AdditiveExpr
/// ```
fn parse_relation_expr<'a>(
    xpath: &mut &[Token<'a>],
    tree: &mut Vec<XPathSyntaxTree>,
) -> Result<usize, XPathCompileError> {
    let mut left = parse_additive_expr(xpath, tree)?;
    loop {
        let new = if let Some(rem) = xpath.strip_prefix(&[Token::Less]) {
            *xpath = rem;
            let right = parse_additive_expr(xpath, tree)?;
            XPathSyntaxTree::Less(left, right)
        } else if let Some(rem) = xpath.strip_prefix(&[Token::LessOrEqual]) {
            *xpath = rem;
            let right = parse_additive_expr(xpath, tree)?;
            XPathSyntaxTree::LessOrEqual(left, right)
        } else if let Some(rem) = xpath.strip_prefix(&[Token::Greater]) {
            *xpath = rem;
            let right = parse_additive_expr(xpath, tree)?;
            XPathSyntaxTree::Greater(left, right)
        } else if let Some(rem) = xpath.strip_prefix(&[Token::GreaterOrEqual]) {
            *xpath = rem;
            let right = parse_additive_expr(xpath, tree)?;
            XPathSyntaxTree::GreaterOrEqual(left, right)
        } else {
            break;
        };
        left = tree.len();
        tree.push(new);
    }
    Ok(left)
}

/// ```text
/// [25] AdditiveExpr ::= MultiplicativeExpr
///                       | AdditiveExpr '+' MultiplicativeExpr
///                       | AdditiveExpr '-' MultiplicativeExpr
/// ```
fn parse_additive_expr<'a>(
    xpath: &mut &[Token<'a>],
    tree: &mut Vec<XPathSyntaxTree>,
) -> Result<usize, XPathCompileError> {
    let mut left = parse_multiplicative_expr(xpath, tree)?;
    loop {
        let new = if let Some(rem) = xpath.strip_prefix(&[Token::Plus]) {
            *xpath = rem;
            let rigth = parse_multiplicative_expr(xpath, tree)?;
            XPathSyntaxTree::Addition(left, rigth)
        } else if let Some(rem) = xpath.strip_prefix(&[Token::Minus]) {
            *xpath = rem;
            let right = parse_multiplicative_expr(xpath, tree)?;
            XPathSyntaxTree::Subtraction(left, right)
        } else {
            break;
        };
        left = tree.len();
        tree.push(new);
    }
    Ok(left)
}

/// ```text
/// [26] MultiplicativeExpr ::= UnaryExpr
///                             | MultiplicativeExpr MultiplyOperator UnaryExpr
///                             | MultiplicativeExpr 'div' UnaryExpr
///                             | MultiplicativeExpr 'mod' UnaryExpr
/// ```
fn parse_multiplicative_expr<'a>(
    xpath: &mut &[Token<'a>],
    tree: &mut Vec<XPathSyntaxTree>,
) -> Result<usize, XPathCompileError> {
    let mut left = parse_unary_expr(xpath, tree)?;
    loop {
        let new = if let Some(rem) = xpath.strip_prefix(&[Token::Mul]) {
            *xpath = rem;
            let rigth = parse_unary_expr(xpath, tree)?;
            XPathSyntaxTree::Multiplication(left, rigth)
        } else if let Some(rem) = xpath.strip_prefix(&[Token::Div]) {
            *xpath = rem;
            let right = parse_unary_expr(xpath, tree)?;
            XPathSyntaxTree::Division(left, right)
        } else if let Some(rem) = xpath.strip_prefix(&[Token::Mod]) {
            *xpath = rem;
            let right = parse_unary_expr(xpath, tree)?;
            XPathSyntaxTree::Remainder(left, right)
        } else {
            break;
        };
        left = tree.len();
        tree.push(new);
    }
    Ok(left)
}

/// ```text
/// [27] UnaryExpr ::= UnionExpr | '-' UnaryExpr
/// ```
fn parse_unary_expr<'a>(
    xpath: &mut &[Token<'a>],
    tree: &mut Vec<XPathSyntaxTree>,
) -> Result<usize, XPathCompileError> {
    if let Some(rem) = xpath.strip_prefix(&[Token::Minus]) {
        *xpath = rem;
        let child = parse_unary_expr(xpath, tree)?;
        let new = XPathSyntaxTree::Negation(child);
        let ret = tree.len();
        tree.push(new);
        Ok(ret)
    } else {
        parse_union_expr(xpath, tree)
    }
}

/// ```text
/// [36] VariableReference ::= '$' QName
/// ```
fn parse_variable_reference<'a>(
    xpath: &mut &[Token<'a>],
    tree: &mut Vec<XPathSyntaxTree>,
) -> Result<usize, XPathCompileError> {
    match **xpath {
        [Token::VariableReference(var), ..] => {
            *xpath = &xpath[1..];
            tree.push(XPathSyntaxTree::VariableReference(var.into()));
            Ok(tree.len() - 1)
        }
        _ => Err(XPathCompileError::InvalidVariableReference),
    }
}
