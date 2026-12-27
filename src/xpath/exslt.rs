//! Implementation of the [EXSLT](https://exslt.github.io/) additional library.
//!
//! TODO:
//! - strings module: str:encode-uri, str:decode-uri
//! - other modules: all functions

use std::{cmp::Reverse, collections::HashSet};

use crate::{
    tree::{Node, NodeType, node::NodeSpec},
    xpath::{FunctionLibrary, XPathContext, XPathError, XPathNodeSet, XPathObject},
};

pub const XML_EXSLT_COMMON_NAMESPACE: &str = "http://exslt.org/common";
pub const XML_EXSLT_DATETIME_NAMESPACE: &str = "http://exslt.org/dates-and-times";
pub const XML_EXSLT_DYNAMIC_NAMESPACE: &str = "http://exslt.org/dynamic";
pub const XML_EXSLT_FUNCTIONS_NAMESPACE: &str = "http://exslt.org/functions";
pub const XML_EXSLT_MATH_NAMESPACE: &str = "http://exslt.org/math";
pub const XML_EXSLT_RANDOM_NAMESPACE: &str = "http://exslt.org/random";
pub const XML_EXSLT_REGEX_NAMESPACE: &str = "http://exslt.org/regular-expressions";
pub const XML_EXSLT_SETS_NAMESPACE: &str = "http://exslt.org/sets";
pub const XML_EXSLT_STRINGS_NAMESPACE: &str = "http://exslt.org/strings";

pub(super) fn register_exslt_functions(library: &mut FunctionLibrary) {
    // "math" functions
    library.register_function(Some(XML_EXSLT_MATH_NAMESPACE), "min", math_min);
    library.register_function(Some(XML_EXSLT_MATH_NAMESPACE), "max", math_max);
    library.register_function(Some(XML_EXSLT_MATH_NAMESPACE), "lowest", math_lowest);
    library.register_function(Some(XML_EXSLT_MATH_NAMESPACE), "highest", math_highest);
    library.register_function(Some(XML_EXSLT_MATH_NAMESPACE), "abs", math_abs);
    library.register_function(Some(XML_EXSLT_MATH_NAMESPACE), "sqrt", math_sqrt);
    library.register_function(Some(XML_EXSLT_MATH_NAMESPACE), "power", math_power);
    library.register_function(Some(XML_EXSLT_MATH_NAMESPACE), "log", math_log);
    library.register_function(Some(XML_EXSLT_MATH_NAMESPACE), "sin", math_sin);
    library.register_function(Some(XML_EXSLT_MATH_NAMESPACE), "cos", math_cos);
    library.register_function(Some(XML_EXSLT_MATH_NAMESPACE), "tan", math_tan);
    library.register_function(Some(XML_EXSLT_MATH_NAMESPACE), "asin", math_asin);
    library.register_function(Some(XML_EXSLT_MATH_NAMESPACE), "acos", math_acos);
    library.register_function(Some(XML_EXSLT_MATH_NAMESPACE), "atan", math_atan);
    library.register_function(Some(XML_EXSLT_MATH_NAMESPACE), "atan2", math_atan2);
    library.register_function(Some(XML_EXSLT_MATH_NAMESPACE), "exp", math_exp);
    // "sets" functions
    library.register_function(Some(XML_EXSLT_SETS_NAMESPACE), "difference", set_difference);
    library.register_function(
        Some(XML_EXSLT_SETS_NAMESPACE),
        "intersection",
        set_intersection,
    );
    library.register_function(Some(XML_EXSLT_SETS_NAMESPACE), "distinct", set_distinct);
    library.register_function(
        Some(XML_EXSLT_SETS_NAMESPACE),
        "has-same-node",
        set_has_same_node,
    );
    library.register_function(Some(XML_EXSLT_SETS_NAMESPACE), "leading", set_leading);
    library.register_function(Some(XML_EXSLT_SETS_NAMESPACE), "trailing", set_trailing);
    // "strings" functions
    library.register_function(Some(XML_EXSLT_STRINGS_NAMESPACE), "tokenize", str_tokenize);
    library.register_function(Some(XML_EXSLT_STRINGS_NAMESPACE), "split", str_split);
    library.register_function(Some(XML_EXSLT_STRINGS_NAMESPACE), "replace", str_replace);
    library.register_function(Some(XML_EXSLT_STRINGS_NAMESPACE), "padding", str_padding);
    library.register_function(Some(XML_EXSLT_STRINGS_NAMESPACE), "align", str_align);
    library.register_function(Some(XML_EXSLT_STRINGS_NAMESPACE), "concat", str_concat);
}

fn split_tokenize_common(
    context: &mut XPathContext,
    num_args: usize,
    default_delimitor: &[char],
) -> Result<XPathObject, XPathError> {
    if num_args == 0 || num_args > 2 {
        return Err(XPathError::IncorrectNumberOfArgument);
    }

    let s = context
        .pop_object()
        .ok_or(XPathError::IncorrectNumberOfArgument)?
        .as_string()?;

    fn wrap_token(context: &XPathContext, token: &str) -> Result<Node<dyn NodeSpec>, XPathError> {
        let doc = context
            .node
            .as_ref()
            .ok_or(XPathError::InternalError)?
            .owner_document();
        let mut e = doc.create_element("token", None)?;
        let text = doc.create_text(token)?;
        e.append_child(text)?;
        Ok(e.into())
    }

    let ret = if num_args == 2 {
        let f = context
            .pop_object()
            .ok_or(XPathError::IncorrectNumberOfArgument)?
            .as_string()?;
        if s.is_empty() {
            let mut buf = [0u8; 6];
            f.chars()
                .map(|c| {
                    let tok = c.encode_utf8(&mut buf);
                    wrap_token(context, tok)
                })
                .collect::<Result<Vec<_>, XPathError>>()?
        } else {
            f.split(|c| s.contains(c))
                .map(|tok| wrap_token(context, tok))
                .collect::<Result<Vec<_>, XPathError>>()?
        }
    } else {
        s.split(default_delimitor)
            .map(|tok| wrap_token(context, tok))
            .collect::<Result<Vec<_>, XPathError>>()?
    };

    // In the current implementation, `FromIterator` automatically
    // sorts the data, so I'm building the node set using `push`.
    // I think the implementation of `FromIterator` isn't very good,
    // so I'll improve it eventually.
    let mut set = XPathNodeSet::default();
    for e in ret {
        set.push(e);
    }
    Ok(set.into())
}

/// "str:tokenize" function.
///
/// # Reference
/// - [EXSLT - str:tokenize - Implementer Page](https://exslt.github.io/str/functions/tokenize/str.tokenize.html)
fn str_tokenize(context: &mut XPathContext, num_args: usize) -> Result<XPathObject, XPathError> {
    split_tokenize_common(context, num_args, &['\x09', '\x0A', '\x0D', '\x20'])
}

/// "str:split" function.
///
/// # Reference
/// - [EXSLT - str:split - Implementer Page](https://exslt.github.io/str/functions/split/str.split.html)
fn str_split(context: &mut XPathContext, num_args: usize) -> Result<XPathObject, XPathError> {
    split_tokenize_common(context, num_args, &['\x20'])
}

/// "str:replace" function.
///
/// # Reference
/// - [EXSLT - str:replace - Implementer Page](https://exslt.github.io/str/functions/replace/str.replace.html)
fn str_replace(context: &mut XPathContext, num_args: usize) -> Result<XPathObject, XPathError> {
    if num_args != 3 {
        return Err(XPathError::IncorrectNumberOfArgument);
    }

    let th = context
        .pop_object()
        .ok_or(XPathError::IncorrectNumberOfArgument)?;
    let se = context
        .pop_object()
        .ok_or(XPathError::IncorrectNumberOfArgument)?;
    let fi = context
        .pop_object()
        .ok_or(XPathError::IncorrectNumberOfArgument)?
        .as_string()?;

    let doc = context
        .node
        .as_ref()
        .ok_or(XPathError::InternalError)?
        .owner_document();
    let to = if matches!(th, XPathObject::NodeSet(_)) {
        let mut nodeset = th.as_nodeset()?;
        nodeset.sort();
        nodeset.into_iter().collect::<Vec<_>>()
    } else {
        let s = th.as_string()?;
        vec![doc.create_text(s)?.into()]
    };

    if to
        .iter()
        .any(|to| matches!(to.node_type(), NodeType::Attribute | NodeType::Namespace))
    {
        return Err(XPathError::IncorrectArgumentType);
    }

    let from = if matches!(se, XPathObject::NodeSet(_)) {
        let mut nodeset = se.as_nodeset()?;
        nodeset.sort();
        nodeset
            .into_iter()
            .map(|n| n.xpath_string_value())
            .collect::<Vec<_>>()
    } else {
        vec![se.as_string()?.into()]
    };

    let mut mapping = from
        .into_iter()
        .zip(to.into_iter().map(Some).chain(std::iter::repeat(None)))
        .collect::<Vec<_>>();
    mapping.sort_unstable_by_key(|t| Reverse(t.0.len()));

    enum Object {
        String(String),
        Node(Node<dyn NodeSpec>),
    }

    let mut ret = vec![Object::String(fi.into())];
    for (from, to) in mapping {
        let mut new = vec![];
        for obj in ret {
            match obj {
                Object::Node(node) => new.push(Object::Node(node)),
                Object::String(s) => {
                    if let Some(node) = to.as_ref() {
                        let mut split = s.split(from.as_str());
                        if let Some(s) = split.next() {
                            new.push(Object::String(s.into()));
                        }
                        for s in split {
                            new.push(Object::Node(node.clone()));
                            new.push(Object::String(s.into()));
                        }
                    } else {
                        new.push(Object::String(s.replace(&from, "")));
                    }
                }
            }
        }
        ret = new;
    }

    let mut nodeset = XPathNodeSet::default();
    for obj in ret {
        match obj {
            Object::Node(node) => nodeset.push(node),
            Object::String(s) => {
                let text = doc.create_text(s)?;
                nodeset.push(text);
            }
        }
    }
    Ok(nodeset.into())
}

/// "str:padding" function.
///
/// # Reference
/// - [EXSLT - str:padding - Implementer Page](https://exslt.github.io/str/functions/padding/str.padding.html)
fn str_padding(context: &mut XPathContext, num_args: usize) -> Result<XPathObject, XPathError> {
    if num_args == 0 || num_args > 2 {
        return Err(XPathError::IncorrectNumberOfArgument);
    }

    let s = context
        .pop_object()
        .ok_or(XPathError::IncorrectNumberOfArgument)?;
    let ret = if num_args == 2 {
        let num = context
            .pop_object()
            .ok_or(XPathError::IncorrectNumberOfArgument)?
            .as_number()?
            .max(0.0) as usize;
        let pad = s.as_string()?;
        pad.chars().cycle().take(num).collect::<Box<str>>()
    } else {
        let num = s.as_number()?.max(0.0) as usize;
        " ".repeat(num).into()
    };

    Ok(ret.into())
}

/// "str:align" function.
///
/// # Reference
/// - [EXSLT - str:align - Implementer Page](https://exslt.github.io/str/functions/align/str.align.html)
fn str_align(context: &mut XPathContext, num_args: usize) -> Result<XPathObject, XPathError> {
    if !(2..=3).contains(&num_args) {
        return Err(XPathError::IncorrectNumberOfArgument);
    }

    let mut s1 = context
        .pop_object()
        .ok_or(XPathError::IncorrectNumberOfArgument)?;
    let mut s0 = context
        .pop_object()
        .ok_or(XPathError::IncorrectNumberOfArgument)?;
    // 0: left, 1: center, 2: right
    let th = if num_args == 3 {
        let th;
        (s0, s1, th) = (
            context
                .pop_object()
                .ok_or(XPathError::IncorrectNumberOfArgument)?,
            s0,
            s1.as_string()?,
        );
        match th.as_ref() {
            "center" => 1,
            "right" => 2,
            _ => 0,
        }
    } else {
        0
    };

    let fi = s0.as_string()?;
    let se = s1.as_string()?;

    let flen = fi.chars().count();
    let slen = se.chars().count();
    if flen >= slen {
        return Ok(fi.chars().take(slen).collect::<Box<str>>().into());
    }

    let ret = match th {
        0 => {
            // 'left'
            fi.chars()
                .chain(se.chars().skip(flen))
                .collect::<Box<str>>()
        }
        1 => {
            // 'center'
            let diff = slen - flen;
            let left = diff / 2;
            se.chars()
                .take(left)
                .chain(fi.chars())
                .chain(se.chars().skip(flen + left))
                .collect::<Box<str>>()
        }
        2 => {
            // 'right'
            se.chars()
                .take(slen - flen)
                .chain(fi.chars())
                .collect::<Box<str>>()
        }
        _ => unreachable!(),
    };
    Ok(ret.into())
}

/// "str:concat" function.
///
/// # Reference
/// - [EXSLT - str:concat - Implementer Page](https://exslt.github.io/str/functions/concat/str.concat.html)
fn str_concat(context: &mut XPathContext, num_args: usize) -> Result<XPathObject, XPathError> {
    if num_args != 1 {
        return Err(XPathError::IncorrectNumberOfArgument);
    }

    let nodeset = context
        .pop_object()
        .ok_or(XPathError::IncorrectNumberOfArgument)?
        .as_nodeset()?;
    let mut buf = String::new();
    for node in nodeset {
        buf.push_str(&node.xpath_string_value());
    }
    Ok(buf.into())
}

/// "set:difference" function.
///
/// # Reference
/// - [EXSLT - set:difference - Implementer Page](https://exslt.github.io/set/functions/difference/set.difference.html)
fn set_difference(context: &mut XPathContext, num_args: usize) -> Result<XPathObject, XPathError> {
    if num_args != 2 {
        return Err(XPathError::IncorrectNumberOfArgument);
    }

    let se = context
        .pop_object()
        .ok_or(XPathError::IncorrectNumberOfArgument)?
        .as_nodeset()?;
    let fi = context
        .pop_object()
        .ok_or(XPathError::IncorrectNumberOfArgument)?
        .as_nodeset()?;
    Ok(fi.difference(&se).into())
}

/// "set:intersection" function.
///
/// # Reference
/// - [EXSLT - set:intersection - Implementer Page](https://exslt.github.io/set/functions/intersection/set.intersection.html)
fn set_intersection(
    context: &mut XPathContext,
    num_args: usize,
) -> Result<XPathObject, XPathError> {
    if num_args != 2 {
        return Err(XPathError::IncorrectNumberOfArgument);
    }

    let se = context
        .pop_object()
        .ok_or(XPathError::IncorrectNumberOfArgument)?
        .as_nodeset()?;
    let fi = context
        .pop_object()
        .ok_or(XPathError::IncorrectNumberOfArgument)?
        .as_nodeset()?;
    Ok(fi.intersection(&se).into())
}

/// "set:distinct" function.
///
/// # Reference
/// - [EXSLT - set:distinct - Implementer Page](https://exslt.github.io/set/functions/distinct/set.distinct.html)
fn set_distinct(context: &mut XPathContext, num_args: usize) -> Result<XPathObject, XPathError> {
    if num_args != 1 {
        return Err(XPathError::IncorrectNumberOfArgument);
    }

    let nodeset = context
        .pop_object()
        .ok_or(XPathError::IncorrectNumberOfArgument)?
        .as_nodeset()?;
    let mut set = HashSet::new();
    let mut ret = XPathNodeSet::default();
    for node in nodeset {
        let s = node.xpath_string_value();
        if set.insert(s) {
            ret.push(node);
        }
    }
    Ok(ret.into())
}

/// "set:has-same-node" function.
///
/// # Reference
/// - [EXSLT - set:has-same-node - Implementer Page](https://exslt.github.io/set/functions/has-same-node/set.has-same-node.html)
fn set_has_same_node(
    context: &mut XPathContext,
    num_args: usize,
) -> Result<XPathObject, XPathError> {
    if num_args != 2 {
        return Err(XPathError::IncorrectNumberOfArgument);
    }

    let se = context
        .pop_object()
        .ok_or(XPathError::IncorrectNumberOfArgument)?
        .as_nodeset()?;
    let fi = context
        .pop_object()
        .ok_or(XPathError::IncorrectNumberOfArgument)?
        .as_nodeset()?;
    Ok(fi.into_iter().any(|n| se.contains(n)).into())
}

/// "set:leading" function.
///
/// # Reference
/// - [EXSLT - set:leading - Implementer Page](https://exslt.github.io/set/functions/leading/set.leading.html)
fn set_leading(context: &mut XPathContext, num_args: usize) -> Result<XPathObject, XPathError> {
    if num_args != 2 {
        return Err(XPathError::IncorrectNumberOfArgument);
    }

    let se = context
        .pop_object()
        .ok_or(XPathError::IncorrectNumberOfArgument)?
        .as_nodeset()?;
    let fi = context
        .pop_object()
        .ok_or(XPathError::IncorrectNumberOfArgument)?
        .as_nodeset()?;
    if se.is_empty() {
        return Ok(fi.into());
    }
    if !fi.contains(&se[0]) {
        return Ok(XPathNodeSet::default().into());
    }
    Ok(fi
        .into_iter()
        .take_while(|n| n.compare_document_order(se[0].clone()).is_lt())
        .collect::<XPathNodeSet>()
        .into())
}

/// "set:trailing" function.
///
/// # Reference
/// - [EXSLT - set:trailing - Implementer Page](https://exslt.github.io/set/functions/trailing/set.trailing.html)
fn set_trailing(context: &mut XPathContext, num_args: usize) -> Result<XPathObject, XPathError> {
    if num_args != 2 {
        return Err(XPathError::IncorrectNumberOfArgument);
    }

    let se = context
        .pop_object()
        .ok_or(XPathError::IncorrectNumberOfArgument)?
        .as_nodeset()?;
    let fi = context
        .pop_object()
        .ok_or(XPathError::IncorrectNumberOfArgument)?
        .as_nodeset()?;
    if se.is_empty() {
        return Ok(fi.into());
    }
    if !fi.contains(&se[0]) {
        return Ok(XPathNodeSet::default().into());
    }
    Ok(fi
        .into_iter()
        .skip_while(|n| n.compare_document_order(se[0].clone()).is_le())
        .collect::<XPathNodeSet>()
        .into())
}

/// "math:min" function.
///
/// # Reference
/// - [EXSLT - math:min - Implementer Page](https://exslt.github.io/math/functions/min/math.min.html)
fn math_min(context: &mut XPathContext, num_args: usize) -> Result<XPathObject, XPathError> {
    if num_args != 1 {
        return Err(XPathError::IncorrectNumberOfArgument);
    }

    let nodeset = context
        .pop_object()
        .ok_or(XPathError::IncorrectNumberOfArgument)?
        .as_nodeset()?;
    if nodeset.is_empty() {
        return Ok(f64::NAN.into());
    }

    let mut ret = f64::MAX;
    for node in nodeset {
        let n = node.xpath_string_value().parse::<f64>().unwrap_or(f64::NAN);
        if n.is_nan() {
            return Ok(f64::NAN.into());
        }
        ret = ret.min(n);
    }
    Ok(ret.into())
}

/// "math:max" function.
///
/// # Reference
/// - [EXSLT - math:max - Implementer Page](https://exslt.github.io/math/functions/max/math.max.html)
fn math_max(context: &mut XPathContext, num_args: usize) -> Result<XPathObject, XPathError> {
    if num_args != 1 {
        return Err(XPathError::IncorrectNumberOfArgument);
    }

    let nodeset = context
        .pop_object()
        .ok_or(XPathError::IncorrectNumberOfArgument)?
        .as_nodeset()?;
    if nodeset.is_empty() {
        return Ok(f64::NAN.into());
    }

    let mut ret = f64::MIN;
    for node in nodeset {
        let n = node.xpath_string_value().parse::<f64>().unwrap_or(f64::NAN);
        if n.is_nan() {
            return Ok(f64::NAN.into());
        }
        ret = ret.max(n);
    }
    Ok(ret.into())
}

/// "math:lowest" function.
///
/// # Reference
/// - [EXSLT - math:lowest - Implementer Page](https://exslt.github.io/math/functions/lowest/math.lowest.html)
fn math_lowest(context: &mut XPathContext, num_args: usize) -> Result<XPathObject, XPathError> {
    if num_args != 1 {
        return Err(XPathError::IncorrectNumberOfArgument);
    }

    let nodeset = context
        .pop_object()
        .ok_or(XPathError::IncorrectNumberOfArgument)?
        .as_nodeset()?;
    if nodeset.is_empty() {
        return Ok(XPathNodeSet::default().into());
    }

    let mut min = f64::MAX;
    let mut ret = XPathNodeSet::default();
    for node in nodeset {
        let n = node.xpath_string_value().parse::<f64>().unwrap_or(f64::NAN);
        if n.is_nan() {
            return Ok(XPathNodeSet::default().into());
        }
        if n < min {
            ret.clear();
            ret.push(node);
            min = n;
        } else if min == n {
            ret.push(node);
        }
    }
    Ok(ret.into())
}

/// "math:highest" function.
///
/// # Reference
/// - [EXSLT - math:highest - Implementer Page](https://exslt.github.io/math/functions/highest/math.highest.html)
fn math_highest(context: &mut XPathContext, num_args: usize) -> Result<XPathObject, XPathError> {
    if num_args != 1 {
        return Err(XPathError::IncorrectNumberOfArgument);
    }

    let nodeset = context
        .pop_object()
        .ok_or(XPathError::IncorrectNumberOfArgument)?
        .as_nodeset()?;
    if nodeset.is_empty() {
        return Ok(XPathNodeSet::default().into());
    }

    let mut max = f64::MIN;
    let mut ret = XPathNodeSet::default();
    for node in nodeset {
        let n = node.xpath_string_value().parse::<f64>().unwrap_or(f64::NAN);
        if n.is_nan() {
            return Ok(XPathNodeSet::default().into());
        }
        if max < n {
            ret.clear();
            ret.push(node);
            max = n;
        } else if max == n {
            ret.push(node);
        }
    }
    Ok(ret.into())
}

/// "math:abs" function.
///
/// # Reference
/// - [EXSLT - math:abs - Implementer Page](https://exslt.github.io/math/functions/abs/math.abs.html)
fn math_abs(context: &mut XPathContext, num_args: usize) -> Result<XPathObject, XPathError> {
    if num_args != 1 {
        return Err(XPathError::IncorrectNumberOfArgument);
    }

    let number = context
        .pop_object()
        .ok_or(XPathError::IncorrectNumberOfArgument)?
        .as_number()?;
    Ok(number.abs().into())
}

/// "math:sqrt" function.
///
/// # Reference
/// - [EXSLT - math:sqrt - Implementer Page](https://exslt.github.io/math/functions/sqrt/math.sqrt.html)
fn math_sqrt(context: &mut XPathContext, num_args: usize) -> Result<XPathObject, XPathError> {
    if num_args != 1 {
        return Err(XPathError::IncorrectNumberOfArgument);
    }

    let number = context
        .pop_object()
        .ok_or(XPathError::IncorrectNumberOfArgument)?
        .as_number()?;
    Ok(number.max(0.0).sqrt().into())
}

/// "math:power" function.
///
/// # Reference
/// - [EXSLT - math:power - Implementer Page](https://exslt.github.io/math/functions/power/math.power.html)
fn math_power(context: &mut XPathContext, num_args: usize) -> Result<XPathObject, XPathError> {
    if num_args != 2 {
        return Err(XPathError::IncorrectNumberOfArgument);
    }

    let se = context
        .pop_object()
        .ok_or(XPathError::IncorrectNumberOfArgument)?
        .as_number()?;
    let fi = context
        .pop_object()
        .ok_or(XPathError::IncorrectNumberOfArgument)?
        .as_number()?;
    Ok(fi.powf(se).into())
}

/// "math:log" function.
///
/// # Reference
/// - [EXSLT - math:log - Implementer Page](https://exslt.github.io/math/functions/log/math.log.html)
fn math_log(context: &mut XPathContext, num_args: usize) -> Result<XPathObject, XPathError> {
    if num_args != 1 {
        return Err(XPathError::IncorrectNumberOfArgument);
    }

    let number = context
        .pop_object()
        .ok_or(XPathError::IncorrectNumberOfArgument)?
        .as_number()?;
    Ok(number.ln().into())
}

/// "math:sin" function.
///
/// # Reference
/// - [EXSLT - math:sin - Implementer Page](https://exslt.github.io/math/functions/sin/math.sin.html)
fn math_sin(context: &mut XPathContext, num_args: usize) -> Result<XPathObject, XPathError> {
    if num_args != 1 {
        return Err(XPathError::IncorrectNumberOfArgument);
    }

    let number = context
        .pop_object()
        .ok_or(XPathError::IncorrectNumberOfArgument)?
        .as_number()?;
    Ok(number.sin().into())
}

/// "math:cos" function.
///
/// # Reference
/// - [EXSLT - math:cos - Implementer Page](https://exslt.github.io/math/functions/cos/math.cos.html)
fn math_cos(context: &mut XPathContext, num_args: usize) -> Result<XPathObject, XPathError> {
    if num_args != 1 {
        return Err(XPathError::IncorrectNumberOfArgument);
    }

    let number = context
        .pop_object()
        .ok_or(XPathError::IncorrectNumberOfArgument)?
        .as_number()?;
    Ok(number.cos().into())
}

/// "math:tan" function.
///
/// # Reference
/// - [EXSLT - math:tan - Implementer Page](https://exslt.github.io/math/functions/tan/math.tan.html)
fn math_tan(context: &mut XPathContext, num_args: usize) -> Result<XPathObject, XPathError> {
    if num_args != 1 {
        return Err(XPathError::IncorrectNumberOfArgument);
    }

    let number = context
        .pop_object()
        .ok_or(XPathError::IncorrectNumberOfArgument)?
        .as_number()?;
    Ok(number.tan().into())
}

/// "math:asin" function.
///
/// # Reference
/// - [EXSLT - math:asin - Implementer Page](https://exslt.github.io/math/functions/asin/math.asin.html)
fn math_asin(context: &mut XPathContext, num_args: usize) -> Result<XPathObject, XPathError> {
    if num_args != 1 {
        return Err(XPathError::IncorrectNumberOfArgument);
    }

    let number = context
        .pop_object()
        .ok_or(XPathError::IncorrectNumberOfArgument)?
        .as_number()?;
    Ok(number.asin().into())
}

/// "math:acos" function.
///
/// # Reference
/// - [EXSLT - math:acos - Implementer Page](https://exslt.github.io/math/functions/acos/math.acos.html)
fn math_acos(context: &mut XPathContext, num_args: usize) -> Result<XPathObject, XPathError> {
    if num_args != 1 {
        return Err(XPathError::IncorrectNumberOfArgument);
    }

    let number = context
        .pop_object()
        .ok_or(XPathError::IncorrectNumberOfArgument)?
        .as_number()?;
    Ok(number.acos().into())
}

/// "math:atan" function.
///
/// # Reference
/// - [EXSLT - math:atan - Implementer Page](https://exslt.github.io/math/functions/atan/math.atan.html)
fn math_atan(context: &mut XPathContext, num_args: usize) -> Result<XPathObject, XPathError> {
    if num_args != 1 {
        return Err(XPathError::IncorrectNumberOfArgument);
    }

    let number = context
        .pop_object()
        .ok_or(XPathError::IncorrectNumberOfArgument)?
        .as_number()?;
    Ok(number.atan().into())
}

/// "math:atan2" function.
///
/// # Reference
/// - [EXSLT - math:atan2 - Implementer Page](https://exslt.github.io/math/functions/atan2/math.atan2.html)
fn math_atan2(context: &mut XPathContext, num_args: usize) -> Result<XPathObject, XPathError> {
    if num_args != 2 {
        return Err(XPathError::IncorrectNumberOfArgument);
    }

    let x = context
        .pop_object()
        .ok_or(XPathError::IncorrectNumberOfArgument)?
        .as_number()?;
    let y = context
        .pop_object()
        .ok_or(XPathError::IncorrectNumberOfArgument)?
        .as_number()?;
    Ok(y.atan2(x).into())
}

/// "math:exp" function.
///
/// # Reference
/// - [EXSLT - math:exp - Implementer Page](https://exslt.github.io/math/functions/exp/math.exp.html)
fn math_exp(context: &mut XPathContext, num_args: usize) -> Result<XPathObject, XPathError> {
    if num_args != 1 {
        return Err(XPathError::IncorrectNumberOfArgument);
    }

    let number = context
        .pop_object()
        .ok_or(XPathError::IncorrectNumberOfArgument)?
        .as_number()?;
    Ok(number.exp().into())
}
