//! Implementation of the core function library added in
//! [Chapter 12 of XSLT 1.0](https://www.w3.org/TR/xslt-10/#add-func)
//! and [Chapter 15 of XSLT 1.0](https://www.w3.org/TR/xslt-10/#fallback).

use std::{borrow::Cow, collections::HashMap};

use crate::{
    XMLVersion,
    error::XMLError,
    sax::{ParserConfig, XMLReader},
    tree::{Document, Node, NodeType, TreeBuildHandler, node::NodeSpec},
    uri::URIString,
    xpath::{
        Axis, FunctionLibrary, NodeTest, XPathCompileError, XPathContext, XPathError,
        XPathExpression, XPathNodeSet, XPathObject, compile, parse_expr, parse_node_test,
        register_exslt_functions,
        tokenize::{Token, tokenize},
    },
};

/// XSLT namespace.
pub const XML_XSLT_NAMESPACE: &str = "http://www.w3.org/1999/XSL/Transform";

/// The context required to execute an XSLT extension function.
#[derive(Clone)]
pub struct XSLTContext {
    /// [current node](https://www.w3.org/TR/xslt-10/#dt-current-node).  \
    /// It is usually equal to the context node at the start of the expression evaluation.
    ///
    /// # Reference
    /// - [4 Expressions](https://www.w3.org/TR/xslt-10/#section-Expressions)
    pub(super) current_node: Option<Node<dyn NodeSpec>>,
    /// Cache of generated document nodes.  \
    /// This is necessary to prevent a document node (and its descendant nodes) from
    /// being generated more than once from a given URI.
    pub doc_cache: HashMap<URIString, Document>,
    /// The base URI of the style sheet.  \
    /// If the second argument of the `document` function is omitted, it may
    /// be used to resolve the relative reference that is the first argument.
    pub stylesheet_base_uri: URIString,
    /// A set of defined `xsl:key` elements.  \
    /// Each key consists of a pair of namespace name and local name—the result of
    /// expanding the `name` attribute—and its value is a pair of `match` and `use`.
    pub keys: HashMap<(Option<Cow<'static, str>>, Cow<'static, str>), KeyDef>,
    /// A cache of the evaluation results of the `key` function.  \
    /// The result is cached each time the `key` function is executed. Users can reuse
    /// this cache only if the key definitions with the same name are equivalent and no
    /// changes have been made to the evaluation document.
    pub key_cache: KeyCache,
    /// A set of defined `xsl:decimal-format` elements.  \
    /// Each key consists of a pair of namespace name and local name—the result of
    /// expanding the `name` attribute.  \
    /// Default decimal-format must be registered with the name (None, ""). Note that
    /// any default formats are not inserted by this crate automatically.
    pub fmts: HashMap<(Option<Cow<'static, str>>, Cow<'static, str>), DecimalFormat>,
    /// Parser config used for parsing external documents by `document()` function.
    pub parser_config: ParserConfig,
}

impl Default for XSLTContext {
    fn default() -> Self {
        let stylesheet_base_uri = std::env::current_dir()
            .map_err(XMLError::from)
            .and_then(|p| URIString::parse_file_path(p).map_err(XMLError::from))
            .unwrap_or_else(|_| URIString::parse("file:///").unwrap())
            .resolve(&URIString::parse("document.xml").unwrap());
        Self {
            current_node: None,
            doc_cache: HashMap::new(),
            stylesheet_base_uri,
            keys: HashMap::new(),
            key_cache: KeyCache::default(),
            fmts: HashMap::new(),
            parser_config: ParserConfig::default(),
        }
    }
}

/// XSLT key definition.
///
/// An instance of this type corresponds to an `<xsl:key>`.
#[derive(Clone, Default)]
pub struct KeyDef {
    /// "match" attribute.
    pub r#match: Box<str>,
    /// "use" attribute.
    pub r#use: Box<str>,
}

#[derive(Clone, Default)]
pub struct KeyCache {
    // key:   (namespace_name, local_name, document_id)
    // value: key map (key=key_value, value=node)
    cache: HashMap<
        (Option<Cow<'static, str>>, Cow<'static, str>, usize),
        HashMap<String, Vec<Node<dyn NodeSpec>>>,
    >,
}

pub(super) fn register_xslt_functions(library: &mut FunctionLibrary) {
    // 12.1 Multiple Source Documents
    library.register_function(None, "document", document);
    // 12.2 Keys
    library.register_function(None, "key", key);
    // 12.3 Number Formatting
    library.register_function(None, "format-number", format_number);
    // 12.4 Miscellaneous Additional Functions
    library.register_function(None, "current", current);
    library.register_function(None, "unparsed-entity-uri", unparsed_entity_uri);
    library.register_function(None, "generate-id", generate_id);
    library.register_function(None, "system-property", system_property);
    // 15 Fallback
    library.register_function(None, "element-available", element_available);
    library.register_function(None, "function-available", function_available);
}

/// "document" function.
///
/// # Reference
/// - [Function: node-set document(object, node-set?)](https://www.w3.org/TR/xslt-10/#function-document)
fn document(context: &mut XPathContext, num_args: usize) -> Result<XPathObject, XPathError> {
    if num_args == 0 || num_args > 2 {
        return Err(XPathError::IncorrectNumberOfArgument);
    }

    let mut uris = vec![];
    if num_args == 2 {
        let mut second = context
            .pop_object()
            .ok_or(XPathError::IncorrectNumberOfArgument)?
            .as_nodeset()?;
        second.sort();
        let base_uri = if second.is_empty() {
            context.xslt.stylesheet_base_uri.clone()
        } else {
            second[0].base_uri().unwrap_or(
                second[0]
                    .owner_document()
                    .document_base_uri()
                    .as_ref()
                    .into(),
            )
        };
        let first = context
            .pop_object()
            .ok_or(XPathError::IncorrectNumberOfArgument)?;
        if let XPathObject::NodeSet(nodeset) = first {
            for node in &nodeset {
                let uri = URIString::parse(node.xpath_string_value())
                    .map_err(|_| XPathError::UnresolvableURI)?;
                uris.push(base_uri.resolve(&uri));
            }
        } else {
            let uri =
                URIString::parse(first.as_string()?).map_err(|_| XPathError::UnresolvableURI)?;
            uris.push(base_uri.resolve(&uri));
        }
    } else {
        let obj = context
            .pop_object()
            .ok_or(XPathError::IncorrectNumberOfArgument)?;
        if let XPathObject::NodeSet(nodeset) = obj {
            for node in &nodeset {
                let uri = URIString::parse(node.xpath_string_value())
                    .map_err(|_| XPathError::UnresolvableURI)?;
                let base_uri = node
                    .base_uri()
                    .unwrap_or(node.owner_document().document_base_uri().as_ref().into());
                uris.push(base_uri.resolve(&uri));
            }
        } else {
            let uri =
                URIString::parse(obj.as_string()?).map_err(|_| XPathError::UnresolvableURI)?;
            uris.push(context.xslt.stylesheet_base_uri.resolve(&uri));
        }
    }

    let mut handler = TreeBuildHandler::default();
    handler.coalescing = true;
    handler.expand_entity_reference = true;
    let mut reader = XMLReader::builder()
        .set_handler(handler)
        .set_parser_config(context.xslt.parser_config.clone())
        .build();
    let mut ret = XPathNodeSet::default();
    for uri in uris {
        if let Some(doc) = context.xslt.doc_cache.get(&uri) {
            ret.push(doc);
            continue;
        }

        if reader.parse_uri(uri.as_ref(), None).is_ok() {
            let mut doc = reader.handler.document.clone();
            doc.cache_document_order();
            ret.push(doc.clone());
            context.xslt.doc_cache.insert(uri, doc);
        }
    }
    Ok(ret.into())
}

/// "key" function.
///
/// # Reference
/// - [Function: node-set key(string, object)](https://www.w3.org/TR/xslt-10/#function-key)
fn key(context: &mut XPathContext, num_args: usize) -> Result<XPathObject, XPathError> {
    if num_args != 2 {
        return Err(XPathError::IncorrectNumberOfArgument);
    }

    let obj = context
        .pop_object()
        .ok_or(XPathError::IncorrectNumberOfArgument)?;
    let name = context
        .pop_object()
        .ok_or(XPathError::IncorrectNumberOfArgument)?
        .as_string()?;

    if !XMLVersion::XML10.validate_qname(&name) {
        return Err(XPathError::IncorrectArgumentType);
    }

    let (namespace, name) = if let Some((pre, loc)) = name.split_once(':') {
        let namespace = context
            .namespaces
            .get(Some(pre))
            .ok_or(XPathError::InvalidNamespacePrefix)?;
        (Some(Cow::Borrowed(namespace)), loc)
    } else {
        (None, name.as_ref())
    };

    let key = context
        .xslt
        .keys
        .get(&(namespace.as_deref().map(Cow::Borrowed), Cow::Borrowed(name)))
        .ok_or(XPathError::UnresolvableKey)?;
    let mut values = match obj {
        XPathObject::NodeSet(ns) => ns
            .iter()
            .map(|n| n.xpath_string_value())
            .collect::<Vec<_>>(),
        object => {
            vec![object.as_string()?.into()]
        }
    };
    values.sort_unstable();
    values.dedup();

    let document = context
        .node
        .clone()
        .ok_or(XPathError::InternalError)?
        .owner_document();

    let mut ret = XPathNodeSet::default();
    if let Some(cache) = context.xslt.key_cache.cache.get(&(
        namespace.as_deref().map(Cow::Borrowed),
        Cow::Borrowed(name),
        document.generate_id(),
    )) {
        for v in values {
            if let Some(list) = cache.get(&v) {
                for l in list {
                    ret.push(l.clone());
                }
            }
        }
    } else {
        let mut r#match = compile_pattern(&key.r#match)?;
        let mut r#use = compile(&key.r#use)?;
        let matches = r#match.match_decendants(document.clone().into());
        let mut cache: HashMap<String, Vec<Node<dyn NodeSpec>>> = HashMap::new();
        for x in matches {
            let u = r#use.evaluate(x.clone())?;
            match u {
                XPathObject::NodeSet(u) => {
                    let mut is_match = false;
                    for u in u {
                        let key = u.xpath_string_value();
                        cache.entry(key.clone()).or_default().push(x.clone());
                        is_match |= values
                            .binary_search_by_key(&key.as_str(), |s| s.as_str())
                            .is_ok();
                    }
                    if is_match {
                        ret.push(x);
                    }
                }
                u => {
                    let u = u.as_string()?;
                    cache.entry(u.to_string()).or_default().push(x.clone());
                    if values
                        .binary_search_by_key(&u.as_ref(), |s| s.as_str())
                        .is_ok()
                    {
                        ret.push(x);
                    }
                }
            }
        }
        context.xslt.key_cache.cache.insert(
            (
                namespace.map(|ns| Cow::Owned(ns.into_owned())),
                Cow::Owned(name.to_owned()),
                document.generate_id(),
            ),
            cache,
        );
    }

    ret.sort();
    Ok(ret.into())
}

/// "format-number" function.
///
/// # Reference
/// - [Function: string format-number(number, string, string?)](https://www.w3.org/TR/xslt-10/#function-format-number)
fn format_number(context: &mut XPathContext, num_args: usize) -> Result<XPathObject, XPathError> {
    if num_args != 2 && num_args != 3 {
        return Err(XPathError::IncorrectNumberOfArgument);
    }

    let name = (num_args == 3)
        .then(|| context.pop_object())
        .map(|obj| obj.ok_or(XPathError::IncorrectNumberOfArgument))
        .transpose()?
        .map(|obj| obj.as_string())
        .transpose()?;
    let name = name.as_deref().unwrap_or_default();
    let pattern = context
        .pop_object()
        .ok_or(XPathError::IncorrectNumberOfArgument)?
        .as_string()?;
    let number = context
        .pop_object()
        .ok_or(XPathError::IncorrectNumberOfArgument)?
        .as_number()?;

    if !name.is_empty() && !XMLVersion::XML10.validate_qname(name) {
        return Err(XPathError::IncorrectArgumentType);
    }

    let (namespace, name) = if let Some((pre, loc)) = name.split_once(':') {
        let namespace = context
            .namespaces
            .get(Some(pre))
            .ok_or(XPathError::InvalidNamespacePrefix)?;
        (Some(Cow::Borrowed(namespace)), loc)
    } else {
        (None, name)
    };
    let format = context
        .xslt
        .fmts
        .get(&(namespace, Cow::Borrowed(name)))
        .ok_or(XPathError::UnresolvableNumberFormat)?;

    let mut result = String::new();
    format.format(&pattern, number, &mut result)?;
    Ok(result.into())
}

/// "current" function.
///
/// # Reference
/// - [Function: node-set current()](https://www.w3.org/TR/xslt-10/#function-current)
fn current(context: &mut XPathContext, num_args: usize) -> Result<XPathObject, XPathError> {
    if num_args != 0 {
        return Err(XPathError::IncorrectNumberOfArgument);
    }
    let mut node_set = XPathNodeSet::default();
    let Some(node) = context.xslt.current_node.clone() else {
        return Err(XPathError::InvalidXSLTContext);
    };
    node_set.push(node);
    Ok(node_set.into())
}

/// "unparsed-entity-uri" function.
///
/// # Reference
/// - [Function: string unparsed-entity-uri(string)](https://www.w3.org/TR/xslt-10/#function-unparsed-entity-uri)
fn unparsed_entity_uri(
    context: &mut XPathContext,
    num_args: usize,
) -> Result<XPathObject, XPathError> {
    if num_args != 1 {
        return Err(XPathError::IncorrectNumberOfArgument);
    }
    let name = context
        .pop_object()
        .ok_or(XPathError::IncorrectNumberOfArgument)?
        .as_string()?;
    let Some(node) = context.node.clone() else {
        return Ok("".into());
    };
    let doc = node.owner_document();
    Ok(doc
        .document_type()
        .and_then(|doctype| doctype.get_entity_decl(&name))
        .filter(|ent| ent.notation_name().is_some())
        .and_then(|ent| ent.system_id())
        .map(|uri| uri.to_string())
        .unwrap_or_default()
        .into())
}

/// "generate-id" function.
///
/// # Reference
/// - [Function: string generate-id(node-set?)](https://www.w3.org/TR/xslt-10/#function-generate-id)
fn generate_id(context: &mut XPathContext, num_args: usize) -> Result<XPathObject, XPathError> {
    let node = match num_args {
        0 => context.node.clone(),
        1 => context
            .pop_object()
            .ok_or(XPathError::IncorrectNumberOfArgument)?
            .as_nodeset()?
            .first()
            .cloned(),
        _ => return Err(XPathError::IncorrectNumberOfArgument),
    };
    let Some(node) = node else {
        return Ok("".into());
    };
    Ok(format!("id{}", node.generate_id()).into())
}

/// "system-property" function.
///
/// # Reference
/// - [Function: object system-property(string)](https://www.w3.org/TR/xslt-10/#function-system-property)
fn system_property(context: &mut XPathContext, num_args: usize) -> Result<XPathObject, XPathError> {
    if num_args != 1 {
        return Err(XPathError::IncorrectNumberOfArgument);
    }

    let qname = context
        .pop_object()
        .ok_or(XPathError::IncorrectNumberOfArgument)?
        .as_string()?;
    if let Some((pre, loc)) = qname.split_once(':') {
        let Some(namespace) = context.namespaces.get(Some(pre)) else {
            return Ok("".into());
        };

        if namespace == XML_XSLT_NAMESPACE {
            // Since there is no vendor name or vendor URL, I'll return the
            // crate name and the crates.io URL that manages the crate for now.
            match loc {
                "version" => Ok("1.0".into()),
                "vendor" => Ok("anyxml".into()),
                "vendor-url" => Ok("https://crates.io/crates/anyxml/".into()),
                _ => Ok("".into()),
            }
        } else {
            Ok("".into())
        }
    } else {
        Ok("".into())
    }
}

/// "element-available" function.
///
/// # Reference
/// - [Function: boolean element-available(string)](https://www.w3.org/TR/xslt-10/#function-element-available)
fn element_available(
    context: &mut XPathContext,
    num_args: usize,
) -> Result<XPathObject, XPathError> {
    if num_args != 1 {
        return Err(XPathError::IncorrectNumberOfArgument);
    }

    let qname = context
        .pop_object()
        .ok_or(XPathError::IncorrectNumberOfArgument)?
        .as_string()?;
    let (namespace, loc) = if let Some((pre, loc)) = qname.split_once(':')
        && let Some(ns) = context.namespaces.get(Some(pre))
    {
        (ns, loc)
    } else if let Some(ns) = context.namespaces.get(None) {
        (ns, qname.as_ref())
    } else {
        return Ok(false.into());
    };

    if namespace == XML_XSLT_NAMESPACE {
        Ok(matches!(
            loc,
            "apply-imports"
                | "apply-templates"
                | "attribute"
                | "call-template"
                | "choose"
                | "comment"
                | "copy"
                | "copy-of"
                | "element"
                | "fallback"
                | "for-each"
                | "if"
                | "message"
                | "number"
                | "otherwise"
                | "processing-instruction"
                | "sort"
                | "text"
                | "value-of"
                | "variable"
                | "when"
                | "with-param"
        )
        .into())
    } else {
        Ok(false.into())
    }
}

/// "function-available" function.
///
/// # Reference
/// - [Function: boolean function-available(string)](https://www.w3.org/TR/xslt-10/#function-function-available)
fn function_available(
    context: &mut XPathContext,
    num_args: usize,
) -> Result<XPathObject, XPathError> {
    if num_args != 1 {
        return Err(XPathError::IncorrectNumberOfArgument);
    }

    let qname = context
        .pop_object()
        .ok_or(XPathError::IncorrectNumberOfArgument)?
        .as_string()?;
    let ret = if let Some((pre, loc)) = qname.split_once(':') {
        context.functions.get(Some(pre), loc).is_ok()
    } else {
        context.functions.get(None, &qname).is_ok()
    };
    Ok(ret.into())
}

pub struct XSLTPattern {
    context: Box<XPathContext>,
    branches: Vec<XSLTPatternBranch>,
}

impl XSLTPattern {
    /// Add a namespace binding.
    ///
    /// If the prefix is empty or not an NCName, return [`Err`].
    pub fn add_namespace(&mut self, prefix: &str, namespace_name: &str) -> Result<(), XPathError> {
        self.context.namespaces.insert(prefix, namespace_name)
    }

    /// Get the mutable XSLT context.
    pub fn xslt_context(&mut self) -> &mut XSLTContext {
        &mut self.context.xslt
    }

    /// Check whether `node` matches to this pattern.
    pub fn is_match(&mut self, node: Node<dyn NodeSpec>) -> bool {
        self.branches
            .iter_mut()
            .any(|branch| branch.is_match(node.clone(), &mut self.context))
    }

    /// Collect the descendants of the `node` that match the pattern.
    pub fn match_decendants(&mut self, node: Node<dyn NodeSpec>) -> Vec<Node<dyn NodeSpec>> {
        let mut ret = vec![];
        for branch in &mut self.branches {
            ret.extend(branch.match_decendants(node.clone(), &mut self.context));
        }
        ret.sort_unstable_by_key(|node| node.generate_id());
        ret.dedup_by_key(|node| node.generate_id());
        ret
    }

    /// Calculates the default priority from a pattern.
    ///
    /// If `node` does not match the pattern, it returns [`None`].  \
    /// If it matches the pattern, it calculates the default priority for each
    /// matching branch of the pattern separated by "|" and returns the maximum value.
    pub fn compute_priority(&mut self, node: Node<dyn NodeSpec>) -> Option<f64> {
        let mut ret = None;
        for branch in &mut self.branches {
            if branch.is_match(node.clone(), &mut self.context) {
                let ret = ret.get_or_insert(f64::MIN);
                *ret = branch.compute_priority().max(*ret);
            }
        }
        ret
    }
}

struct XSLTPatternBranch {
    steps: Vec<PatternStep>,
}

impl XSLTPatternBranch {
    fn is_match(&mut self, node: Node<dyn NodeSpec>, context: &mut Box<XPathContext>) -> bool {
        let mut now = Some(node.clone());
        let mut state = vec![self.steps.len() - 1];
        while let Some(node) = now {
            if matches!(node.node_type(), NodeType::EntityReference) {
                now = node.parent_node().map(From::from);
                continue;
            }
            let mut new_state = vec![];
            for state in state {
                match self.steps[state] {
                    PatternStep::Root => {
                        if matches!(node.node_type(), NodeType::Document) {
                            return true;
                        }
                    }
                    PatternStep::Test {
                        ref axis,
                        ref node_test,
                        ref mut predicate,
                    } => {
                        let principal = match axis {
                            Axis::DescendantOrSelf => {
                                // Since `descendant-or-self` never appears anywhere other than `//`,
                                // it is possible to be safely assume that `node_test` is always a
                                // `Node` and `predicate` is always empty.
                                assert!(matches!(node_test, NodeTest::Node));
                                assert!(predicate.is_empty());
                                if matches!(
                                    node.node_type(),
                                    NodeType::Attribute | NodeType::Namespace
                                ) {
                                    continue;
                                }
                                new_state.push(state);
                                new_state.push(state - 1);
                                continue;
                            }
                            Axis::Attribute => {
                                if !matches!(node.node_type(), NodeType::Attribute) {
                                    continue;
                                }
                                NodeType::Attribute
                            }
                            Axis::Child => {
                                if matches!(
                                    node.node_type(),
                                    NodeType::Attribute | NodeType::Namespace
                                ) {
                                    continue;
                                }
                                NodeType::Element
                            }
                            _ => unreachable!("axis: {axis:?}"),
                        };
                        if !node_test.match_node(&node, principal, &context.namespaces) {
                            continue;
                        }
                        if predicate.is_empty() {
                            if state == 0 {
                                return true;
                            }
                            new_state.push(state - 1);
                            continue;
                        }

                        let mut nodeset = match principal {
                            NodeType::Attribute => {
                                if let Some(att) = node.as_attribute()
                                    && let Some(elem) = att.owner_element()
                                {
                                    elem.attributes()
                                        .filter(|att| {
                                            node_test.match_attribute(
                                                att,
                                                true,
                                                &context.namespaces,
                                            )
                                        })
                                        .map(Node::<dyn NodeSpec>::from)
                                        .collect::<Vec<_>>()
                                } else {
                                    continue;
                                }
                            }
                            NodeType::Element => collect_sibling(node.clone(), |node| {
                                node_test.match_node(&node, principal, &context.namespaces)
                            }),
                            _ => unreachable!(),
                        };

                        for expr in predicate {
                            if nodeset.is_empty() {
                                break;
                            }
                            expr.context = std::mem::take(context);
                            let mut new_nodeset = vec![];
                            let size = nodeset.len().try_into().unwrap();
                            for (i, node) in nodeset.into_iter().enumerate() {
                                let pos = (i + 1).try_into().unwrap();
                                expr.set_context_position_and_size(pos, size).unwrap();
                                let ret = match expr.evaluate(node.clone()) {
                                    Ok(XPathObject::Number(ret)) => ret == pos.get() as f64,
                                    Ok(obj) => obj.as_boolean().is_ok_and(|f| f),
                                    Err(_) => false,
                                };
                                if ret {
                                    new_nodeset.push(node);
                                }
                            }
                            nodeset = new_nodeset;
                            *context = std::mem::take(&mut expr.context);
                        }
                        if nodeset.iter().any(|n| node.is_same_node(n)) {
                            if state == 0 {
                                return true;
                            }
                            new_state.push(state - 1);
                        }
                    }
                    PatternStep::Id { ref id } => {
                        if let Some(elem) = node.as_element()
                            && elem
                                .attributes()
                                .any(|att| att.is_id() && att.value().as_str() == id.as_ref())
                        {
                            if state == 0 {
                                return true;
                            }
                            new_state.push(state - 1);
                        }
                    }
                    PatternStep::Key {
                        key: ref k,
                        ref value,
                    } => {
                        context.push_object(k.clone().into());
                        context.push_object(value.clone().into());
                        if let Ok(XPathObject::NodeSet(ret)) = key(context, 2)
                            && ret.contains(node.clone())
                        {
                            if state == 0 {
                                return true;
                            }
                            new_state.push(state - 1);
                        }
                    }
                };
            }
            if new_state.is_empty() {
                return false;
            }
            new_state.sort_unstable();
            new_state.dedup();
            state = new_state;
            now = node.parent_node().map(From::from);
        }
        false
    }

    fn match_decendants(
        &mut self,
        node: Node<dyn NodeSpec>,
        context: &mut Box<XPathContext>,
    ) -> Vec<Node<dyn NodeSpec>> {
        let mut ret = vec![];
        if let Some(elem) = node.as_element() {
            ret.extend(
                elem.attributes()
                    .map(Node::<dyn NodeSpec>::from)
                    .filter(|att| self.is_match(att.clone(), context)),
            );
        }
        let mut children = node.first_child();
        while let Some(mut child) = children {
            if self.is_match(child.clone(), context) {
                ret.push(child.clone());
            }
            if let Some(elem) = child.as_element() {
                ret.extend(
                    elem.attributes()
                        .map(Node::<dyn NodeSpec>::from)
                        .filter(|att| self.is_match(att.clone(), context)),
                );
            }

            if !matches!(child.node_type(), NodeType::DocumentType)
                && let Some(first) = child.first_child()
            {
                children = Some(first);
            } else if let Some(next) = child.next_sibling() {
                children = Some(next);
            } else {
                children = None;
                while let Some(par) = child.parent_node().filter(|p| !node.is_same_node(p)) {
                    if let Some(next) = par.next_sibling() {
                        children = Some(next);
                        break;
                    }
                    child = par.into();
                }
            }
        }
        ret
    }

    fn compute_priority(&self) -> f64 {
        if self.steps.len() != 1 {
            return 0.5;
        }
        match &self.steps[0] {
            PatternStep::Test {
                axis, node_test, ..
            } => {
                if !matches!(axis, Axis::Child | Axis::Attribute) {
                    0.5
                } else {
                    match node_test {
                        NodeTest::QName(_) | NodeTest::ProcessingInstruction(Some(_)) => 0.0,
                        NodeTest::AnyLocalName(_) => -0.25,
                        _ => -0.5,
                    }
                }
            }
            _ => 0.5,
        }
    }
}

fn collect_sibling(
    node: Node<dyn NodeSpec>,
    pred: impl Fn(Node<dyn NodeSpec>) -> bool,
) -> Vec<Node<dyn NodeSpec>> {
    let mut ret = vec![node.clone()];
    let mut prev = node.previous_sibling();
    let mut depth = 0;
    while let Some(n) = prev {
        if pred(n.clone()) {
            ret.push(n.clone());
        }
        if matches!(n.node_type(), NodeType::EntityReference)
            && let Some(last) = n.last_child()
        {
            depth += 1;
            prev = Some(last);
        } else if let Some(p) = n.previous_sibling() {
            prev = Some(p);
        } else if depth > 0
            && let Some(p) = n.parent_node()
        {
            depth -= 1;
            prev = p.previous_sibling();
        } else {
            break;
        }
    }
    assert_eq!(depth, 0);
    ret.reverse();

    let mut next = node.next_sibling();
    while let Some(n) = next {
        if pred(n.clone()) {
            ret.push(n.clone());
        }
        if matches!(n.node_type(), NodeType::EntityReference)
            && let Some(first) = n.first_child()
        {
            depth += 1;
            next = Some(first);
        } else if let Some(n) = n.next_sibling() {
            next = Some(n);
        } else if depth > 0
            && let Some(p) = n.parent_node()
        {
            depth -= 1;
            next = p.next_sibling();
        } else {
            break;
        }
    }

    ret
}

enum PatternStep {
    Root,
    Test {
        axis: Axis,
        node_test: NodeTest,
        predicate: Vec<XPathExpression>,
    },
    Id {
        id: Box<str>,
    },
    Key {
        key: Box<str>,
        value: Box<str>,
    },
}

/// Compile `pattern` as a XSLT pattern.
///
/// This function compiles a pattern according to the XSLT 1.0 specification and, if successful,
/// returns the compiled pattern. Since patterns are a subset of XPath expressions, the return
/// value is an [`XSLTPattern`].
///
/// # Reference
/// - [5.2 Patterns](https://www.w3.org/TR/xslt-10/#patterns)
pub fn compile_pattern(pattern: &str) -> Result<XSLTPattern, XPathCompileError> {
    let token = tokenize(pattern)?;
    let mut token = token.as_slice();
    let mut branches = vec![];
    parse_pattern(&mut token, &mut branches)?;
    if !token.is_empty() {
        return Err(XPathCompileError::ExpressionNotTerminated);
    }

    let mut context = XPathContext::default();
    register_xslt_functions(&mut context.functions);
    register_exslt_functions(&mut context.functions);
    Ok(XSLTPattern {
        context: Box::new(context),
        branches,
    })
}

/// [Pattern](https://www.w3.org/TR/xslt-10/#NT-Pattern)
fn parse_pattern<'a>(
    pattern: &mut &[Token<'a>],
    branches: &mut Vec<XSLTPatternBranch>,
) -> Result<(), XPathCompileError> {
    parse_location_path_pattern(pattern, branches)?;
    while let Some(pat) = pattern.strip_prefix(&[Token::Union]) {
        *pattern = pat;
        parse_location_path_pattern(pattern, branches)?;
    }
    Ok(())
}

/// [LocationPathPattern](https://www.w3.org/TR/xslt-10/#NT-LocationPathPattern)
fn parse_location_path_pattern<'a>(
    pattern: &mut &[Token<'a>],
    branches: &mut Vec<XSLTPatternBranch>,
) -> Result<(), XPathCompileError> {
    let mut steps = vec![];
    if matches!(pattern, [Token::Slash | Token::DoubleSlash, ..]) {
        parse_absolute_location_path_pattern(pattern, &mut steps)?;
    } else if matches!(pattern, [Token::FunctionName(_), ..]) {
        parse_id_key_pattern(pattern, &mut steps)?;
    } else {
        parse_relative_path_pattern(pattern, &mut steps)?;
    }
    branches.push(XSLTPatternBranch { steps });
    Ok(())
}
fn parse_absolute_location_path_pattern<'a>(
    pattern: &mut &[Token<'a>],
    steps: &mut Vec<PatternStep>,
) -> Result<(), XPathCompileError> {
    steps.push(PatternStep::Root);

    if let Some(rem) = pattern.strip_prefix(&[Token::Slash]) {
        *pattern = rem;
    } else if let Some(rem) = pattern.strip_prefix(&[Token::DoubleSlash]) {
        // '//' is equal to '/descendant-or-self::node()'

        *pattern = rem;

        steps.push(PatternStep::Test {
            axis: Axis::DescendantOrSelf,
            node_test: NodeTest::Node,
            predicate: vec![],
        });

        parse_relative_path_pattern(pattern, steps)?;
        return Ok(());
    } else {
        return Err(XPathCompileError::UnknownError);
    }

    // RelativeLocationPath may not appear, so we need to check if RelativeLocationPath starts.
    // RelativeLocationPath starts with Step,
    // and Step starts with AxisSpecifier, NodeTest or AbbreviatedStep ('.', '..').

    if !pattern.is_empty()
        && matches!(
            pattern[0],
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
        parse_relative_path_pattern(pattern, steps)?;
    }

    Ok(())
}

/// [IdKeyPattern](https://www.w3.org/TR/xslt-10/#NT-IdKeyPattern)
fn parse_id_key_pattern<'a>(
    pattern: &mut &[Token<'a>],
    steps: &mut Vec<PatternStep>,
) -> Result<(), XPathCompileError> {
    match **pattern {
        [
            Token::FunctionName("id"),
            Token::OpenParenthesis,
            Token::Literal(lit),
            Token::CloseParenthesis,
            ..,
        ] => {
            *pattern = &pattern[4..];
            steps.push(PatternStep::Id { id: lit.into() });
        }
        [
            Token::FunctionName("key"),
            Token::OpenParenthesis,
            Token::Literal(lit0),
            Token::Comma,
            Token::Literal(lit1),
            Token::CloseParenthesis,
            ..,
        ] => {
            *pattern = &pattern[6..];
            steps.push(PatternStep::Key {
                key: lit0.into(),
                value: lit1.into(),
            });
        }
        _ => {
            return Err(XPathCompileError::InvalidFunctionCall);
        }
    }

    if let Some(pat) = pattern.strip_prefix(&[Token::DoubleSlash]) {
        // '//' is equal to '/descendant-or-self::node()'

        *pattern = pat;
        steps.push(PatternStep::Test {
            axis: Axis::DescendantOrSelf,
            node_test: NodeTest::Node,
            predicate: vec![],
        });
        parse_step_pattern(pattern, steps)?;
    } else if let Some(pat) = pattern.strip_prefix(&[Token::Slash]) {
        *pattern = pat;
        parse_step_pattern(pattern, steps)?;
    }
    Ok(())
}

/// [RelativePathPattern](https://www.w3.org/TR/xslt-10/#NT-RelativePathPattern)
fn parse_relative_path_pattern<'a>(
    pattern: &mut &[Token<'a>],
    steps: &mut Vec<PatternStep>,
) -> Result<(), XPathCompileError> {
    parse_step_pattern(pattern, steps)?;
    while let [tok @ (Token::Slash | Token::DoubleSlash), ..] = *pattern {
        *pattern = &pattern[1..];
        if matches!(tok, Token::DoubleSlash) {
            // '//' is equal to '/descendant-or-self::node()'

            steps.push(PatternStep::Test {
                axis: Axis::DescendantOrSelf,
                node_test: NodeTest::Node,
                predicate: vec![],
            });
            parse_step_pattern(pattern, steps)?;
        } else {
            parse_step_pattern(pattern, steps)?;
        }
    }
    Ok(())
}

/// [StepPattern](https://www.w3.org/TR/xslt-10/#NT-StepPattern)
fn parse_step_pattern<'a>(
    pattern: &mut &[Token<'a>],
    steps: &mut Vec<PatternStep>,
) -> Result<(), XPathCompileError> {
    let axis = parse_child_or_attribute_axis_specifier(pattern)?;
    let node_test = parse_node_test(pattern)?;

    let mut predicate = vec![];
    while let Some(rem) = pattern.strip_prefix(&[Token::OpenBracket]) {
        *pattern = rem;
        let mut tree = vec![];
        let root = parse_expr(pattern, &mut tree)?;
        predicate.push(XPathExpression::from_syntax_tree(root, tree));
        *pattern = pattern
            .strip_prefix(&[Token::CloseBracket])
            .ok_or(XPathCompileError::InvalidPredicate)?;
    }
    steps.push(PatternStep::Test {
        axis,
        node_test,
        predicate,
    });
    Ok(())
}

/// [ChildOrAttributeAxisSpecifier](https://www.w3.org/TR/xslt-10/#NT-ChildOrAttributeAxisSpecifier)
fn parse_child_or_attribute_axis_specifier<'a>(
    pattern: &mut &[Token<'a>],
) -> Result<Axis, XPathCompileError> {
    match **pattern {
        [Token::AxisName(axis), Token::DoubleColon, ..] => {
            if !matches!(axis, Axis::Attribute | Axis::Child) {
                return Err(XPathCompileError::InvalidNodeTest);
            }
            *pattern = &pattern[2..];
            Ok(axis)
        }
        [Token::At, ..] => {
            *pattern = &pattern[1..];
            Ok(Axis::Attribute)
        }
        _ => Ok(Axis::Child),
    }
}

const SYMBOL_QUOTE: char = '\'';

struct FormatNumberInfo {
    integer_hash: i32,         // Number of '#' in integer part
    integer_digits: i32,       // Number of '0' in integer part
    frac_digits: i32,          // Number of '0' in fractional part
    frac_hash: i32,            // Number of '#' in fractional part
    group: i32,                // Number of chars per display 'group'
    multiplier: i32,           // Scaling for percent or permille
    add_decimal: bool,         // Flag for whether decimal point appears in pattern
    is_multiplier_set: bool,   // Flag to catch multiple occurences of percent/permille
    is_negative_pattern: bool, // Flag for processing -ve prefix/suffix
}

/// XSLT decimal-format definition.
///
/// An instance of this type corresponds to an `<xsl:decimal-format>`.
#[derive(Clone)]
pub struct DecimalFormat {
    /// "decimal-separator" attribute.
    pub decimal_separator: char,
    /// "grouping-separator" attribute.
    pub grouping_separator: char,
    /// "infinity" attribute.
    pub infinity: String,
    /// "minus-sign" attribute.
    pub minus_sign: char,
    /// "NaN" attribute.
    pub nan: String,
    /// "percent" attribute.
    pub percent: char,
    /// "per-mille" attribute.
    pub permille: char,
    /// "zero-digit" attribute.
    pub zero_digit: char,
    /// "digit" attribute.
    pub digit: char,
    /// "pattern-separator" attribute.
    pub pattern_separator: char,
}

impl DecimalFormat {
    fn is_special(&self, letter: char) -> bool {
        self.zero_digit == letter
            || self.digit == letter
            || self.decimal_separator == letter
            || self.grouping_separator == letter
            || self.pattern_separator == letter
    }

    fn pre_suffix(
        &self,
        format: &mut &str,
        info: &mut FormatNumberInfo,
    ) -> Result<usize, XPathError> {
        let mut count = 0;

        loop {
            if format.is_empty() {
                break Ok(count);
            }
            if format.starts_with(SYMBOL_QUOTE) {
                *format = &format[SYMBOL_QUOTE.len_utf8()..];
                if format.is_empty() {
                    break Err(XPathError::WrongNumberFormat);
                }
            } else if self.is_special(format.chars().next().unwrap()) {
                break Ok(count);
            } else if format.starts_with(self.percent) {
                if info.is_multiplier_set {
                    break Err(XPathError::WrongNumberFormat);
                }
                info.multiplier = 100;
                info.is_multiplier_set = true;
            } else if format.starts_with(self.permille) {
                if info.is_multiplier_set {
                    break Err(XPathError::WrongNumberFormat);
                }
                info.multiplier = 1000;
                info.is_multiplier_set = true;
            }

            let c = format.chars().next().unwrap();
            let len = c.len_utf8();
            *format = &format[len..];
            count += len;
        }
    }

    fn format(&self, format: &str, mut number: f64, result: &mut String) -> Result<(), XPathError> {
        let mut delayed_multiplier = 0;

        if format.is_empty() {
            return Err(XPathError::WrongNumberFormat);
        }
        result.clear();
        if number.is_nan() {
            *result = self.nan.clone();
            return Ok(());
        }

        let mut format_info = FormatNumberInfo {
            integer_hash: 0,
            integer_digits: 0,
            frac_digits: 0,
            frac_hash: 0,
            group: -1,
            multiplier: 1,
            add_decimal: false,
            is_multiplier_set: false,
            is_negative_pattern: false,
        };

        let mut the_format = format;

        let mut prefix = the_format;
        let mut prefix_length = self.pre_suffix(&mut the_format, &mut format_info)?;

        while !the_format.is_empty()
            && !the_format.starts_with(self.decimal_separator)
            && !the_format.starts_with(self.pattern_separator)
        {
            if delayed_multiplier != 0 {
                format_info.multiplier = delayed_multiplier;
                format_info.is_multiplier_set = true;
                delayed_multiplier = 0;
            }
            if the_format.starts_with(self.digit) {
                if format_info.integer_digits > 0 {
                    return Err(XPathError::WrongNumberFormat);
                }
                format_info.integer_hash += 1;
                if format_info.group >= 0 {
                    format_info.group += 1;
                }
            } else if the_format.starts_with(self.zero_digit) {
                format_info.integer_digits += 1;
                if format_info.group >= 0 {
                    format_info.group += 1;
                }
            } else if the_format.starts_with(self.grouping_separator) {
                format_info.group = 0;
                the_format = &the_format[self.grouping_separator.len_utf8()..];
                continue;
            } else if the_format.starts_with(self.percent) {
                if format_info.is_multiplier_set {
                    return Err(XPathError::WrongNumberFormat);
                }
                delayed_multiplier = 100;
            } else if the_format.starts_with(self.permille) {
                if format_info.is_multiplier_set {
                    return Err(XPathError::WrongNumberFormat);
                }
                delayed_multiplier = 1000;
            } else {
                break;
            }
            let c = the_format.chars().next().unwrap();
            let len = c.len_utf8();
            the_format = &the_format[len..];
        }

        if !the_format.is_empty() && the_format.starts_with(self.decimal_separator) {
            format_info.add_decimal = true;
            the_format = &the_format[self.decimal_separator.len_utf8()..];
        }

        while !the_format.is_empty() {
            if the_format.starts_with(self.zero_digit) {
                if format_info.frac_hash != 0 {
                    return Err(XPathError::WrongNumberFormat);
                }
                format_info.frac_digits += 1;
            } else if the_format.starts_with(self.digit) {
                format_info.frac_hash += 1;
            } else if the_format.starts_with(self.percent) {
                if format_info.is_multiplier_set {
                    return Err(XPathError::WrongNumberFormat);
                }
                delayed_multiplier = 100;
                the_format = &the_format[self.percent.len_utf8()..];
                continue;
            } else if the_format.starts_with(self.permille) {
                if format_info.is_multiplier_set {
                    return Err(XPathError::WrongNumberFormat);
                }
                delayed_multiplier = 1000;
                the_format = &the_format[self.permille.len_utf8()..];
                continue;
            } else if !the_format.starts_with(self.grouping_separator) {
                break;
            }
            let c = the_format.chars().next().unwrap();
            the_format = &the_format[c.len_utf8()..];
            if delayed_multiplier != 0 {
                format_info.multiplier = delayed_multiplier;
                delayed_multiplier = 0;
                format_info.is_multiplier_set = true;
            }
        }

        if delayed_multiplier != 0 {
            let pre = &format[..format.len() - the_format.len()];
            let back = pre.chars().next_back().unwrap();
            the_format = &pre[pre.len() - back.len_utf8()..];
            delayed_multiplier = 0;
        }

        let mut suffix = the_format;
        let mut suffix_length = self.pre_suffix(&mut the_format, &mut format_info)?;
        if !the_format.is_empty() && !the_format.starts_with(self.pattern_separator) {
            return Err(XPathError::WrongNumberFormat);
        }

        let mut default_sign = number < 0.0;
        if default_sign && let Some((_, fmt)) = format.split_once(self.pattern_separator) {
            the_format = fmt;
            format_info.is_negative_pattern = true;
            format_info.is_multiplier_set = false;

            let nprefix = the_format;
            let nprefix_length = self.pre_suffix(&mut the_format, &mut format_info)?;
            while !the_format.is_empty() {
                if the_format.starts_with(self.percent) || the_format.starts_with(self.permille) {
                    if format_info.is_multiplier_set {
                        return Err(XPathError::WrongNumberFormat);
                    }
                    format_info.is_multiplier_set = true;
                    delayed_multiplier = 1;
                } else if self.is_special(the_format.chars().next().unwrap()) {
                    delayed_multiplier = 0;
                } else {
                    break;
                }
                let c = the_format.chars().next().unwrap();
                the_format = &the_format[c.len_utf8()..];
            }
            if delayed_multiplier != 0 {
                format_info.is_multiplier_set = false;
                let pre = &format[..format.len() - the_format.len()];
                let back = pre.chars().next_back().unwrap();
                the_format = &pre[pre.len() - back.len_utf8()..];
            }

            let (nsuffix, nsuffix_length) = if !the_format.is_empty() {
                let nsuffix = the_format;
                let len = self.pre_suffix(&mut the_format, &mut format_info)?;
                (&nsuffix[..len], len)
            } else {
                ("", 0)
            };
            if !the_format.is_empty() {
                return Err(XPathError::WrongNumberFormat);
            }
            if (nprefix_length != prefix_length)
                || (nsuffix_length != suffix_length)
                || (nprefix_length > 0 && nprefix[..prefix_length] != prefix[..prefix_length])
                || (nsuffix_length > 0 && nsuffix[..suffix_length] != suffix[..suffix_length])
            {
                prefix = nprefix;
                prefix_length = nprefix_length;
                suffix = nsuffix;
                suffix_length = nsuffix_length;
            }
            default_sign = prefix_length == 0;
        }

        number *= format_info.multiplier as f64;
        if number.is_infinite() {
            if number.is_sign_negative() {
                result.push(self.minus_sign);
            }
            result.push_str(&self.infinity);
            return Ok(());
        }

        if default_sign {
            result.push(self.minus_sign);
        }

        result.extend(
            prefix[..prefix_length]
                .chars()
                .filter(|&c| c != SYMBOL_QUOTE),
        );

        number = number.abs();
        let mut exp10 = format_info.frac_digits + format_info.frac_hash;
        if exp10 > f64::MAX_10_EXP {
            format_info.frac_digits = format_info.frac_digits.min(f64::MAX_10_EXP);
            format_info.frac_hash = f64::MAX_10_EXP - format_info.frac_digits;
            exp10 = f64::MAX_10_EXP;
        }
        let scale = 10.0f64.powf(exp10 as f64);
        number += 0.5 / scale;
        number -= number % (1.0 / scale);
        format_decimal(
            result,
            number.floor(),
            self.zero_digit,
            format_info.integer_digits as usize,
            format_info.group as usize,
            self.grouping_separator,
        )?;

        // Special case: java treats '.#' like '.0', '.##' like '.0#', etc.
        if (format_info.integer_digits + format_info.integer_hash + format_info.frac_digits == 0)
            && (format_info.frac_hash > 0)
        {
            format_info.frac_digits += 1;
            format_info.frac_hash -= 1;
        }

        // Add leading zero, if required
        if number.floor() == 0.0 && format_info.integer_digits + format_info.frac_digits == 0 {
            result.push(self.zero_digit);
        }

        // Next the fractional part, if required
        if format_info.frac_digits + format_info.frac_hash == 0 {
            if format_info.add_decimal {
                result.push(self.decimal_separator);
            }
        } else {
            number -= number.floor();
            if number != 0.0 || format_info.frac_digits != 0 {
                result.push(self.decimal_separator);
                number = (scale * number + 0.5).floor();
                let mut j = format_info.frac_hash;
                while j > 0 {
                    if number % 10.0 >= 1.0 {
                        break;
                    }
                    number /= 10.0;
                    j -= 1;
                }
                format_decimal(
                    result,
                    number.floor(),
                    self.zero_digit,
                    format_info.frac_digits as usize + j as usize,
                    0,
                    '\0',
                )?;
            }
        }
        result.extend(
            suffix[..suffix_length]
                .chars()
                .filter(|&c| c != SYMBOL_QUOTE),
        );
        Ok(())
    }
}

impl Default for DecimalFormat {
    fn default() -> Self {
        Self {
            decimal_separator: '.',
            grouping_separator: ',',
            infinity: "Infinity".into(),
            minus_sign: '-',
            nan: "NaN".into(),
            percent: '%',
            permille: '\u{2030}',
            zero_digit: '0',
            digit: '#',
            pattern_separator: ';',
        }
    }
}

fn format_decimal(
    buffer: &mut String,
    mut number: f64,
    digit_zero: char,
    width: usize,
    digits_per_group: usize,
    grouping_character: char,
) -> Result<(), XPathError> {
    assert!(number >= 0.0);

    let mut formatted = Vec::with_capacity(64);
    let mut i = 0;
    while i < width || number >= 1.0 {
        if i > 0 && grouping_character != '\0' && digits_per_group > 0 && i % digits_per_group == 0
        {
            formatted.push(grouping_character);
        }

        let val = (digit_zero as u32) + (number % 10.0) as u32;
        let val = char::from_u32(val).ok_or(XPathError::NumberFormatApplicationFailure)?;
        formatted.push(val);
        number /= 10.0;
        i += 1;
    }
    buffer.extend(formatted.into_iter().rev());
    Ok(())
}

#[cfg(test)]
mod tests {
    use crate::tree::NodeType;

    use super::*;

    #[test]
    fn current_function_tests() {
        const XML: &str = r#"<doc><child>text</child></doc>"#;

        let mut reader = XMLReader::builder()
            .set_handler(TreeBuildHandler::default())
            .build();
        reader.parse_str(XML, None).unwrap();
        let doc = reader.handler.document;

        let mut exp = crate::xpath::compile("current()").unwrap();
        let ret = exp.evaluate(doc.clone()).unwrap().as_nodeset().unwrap();

        assert_eq!(ret.len(), 1);
        let node = ret[0].clone();
        assert_eq!(node.node_type(), NodeType::Document);
        let node = node.as_document().unwrap();
        assert!(doc.is_same_node(node));
    }

    #[test]
    fn document_function_tests() {
        const BASE_URI: &str =
            concat!(env!("CARGO_MANIFEST_DIR"), "/resources/xpath/testsuite.xml");
        let uri = URIString::parse_file_path(BASE_URI).unwrap();

        let mut reader = XMLReader::builder()
            .set_handler(TreeBuildHandler::default())
            .build();
        reader.parse_uri(uri, None).unwrap();
        let doc = reader.handler.document;

        let mut exp = crate::xpath::compile("document('testsuite.xml',.)").unwrap();
        let ret = exp.evaluate(doc.clone()).unwrap().as_nodeset().unwrap();

        assert_eq!(ret.len(), 1);
        let node = ret[0].clone();
        assert_eq!(node.node_type(), NodeType::Document);
        let node = node.as_document().unwrap();
        assert!(doc.is_same_node(node));

        let mut exp = crate::xpath::compile("document('testsuite.xml',.)/*[1]").unwrap();
        let ret = exp.evaluate(doc.clone()).unwrap().as_nodeset().unwrap();

        assert_eq!(ret.len(), 1);
        let node = ret[0].clone();
        assert_eq!(node.node_type(), NodeType::Element);
        let node = node.as_element().unwrap();
        assert!(node.is_same_node(doc.document_element().unwrap()));
    }

    #[test]
    fn generate_id_function_tests() {
        const BASE_URI: &str =
            concat!(env!("CARGO_MANIFEST_DIR"), "/resources/xpath/testsuite.xml");
        let uri = URIString::parse_file_path(BASE_URI).unwrap();

        let mut reader = XMLReader::builder()
            .set_handler(TreeBuildHandler::default())
            .build();
        reader.parse_uri(uri, None).unwrap();
        let doc = reader.handler.document;

        let mut exp =
            crate::xpath::compile("generate-id(document('testsuite.xml',.))=generate-id(.)")
                .unwrap();
        assert!(exp.evaluate(doc.clone()).unwrap().as_boolean().unwrap());
    }

    #[test]
    fn format_number_function_tests() {
        let mut doc = Document::new();
        let elem = doc.create_element("dummy", None).unwrap();
        doc.append_child(elem).unwrap();

        macro_rules! execute {
            ($expr:literal, $( $field:ident : $value:expr ),*) => {{
                let mut exp = compile($expr).unwrap();
                #[allow(unused_mut)]
                let mut format = DecimalFormat::default();
                $( format.$field = $value; )*
                exp.xslt_context().fmts.insert((None, "".into()), format);
                exp.evaluate(doc.clone()).unwrap().as_string().unwrap()
            }};
            ($expr:literal) => {
                execute!($expr,)
            }
        }

        // numberformat1
        let ret = execute!("format-number(2392.14*36.58,'000,000.000000')");
        assert_eq!(&*ret, "087,504.481200");
        // numberformat2
        let ret = execute!("format-number(12792.14*96.58,'##,###,000.000###')");
        assert_eq!(&*ret, "1,235,464.8812");
        // numberformat3
        let ret = execute!("format-number(2792.14*(-36.58),'000,000.000###')");
        assert_eq!(&*ret, "-102,136.4812");
        // numberformat4
        let ret = execute!("format-number(2392.14*(-36.58),'###,###.000###;(###,###.000###)')");
        assert_eq!(&*ret, "(87,504.4812)");
        // numberformat5
        let ret = execute!("format-number(0.4857,'###.###%')");
        assert_eq!(&*ret, "48.57%");
        // numberformat6
        let ret = execute!("format-number(0.4857,'###.###\u{2030}')");
        assert_eq!(&*ret, "485.7\u{2030}");
        // numberformat7
        let ret = execute!("format-number(95.4857,'\u{A4}###.####')");
        assert_eq!(&*ret, "\u{A4}95.4857");
        // numberformat8
        let ret = execute!("format-number(2.14*86.58,'PREFIX##00.000###SUFFIX')");
        assert_eq!(&*ret, "PREFIX185.2812SUFFIX");
        // numberformat9
        let ret = execute!("format-number(931.4857,'000.000|###')", decimal_separator: '|', grouping_separator: '.');
        assert_eq!(&*ret, "000.931|486");
        // numberformat11
        let ret = execute!("format-number(26931.4,'+!!!,!!!.!!!\\-!!,!!!.!!!')", digit: '!', pattern_separator: '\\');
        assert_eq!(&*ret, "+26,931.4");
        // numberformat12
        let ret = execute!("format-number(-26931.4,'+!!,!!!.!!!\\-!!!,!!!.!!!')", digit: '!', pattern_separator: '\\');
        assert_eq!(&*ret, "-26,931.4");
        // numberformat13
        let ret =
            execute!("format-number(-26931.4,'!!!,!!!.!!!')", digit: '!', pattern_separator: '\\');
        assert_eq!(&*ret, "-26,931.4");
        // numberformat14
        let ret = execute!("format-number(1 div 0,'###############################')", infinity: "off-the-scale".into());
        assert_eq!(&*ret, "off-the-scale");
        // numberformat15
        let ret = execute!("format-number('foo','#############')", nan: "non-numeric".into());
        assert_eq!(&*ret, "non-numeric");
        // numberformat16
        let ret = execute!("format-number(0.4857,'###.###m')", permille: 'm');
        assert_eq!(&*ret, "485.7m");
        // numberformat17
        let ret = execute!("format-number(-26931.4,'+###,###.###;-###,###.###')", minus_sign: '_');
        assert_eq!(&*ret, "-26,931.4");
        // numberformat18
        let ret = execute!("format-number(-26931.4,'###,###.###')", minus_sign: '_');
        assert_eq!(&*ret, "_26,931.4");
        // numberformat19
        let ret = execute!("format-number(-26931.4,'###,###.###')", minus_sign: '_');
        assert_eq!(&*ret, "_26,931.4");
        let ret = execute!("format-number(-42857.1,'###,###.###')");
        assert_eq!(&*ret, "-42,857.1");
        // numberformat20
        let ret = execute!("format-number(1234.567,'#*###*###!###')", decimal_separator: '!', grouping_separator: '*');
        assert_eq!(&*ret, "1*234!567");
        // numberformat21
        let ret = execute!("format-number(-26931.4,'###.###,###')", decimal_separator: ',', grouping_separator: '.');
        assert_eq!(&*ret, "-26.931,4");
        let ret = execute!("format-number(-42857.1,'###,###.###')", minus_sign: '_');
        assert_eq!(&*ret, "_42,857.1");
        let ret = execute!("format-number(-73816.9,'###,###.###')");
        assert_eq!(&*ret, "-73,816.9");
        let ret = execute!("format-number('', '#.##')");
        assert_eq!(&*ret, "NaN");

        // The expected behavior of this test is questionable.
        // Neither the JDK specification nor the XSLT specification mentions how the system
        // should behave when symbols conflict. Since newer versions of the JDK state that
        // symbols must not conflict, it is unclear what the intended behavior is.
        // // numberformat25
        // let ret = execute!("format-number(931.4857,'###!###!###')", decimal_separator: '!', grouping_separator: '!');
        // assert_eq!(&*ret, "931");

        // numberformat26
        let ret = execute!("format-number(7654321.4857,'### ### ###,#####')", decimal_separator: ',', grouping_separator: ' ');
        assert_eq!(&*ret, "7 654 321,4857");
        // numberformat27
        let ret = execute!("format-number(2392.14*36.58,'000,000.000000')", minus_sign: '_');
        assert_eq!(&*ret, "087,504.481200");
        let ret = execute!("format-number(2392.14*36.58,'000,000.000000;###,###.000###')");
        assert_eq!(&*ret, "087,504.481200");
        let ret = execute!("format-number(2392.14*36.58,'000,000.000000;###,###.000###')", minus_sign: '_');
        assert_eq!(&*ret, "087,504.481200");
        // numberformat28
        let ret = execute!("format-number(2392.14*(-36.58),'+###,###.000###;-###,###.000###')");
        assert_eq!(&*ret, "-87,504.4812");
        // numberformat29
        let ret = execute!("format-number(-26931.4,'+###,###.###;_###,###.###')");
        assert_eq!(&*ret, "_26,931.4");
        // numberformat30
        let ret = execute!("format-number(-26931.4,'-###,###.###')");
        assert_eq!(&*ret, "--26,931.4");
        let ret = execute!("format-number(-26931.4,'-###,###.###')", minus_sign: '_');
        assert_eq!(&*ret, "_-26,931.4");
        let ret = execute!("format-number(-26931.4,'_###,###.###')", minus_sign: '_');
        assert_eq!(&*ret, "__26,931.4");
        // numberformat31
        let ret = execute!("format-number(-26931.4,'###,###.###;###,###.###')", minus_sign: '_');
        assert_eq!(&*ret, "_26,931.4");
        // numberformat32
        let ret = execute!("format-number(0.4857,'###.###c')", percent: 'c');
        assert_eq!(&*ret, "48.57c");
        // numberformat34
        let ret = execute!("format-number(4030201.0506,'#!!!,!!!,aaa.aaaaaa0')", digit: '!', zero_digit: 'a');
        assert_eq!(&*ret, "#e,ada,cab.afagaa0");
        // numberformat35
        let ret = execute!("format-number(987654321,'###,##0,00.00')");
        assert_eq!(&*ret, "9,87,65,43,21.00");
        // numberformat36
        let ret = execute!("format-number(239236.588,'00000.00')");
        assert_eq!(&*ret, "239236.59");
        // numberformat37
        let ret = execute!("format-number(1 div 0,'###############################')");
        assert_eq!(&*ret, "Infinity");
        // numberformat38
        let ret = execute!("format-number('foo','#############')");
        assert_eq!(&*ret, "NaN");
        // numberformat39
        let ret = execute!("format-number(-1 div 0,'###############################')");
        assert_eq!(&*ret, "-Infinity");
        // numberformat40
        let ret = execute!("format-number(-1 div 0,'###############################')", infinity: "huge".into());
        assert_eq!(&*ret, "-huge");
        // numberformat41
        let ret =
            execute!("format-number('NaN','###')", minus_sign: '-', nan: "not a number".into());
        assert_eq!(&*ret, "not a number");
        let ret =
            execute!("format-number(-13.2,'###.0')", minus_sign: '-', nan: "not a number".into());
        assert_eq!(&*ret, "-13.2");
        let ret = execute!("format-number('NaN','###')", nan: "not a number".into(), decimal_separator: '.');
        assert_eq!(&*ret, "not a number");
        let ret = execute!("format-number(-13.2,'###.0')", nan: "not a number".into(), decimal_separator: '.');
        assert_eq!(&*ret, "-13.2");
        // numberformat42
        let ret = execute!("format-number('NaN','###')", nan: "not a number".into(), decimal_separator: '.');
        assert_eq!(&*ret, "not a number");
        let ret = execute!("format-number(3.2,'###.0')", nan: "not a number".into(), decimal_separator: '.');
        assert_eq!(&*ret, "3.2");
        // numberformat43
        let ret = execute!("format-number('NaN','###')", nan: "not a number".into(), decimal_separator: '.');
        assert_eq!(&*ret, "not a number");
        let ret = execute!("format-number(-13.2,'###.0')", nan: "not a number".into(), decimal_separator: '.');
        assert_eq!(&*ret, "-13.2");
        // numberformat44
        let ret = execute!("format-number('NaN','###')", digit: '#', nan: "not a number".into());
        assert_eq!(&*ret, "not a number");
        let ret = execute!("format-number(-13.2,'###.0')", digit: '#', nan: "not a number".into());
        assert_eq!(&*ret, "-13.2");
        // numberformat45
        let ret = execute!("format-number(12345.67,'000.000,###')", decimal_separator: ',', grouping_separator: '.');
        assert_eq!(&*ret, "012.345,67");
        let ret = execute!("format-number(-98765.4321,'##0.000,000')", decimal_separator: ',', grouping_separator: '.');
        assert_eq!(&*ret, "-98.765,432");
        // numberformat46
        let ret = execute!("format-number(12345.67,'000.000,###')", decimal_separator: ',', grouping_separator: '.');
        assert_eq!(&*ret, "012.345,67");
        let ret = execute!("format-number(-98765.4321,'##0.000,000')", decimal_separator: ',', grouping_separator: '.');
        assert_eq!(&*ret, "-98.765,432");

        let mut expr = compile("format-number($empty, '#.##')").unwrap();
        expr.xslt_context()
            .fmts
            .insert(Default::default(), DecimalFormat::default());
        expr.add_variable(None, "empty", XPathNodeSet::default().into());
        let ret = expr.evaluate(Document::new()).unwrap();
        assert_eq!(ret.as_string().unwrap().as_ref(), "NaN");
    }

    #[test]
    fn element_available_function_tests() {
        let mut expr = compile("element-available('attribute-set')").unwrap();
        expr.add_namespace("", XML_XSLT_NAMESPACE).unwrap();
        assert!(
            !expr
                .evaluate(Document::new())
                .unwrap()
                .as_boolean()
                .unwrap()
        );

        let mut expr = compile("element-available('apply-templates')").unwrap();
        expr.add_namespace("", XML_XSLT_NAMESPACE).unwrap();
        assert!(
            expr.evaluate(Document::new())
                .unwrap()
                .as_boolean()
                .unwrap()
        );
    }

    #[test]
    fn key_function_tests() {
        const XML: &str = include_str!(concat!(
            env!("CARGO_MANIFEST_DIR"),
            "/resources/XSLT-testsuite-04/TESTS/Xalan_Conformance_Tests/position/position05.xml"
        ));

        let mut reader = XMLReader::builder()
            .set_handler(TreeBuildHandler::default())
            .build();
        reader.parse_str(XML, None).unwrap();

        let doc = reader.handler.document.clone();
        let mut expr = compile("key('k','true')[position()=4]/num").unwrap();
        expr.xslt_context().keys.insert(
            (None, "k".into()),
            KeyDef {
                r#match: "a".into(),
                r#use: "@test".into(),
            },
        );
        assert_eq!(&*expr.evaluate(doc).unwrap().as_string().unwrap(), "4");
    }

    #[test]
    fn parse_pattern_tests() {
        // [5.2 Patterns](https://www.w3.org/TR/xslt-10/#patterns)
        compile_pattern("para").unwrap();
        compile_pattern("*").unwrap();
        compile_pattern("chapter|appendix").unwrap();
        compile_pattern("olist/item").unwrap();
        compile_pattern("appendix//para").unwrap();
        compile_pattern("/").unwrap();
        compile_pattern("text()").unwrap();
        compile_pattern("processing-instruction()").unwrap();
        compile_pattern("node()").unwrap();
        compile_pattern("id(\"W11\")").unwrap();
        compile_pattern("para[1]").unwrap();
        compile_pattern("*[position()=1 and self::para]").unwrap();
        compile_pattern("para[last()=1]").unwrap();
        compile_pattern("items/item[position()>1]").unwrap();
        compile_pattern("item[position() mod 2 = 1]").unwrap();
        compile_pattern("div[@class=\"appendix\"]//p").unwrap();
        compile_pattern("@class").unwrap();
        compile_pattern("@*").unwrap();
    }

    #[test]
    fn pattern_matching_tests() {
        const XML: &str = r#"<doc><?pi-a?>
            <title>Document Title</title>
            <chapter>
                <title>Chapter Title</title>
                <section>
                    <title>Section Title</title>
                    <para>This is a test.</para>
                    <note>This is a note.</note>
                </section>
                <section>
                    <title><?pi-b?>Another Section Title</title>
                    <para>This is <emph>another</emph> test.</para>
                    <note>This is another note.</note>
                </section>
            </chapter>
            <appendix xml:id="W11" class="hoge">
                <olist>
                    <item>appendix A</item>
                    <item>appendix B</item>
                </olist>
                <section>
                    <para>This is an appendix note.</para>
                    <para>This ia another appendix note.</para>
                </section>
            </appendix>
        </doc>"#;
        let mut reader = XMLReader::builder()
            .set_handler(TreeBuildHandler::default())
            .build();
        reader.parse_str(XML, None).unwrap();
        let doc = reader.handler.document;
        let node = Node::<dyn NodeSpec>::from(doc);

        let mut p = compile_pattern("para").unwrap();
        assert_eq!(p.match_decendants(node.clone()).len(), 4);
        let mut p = compile_pattern("*").unwrap();
        assert_eq!(p.match_decendants(node.clone()).len(), 20);
        let mut p = compile_pattern("chapter|appendix").unwrap();
        assert_eq!(p.match_decendants(node.clone()).len(), 2);
        let mut p = compile_pattern("olist/item").unwrap();
        assert_eq!(p.match_decendants(node.clone()).len(), 2);
        let mut p = compile_pattern("appendix//para").unwrap();
        assert_eq!(p.match_decendants(node.clone()).len(), 2);
        let mut p = compile_pattern("/").unwrap();
        assert_eq!(p.match_decendants(node.clone()).len(), 0);
        assert!(p.is_match(node.clone()));
        let mut p = compile_pattern("text()").unwrap();
        assert_eq!(p.match_decendants(node.clone()).len(), 39);
        let mut p = compile_pattern("processing-instruction()").unwrap();
        assert_eq!(p.match_decendants(node.clone()).len(), 2);
        let mut p = compile_pattern("node()").unwrap();
        assert_eq!(p.match_decendants(node.clone()).len(), 61);
        let mut p = compile_pattern("id(\"W11\")").unwrap();
        assert_eq!(p.match_decendants(node.clone()).len(), 1);
        let mut p = compile_pattern("para[1]").unwrap();
        assert_eq!(p.match_decendants(node.clone()).len(), 3);
        let mut p = compile_pattern("*[position()=1 and self::para]").unwrap();
        assert_eq!(p.match_decendants(node.clone()).len(), 1);
        let mut p = compile_pattern("para[last()=1]").unwrap();
        assert_eq!(p.match_decendants(node.clone()).len(), 2);
        let mut p = compile_pattern("items/item[position()>1]").unwrap();
        assert_eq!(p.match_decendants(node.clone()).len(), 0);
        let mut p = compile_pattern("item[position() mod 2 = 1]").unwrap();
        assert_eq!(p.match_decendants(node.clone()).len(), 1);
        let mut p = compile_pattern("@class").unwrap();
        assert_eq!(p.match_decendants(node.clone()).len(), 1);
        let mut p = compile_pattern("@*").unwrap();
        assert_eq!(p.match_decendants(node.clone()).len(), 2);
    }
}
