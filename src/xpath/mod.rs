//! Provide APIs for compiling and evaluating XPath.
//!
//! The current implementation supports only XPath 1.0.
//!
//! # Example
//! ```rust
//! use anyxml::xpath::evaluate_str;
//!
//! const DOCUMENT: &str = r#"<root>
//!     <greeting xml:lang='en'>Hello</greeting>
//!     <greeting xml:lang='ja'>こんにちは</greeting>
//!     <greeting xml:lang='ch'>你好</greeting>
//! </root>
//! "#;
//! const XPATH: &str = "//greeting[lang('ja')]/text()";
//!
//! let text = evaluate_str(XPATH, DOCUMENT, None)
//!     .unwrap()
//!     .as_string()
//!     .unwrap();
//! assert_eq!(text.as_ref(), "こんにちは");
//! ```
//!
//! If a single expression is reused multiple times,
//! it can be precompiled using the `compile` function.
//!
//! ```rust
//! use anyxml::{
//!     sax::XMLReader,
//!     tree::TreeBuildHandler,
//!     xpath::compile,
//! };
//!
//! const DOCUMENT: &str = r#"<root>
//!     <greeting xml:lang='en'>Hello</greeting>
//!     <greeting xml:lang='ja'>こんにちは</greeting>
//!     <greeting xml:lang='ch'>你好</greeting>
//! </root>
//! "#;
//! const XPATH: &str = "//greeting[lang('ja')]/text()";
//!
//! let mut reader = XMLReader::builder()
//!     .set_handler(TreeBuildHandler::default())
//!     .build();
//! reader.parse_str(DOCUMENT, None).unwrap();
//! let document = reader.handler.document;
//!
//! let mut expression = compile(XPATH).unwrap();
//! let text = expression.evaluate(document)
//!     .unwrap()
//!     .as_string()
//!     .unwrap();
//! assert_eq!(text.as_ref(), "こんにちは");
//! ```

mod compile;
mod exslt;
mod function;
mod ops;
mod step;
mod tokenize;
mod xslt;

use std::{borrow::Cow, collections::HashMap, io::Read, num::NonZeroUsize, sync::Arc};

pub use compile::*;
pub use exslt::*;
pub use xslt::{
    DecimalFormat, KeyCache, KeyDef, XML_XSLT_NAMESPACE, XSLTContext, XSLTPattern, compile_pattern,
};

use crate::{
    XML_NS_NAMESPACE, XML_XML_NAMESPACE, XMLVersion,
    error::XMLError,
    sax::XMLReader,
    tree::{
        Attribute, CDATASection, Comment, Document, Element, Node, NodeType, ProcessingInstruction,
        Text, TreeBuildHandler, XMLTreeError, convert::NodeKind, namespace::Namespace,
        node::NodeSpec,
    },
    uri::URIStr,
    xpath::{function::FunctionLibrary, step::location_step, xslt::register_xslt_functions},
};

/// XPath error codes.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum XPathError {
    IncorrectOperandType,
    IncorrectNumberOfArgument,
    IncorrectArgumentType,
    WrongTypeConversion,
    WrongNumberFormat,
    UnresolvableFunctionName,
    UnresolvableVariableName,
    UnresolvableURI,
    UnresolvableKey,
    UnresolvableNumberFormat,
    InvalidNamespacePrefix,
    InvalidContextPosition,
    InvalidXSLTContext,
    UnsupportedNodeType,
    NumberFormatApplicationFailure,
    CompileError(XPathCompileError),
    TreeError(XMLTreeError),
    InternalError,
}

impl From<XPathCompileError> for XPathError {
    fn from(value: XPathCompileError) -> Self {
        XPathError::CompileError(value)
    }
}

impl From<XMLTreeError> for XPathError {
    fn from(value: XMLTreeError) -> Self {
        XPathError::TreeError(value)
    }
}

impl std::fmt::Display for XPathError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{self:?}")
    }
}

impl std::error::Error for XPathError {}

/// Evaluate `xpath` as an XPath expression with `context_node` as the initial context node.
///
/// If successfully executed, it returns an [`XPathObject`] representing the evaluation
/// result of the XPath expression.  \
/// If the compilation or evaluation of the XPath expression fails, it returns [`Err`].
///
/// Additionally, if the node provided as a context node has an unsupported type, return [`Err`].  \
/// Specifically, an error is returned if a node of a type other than `Document`, `Element`,
/// `Attribute`, `ProcessingInstruction`, `Comment`, `Text`, or `CDATASection` is provided.
///
/// # Note
/// The `Namespace` node type is not supported.  \
/// Although this type should be supported according to the XPath data model, the `Namespace`
/// node type in this crate does not align with the XPath data model; therefore, to avoid
/// confusion, it is not supported.
pub fn evaluate(
    xpath: &str,
    context_node: impl Into<Node<dyn NodeSpec>>,
) -> Result<XPathObject, XPathError> {
    compile(xpath)?.evaluate(context_node)
}

/// Parse `xml` as the XML document and evaluate `xpath` as an XPath expression.
///
/// If successfully executed, it returns an [`XPathObject`] representing the evaluation
/// result of the XPath expression.  \
/// If the compilation or evaluation of the XPath expression fails,
/// or if the XML document cannot be parsed, it returns [`Err`].
///
/// `uri` is treated as the base URI for the XML document, and it is recommended
/// to specify it in documents that may retrieve external resources.
pub fn evaluate_str(xpath: &str, xml: &str, uri: Option<&URIStr>) -> Result<XPathObject, XMLError> {
    let mut expression = compile(xpath)?;
    let mut handler = TreeBuildHandler::default();
    handler.coalescing = true;
    handler.expand_entity_reference = true;
    let mut reader = XMLReader::builder().set_handler(handler).build();
    reader.parse_str(xml, uri)?;

    let document = reader.handler.document;
    Ok(expression.evaluate(document)?)
}

/// Parse the XML document where `uri` is the base URI of the source, and evaluate `xpath`
/// as an XPath expression.
///
/// If successfully executed, it returns an [`XPathObject`] representing the evaluation
/// result of the XPath expression.  \
/// If the compilation or evaluation of the XPath expression fails,
/// or if the XML document cannot be parsed, it returns [`Err`].
///
/// `encoding` allows you to optionally specify the preferred encoding method to use.
pub fn evaluate_uri(
    xpath: &str,
    uri: impl AsRef<URIStr>,
    encoding: Option<&str>,
) -> Result<XPathObject, XMLError> {
    let mut expression = compile(xpath)?;
    let mut handler = TreeBuildHandler::default();
    handler.coalescing = true;
    handler.expand_entity_reference = true;
    let mut reader = XMLReader::builder().set_handler(handler).build();
    reader.parse_uri(uri, encoding)?;

    let document = reader.handler.document;
    Ok(expression.evaluate(document)?)
}

/// Parse the XML documents using `reader` as the source and evaluate `xpath` as an XPath expression.
///
/// If successfully executed, it returns an [`XPathObject`] representing the evaluation
/// result of the XPath expression.  \
/// If the compilation or evaluation of the XPath expression fails,
/// or if the XML document cannot be parsed, it returns [`Err`].
///
/// `encoding` allows you to optionally specify the preferred encoding method to use.
///
/// `uri` is treated as the base URI for the XML document, and it is recommended
/// to specify it in documents that may retrieve external resources.
pub fn evaluate_reader<'a>(
    xpath: &str,
    reader: impl Read + 'a,
    encoding: Option<&str>,
    uri: Option<&URIStr>,
) -> Result<XPathObject, XMLError> {
    let mut expression = compile(xpath)?;
    let mut handler = TreeBuildHandler::default();
    handler.coalescing = true;
    handler.expand_entity_reference = true;
    let mut parser = XMLReader::builder().set_handler(handler).build();
    parser.parse_reader(reader, encoding, uri)?;

    let document = parser.handler.document;
    Ok(expression.evaluate(document)?)
}

/// Precompiled XPath expression.
#[derive(Clone)]
pub struct XPathExpression {
    root: usize,
    tree: Vec<XPathSyntaxTree>,
    context: Box<XPathContext>,
}

impl XPathExpression {
    fn from_syntax_tree(root: usize, tree: Vec<XPathSyntaxTree>) -> Self {
        let mut context = Box::new(XPathContext::default());
        assert_eq!(context.size, 1);
        assert_eq!(context.position, 1);
        register_xslt_functions(&mut context.functions);
        register_exslt_functions(&mut context.functions);
        XPathExpression {
            root,
            tree,
            context,
        }
    }

    /// Evaluate the precompiled XPath expression with `context_node` as the initial context node.
    ///
    /// If successfully executed, it returns an [`XPathObject`] representing the evaluation
    /// result of the XPath expression.  \
    /// If the evaluation of the XPath expression fails, it returns [`Err`].
    ///
    /// Additionally, if the node provided as a context node has an unsupported type, return [`Err`].  \
    /// Specifically, an error is returned if a node of a type other than `Document`, `Element`,
    /// `Attribute`, `ProcessingInstruction`, `Comment`, `Text`, or `CDATASection` is provided.
    ///
    /// # Note
    /// The `Namespace` node type is not supported.  \
    /// Although this type should be supported according to the XPath data model, the `Namespace`
    /// node type in this crate does not align with the XPath data model; therefore, to avoid
    /// confusion, it is not supported.
    pub fn evaluate(
        &mut self,
        context_node: impl Into<Node<dyn NodeSpec>>,
    ) -> Result<XPathObject, XPathError> {
        let context_node: Node<dyn NodeSpec + 'static> = context_node.into();
        self.context.xslt.current_node = Some(context_node.clone());
        let doc = context_node.owner_document();
        self.context
            .xslt
            .doc_cache
            .insert(doc.document_base_uri().as_ref().into(), doc);
        let ret = self.evaluate_node(context_node);

        // reset for next execution
        self.context.position = 1;
        self.context.size = 1;

        ret
    }

    fn evaluate_node(
        &mut self,
        context_node: Node<dyn NodeSpec>,
    ) -> Result<XPathObject, XPathError> {
        if !matches!(
            context_node.node_type(),
            NodeType::Document
                | NodeType::Element
                | NodeType::Attribute
                | NodeType::ProcessingInstruction
                | NodeType::Comment
                | NodeType::Text
                | NodeType::CDATASection
                | NodeType::Namespace
        ) {
            return Err(XPathError::UnsupportedNodeType);
        }

        // clear context stack
        self.context.stack.clear();
        // initialize context node
        self.context.node = Some(context_node);

        // start evaluation
        self.do_evaluate(self.root)?;
        assert_eq!(self.context.stack.len(), 1);
        self.context.stack.pop().ok_or(XPathError::InternalError)
    }

    fn do_evaluate(&mut self, op: usize) -> Result<(), XPathError> {
        match self.tree[op] {
            XPathSyntaxTree::Union(left, right) => {
                self.do_evaluate(left)?;
                self.do_evaluate(right)?;
                let right = self.context.stack.pop().unwrap();
                let left = self.context.stack.pop().unwrap();
                self.context.push_object(left.union(right)?);
            }
            XPathSyntaxTree::Slash(left, right) => {
                self.do_evaluate(left)?;
                self.do_evaluate(right)?;
            }
            XPathSyntaxTree::LocationPathRoot => {
                let mut node_set = XPathNodeSet::default();
                node_set.push(self.context.node.clone().unwrap().owner_document());
                self.context.push_object(node_set.into());
            }
            XPathSyntaxTree::Step {
                first,
                axis,
                ref node_test,
                predicate,
            } => {
                let current_node_set = if !first {
                    self.context
                        .stack
                        .pop()
                        .ok_or(XPathError::InternalError)?
                        .as_nodeset()
                        .map_err(|_| XPathError::IncorrectOperandType)?
                        .into()
                } else {
                    vec![self.context.node.clone().unwrap()]
                };

                let node_test = node_test.clone();

                let old_context_node = self.context.node.take();
                let old_context_position = self.context.position;
                let old_context_size = self.context.size;

                self.context.size = current_node_set.len();
                let mut new_node_set = vec![];
                for (i, node) in current_node_set.into_iter().enumerate() {
                    self.context.position = i + 1;
                    self.context.node = Some(node);
                    if predicate < usize::MAX {
                        let mut node_set = vec![];
                        location_step(&self.context, axis, &node_test, &mut node_set);
                        let mut node_set = node_set.into_iter().collect::<XPathNodeSet>();
                        if matches!(
                            axis,
                            Axis::Ancestor
                                | Axis::AncestorOrSelf
                                | Axis::Preceding
                                | Axis::PrecedingSibling
                        ) {
                            node_set.nodes.reverse();
                        }
                        self.context.push_object(node_set.into());
                        self.do_evaluate(predicate)?;
                        let node_set = self.context.pop_object().unwrap().as_nodeset()?;
                        for node in &node_set {
                            new_node_set.push(node.clone());
                        }
                    } else {
                        location_step(&self.context, axis, &node_test, &mut new_node_set);
                    }
                }

                self.context.node = old_context_node;
                self.context.position = old_context_position;
                self.context.size = old_context_size;

                let mut new_node_set = new_node_set.into_iter().collect::<XPathNodeSet>();
                if matches!(
                    axis,
                    Axis::Ancestor
                        | Axis::AncestorOrSelf
                        | Axis::Preceding
                        | Axis::PrecedingSibling
                ) {
                    new_node_set.nodes.reverse();
                }

                self.context.push_object(new_node_set.into());
            }
            XPathSyntaxTree::Predicate { expression, next } => {
                let XPathObject::NodeSet(node_set) = self.context.stack.pop().unwrap() else {
                    return Err(XPathError::IncorrectOperandType);
                };

                let old_context_node = self.context.node.take();
                let old_context_position = self.context.position;
                let old_context_size = self.context.size;
                self.context.size = node_set.len();
                let mut new = XPathNodeSet::default();
                let stack_depth = self.context.stack.len();
                for (i, node) in node_set.iter().enumerate() {
                    self.context.position = i + 1;
                    self.context.node = Some(node.clone());
                    self.do_evaluate(expression)?;
                    let ret = match self.context.stack.pop().unwrap() {
                        XPathObject::Number(number) => number == (i + 1) as f64,
                        object => object.as_boolean()?,
                    };
                    assert!(
                        stack_depth == self.context.stack.len(),
                        "stack_depth: {stack_depth}, context stack: {}",
                        self.context.stack.len(),
                    );
                    if ret {
                        new.push(node);
                    }
                }

                self.context.node = old_context_node;
                self.context.position = old_context_position;
                self.context.size = old_context_size;
                let is_empty = new.is_empty();
                self.context.push_object(new.into());

                if !is_empty && next < usize::MAX {
                    self.do_evaluate(next)?;
                }
            }
            XPathSyntaxTree::FilterExpr {
                expression,
                predicate,
            } => {
                self.do_evaluate(expression)?;
                let XPathObject::NodeSet(mut node_set) = self.context.stack.pop().unwrap() else {
                    return Err(XPathError::IncorrectOperandType);
                };
                // Since predicates for expressions are treated as filters on the child axis,
                // the node set is sorted in document order.
                //
                // # Reference
                // [3.3 Node-sets](https://www.w3.org/TR/1999/REC-xpath-19991116/#node-sets)
                // "Predicates are used to filter expressions in the same way that they are used
                // in location paths. It is an error if the expression to be filtered does not
                // evaluate to a node-set. The Predicate filters the node-set with respect to the
                // child axis."
                node_set.sort();

                let old_context_node = self.context.node.take();
                let old_context_position = self.context.position;
                let old_context_size = self.context.size;
                self.context.size = node_set.len();
                let mut new = XPathNodeSet::default();
                let stack_depth = self.context.stack.len();
                for (i, node) in node_set.iter().enumerate() {
                    self.context.position = i + 1;
                    self.context.node = Some(node.clone());
                    self.do_evaluate(predicate)?;
                    let ret = match self.context.stack.pop().unwrap() {
                        XPathObject::Number(number) => number == (i + 1) as f64,
                        object => object.as_boolean()?,
                    };
                    assert!(stack_depth == self.context.stack.len());
                    if ret {
                        new.push(node);
                    }
                }

                self.context.node = old_context_node;
                self.context.position = old_context_position;
                self.context.size = old_context_size;
                self.context.push_object(new.into());
            }
            XPathSyntaxTree::FunctionCall {
                ref name,
                ref arguments,
            } => {
                let func = if let Some((pre, loc)) = name.split_once(':') {
                    let namespace = self
                        .context
                        .namespaces
                        .get(Some(pre))
                        .ok_or(XPathError::InvalidNamespacePrefix)?;
                    self.context.functions.get(Some(namespace), loc)?
                } else {
                    self.context.functions.get(None, name)?
                };
                let num_args = arguments.len();
                let arguments = arguments.clone();
                for arg in arguments {
                    self.do_evaluate(arg)?;
                }
                let object = func(&mut self.context, num_args)?;
                self.context.push_object(object);
            }
            XPathSyntaxTree::Equal(left, right) => {
                self.do_evaluate(left)?;
                self.do_evaluate(right)?;
                let right = self.context.stack.pop().unwrap();
                let left = self.context.stack.pop().unwrap();
                self.context.push_object(left.eq(right)?);
            }
            XPathSyntaxTree::NotEqual(left, right) => {
                self.do_evaluate(left)?;
                self.do_evaluate(right)?;
                let right = self.context.stack.pop().unwrap();
                let left = self.context.stack.pop().unwrap();
                self.context.push_object(left.ne(right)?);
            }
            XPathSyntaxTree::Less(left, right) => {
                self.do_evaluate(left)?;
                self.do_evaluate(right)?;
                let right = self.context.stack.pop().unwrap();
                let left = self.context.stack.pop().unwrap();
                self.context.push_object(left.lt(right)?);
            }
            XPathSyntaxTree::LessOrEqual(left, right) => {
                self.do_evaluate(left)?;
                self.do_evaluate(right)?;
                let right = self.context.stack.pop().unwrap();
                let left = self.context.stack.pop().unwrap();
                self.context.push_object(left.le(right)?);
            }
            XPathSyntaxTree::Greater(left, right) => {
                self.do_evaluate(left)?;
                self.do_evaluate(right)?;
                let right = self.context.stack.pop().unwrap();
                let left = self.context.stack.pop().unwrap();
                self.context.push_object(left.gt(right)?);
            }
            XPathSyntaxTree::GreaterOrEqual(left, right) => {
                self.do_evaluate(left)?;
                self.do_evaluate(right)?;
                let right = self.context.stack.pop().unwrap();
                let left = self.context.stack.pop().unwrap();
                self.context.push_object(left.ge(right)?);
            }
            XPathSyntaxTree::And(left, right) => {
                self.do_evaluate(left)?;
                let mut ret = self.context.stack.pop().unwrap().as_boolean()?;
                if ret {
                    self.do_evaluate(right)?;
                    ret &= self.context.stack.pop().unwrap().as_boolean()?;
                }
                self.context.push_object(ret.into());
            }
            XPathSyntaxTree::Or(left, right) => {
                self.do_evaluate(left)?;
                let mut ret = self.context.stack.pop().unwrap().as_boolean()?;
                if !ret {
                    self.do_evaluate(right)?;
                    ret |= self.context.stack.pop().unwrap().as_boolean()?;
                }
                self.context.push_object(ret.into());
            }
            XPathSyntaxTree::Addition(left, right) => {
                self.do_evaluate(left)?;
                self.do_evaluate(right)?;
                let right = self.context.stack.pop().unwrap();
                let left = self.context.stack.pop().unwrap();
                let ret = left.add(right)?;
                self.context.push_object(ret);
            }
            XPathSyntaxTree::Subtraction(left, right) => {
                self.do_evaluate(left)?;
                self.do_evaluate(right)?;
                let right = self.context.stack.pop().unwrap();
                let left = self.context.stack.pop().unwrap();
                let ret = left.sub(right)?;
                self.context.push_object(ret);
            }
            XPathSyntaxTree::Multiplication(left, right) => {
                self.do_evaluate(left)?;
                self.do_evaluate(right)?;
                let right = self.context.stack.pop().unwrap();
                let left = self.context.stack.pop().unwrap();
                let ret = left.mul(right)?;
                self.context.push_object(ret);
            }
            XPathSyntaxTree::Division(left, right) => {
                self.do_evaluate(left)?;
                self.do_evaluate(right)?;
                let right = self.context.stack.pop().unwrap();
                let left = self.context.stack.pop().unwrap();
                let ret = left.div(right)?;
                self.context.push_object(ret);
            }
            XPathSyntaxTree::Remainder(left, right) => {
                self.do_evaluate(left)?;
                self.do_evaluate(right)?;
                let right = self.context.stack.pop().unwrap();
                let left = self.context.stack.pop().unwrap();
                let ret = left.rem(right)?;
                self.context.push_object(ret);
            }
            XPathSyntaxTree::Negation(expr) => {
                self.do_evaluate(expr)?;
                let neg = self.context.stack.pop().unwrap().neg()?;
                self.context.push_object(neg);
            }
            XPathSyntaxTree::Literal(ref literal) => {
                self.context.push_object(literal.clone().into());
            }
            XPathSyntaxTree::Number(number) => {
                self.context.push_object(number.into());
            }
            XPathSyntaxTree::VariableReference(ref reference) => {
                let (namespace_name, name) = if let Some((pre, loc)) = reference.split_once(':') {
                    let namespace_name = self
                        .context
                        .namespaces
                        .get(Some(pre))
                        .ok_or(XPathError::UnresolvableVariableName)?;
                    (Some(namespace_name), loc)
                } else {
                    (None, reference.as_ref())
                };
                self.context
                    .push_object(self.context.variables.get(namespace_name, name)?);
            }
        }
        Ok(())
    }

    /// Get current context position.
    ///
    /// Unless [`set_context_position_and_size`](XPathExpression::set_context_position_and_size)
    /// is called beforehand, this method returns `1`.
    pub fn context_position(&self) -> usize {
        self.context.position
    }

    /// Get current context size.
    ///
    /// Unless [`set_context_position_and_size`](XPathExpression::set_context_position_and_size)
    /// is called beforehand, this method returns `1`.
    pub fn context_size(&self) -> usize {
        self.context.size
    }

    /// Add a variable binding.
    ///
    /// If a variable with the same name already exists, return the existing value and
    /// overwrite it with the new value.
    ///
    /// # Note
    /// Although variables should be QNames, this function does not verify whether `name`
    /// is a QName. Therefore, it is possible to add variable bindings with names that are
    /// not QNames.  \
    /// However, since such variables are never referenced in a validly compiled XPath
    /// expression, this is merely a waste of resources and has no harmful effects.
    pub fn add_variable(
        &mut self,
        namespace_name: Option<&str>,
        name: &str,
        object: XPathObject,
    ) -> Option<XPathObject> {
        self.context.variables.insert(namespace_name, name, object)
    }

    /// Add a namespace binding.
    ///
    /// If the prefix is empty or not an NCName, return [`Err`].
    pub fn add_namespace(&mut self, prefix: &str, namespace_name: &str) -> Result<(), XPathError> {
        self.context.namespaces.insert(prefix, namespace_name)
    }

    /// Set context position and size for the next execution and return old position and size.
    ///
    /// If `position` is greater than `size`, return [`Err`].
    ///
    /// # Example
    /// ```rust
    /// use std::num::NonZeroUsize;
    /// use anyxml::{tree::Document, xpath::compile};
    ///
    /// # fn main() -> Result<(), Box<dyn std::error::Error>> {
    /// let mut exp = compile("position()")?;
    /// let mut doc = Document::new();
    /// let elem = doc.create_element("doc", None)?;
    /// doc.append_child(elem)?;
    ///
    /// // Default position is '1'.
    /// let ret = exp.evaluate(&doc)?.as_number()?;
    /// assert_eq!(ret, 1.0);
    ///
    /// exp.set_context_position_and_size(
    ///     NonZeroUsize::new(5).unwrap(),
    ///     NonZeroUsize::new(5).unwrap(),
    /// )?;
    ///
    /// let ret = exp.evaluate(&doc)?.as_number()?;
    /// assert_eq!(ret, 5.0);
    ///
    /// // context position and size are reset per execution.
    /// let ret = exp.evaluate(&doc)?.as_number()?;
    /// assert_eq!(ret, 1.0);
    /// # Ok(())
    /// # }
    /// ```
    pub fn set_context_position_and_size(
        &mut self,
        position: NonZeroUsize,
        size: NonZeroUsize,
    ) -> Result<(usize, usize), XPathError> {
        let old_position = self.context.position;
        let old_size = self.context.size;
        let position = position.get();
        let size = size.get();
        if position > size {
            return Err(XPathError::InvalidContextPosition);
        }
        self.context.position = position;
        self.context.size = size;
        Ok((old_position, old_size))
    }

    /// Get the mutable XSLT context.
    pub fn xslt_context(&mut self) -> &mut XSLTContext {
        &mut self.context.xslt
    }
}

/// XPath evaluation context.
///
/// # Rerefence
/// - [1 Introduction](https://www.w3.org/TR/1999/REC-xpath-19991116/#section-Introduction)
///
/// > Expression evaluation occurs with respect to a context. XSLT and XPointer specify how
/// > the context is determined for XPath expressions used in XSLT and XPointer respectively.
/// > The context consists of:
/// >   - a node (the context node)
/// >   - a pair of non-zero positive integers (the context position and the context size)
/// >   - a set of variable bindings
/// >   - a function library
/// >   - the set of namespace declarations in scope for the expression
#[derive(Clone)]
pub struct XPathContext {
    node: Option<Node<dyn NodeSpec>>,
    position: usize,
    size: usize,
    variables: VariableSet,
    functions: FunctionLibrary,
    namespaces: NamespaceSet,
    stack: Vec<XPathObject>,
    xslt: XSLTContext,
}

impl XPathContext {
    pub(super) fn push_object(&mut self, object: XPathObject) {
        self.stack.push(object);
    }

    pub(super) fn pop_object(&mut self) -> Option<XPathObject> {
        self.stack.pop()
    }
}

impl Default for XPathContext {
    fn default() -> Self {
        Self {
            node: None,
            position: 1,
            size: 1,
            variables: VariableSet::default(),
            functions: FunctionLibrary::default(),
            namespaces: NamespaceSet::default(),
            stack: vec![],
            xslt: XSLTContext::default(),
        }
    }
}

/// XPath object types.
///
/// Currently, only the basic types defined in the XPath 1.0 specification are available.
///
/// # Reference
/// - [1 Introduction](https://www.w3.org/TR/1999/REC-xpath-19991116/#section-Introduction)
///
/// > The primary syntactic construct in XPath is the expression. An expression matches the
/// > production Expr. An expression is evaluated to yield an object, which has one of the
/// > following four basic types:
/// >   - node-set (an unordered collection of nodes without duplicates)
/// >   - boolean (true or false)
/// >   - number (a floating-point number)
/// >   - string (a sequence of UCS characters)
#[derive(Clone)]
pub enum XPathObject {
    /// number (a floating-point number)
    Number(f64),
    /// string (a sequence of UCS characters)
    String(Box<str>),
    /// boolean (true or false)
    Boolean(bool),
    /// node-set (an unordered collection of nodes without duplicates)
    NodeSet(XPathNodeSet),
}

impl XPathObject {
    /// Attempt to cast to a number type object.
    ///
    /// # Reference
    /// - [Function: number number(object?)](https://www.w3.org/TR/1999/REC-xpath-19991116/#function-number)
    pub fn cast_to_number(self) -> Result<Self, XPathError> {
        match self {
            XPathObject::Number(number) => Ok(XPathObject::Number(number)),
            XPathObject::Boolean(boolean) => Ok(XPathObject::Number(boolean as u8 as f64)),
            XPathObject::String(string) => Ok(XPathObject::Number(
                string.trim().parse::<f64>().unwrap_or(f64::NAN),
            )),
            node_set @ XPathObject::NodeSet(_) => node_set.cast_to_string()?.cast_to_number(),
        }
    }

    /// Attempt to cast to a string type object.
    ///
    /// # Reference
    /// - [Function: string string(object?)](https://www.w3.org/TR/1999/REC-xpath-19991116/#function-string)
    pub fn cast_to_string(self) -> Result<Self, XPathError> {
        match self {
            XPathObject::Number(number) => {
                if number.is_nan() {
                    Ok(XPathObject::String("NaN".into()))
                } else if number == 0.0 && number == -0.0 {
                    Ok(XPathObject::String("0".into()))
                } else if number == f64::INFINITY {
                    Ok(XPathObject::String("Infinity".into()))
                } else if number == f64::NEG_INFINITY {
                    Ok(XPathObject::String("-Infinity".into()))
                } else {
                    Ok(XPathObject::String(number.to_string().into()))
                }
            }
            XPathObject::Boolean(boolean) => Ok(XPathObject::String(boolean.to_string().into())),
            XPathObject::String(string) => Ok(XPathObject::String(string)),
            XPathObject::NodeSet(node_set) => Ok(node_set
                .first()
                .map(|node| node.xpath_string_value())
                .unwrap_or_default()
                .into()),
        }
    }

    /// Attempt to cast to a boolean type object.
    ///
    /// # Reference
    /// - [Function: boolean boolean(object)](https://www.w3.org/TR/1999/REC-xpath-19991116/#function-boolean)
    pub fn cast_to_boolean(self) -> Result<Self, XPathError> {
        match self {
            XPathObject::Number(number) => Ok(XPathObject::Boolean(
                number != 0.0 && number != -0.0 && !number.is_nan(),
            )),
            XPathObject::Boolean(boolean) => Ok(XPathObject::Boolean(boolean)),
            XPathObject::String(string) => Ok(XPathObject::Boolean(!string.is_empty())),
            XPathObject::NodeSet(node_set) => Ok(XPathObject::Boolean(!node_set.is_empty())),
        }
    }

    /// When castable to a number type object, retrieve the internal data.
    pub fn as_number(self) -> Result<f64, XPathError> {
        match self {
            XPathObject::Number(number) => Ok(number),
            object => {
                let XPathObject::Number(number) = object.cast_to_number()? else {
                    unreachable!()
                };
                Ok(number)
            }
        }
    }

    /// When castable to a string type object, retrieve the internal data.
    pub fn as_string(self) -> Result<Box<str>, XPathError> {
        match self {
            XPathObject::String(string) => Ok(string),
            object => {
                let XPathObject::String(string) = object.cast_to_string()? else {
                    unreachable!()
                };
                Ok(string)
            }
        }
    }

    /// When castable to a boolean type object, retrieve the internal data.
    pub fn as_boolean(self) -> Result<bool, XPathError> {
        match self {
            XPathObject::Boolean(boolean) => Ok(boolean),
            object => {
                let XPathObject::Boolean(boolean) = object.cast_to_boolean()? else {
                    unreachable!()
                };
                Ok(boolean)
            }
        }
    }

    /// When castable to a node-set type object, retrieve the internal data.
    pub fn as_nodeset(self) -> Result<XPathNodeSet, XPathError> {
        if let XPathObject::NodeSet(node_set) = self {
            Ok(node_set)
        } else {
            Err(XPathError::WrongTypeConversion)
        }
    }
}

macro_rules! impl_number_to_xpath_object {
    ( $( $t:ty ),* ) => {
        $(
            impl From<$t> for XPathObject {
                fn from(value: $t) -> Self {
                    XPathObject::Number(value as f64)
                }
            }
        )*
    };
}
impl_number_to_xpath_object!(
    i8, i16, i32, i64, i128, isize, u8, u16, u32, u64, u128, usize, f32, f64
);

macro_rules! impl_string_to_xpath_object {
    ( $( $t:ty ),* ) => {
        $(
            impl From<$t> for XPathObject {
                fn from(value: $t) -> Self {
                    let s: &str = value.as_ref();
                    XPathObject::String(s.into())
                }
            }
        )*
    };
}
impl_string_to_xpath_object!(
    &str,
    String,
    Box<str>,
    std::rc::Rc<str>,
    std::sync::Arc<str>,
    std::borrow::Cow<'_, str>
);

impl From<bool> for XPathObject {
    fn from(value: bool) -> Self {
        XPathObject::Boolean(value)
    }
}

impl From<XPathNodeSet> for XPathObject {
    fn from(value: XPathNodeSet) -> Self {
        XPathObject::NodeSet(value)
    }
}

macro_rules! impl_node_to_xpath_object {
    ( $( $t:ty ),* ) => {
        $(
            impl From<$t> for XPathObject {
                fn from(value: $t) -> Self {
                    let mut nodeset = XPathNodeSet::default();
                    nodeset.push(value);
                    XPathObject::NodeSet(nodeset)
                }
            }
        )*
    };
}

impl_node_to_xpath_object!(
    Document,
    Element,
    Attribute,
    Namespace,
    ProcessingInstruction,
    Comment,
    Text,
    CDATASection
);

/// XPath node-set defined in [XPath 1.0](https://www.w3.org/TR/1999/REC-xpath-19991116/).
#[derive(Clone, Default)]
pub struct XPathNodeSet {
    nodes: Vec<Node<dyn NodeSpec>>,
}

impl XPathNodeSet {
    /// The length of this node-set.
    pub fn len(&self) -> usize {
        self.nodes.len()
    }

    /// Check if this node-set is empty or not.
    pub fn is_empty(&self) -> bool {
        self.nodes.is_empty()
    }

    /// Generate an iterator to scan all nodes in this node-set.
    pub fn iter(&self) -> impl Iterator<Item = Node<dyn NodeSpec>> + '_ {
        self.nodes.iter().cloned()
    }

    /// Get the first node in this node-set.
    ///
    /// # Note
    /// In XPath 1.0, a node set is an unordered set; therefore,
    /// it is not the first node in any meaningful order.
    pub fn first(&self) -> Option<&Node<dyn NodeSpec>> {
        self.nodes.first()
    }

    /// Get the last node in this node-set.
    ///
    /// # Note
    /// In XPath 1.0, a node set is an unordered set; therefore,
    /// it is not the last node in any meaningful order.
    pub fn last(&self) -> Option<&Node<dyn NodeSpec>> {
        self.nodes.last()
    }

    /// Check whether `node` is included in this node-set.
    ///
    /// The check is performed based on identity, not equality.
    pub fn contains(&self, node: impl Into<Node<dyn NodeSpec>>) -> bool {
        let node: Node<dyn NodeSpec> = node.into();
        self.iter().any(|n| node.is_same_node(n))
    }

    pub(crate) fn push(&mut self, node: impl Into<Node<dyn NodeSpec>>) {
        let node: Node<dyn NodeSpec> = node.into();
        if self.nodes.iter().any(|n| node.is_same_node(n)) {
            return;
        }
        self.nodes.push(node);
    }

    /// Clear all node-set elements.
    pub fn clear(&mut self) {
        self.nodes.clear();
    }

    pub(crate) fn sort(&mut self) {
        self.nodes
            .sort_unstable_by(|l, r| l.compare_document_order(r));
    }

    /// Returns the union of node-sets.
    ///
    /// Node duplication checks are based on identity, not equality.
    pub fn union(&self, other: &Self) -> Self {
        let mut ret = self.clone();
        for node in other.iter() {
            ret.push(node);
        }
        ret.sort();
        ret
    }

    /// Returns the difference of node-sets.
    ///
    /// Node duplication checks are based on identity, not equality.
    pub fn difference(&self, other: &Self) -> Self {
        let mut ret = Self::default();
        for node in other.iter() {
            if !self.contains(&node) {
                ret.push(node);
            }
        }
        for node in self.iter() {
            if !other.contains(&node) {
                ret.push(node);
            }
        }
        ret.sort();
        ret
    }

    /// Returns the intersection of node-sets.
    ///
    /// Node duplication checks are based on identity, not equality.
    pub fn intersection(&self, other: &Self) -> Self {
        let mut ret = Self::default();
        for node in other.iter() {
            if self.contains(&node) {
                ret.push(node);
            }
        }
        ret.sort();
        ret
    }
}

impl From<XPathNodeSet> for Vec<Node<dyn NodeSpec>> {
    fn from(value: XPathNodeSet) -> Self {
        value.nodes
    }
}

impl FromIterator<Node<dyn NodeSpec>> for XPathNodeSet {
    fn from_iter<T: IntoIterator<Item = Node<dyn NodeSpec>>>(iter: T) -> Self {
        let mut nodes = iter.into_iter().collect::<Vec<_>>();
        nodes.sort_unstable_by_key(|n| n.generate_id());
        nodes.dedup_by_key(|n| n.generate_id());
        nodes.sort_unstable_by(|l, r| l.compare_document_order(r));
        Self { nodes }
    }
}

impl IntoIterator for XPathNodeSet {
    type Item = Node<dyn NodeSpec>;
    type IntoIter = std::vec::IntoIter<Self::Item>;

    fn into_iter(self) -> Self::IntoIter {
        self.nodes.into_iter()
    }
}

impl<'a> IntoIterator for &'a XPathNodeSet {
    type Item = &'a Node<dyn NodeSpec>;
    type IntoIter = std::slice::Iter<'a, Node<dyn NodeSpec>>;

    fn into_iter(self) -> Self::IntoIter {
        self.nodes.iter()
    }
}

impl std::ops::Index<usize> for XPathNodeSet {
    type Output = Node<dyn NodeSpec>;

    fn index(&self, index: usize) -> &Self::Output {
        &self.nodes[index]
    }
}

#[derive(Default, Clone)]
struct VariableSet {
    map: HashMap<(Option<Cow<'static, str>>, Cow<'static, str>), XPathObject>,
}

impl VariableSet {
    fn get(&self, namespace_name: Option<&str>, name: &str) -> Result<XPathObject, XPathError> {
        self.map
            .get(&(namespace_name.map(From::from), Cow::Borrowed(name)))
            .cloned()
            .ok_or(XPathError::UnresolvableVariableName)
    }

    fn insert(
        &mut self,
        namespace_name: Option<&str>,
        name: &str,
        object: XPathObject,
    ) -> Option<XPathObject> {
        self.map.insert(
            (
                namespace_name.map(ToOwned::to_owned).map(Cow::Owned),
                Cow::Owned(name.to_owned()),
            ),
            object,
        )
    }
}

#[derive(Clone)]
struct NamespaceSet {
    // (prefix, namespace name)
    prefix_map: HashMap<Cow<'static, str>, Cow<'static, str>>,
}

impl NamespaceSet {
    fn get(&self, prefix: Option<&str>) -> Option<&str> {
        let prefix = prefix.unwrap_or("");
        self.prefix_map
            .get(prefix)
            .map(|namespace_name| namespace_name.as_ref())
    }

    fn insert(&mut self, prefix: &str, namespace_name: &str) -> Result<(), XPathError> {
        if !prefix.is_empty() && !XMLVersion::default().validate_ncname(prefix) {
            return Err(XPathError::InvalidNamespacePrefix);
        }
        self.prefix_map.insert(
            Cow::Owned(prefix.to_owned()),
            Cow::Owned(namespace_name.to_owned()),
        );
        Ok(())
    }
}

impl Default for NamespaceSet {
    fn default() -> Self {
        Self {
            prefix_map: HashMap::from([
                (Cow::Borrowed("xml"), Cow::Borrowed(XML_XML_NAMESPACE)),
                (Cow::Borrowed("xmlns"), Cow::Borrowed(XML_NS_NAMESPACE)),
            ]),
        }
    }
}

/// XPath compile error.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum XPathCompileError {
    ExpressionNotTerminated,
    InvalidAbsoluteLocationPath,
    InvalidNodeTest,
    InvalidPredicate,
    InvalidFunctionCall,
    InvalidFunctionName,
    InvalidOperator,
    InvalidPrimaryExpr,
    InvalidLiteral,
    InvalidNumber,
    InvalidVariableReference,
    InvalidNCName,
    InvalidQName,
    UnknownError,
}

impl std::fmt::Display for XPathCompileError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{self:?}")
    }
}

impl std::error::Error for XPathCompileError {}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Axis {
    Ancestor,
    AncestorOrSelf,
    Attribute,
    Child,
    Descendant,
    DescendantOrSelf,
    Following,
    FollowingSibling,
    Namespace,
    Parent,
    Preceding,
    PrecedingSibling,
    SelfNode,
}

#[derive(Debug)]
enum NodeTest {
    Any,
    AnyLocalName(Box<str>),
    QName(Box<str>),
    Comment,
    Text,
    ProcessingInstruction(Option<Box<str>>),
    Node,
}

impl NodeTest {
    fn verify_node_type(&self, node_type: NodeType) -> bool {
        use NodeType::*;

        matches!(
            node_type,
            Document
                | Element
                | Attribute
                | Namespace
                | ProcessingInstruction
                | Comment
                | Text
                | CDATASection
        )
    }

    fn match_node(
        &self,
        node: &Node<dyn NodeSpec>,
        principal_node_type: NodeType,
        namespace_set: &NamespaceSet,
    ) -> bool {
        assert!(matches!(
            principal_node_type,
            NodeType::Attribute | NodeType::Element | NodeType::Namespace
        ));
        if !self.verify_node_type(node.node_type()) {
            return false;
        }
        match node.downcast() {
            NodeKind::Document(_) => self.match_document(),
            NodeKind::Element(element) => self.match_element(
                &element,
                matches!(principal_node_type, NodeType::Element),
                namespace_set,
            ),
            NodeKind::Attribute(attribute) => self.match_attribute(
                &attribute,
                matches!(principal_node_type, NodeType::Attribute),
                namespace_set,
            ),
            NodeKind::Namespace(namespace) => self.match_namespace(
                &namespace,
                matches!(principal_node_type, NodeType::Namespace),
            ),
            NodeKind::ProcessingInstruction(pi) => self.match_processing_instruction(&pi),
            NodeKind::Comment(_) => self.match_comment(),
            NodeKind::Text(_) | NodeKind::CDATASection(_) => self.match_text(),
            _ => false,
        }
    }

    fn match_document(&self) -> bool {
        matches!(self, NodeTest::Node)
    }

    fn match_element(
        &self,
        element: &Element,
        principal: bool,
        namespace_set: &NamespaceSet,
    ) -> bool {
        match self {
            NodeTest::Any => principal,
            NodeTest::Node => true,
            NodeTest::AnyLocalName(prefix) => {
                principal
                    && namespace_set
                        .get(Some(prefix))
                        .is_some_and(|ns| Some(ns) == element.namespace_name().as_deref())
            }
            NodeTest::QName(qname) => {
                if !principal {
                    return false;
                }
                if let Some((prefix, local_name)) = qname.split_once(':') {
                    namespace_set
                        .get(Some(prefix))
                        .is_some_and(|namespace_name| {
                            element.namespace_name().as_deref() == Some(namespace_name)
                                && local_name == element.local_name().as_ref()
                        })
                } else {
                    qname.as_ref() == element.name().as_ref() && element.namespace_name().is_none()
                }
            }
            NodeTest::Comment | NodeTest::ProcessingInstruction(_) | NodeTest::Text => false,
        }
    }

    fn match_attribute(
        &self,
        attribute: &Attribute,
        principal: bool,
        namespace_set: &NamespaceSet,
    ) -> bool {
        match self {
            NodeTest::Any => principal,
            NodeTest::Node => true,
            NodeTest::AnyLocalName(prefix) => {
                principal
                    && namespace_set
                        .get(Some(prefix))
                        .is_some_and(|ns| Some(ns) == attribute.namespace_name().as_deref())
            }
            NodeTest::QName(qname) => {
                if !principal {
                    return false;
                }
                if let Some((prefix, local_name)) = qname.split_once(':') {
                    namespace_set
                        .get(Some(prefix))
                        .is_some_and(|namespace_name| {
                            attribute.namespace_name().as_deref() == Some(namespace_name)
                                && local_name == attribute.local_name().as_ref()
                        })
                } else {
                    qname.as_ref() == attribute.name().as_ref()
                        && attribute.namespace_name().is_none()
                }
            }
            NodeTest::Comment | NodeTest::ProcessingInstruction(_) | NodeTest::Text => false,
        }
    }

    fn match_namespace(&self, namespace: &Namespace, principal: bool) -> bool {
        match self {
            NodeTest::Any => principal,
            NodeTest::Node => true,
            NodeTest::QName(name) | NodeTest::AnyLocalName(name) => {
                principal && name.as_ref() == namespace.prefix().as_deref().unwrap_or_default()
            }
            NodeTest::Comment | NodeTest::ProcessingInstruction(_) | NodeTest::Text => false,
        }
    }

    fn match_processing_instruction(&self, pi: &ProcessingInstruction) -> bool {
        match self {
            NodeTest::Node => true,
            NodeTest::ProcessingInstruction(literal) => literal
                .as_deref()
                .is_none_or(|literal| literal == pi.target().as_ref()),
            NodeTest::QName(_)
            | NodeTest::AnyLocalName(_)
            | NodeTest::Any
            | NodeTest::Comment
            | NodeTest::Text => false,
        }
    }

    fn match_comment(&self) -> bool {
        matches!(self, NodeTest::Comment | NodeTest::Node)
    }

    fn match_text(&self) -> bool {
        matches!(self, NodeTest::Text | NodeTest::Node)
    }
}

#[derive(Debug, Clone)]
enum XPathSyntaxTree {
    Union(usize, usize),
    Slash(usize, usize),
    LocationPathRoot,
    Step {
        first: bool,
        axis: Axis,
        node_test: Arc<NodeTest>,
        predicate: usize,
    },
    Predicate {
        expression: usize,
        next: usize,
    },
    FilterExpr {
        expression: usize,
        predicate: usize,
    },
    FunctionCall {
        name: Box<str>,
        arguments: Vec<usize>,
    },
    Equal(usize, usize),
    NotEqual(usize, usize),
    Less(usize, usize),
    LessOrEqual(usize, usize),
    Greater(usize, usize),
    GreaterOrEqual(usize, usize),
    And(usize, usize),
    Or(usize, usize),
    Addition(usize, usize),
    Subtraction(usize, usize),
    Multiplication(usize, usize),
    Division(usize, usize),
    Remainder(usize, usize),
    Negation(usize),
    Literal(Box<str>),
    Number(f64),
    VariableReference(Box<str>),
}

impl Node<dyn NodeSpec> {
    fn xpath_string_value(&self) -> String {
        match self.downcast() {
            NodeKind::Document(document) => document.xpath_string_value(),
            NodeKind::Element(element) => element.xpath_string_value(),
            NodeKind::Attribute(attribute) => attribute.xpath_string_value(),
            NodeKind::Namespace(namespace) => namespace.xpath_string_value(),
            NodeKind::ProcessingInstruction(pi) => pi.xpath_string_value(),
            NodeKind::Comment(comment) => comment.xpath_string_value(),
            NodeKind::Text(text) => text.xpath_string_value(),
            _ => unimplemented!(),
        }
    }
}

impl Document {
    fn xpath_string_value(&self) -> String {
        let mut buf = String::new();
        let mut children = self.first_child();
        while let Some(child) = children {
            if let Some(element) = child.as_element() {
                buf.push_str(&element.xpath_string_value());
            }
            children = child.next_sibling();
        }
        buf
    }
}

impl Element {
    fn xpath_string_value(&self) -> String {
        let mut buf = String::new();
        let mut children = self.first_child();
        while let Some(child) = children {
            match child.downcast() {
                NodeKind::Text(text) => buf.push_str(&text.data()),
                NodeKind::CDATASection(cdata) => buf.push_str(&cdata.data()),
                _ => {}
            }

            if let Some(first) = child.first_child() {
                children = Some(first);
            } else if let Some(next) = child.next_sibling() {
                children = Some(next);
            } else {
                children = None;
                let mut par = child.parent_node();
                while let Some(now) = par {
                    if self.is_same_node(&now) {
                        break;
                    }
                    if let Some(next) = now.next_sibling() {
                        children = Some(next);
                        break;
                    }
                    par = now.parent_node();
                }
            }
        }
        buf
    }
}

impl Attribute {
    fn xpath_string_value(&self) -> String {
        self.value()
    }
}

impl Namespace {
    fn xpath_string_value(&self) -> String {
        self.namespace_name().to_string()
    }
}

impl ProcessingInstruction {
    fn xpath_string_value(&self) -> String {
        self.data().map(|data| data.to_string()).unwrap_or_default()
    }
}

impl Comment {
    fn xpath_string_value(&self) -> String {
        self.data().to_string()
    }
}

impl Text {
    fn xpath_string_value(&self) -> String {
        self.data().to_string()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn digit_compile_tests() {
        const DOCUMENT: &str = "<doc/>";
        let mut reader = XMLReader::builder()
            .set_handler(TreeBuildHandler::default())
            .build();
        reader.parse_str(DOCUMENT, None).unwrap();
        let doc = reader.handler.document;

        let mut expr = compile(".5").unwrap();
        let ret = expr.evaluate(&doc).unwrap().as_number().unwrap();
        assert_eq!(ret, 0.5);

        let mut expr = compile("string(.5)").unwrap();
        let ret = expr.evaluate(&doc).unwrap().as_string().unwrap();
        assert_eq!(&*ret, "0.5");
    }

    #[test]
    fn element_context_node_tests() {
        const DOCUMENT: &str = r#"<doc>
            <ch1>ch1-1</ch1>
            <ch1>ch1-2</ch1>
            <ch2>ch2-1</ch2>
            <ch2>ch2-2</ch2>
            <ch3><gch3>gch3</gch3></ch3>
        </doc>"#;

        let mut reader = XMLReader::builder()
            .set_handler(TreeBuildHandler::default())
            .build();
        reader.parse_str(DOCUMENT, None).unwrap();
        let document = reader.handler.document;

        let ch1_1 = evaluate("/doc/ch1[1]", document.clone())
            .unwrap()
            .as_nodeset()
            .unwrap()[0]
            .clone();
        assert_eq!(ch1_1.text_content(), "ch1-1");

        let ch1_2 = evaluate("./parent::*/ch1[2]", ch1_1.clone())
            .unwrap()
            .as_nodeset()
            .unwrap()[0]
            .clone();
        assert_eq!(ch1_2.text_content(), "ch1-2");

        let ch2_1 = evaluate("./following::*[.='ch2-1']", ch1_1.clone())
            .unwrap()
            .as_nodeset()
            .unwrap()[0]
            .clone();
        assert_eq!(ch2_1.text_content(), "ch2-1");

        let ch2_1 = evaluate("./following::*[.='gch3']", ch1_1.clone())
            .unwrap()
            .as_nodeset()
            .unwrap()[0]
            .clone();
        assert_eq!(ch2_1.text_content(), "gch3");
    }

    #[test]
    fn comment_context_node_tests() {
        const DOCUMENT: &str = r#"<doc>
            <ch1>ch1-1</ch1>
            <ch1>ch1-2</ch1>
            <!--comment-->
            <ch2>ch2-1</ch2>
            <ch2>ch2-2</ch2>
            <ch3><gch3>gch3</gch3></ch3>
        </doc>"#;

        let mut reader = XMLReader::builder()
            .set_handler(TreeBuildHandler::default())
            .build();
        reader.parse_str(DOCUMENT, None).unwrap();
        let document = reader.handler.document;

        let comment = evaluate("//comment()", document.clone())
            .unwrap()
            .as_nodeset()
            .unwrap()[0]
            .clone();
        assert_eq!(comment.text_content(), "comment");

        let ch1_2 = evaluate("./preceding::*[1]", comment.clone())
            .unwrap()
            .as_nodeset()
            .unwrap()[0]
            .clone();
        assert_eq!(ch1_2.text_content(), "ch1-2");

        let ch2_1 = evaluate("./following::*[.='ch2-1']", comment.clone())
            .unwrap()
            .as_nodeset()
            .unwrap()[0]
            .clone();
        assert_eq!(ch2_1.text_content(), "ch2-1");

        let ch2_1 = evaluate("./following::*[.='gch3']", comment.clone())
            .unwrap()
            .as_nodeset()
            .unwrap()[0]
            .clone();
        assert_eq!(ch2_1.text_content(), "gch3");
    }

    #[test]
    fn namespace_context_node_tests() {
        // resources/XSLT-testsuite-04/TESTS/Xalan_Conformance_Tests/namespace/namespace33.xml
        const DOC: &str = r#"<?xml version="1.0"?>
        <docs>
          <doc xmlns:ext="http://somebody.elses.extension">
            <section xmlns:foo="http://foo.com">
              <inner xmlns:whiz="http://whiz.com/special/page"/>
            </section>
          </doc>
        </docs>"#;
        let mut reader = XMLReader::builder()
            .set_handler(TreeBuildHandler::default())
            .build();
        reader.parse_str(DOC, None).unwrap();

        let doc = reader.handler.document;
        let inner = doc.xpath("//inner[1]").unwrap().as_nodeset().unwrap()[0]
            .as_element()
            .unwrap();
        assert_eq!(&*inner.name(), "inner");

        let ns = inner.xpath("namespace::*").unwrap().as_nodeset().unwrap();
        assert_eq!(ns.len(), 4);
        let mut ns = ns
            .into_iter()
            .map(|ns| ns.as_namespace().unwrap())
            .collect::<Vec<_>>();
        ns.sort_by_key(|ns| ns.namespace_name());

        assert_eq!(&*ns[0].namespace_name(), "http://foo.com");
        assert_eq!(&*ns[1].namespace_name(), "http://somebody.elses.extension");
        assert_eq!(&*ns[2].namespace_name(), "http://whiz.com/special/page");
        assert_eq!(&*ns[3].namespace_name(), XML_XML_NAMESPACE);

        assert_eq!(
            &*ns[0]
                .xpath("namespace-uri(.)")
                .unwrap()
                .as_string()
                .unwrap(),
            ""
        );
        assert_eq!(
            &*ns[0].xpath("string()").unwrap().as_string().unwrap(),
            "http://foo.com"
        );

        let ns = inner
            .xpath("namespace::whiz")
            .unwrap()
            .as_nodeset()
            .unwrap();
        assert_eq!(
            ns.len(),
            1,
            "{:?}",
            ns.into_iter()
                .filter_map(|ns| ns.as_namespace())
                .map(|ns| (ns.namespace_name(), ns.prefix()))
                .collect::<Vec<_>>()
        );
    }

    #[test]
    fn attribute_context_node_tests() {
        // resources/XSLT-testsuite-04/TESTS/Xalan_Conformance_Tests/axes/axes130.xsl
        // resources/XSLT-testsuite-04/TESTS/Xalan_Conformance_Tests/axes/axes130.xml
        // resources/XSLT-testsuite-04/TESTS/Xalan_Conformance_Tests/REF_OUT/axes/axes130.out
        const DOC: &str = r#"<north><center center-attr="here"><south/></center></north>"#;
        let mut reader = XMLReader::builder()
            .set_handler(TreeBuildHandler::default())
            .build();
        reader.parse_str(DOC, None).unwrap();

        let doc = reader.handler.document;
        let att = doc.xpath("//@center-attr").unwrap().as_nodeset().unwrap()[0]
            .as_attribute()
            .unwrap();
        assert_eq!(att.name().as_ref(), "center-attr");

        assert!(
            !att.xpath("self::node()")
                .unwrap()
                .as_nodeset()
                .unwrap()
                .is_empty()
        );
        assert!(
            att.xpath("self::*")
                .unwrap()
                .as_nodeset()
                .unwrap()
                .is_empty()
        );
        assert!(
            att.xpath("self::text()")
                .unwrap()
                .as_nodeset()
                .unwrap()
                .is_empty()
        );
        assert!(
            att.xpath("self::center-attr")
                .unwrap()
                .as_nodeset()
                .unwrap()
                .is_empty()
        );
    }

    #[test]
    fn namespace_binding_tests() {
        const XML: &str = r#"<bookstore xmlns="http://myother.com"><book xmlns:my="http://my.com"><my:title>t</my:title></book></bookstore>"#;

        fn execute(expr: &str, ctx: &Node<dyn NodeSpec>, find: &Node<dyn NodeSpec>) {
            eprintln!("expr: {expr}, ctx: {}", ctx.as_element().unwrap().name());
            let mut exp = compile(expr).unwrap();
            exp.add_namespace("my", "http://my.com").unwrap();
            let obj = exp.evaluate(ctx).unwrap().as_nodeset().unwrap();
            assert!(obj.contains(find));
        }

        let mut reader = XMLReader::builder()
            .set_handler(TreeBuildHandler::default())
            .build();
        reader.parse_str(XML, None).unwrap();
        let doc = reader.handler.document;
        let root = doc.document_element().unwrap();

        let book = root.first_child().unwrap(); // my:book
        assert_eq!(book.node_type(), NodeType::Element);
        assert_eq!(&*book.as_element().unwrap().local_name(), "book");
        let title = book.first_child().unwrap(); // my:title
        assert_eq!(title.node_type(), NodeType::Element);
        assert_eq!(&*title.as_element().unwrap().local_name(), "title");

        execute("my:*", &book, &title);
        execute("self::*", &book, &book);
        execute("*", &book, &title);

        execute("self::my:title", &title, &title);
        execute("self::my:*", &title, &title);
        execute("self::*[namespace-uri()='http://my.com']", &title, &title);
    }
}
