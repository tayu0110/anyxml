use std::{
    cell::RefCell,
    rc::{Rc, Weak},
};

use crate::{
    sax::{AttributeType, ContentSpec, DefaultDecl},
    tree::{
        AttlistDecl, CDATASection, Comment, DocumentFragment, DocumentType, Element, ElementDecl,
        EntityDecl, EntityReference, NodeType, NotationDecl, ProcessingInstruction, Text,
        XMLTreeError,
        convert::NodeKind,
        document_fragment::DocumentFragmentSpec,
        document_type::DocumentTypeSpec,
        element::ElementSpec,
        node::{InternalNodeSpec, Node, NodeCore, NodeSpec},
    },
    uri::{URIStr, URIString},
};

/// Document node spec.
pub struct DocumentSpec {
    first_child: Option<Rc<RefCell<NodeCore<dyn NodeSpec>>>>,
    last_child: Option<Rc<RefCell<NodeCore<dyn NodeSpec>>>>,

    document_element: Option<Rc<RefCell<NodeCore<ElementSpec>>>>,
    document_type: Option<Rc<RefCell<NodeCore<DocumentTypeSpec>>>>,

    version: Option<Rc<str>>,
    encoding: Option<Rc<str>>,
    standalone: Option<bool>,
    base_uri: Rc<URIStr>,

    /// `true` if the document order for all nodes is cached;  \
    /// `false` if it is not cached or if the cache is corrupted.
    order_cached: bool,
}

impl NodeSpec for DocumentSpec {
    fn node_type(&self) -> NodeType {
        NodeType::Document
    }

    fn first_child(&self) -> Option<Rc<RefCell<NodeCore<dyn NodeSpec>>>> {
        self.first_child.clone()
    }

    fn last_child(&self) -> Option<Rc<RefCell<NodeCore<dyn NodeSpec>>>> {
        self.last_child.clone()
    }
}

impl InternalNodeSpec for DocumentSpec {
    fn set_first_child(&mut self, new: Rc<RefCell<NodeCore<dyn NodeSpec>>>) {
        self.first_child = Some(new);
    }
    fn unset_first_child(&mut self) {
        self.first_child = None;
    }

    fn set_last_child(&mut self, new: Rc<RefCell<NodeCore<dyn NodeSpec>>>) {
        self.last_child = Some(new);
    }
    fn unset_last_child(&mut self) {
        self.last_child = None;
    }

    fn pre_child_removal(&mut self, removed_child: Node<dyn NodeSpec>) -> Result<(), XMLTreeError> {
        match removed_child.node_type() {
            NodeType::Element => {
                self.document_element = None;
            }
            NodeType::DocumentType => {
                self.document_type = None;
            }
            _ => {}
        }
        Ok(())
    }

    fn pre_child_insertion(
        &self,
        inserted_child: Node<dyn NodeSpec>,
        mut preceding_node: Option<Node<dyn NodeSpec>>,
    ) -> Result<(), XMLTreeError> {
        match inserted_child.node_type() {
            NodeType::DocumentType => {
                if self.document_type.is_some() {
                    return Err(XMLTreeError::MultipleDocumentType);
                }
                if self.document_element.is_some() {
                    while let Some(now) = preceding_node {
                        if matches!(now.node_type(), NodeType::Element) {
                            return Err(XMLTreeError::UnacceptableHorizontality);
                        }
                        preceding_node = now.previous_sibling();
                    }
                }
            }
            NodeType::Element => {
                if self.document_element.is_some() {
                    return Err(XMLTreeError::MultipleDocumentElement);
                }
                if self.document_type.is_some() {
                    while let Some(now) = preceding_node.as_ref() {
                        if matches!(now.node_type(), NodeType::DocumentType) {
                            break;
                        }
                        preceding_node = now.previous_sibling();
                    }

                    if preceding_node.is_none() {
                        return Err(XMLTreeError::UnacceptableHorizontality);
                    }
                }
            }
            NodeType::Comment | NodeType::ProcessingInstruction => {}
            _ => return Err(XMLTreeError::UnacceptableHierarchy),
        }
        Ok(())
    }

    fn post_child_insertion(&mut self, inserted_child: Node<dyn NodeSpec>) {
        match inserted_child.downcast() {
            NodeKind::DocumentType(doctype) => {
                self.document_type = Some(doctype.core);
            }
            NodeKind::Element(element) => {
                self.document_element = Some(element.core);
            }
            _ => {}
        }
    }
}

/// The root node of the document tree that represents the XML document itself.
///
/// It mostly covers the information provided by the "Document Information Item"
/// in the [XML Infoset](https://www.w3.org/TR/xml-infoset/).
///
/// # Reference
/// [2.1. The Document Information Item](https://www.w3.org/TR/xml-infoset/#infoitem.document)
pub type Document = Node<DocumentSpec>;

impl Document {
    /// Create new [`Document`] node.
    pub fn new() -> Self {
        let weak: Weak<RefCell<NodeCore<DocumentFragmentSpec>>> = Weak::new();
        let rc = Rc::new(RefCell::new(NodeCore {
            parent_node: weak.clone(),
            previous_sibling: weak.clone(),
            next_sibling: None,
            line: 0,
            column: 0,
            spec: DocumentSpec {
                first_child: None,
                last_child: None,
                document_element: None,
                document_type: None,
                version: None,
                encoding: None,
                standalone: None,
                base_uri: URIString::parse_file_path(std::env::current_dir().unwrap_or_default())
                    .unwrap_or_else(|_| URIString::parse("file:///").unwrap())
                    .resolve(&URIString::parse("document.xml").unwrap())
                    .into(),
                order_cached: false,
            },
        }));

        Self {
            core: rc.clone(),
            owner_document: rc.clone(),
        }
    }

    /// Create [`DocumentType`] node.
    pub fn create_document_type(
        &self,
        name: impl Into<Rc<str>>,
        system_id: Option<Rc<URIStr>>,
        public_id: Option<Rc<str>>,
    ) -> Result<DocumentType, XMLTreeError> {
        DocumentType::new(name.into(), system_id, public_id, self.clone())
    }

    /// Create [`Element`] node.
    pub fn create_element(
        &self,
        qname: impl Into<Rc<str>>,
        namespace_name: Option<Rc<str>>,
    ) -> Result<Element, XMLTreeError> {
        Element::new(qname.into(), namespace_name, self.clone())
    }

    /// Create [`Text`] node.
    pub fn create_text(&self, data: impl Into<String>) -> Result<Text, XMLTreeError> {
        Text::new(data.into(), self.clone())
    }

    /// Create [`CDATASection`] node.
    pub fn create_cdata_section(
        &self,
        data: impl Into<String>,
    ) -> Result<CDATASection, XMLTreeError> {
        CDATASection::new(data.into(), self.clone())
    }

    /// Create [`Comment`] node.
    pub fn create_comment(&self, data: impl Into<String>) -> Result<Comment, XMLTreeError> {
        Comment::new(data.into(), self.clone())
    }

    /// Create [`ProcessingInstruction`] node.
    pub fn create_processing_instruction(
        &self,
        target: impl Into<Rc<str>>,
        data: Option<Rc<str>>,
    ) -> Result<ProcessingInstruction, XMLTreeError> {
        ProcessingInstruction::new(target.into(), data, self.clone())
    }

    /// Create [`EntityReference`] node.
    pub fn create_entity_reference(&self, name: impl Into<Rc<str>>) -> EntityReference {
        // TODO: try to expand contents
        EntityReference::new(name.into(), self.clone())
    }

    /// Create [`DocumentFragment`] node.
    pub fn create_document_fragment(&self) -> DocumentFragment {
        DocumentFragment::new(self.clone())
    }

    /// Create [`AttlistDecl`] node.
    pub fn create_attlist_decl(
        &self,
        elem_name: impl Into<Rc<str>>,
        attr_name: impl Into<Rc<str>>,
        attr_type: AttributeType,
        default_decl: DefaultDecl,
    ) -> Result<AttlistDecl, XMLTreeError> {
        AttlistDecl::new(
            elem_name.into(),
            attr_name.into(),
            attr_type,
            default_decl,
            self.clone(),
        )
    }

    /// Create [`ElementDecl`] node.
    pub fn create_element_decl(
        &self,
        name: impl Into<Rc<str>>,
        content_spec: ContentSpec,
    ) -> Result<ElementDecl, XMLTreeError> {
        ElementDecl::new(name.into(), content_spec, self.clone())
    }

    /// Create [`EntityDecl`] node.
    pub fn create_internal_entity_decl(
        &self,
        name: impl Into<Rc<str>>,
        value: impl Into<Rc<str>>,
    ) -> Result<EntityDecl, XMLTreeError> {
        EntityDecl::new_internal_entity_decl(name.into(), value.into(), self.clone())
    }

    /// Create [`EntityDecl`] node.
    pub fn create_external_entity_decl(
        &self,
        name: impl Into<Rc<str>>,
        system_id: impl Into<Rc<URIStr>>,
        public_id: Option<Rc<str>>,
    ) -> Result<EntityDecl, XMLTreeError> {
        EntityDecl::new_external_entity_decl(name.into(), system_id.into(), public_id, self.clone())
    }

    /// Create [`EntityDecl`] node.
    pub fn create_unparsed_entity_decl(
        &self,
        name: impl Into<Rc<str>>,
        system_id: impl Into<Rc<URIStr>>,
        public_id: Option<Rc<str>>,
        notation_name: impl Into<Rc<str>>,
    ) -> Result<EntityDecl, XMLTreeError> {
        EntityDecl::new_unparsed_entity_decl(
            name.into(),
            system_id.into(),
            public_id,
            notation_name.into(),
            self.clone(),
        )
    }

    /// Create [`NotationDecl`] node.
    pub fn create_notation_decl(
        &self,
        name: impl Into<Rc<str>>,
        system_id: Option<Rc<URIStr>>,
        public_id: Option<Rc<str>>,
    ) -> Result<NotationDecl, XMLTreeError> {
        NotationDecl::new(name.into(), system_id, public_id, self.clone())
    }

    /// Returns the document element. If no document element exists, return [`None`].
    pub fn document_element(&self) -> Option<Element> {
        self.core
            .borrow()
            .spec
            .document_element
            .clone()
            .map(|core| Element {
                core,
                owner_document: self.owner_document.clone(),
            })
    }

    /// Returns the document type. If no document type exists, return [`None`].
    pub fn document_type(&self) -> Option<DocumentType> {
        self.core
            .borrow()
            .spec
            .document_type
            .clone()
            .map(|core| DocumentType {
                core,
                owner_document: self.owner_document.clone(),
            })
    }

    /// If XML declaration is present, return the version specified in the declaration.  \
    /// Otherwise, return [`None`].
    pub fn version(&self) -> Option<Rc<str>> {
        self.core.borrow().spec.version.clone()
    }

    /// Set or unset XML version of this document.
    pub fn set_version(&mut self, version: Option<&str>) {
        self.core.borrow_mut().spec.version = version.map(|version| version.into());
    }

    /// If XML declaration is present and it has the encoding declaration,
    /// return the encoding specified in the declaration.  \
    /// Otherwise, return [`None`].
    pub fn encoding(&self) -> Option<Rc<str>> {
        self.core.borrow().spec.encoding.clone()
    }

    /// Set or unset the encoding of this document.
    pub fn set_encoding(&mut self, encoding: Option<&str>) {
        self.core.borrow_mut().spec.encoding = encoding.map(|encoding| encoding.into());
    }

    /// If XML declaration is present and it has the standalone declaration,
    /// return the boolean value specified in the declaration.  \
    /// Otherwise, return `None`.
    pub fn standalone(&self) -> Option<bool> {
        self.core.borrow().spec.standalone
    }

    /// Set or unset the value of the standalone declaration of this document.
    pub fn set_standalone(&mut self, standalone: Option<bool>) {
        self.core.borrow_mut().spec.standalone = standalone;
    }

    /// Return the base URI of this document.
    ///
    /// # Note
    /// The [`Node::base_uri`] method is common to all node types and,
    /// due to implementation constraints, returns a [`URIString`].  \
    /// URI strings are often short, so performance differences should rarely be noticeable.
    /// However, since no allocation occurs, [`Document::document_base_uri`] might be more efficient.
    pub fn document_base_uri(&self) -> Rc<URIStr> {
        self.core.borrow().spec.base_uri.clone()
    }

    /// Set the base URI for the document.
    ///
    /// The base URI must be an absolute URI.
    pub fn set_document_base_uri(
        &mut self,
        base_uri: impl Into<Rc<URIStr>>,
    ) -> Result<(), XMLTreeError> {
        let base_uri = base_uri.into();
        if !base_uri.is_absolute() {
            return Err(XMLTreeError::BaseURINotAbsolute);
        }

        self.core.borrow_mut().spec.base_uri = base_uri;
        Ok(())
    }

    /// Returns the element with an ID attribute whose attribute value is `id`.
    ///
    /// For invalid XML documents, multiple elements may have the same ID attribute value.  \
    /// In such cases, the earliest element appearing in document order is returned.
    pub fn get_element_by_id(&self, id: &str) -> Option<Element> {
        let mut children = self.document_element().map(Node::<dyn NodeSpec>::from);
        while let Some(child) = children {
            if let Some(element) = child.as_element() {
                for att in element.attributes().filter(|att| att.is_id()) {
                    if att.value() == id {
                        return Some(element);
                    }
                }
            }
            if let Some(first) = child.first_child() {
                children = Some(first);
            } else if let Some(next) = child.next_sibling() {
                children = Some(next);
            } else {
                children = None;
                let mut parent = child.parent_node();
                while let Some(now) = parent {
                    if let Some(next) = now.next_sibling() {
                        children = Some(next);
                        break;
                    }
                    parent = now.parent_node();
                }
            }
        }
        None
    }

    /// Returns the elements whose QName is `qname`.
    pub fn get_elements_by_qname(&self, qname: &str) -> impl Iterator<Item = Element> {
        let mut children = self.document_element().map(Node::<dyn NodeSpec>::from);
        let mut ret = vec![];
        while let Some(child) = children {
            if let Some(element) = child.as_element()
                && element.name().as_ref() == qname
            {
                ret.push(element);
            }
            if let Some(first) = child.first_child() {
                children = Some(first);
            } else if let Some(next) = child.next_sibling() {
                children = Some(next);
            } else {
                children = None;
                let mut parent = child.parent_node();
                while let Some(now) = parent {
                    if let Some(next) = now.next_sibling() {
                        children = Some(next);
                        break;
                    }
                    parent = now.parent_node();
                }
            }
        }
        ret.into_iter()
    }

    /// Returns the elements whose expanded name is {`namespace_name`}`local_name`.
    pub fn get_elements_by_expanded_name(
        &self,
        local_name: &str,
        namespace_name: Option<&str>,
    ) -> impl Iterator<Item = Element> {
        let mut children = self.document_element().map(Node::<dyn NodeSpec>::from);
        let mut ret = vec![];
        while let Some(child) = children {
            if let Some(element) = child.as_element()
                && element.local_name().as_ref() == local_name
                && element.namespace_name().as_deref() == namespace_name
            {
                ret.push(element);
            }
            if let Some(first) = child.first_child() {
                children = Some(first);
            } else if let Some(next) = child.next_sibling() {
                children = Some(next);
            } else {
                children = None;
                let mut parent = child.parent_node();
                while let Some(now) = parent {
                    if let Some(next) = now.next_sibling() {
                        children = Some(next);
                        break;
                    }
                    parent = now.parent_node();
                }
            }
        }
        ret.into_iter()
    }

    /// Create new node and copy internal data to the new node other than pointers to neighbor nodes.
    ///
    /// While [`Clone::clone`] merely copies the pointer, this method copies the internal data
    /// to new memory, creating a completely different node. Comparing the source node and
    /// the new node using [`Node::is_same_node`] will always return `false`.
    pub fn deep_copy(&self) -> Self {
        let order_cached = self.core.borrow().spec.order_cached;
        let mut doc = Node::create_node(
            DocumentSpec {
                first_child: None,
                last_child: None,
                document_element: None,
                document_type: None,
                version: self.version(),
                encoding: self.encoding(),
                standalone: self.standalone(),
                base_uri: self.document_base_uri(),
                order_cached,
            },
            self.owner_document(),
        );
        doc.owner_document = doc.core.clone();
        // Although the cache is invalidated when a node is created,
        // since a simple copy does not corrupt the cache, the original value is restored.
        doc.core.borrow_mut().spec.order_cached = order_cached;
        doc
    }

    /// Perform a deep copy on all descendant nodes and construct a tree with the same structure.
    ///
    /// The link to the parent is not preserved.
    pub fn deep_copy_subtree(&self) -> Result<Self, XMLTreeError> {
        let mut ret = self.deep_copy();
        let mut children = self.first_child();
        while let Some(child) = children {
            children = child.next_sibling();
            ret.append_child(child.deep_copy_subtree()?)?;
        }
        Ok(ret)
    }

    /// Imports a node owned by another document into itself.
    ///
    /// This has no effect on nodes it already owns.
    ///
    /// # Note
    /// If there are other nodes instantiated as `Node` within the subtree to which `node` belongs,
    /// this may cause inconsistent behavior.  \
    /// However, identifying such nodes is impossible under the Tree API specification.
    /// Therefore, using this method safely is the user's responsibility,
    /// and this method must not be exposed.
    pub(crate) fn import_node<Spec: NodeSpec + ?Sized>(&self, mut node: Node<Spec>) -> Node<Spec> {
        node.owner_document = self.core.clone();
        node
    }
    /// Perform a deep copy of the node and replace the node's document node with itself.
    ///
    /// Since [`Node::deep_copy`] and [`Node::deep_copy_subtree`] copy the node as a node
    /// belonging to its own document node, they detect the addition of nodes and disable
    /// the document order cache.  \
    /// This method is intended to prevent that behavior.
    pub fn import_deep_copied_node(
        &self,
        node: Node<dyn NodeSpec>,
    ) -> Result<Node<dyn NodeSpec>, XMLTreeError> {
        let order_cached = node.owner_document().core.borrow_mut().spec.order_cached;
        let ret = node.deep_copy()?;
        node.owner_document().core.borrow_mut().spec.order_cached = order_cached;
        Ok(self.import_node(ret))
    }
    /// Perform a deep copy of the subtree and replace the node's document node with itself.
    ///
    /// The purpose of this method is the same as that of [`Document::import_deep_copied_node`].
    pub fn import_deep_copied_subtree(
        &self,
        node: Node<dyn NodeSpec>,
    ) -> Result<Node<dyn NodeSpec>, XMLTreeError> {
        let order_cached = node.owner_document().core.borrow_mut().spec.order_cached;
        let ret = node.deep_copy_subtree()?;
        node.owner_document().core.borrow_mut().spec.order_cached = order_cached;
        Ok(self.import_node(ret))
    }

    /// Cache the document order between nodes.
    ///
    /// Calling this method speeds up document order comparisons between nodes.  \
    /// The cache is invalidated when a document is modified. In other words, if nodes
    /// are added or removed to the document, it is necessary to call this method again
    /// to utilize the document order cache.  \
    /// Please note that the cache is also invalidated if [`Document`] creates a node,
    /// even if the document node decendants have not been edited.
    pub fn cache_document_order(&mut self) {
        if self.core.borrow_mut().spec.order_cached {
            // The document order is already cached.
            return;
        }

        if let Some(document_element) = self.document_element() {
            let mut order = 1;
            let mut stack = vec![Node::<dyn NodeSpec>::from(document_element)];
            while let Some(mut now) = stack.pop() {
                now.set_document_order(order);
                order += 1;
                let mut children = now.last_child();
                while let Some(ch) = children {
                    children = ch.previous_sibling();
                    stack.push(ch);
                }
            }
            self.core.borrow_mut().spec.order_cached = true;
        }
    }
    pub(crate) fn uncache_document_order(&mut self) {
        self.core.borrow_mut().spec.order_cached = false;
    }
    pub fn is_document_order_cached(&self) -> bool {
        self.core.borrow().spec.order_cached
    }
}

impl Default for Document {
    fn default() -> Self {
        Self::new()
    }
}

impl std::fmt::Display for Document {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let mut top_of_document = true;
        if self.version().is_some() || self.encoding().is_some() || self.standalone().is_some() {
            // Regardless of the original document's encoding, documents output
            // via `std::fmt::Display` are encoded in UTF-8.
            write!(
                f,
                "<?xml version=\"{}\" encoding=\"UTF-8\"",
                self.version().as_deref().unwrap_or("1.0")
            )?;
            if let Some(standalone) = self.standalone() {
                if standalone {
                    write!(f, " standalone=\"yes\"")?;
                } else {
                    write!(f, " standalone=\"no\"")?;
                }
            }
            write!(f, "?>")?;
            top_of_document = false;
        }

        let mut children = self.first_child();
        while let Some(child) = children {
            children = child.next_sibling();
            if !top_of_document {
                writeln!(f)?;
            }
            write!(f, "{}", child)?;
            top_of_document = false;
        }
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn document_element_insertion_test() {
        let mut document = Document::new();
        assert!(document.document_element().is_none());
        assert!(document.first_child().is_none());
        assert!(document.last_child().is_none());
        let mut elem = document.create_element("root", None).unwrap();
        document.append_child(elem.clone()).unwrap();
        assert!(document.document_element().is_some());
        assert!(document.document_element().is_some());
        assert!(document.document_element().is_some());

        let elem2 = document.create_element("root2", None).unwrap();
        assert!(document.append_child(elem2.clone()).is_err());
        assert!(
            document
                .document_element()
                .is_some_and(|elem| elem.name().as_ref() == "root")
        );
        assert!(
            document
                .first_child()
                .is_some_and(|elem| elem.as_element().unwrap().name().as_ref() == "root")
        );
        assert!(
            document
                .last_child()
                .is_some_and(|elem| elem.as_element().unwrap().name().as_ref() == "root")
        );
        assert!(
            elem.parent_node()
                .is_some_and(|doc| matches!(doc.node_type(), NodeType::Document))
        );
        assert!(elem2.parent_node().is_none());

        elem.detach().unwrap();

        assert!(document.document_element().is_none());
        assert!(document.first_child().is_none());
        assert!(document.last_child().is_none());
        assert!(elem.parent_node().is_none());
    }

    #[test]
    fn document_type_insertion_test() {
        let mut document = Document::new();
        let mut doctype = document.create_document_type("root", None, None).unwrap();
        document.append_child(doctype.clone()).unwrap();
        assert!(document.document_type().is_some());
        assert!(
            document.first_child().is_some_and(|doctype| &*doctype
                .as_document_type()
                .unwrap()
                .name()
                == "root")
        );
        assert!(
            document.last_child().is_some_and(|doctype| &*doctype
                .as_document_type()
                .unwrap()
                .name()
                == "root")
        );

        let doctype2 = document.create_document_type("root2", None, None).unwrap();
        assert!(document.append_child(doctype2).is_err());
        assert!(
            document
                .document_type()
                .is_some_and(|doctype| &*doctype.name() == "root")
        );
        assert!(
            document.first_child().is_some_and(|doctype| &*doctype
                .as_document_type()
                .unwrap()
                .name()
                == "root")
        );
        assert!(
            document.last_child().is_some_and(|doctype| &*doctype
                .as_document_type()
                .unwrap()
                .name()
                == "root")
        );

        doctype.detach().unwrap();
        assert!(document.document_type().is_none());
        assert!(document.first_child().is_none());
        assert!(document.last_child().is_none());
        assert!(doctype.parent_node().is_none());
    }

    #[test]
    fn document_element_insertion_before_document_type_test() {
        let mut document = Document::new();
        let mut doctype = document.create_document_type("root", None, None).unwrap();
        let root = document.create_element("root", None).unwrap();
        document.append_child(doctype.clone()).unwrap();
        assert!(doctype.insert_previous_sibling(root.clone()).is_err());

        assert!(document.document_type().is_some());
        assert!(document.document_element().is_none());
        assert!(
            document
                .first_child()
                .is_some_and(|doctype| matches!(doctype.node_type(), NodeType::DocumentType))
        );
        assert!(
            document
                .last_child()
                .is_some_and(|doctype| matches!(doctype.node_type(), NodeType::DocumentType))
        );
        assert!(doctype.parent_node().is_some());
        assert!(doctype.previous_sibling().is_none());
        assert!(root.parent_node().is_none());
        assert!(root.next_sibling().is_none());
    }

    #[test]
    fn document_type_insertion_after_document_element_test() {
        let mut document = Document::new();
        let doctype = document.create_document_type("root", None, None).unwrap();
        let mut root = document.create_element("root", None).unwrap();
        document.append_child(root.clone()).unwrap();
        assert!(root.insert_next_sibling(doctype.clone()).is_err());

        assert!(document.document_type().is_none());
        assert!(document.document_element().is_some());
        assert!(
            document
                .first_child()
                .is_some_and(|root| matches!(root.node_type(), NodeType::Element))
        );
        assert!(
            document
                .last_child()
                .is_some_and(|root| matches!(root.node_type(), NodeType::Element))
        );
        assert!(doctype.parent_node().is_none());
        assert!(doctype.previous_sibling().is_none());
        assert!(root.parent_node().is_some());
        assert!(root.next_sibling().is_none());
    }
}
