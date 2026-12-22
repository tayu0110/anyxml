use std::{collections::HashMap, sync::Arc};

use crate::{
    error::XMLError,
    sax::{Attribute, Attributes, NamespaceStack},
    xsd::{
        Schema, XML_SCHEMA_INSTANCE_NAMESPACE, XSDError,
        parse::{
            AttributeDeclaration, AttributeUse, ComplexTypeDefinition, Compositor, ContentType,
            Occurrence, Particle, ProcessContent, Term, TypeDefinition, ValueConstraint, Wildcard,
        },
    },
};

type PatternId = usize;
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub(super) enum Pattern {
    Empty,
    NotAllowed,
    Text,
    Choice(PatternId, PatternId),
    Interleave(PatternId, PatternId),
    Group(PatternId, PatternId),
    OneOrMore(PatternId),
    Data(Option<Arc<str>>, Arc<str>),
    Element(Option<Arc<str>>, Arc<str>),
    After(PatternId, PatternId),
    Repeat(usize, usize, PatternId),
    Wildcard(Arc<Wildcard>),
}

pub(super) struct Grammar {
    patterns: Vec<Pattern>,
    nullable: Vec<bool>,
    memo: HashMap<Pattern, usize>,
    ns_context: NamespaceStack,
}

impl Grammar {
    pub(super) fn new() -> Self {
        Self {
            patterns: vec![Pattern::Empty, Pattern::NotAllowed, Pattern::Text],
            nullable: vec![true, false, true],
            memo: HashMap::from([
                (Pattern::Empty, 0),
                (Pattern::NotAllowed, 1),
                (Pattern::Text, 2),
            ]),
            ns_context: NamespaceStack::default(),
        }
    }

    fn create_node(&mut self, node: Pattern, nullable: bool) -> PatternId {
        if let Some(&index) = self.memo.get(&node) {
            return index;
        }
        let ret = self.patterns.len();
        self.memo.insert(node.clone(), ret);
        self.patterns.push(node);
        self.nullable.push(nullable);
        ret
    }

    const fn empty(&self) -> PatternId {
        0
    }

    const fn not_allowed(&self) -> PatternId {
        1
    }

    const fn text(&self) -> PatternId {
        2
    }

    fn choice(&mut self, l: PatternId, r: PatternId) -> PatternId {
        assert!(l < self.patterns.len() && r < self.patterns.len());
        if l == r {
            return l;
        }
        match (&self.patterns[l], &self.patterns[r]) {
            (_, Pattern::NotAllowed) => l,
            (Pattern::NotAllowed, _) => r,
            (Pattern::Empty, Pattern::Empty) => self.empty(),
            _ => self.create_node(
                Pattern::Choice(l.min(r), l.max(r)),
                self.nullable[l] || self.nullable[r],
            ),
        }
    }

    fn interleave(&mut self, l: PatternId, r: PatternId) -> PatternId {
        assert!(l < self.patterns.len() && r < self.patterns.len());
        match (&self.patterns[l], &self.patterns[r]) {
            (_, Pattern::NotAllowed) => r,
            (Pattern::NotAllowed, _) => l,
            (_, Pattern::Empty) => l,
            (Pattern::Empty, _) => r,
            _ => self.create_node(
                Pattern::Interleave(l.min(r), l.max(r)),
                self.nullable[l] && self.nullable[r],
            ),
        }
    }

    fn group(&mut self, l: PatternId, r: PatternId) -> PatternId {
        assert!(l < self.patterns.len() && r < self.patterns.len());
        match (&self.patterns[l], &self.patterns[r]) {
            (_, Pattern::NotAllowed) => r,
            (Pattern::NotAllowed, _) => l,
            (_, Pattern::Empty) => l,
            (Pattern::Empty, _) => r,
            (_, _) => self.create_node(Pattern::Group(l, r), self.nullable[l] && self.nullable[r]),
        }
    }

    fn after(&mut self, l: PatternId, r: PatternId) -> PatternId {
        assert!(l < self.patterns.len() && r < self.patterns.len());
        match (&self.patterns[l], &self.patterns[r]) {
            (_, Pattern::NotAllowed) => r,
            (Pattern::NotAllowed, _) => l,
            (_, _) => self.create_node(Pattern::After(l, r), false),
        }
    }

    fn one_or_more(&mut self, p: PatternId) -> PatternId {
        assert!(p < self.patterns.len());
        match &self.patterns[p] {
            Pattern::NotAllowed | Pattern::Empty => p,
            _ => self.create_node(Pattern::OneOrMore(p), self.nullable[p]),
        }
    }

    fn repeat(&mut self, min: usize, max: usize, p: PatternId) -> PatternId {
        assert!(min <= max && p < self.patterns.len());
        if min == 0 && max == 0 {
            return self.empty();
        } else if min == 1 && max == 1 {
            return p;
        } else if min == 0 && max == usize::MAX {
            let p = self.one_or_more(p);
            return self.choice(self.empty(), p);
        } else if max == usize::MAX {
            let l = self.repeat(min - 1, min - 1, p);
            let r = self.one_or_more(p);
            return self.group(l, r);
        }
        match &self.patterns[p] {
            Pattern::NotAllowed | Pattern::Empty => p,
            _ => self.create_node(Pattern::Repeat(min, max, p), min == 0 || self.nullable[p]),
        }
    }

    fn data(&mut self, target_namespace: Option<Arc<str>>, name: Arc<str>) -> PatternId {
        if let Some(index) = self
            .memo
            .get(&Pattern::Data(target_namespace.clone(), name.clone()))
        {
            return *index;
        }
        let ret = self.patterns.len();
        self.memo
            .insert(Pattern::Data(target_namespace.clone(), name.clone()), ret);
        self.patterns
            .push(Pattern::Data(target_namespace.clone(), name.clone()));
        self.nullable.push(false);
        ret
    }

    fn element(&mut self, target_namespace: Option<Arc<str>>, name: Arc<str>) -> PatternId {
        if let Some(index) = self
            .memo
            .get(&Pattern::Element(target_namespace.clone(), name.clone()))
        {
            return *index;
        }
        let ret = self.patterns.len();
        self.memo.insert(
            Pattern::Element(target_namespace.clone(), name.clone()),
            ret,
        );
        self.patterns
            .push(Pattern::Element(target_namespace.clone(), name.clone()));
        self.nullable.push(false);
        ret
    }

    fn wildcard(&mut self, wildcard: Wildcard) -> PatternId {
        let wc = Pattern::Wildcard(Arc::new(wildcard));
        if let Some(&index) = self.memo.get(&wc) {
            return index;
        }
        let ret = self.patterns.len();
        self.patterns.push(wc.clone());
        self.memo.insert(wc, ret);
        self.nullable.push(false);
        ret
    }

    /// Since the pattern has not yet been expanded at the time of validating the document
    /// element, specify [`None`] for `pattern`. In this case, it searches for a matching
    /// global element declaration and performs the validation.
    /// If the pattern has already been expanded, specify the current pattern wrapped in
    /// [`Some`] for `pattern`.
    ///
    /// To reflect PSVI Contributions, `atts` must be a mutable variable.
    pub(super) fn validate_element(
        &mut self,
        namespace: Option<&str>,
        local_name: &str,
        atts: &mut Attributes,
        pattern: Option<PatternId>,
        schema: &Schema,
    ) -> Result<PatternId, XMLError> {
        if let Some(pattern) = pattern {
            return self.validate_element_inner(namespace, local_name, atts, pattern, schema);
        }

        let namespace = namespace.map(Arc::<str>::from);
        let local_name = Arc::<str>::from(local_name);
        let decl = schema
            .elem_decls
            .get(&(namespace, local_name))
            .ok_or(XSDError::CvcElt)?;
        let typedef = schema
            .type_defs
            .get(&decl.type_definition)
            .ok_or(XSDError::CvcElt)?;
        match typedef {
            TypeDefinition::Simple(_) => Ok(self.data(
                decl.type_definition.0.clone(),
                decl.type_definition.1.clone(),
            )),
            TypeDefinition::Complex(def) => {
                self.validate_attributes(
                    atts,
                    &def.attribute_uses,
                    def.attribute_wildcard.as_ref(),
                    schema,
                )?;
                Ok(self
                    .expand_complex_content(def.clone(), schema)
                    .ok_or(XSDError::MissingSubComponent)?)
            }
        }
    }

    fn validate_element_inner(
        &mut self,
        namespace: Option<&str>,
        local_name: &str,
        atts: &mut Attributes,
        pattern: PatternId,
        schema: &Schema,
    ) -> Result<PatternId, XMLError> {
        let p = self.start_tag_open_deriv(namespace, local_name, atts, pattern, schema)?;
        self.start_tag_close_deriv(p, schema)
    }

    fn start_tag_open_deriv(
        &mut self,
        namespace: Option<&str>,
        local_name: &str,
        atts: &mut Attributes,
        pattern: PatternId,
        schema: &Schema,
    ) -> Result<PatternId, XMLError> {
        match &self.patterns[pattern] {
            &Pattern::Choice(l, r) => {
                let l = self.start_tag_open_deriv(namespace, local_name, atts, l, schema)?;
                let r = self.start_tag_open_deriv(namespace, local_name, atts, r, schema)?;
                Ok(self.choice(l, r))
            }
            &Pattern::Interleave(p1, p2) => {
                let r = self.start_tag_open_deriv(namespace, local_name, atts, p1, schema)?;
                let q1 = self.apply_after(&move |slf, p| slf.interleave(p, p2), r);
                let r = self.start_tag_open_deriv(namespace, local_name, atts, p2, schema)?;
                let q2 = self.apply_after(&move |slf, p| slf.interleave(p1, p), r);
                Ok(self.choice(q1, q2))
            }
            &Pattern::Group(p1, p2) => {
                let q = self.start_tag_open_deriv(namespace, local_name, atts, p1, schema)?;
                let x = self.apply_after(&move |slf, p1| slf.group(p1, p2), q);
                if self.nullable[p1] {
                    let q = self.start_tag_open_deriv(namespace, local_name, atts, p2, schema)?;
                    Ok(self.choice(x, q))
                } else {
                    Ok(x)
                }
            }
            &Pattern::After(p1, p2) => {
                let q = self.start_tag_open_deriv(namespace, local_name, atts, p1, schema)?;
                Ok(self.apply_after(&move |slf, p1| slf.after(p1, p2), q))
            }
            &Pattern::OneOrMore(p) => {
                let p = self.start_tag_open_deriv(namespace, local_name, atts, p, schema)?;
                Ok(self.apply_after(
                    &move |slf, p| {
                        let q = slf.choice(pattern, slf.empty());
                        slf.group(p, q)
                    },
                    p,
                ))
            }
            &Pattern::Repeat(min, max, pattern) => {
                let q = self.start_tag_open_deriv(namespace, local_name, atts, pattern, schema)?;
                Ok(self.apply_after(
                    &move |slf, p| {
                        let r = slf.repeat(min.saturating_sub(1), max - 1, pattern);
                        let q = slf.choice(r, slf.empty());
                        slf.group(p, q)
                    },
                    q,
                ))
            }
            Pattern::Element(ns, loc) => todo!(),
            Pattern::Wildcard(wc) => todo!(),
            _ => Ok(self.not_allowed()),
        }
    }

    fn apply_after(
        &mut self,
        f: &impl Fn(&mut Grammar, PatternId) -> PatternId,
        pattern: PatternId,
    ) -> PatternId {
        match self.patterns[pattern] {
            Pattern::After(p1, p2) => {
                let p2 = f(self, p2);
                self.after(p1, p2)
            }
            Pattern::Choice(p1, p2) => {
                let q1 = self.apply_after(f, p1);
                let q2 = self.apply_after(f, p2);
                self.choice(q1, q2)
            }
            Pattern::NotAllowed => pattern,
            _ => unreachable!(),
        }
    }

    fn start_tag_close_deriv(
        &mut self,
        pattern: PatternId,
        schema: &Schema,
    ) -> Result<PatternId, XMLError> {
        todo!()
    }

    fn validate_attributes(
        &self,
        atts: &mut Attributes,
        attuses: &[AttributeUse],
        wildcard: Option<&Wildcard>,
        schema: &Schema,
    ) -> Result<(), XMLError> {
        let mut used = vec![false; attuses.len()];
        let decls = attuses
            .iter()
            .map(|attuse| schema.att_decls.get(&attuse.attribute_declaration))
            .map(|decl| decl.ok_or(XSDError::CvcAttribute))
            .collect::<Result<Vec<_>, XSDError>>()?;
        for att in &mut *atts {
            if att.namespace_name.as_deref() == Some(XML_SCHEMA_INSTANCE_NAMESPACE)
                && matches!(
                    att.local_name.as_deref(),
                    Some("type" | "nil" | "schemaLocation" | "noNamespaceSchemaLocation")
                )
            {
                continue;
            }
            if let Some(i) = decls.iter().position(|decl| {
                decl.target_namespace.as_deref() == att.namespace_name.as_deref()
                    && Some(decl.name.as_ref()) == att.local_name.as_deref()
            }) {
                used[i] = true;

                let attuse = &attuses[i];
                let decl = decls[i];
                self.validate_attribute(att, decl, Some(attuse), schema)?;
            } else if let Some(wildcard) = wildcard {
                // [cvc-complex-type] clause 3.2

                // [cvc-wildcard]
                if !wildcard.is_match(att.namespace_name.as_deref()) {
                    return Err(XMLError::XSDError(XSDError::CvcWildcardNamespace));
                }

                // I can't tell from the specifications what to do in each case,
                // but I'll proceed with the verification based on the general
                // operating instructions.
                // My current understanding is as follows:
                // 1.   In accordance with [cvc-complex-type] clause 3.2.2, jump to [cvc-wildcard]
                // 2.   In accordance with [cvc-wildcard-namespace], check the namespace
                // 3.   In accordance with [cvc-wildcard] clauses 1, 2, and 3, determine the
                //      context-determined declaration
                // 4.   Validate the attribute information items according to [cvc-assess-attr]
                // 4.1. In the lax case, since clause 1.1 is not satisfied, check clause 1.2.
                //      If an attribute declaration exists, inspect it according to clauses 2
                //      and 3 to determine validity. If none exists, clause 1.2 is also not
                //      satisfied, so it is not strictly assessed.
                // 4.2. In the strict case, the context-determined declaration is "mustFind",
                //      but since the attribute declaration is unknown, clause 1.1 is not
                //      satisfied. Therefore, the attribute declaration is identified based on
                //      clause 1.2 and checked according to clauses 2 and 3. However, since
                //      there is no mention of what to do if the declaration cannot be identified,
                //      if no declaration can be identified, it is treated as an error; however,
                //      it is unclear on what basis this error is determined.
                // 4.3. In the skip case, the context-determined declaration is "skip", but the
                //      attribute declaration is unknown. Since clause 1.1 is not satisfied,
                //      and clause 1.2 excludes "skip", clause 1.2 is also not satisfied, so
                //      the declaration is not strictly assessed.
                let key = (
                    att.namespace_name.as_deref().map(Arc::<str>::from),
                    Arc::<str>::from(att.local_name.as_deref().unwrap()),
                );
                let decl = match wildcard.process_contents {
                    ProcessContent::Lax => {
                        // [cvc-wildcard] clause 1
                        // section 3.10.1:
                        // lax
                        //    If the item has a uniquely determined declaration available,
                        //    it must be ·valid· with respect to that definition, that is,
                        //    ·validate· if you can, don't worry if you can't.
                        if let Some(decl) = schema.att_decls.get(&key) {
                            decl
                        } else {
                            continue;
                        }
                    }
                    ProcessContent::Strict => {
                        // [cvc-wildcard] clause 2
                        // section 3.10.1:
                        // strict
                        //    There must be a top-level declaration for the item available,
                        //    or the item must have an xsi:type, and the item must be ·valid·
                        //    as appropriate.
                        schema.att_decls.get(&key).ok_or(XSDError::CvcWildcard)?
                    }
                    ProcessContent::Skip => {
                        // [cvc-wildcard] clause 3
                        // section 3.10.1:
                        // skip
                        //    No constraints at all: the item must simply be well-formed XML.
                        continue;
                    }
                };
                self.validate_attribute(att, decl, None, schema)?;
            } else {
                // [cvc-complex-type] clause 3
                return Err(XMLError::XSDError(XSDError::CvcComplexType));
            }
        }
        for i in (0..used.len()).filter(|&i| !used[i]) {
            if matches!(attuses[i].required, Occurrence::Required) {
                // [cvc-complex-type] clause 4
                return Err(XMLError::XSDError(XSDError::CvcComplexType));
            } else if let Some(ValueConstraint::Default(value)) = attuses[i]
                .value_constraint
                .as_ref()
                .or(decls[i].value_constraint.as_ref())
            {
                let default = Attribute {
                    namespace_name: decls[i].target_namespace.as_deref().map(From::from),
                    local_name: Some(decls[i].name.as_ref().into()),
                    qname: decls[i].name.as_ref().into(), // TODO: QName prefix handling
                    value: value.as_ref().into(),
                    flag: 0,
                };
                atts.push(default).map_err(|e| e.1)?;
            }
        }
        Ok(())
    }

    fn validate_attribute(
        &self,
        att: &mut Attribute,
        decl: &AttributeDeclaration,
        attuse: Option<&AttributeUse>,
        schema: &Schema,
    ) -> Result<(), XMLError> {
        let value = schema.parse_simple_type(
            &att.value,
            decl.type_definition.0.as_deref(),
            decl.type_definition.1.as_ref(),
            &self.ns_context,
        )?;

        if let Some(ValueConstraint::Fixed(fixed)) = attuse
            .and_then(|attuse| attuse.value_constraint.as_ref())
            .or(decl.value_constraint.as_ref())
            && fixed.as_ref() != value.canonic_value.as_ref()
        {
            return Err(XMLError::XSDError(XSDError::CvcAttribute));
        }
        Ok(())
    }

    fn expand_complex_content(
        &mut self,
        complex_type: Arc<ComplexTypeDefinition>,
        schema: &Schema,
    ) -> Option<PatternId> {
        match &complex_type.content_type {
            ContentType::Empty => Some(self.empty()),
            ContentType::Simple(ns, loc) => Some(self.data(ns.clone(), loc.clone())),
            ContentType::ElementOnly(pt) => self.expand_particle(pt, schema),
            ContentType::Mixed(pt) => {
                let ptid = self.expand_particle(pt, schema)?;
                Some(self.interleave(ptid, self.text()))
            }
            _ => unreachable!(),
        }
    }

    fn expand_particle(&mut self, pt: &Particle, schema: &Schema) -> Option<PatternId> {
        let mut children = pt.effective_children(schema);
        let mut particles = vec![];
        while let Some(ch) = children.next() {
            particles.push(self.expand_particle(ch.as_ref(), schema)?);
        }

        match &pt.term {
            Term::ModelGroup(_) | Term::ModelGroupRef(_, _) => {
                if particles.is_empty() {
                    Some(self.empty())
                } else if particles.len() == 1 {
                    Some(self.repeat(pt.min_occurs, pt.max_occurs, particles[0]))
                } else {
                    let mg = pt.model_group(schema)?;
                    match mg.compositor {
                        Compositor::Choice => {
                            particles.sort_unstable();
                            let r = particles.pop()?;
                            let mut p = self.choice(particles.pop()?, r);
                            while let Some(l) = particles.pop() {
                                p = self.choice(l, p);
                            }
                            let r = particles.pop()?;
                            let mut p = self.choice(particles.pop()?, r);
                            while let Some(l) = particles.pop() {
                                p = self.choice(l, p);
                            }
                            Some(self.repeat(pt.min_occurs, pt.max_occurs, p))
                        }
                        Compositor::Sequence => {
                            let r = particles.pop()?;
                            let mut p = self.group(particles.pop()?, r);
                            while let Some(l) = particles.pop() {
                                p = self.group(l, p);
                            }
                            Some(self.repeat(pt.min_occurs, pt.max_occurs, p))
                        }
                        Compositor::All => {
                            if pt.min_occurs == 0 {
                                for p in &mut particles {
                                    *p = self.choice(self.empty(), *p);
                                }
                            }
                            particles.sort_unstable();
                            let r = particles.pop()?;
                            let mut p = self.interleave(particles.pop()?, r);
                            while let Some(l) = particles.pop() {
                                p = self.interleave(l, p);
                            }
                            Some(p)
                        }
                    }
                }
            }
            Term::Wildcard(wildcard) => Some(self.wildcard(wildcard.clone())),
            Term::ElementDecl(ns, loc) => {
                if particles.is_empty() {
                    Some(self.element(ns.clone(), loc.clone()))
                } else {
                    particles.sort_unstable();
                    let r = particles.pop()?;
                    let mut p = self.choice(particles.pop()?, r);
                    while let Some(l) = particles.pop() {
                        p = self.choice(l, p);
                    }
                    Some(self.repeat(pt.min_occurs, pt.max_occurs, p))
                }
            }
        }
    }
}
