use std::borrow::Cow;
use std::rc::Rc;
use std::sync::Arc;

use juniper::meta::{DeprecationStatus, EnumValue, Field};
use juniper::parser::ScalarToken;
use juniper::{
    graphql_value, DefaultScalarValue, FromInputValue, GraphQLEnum, GraphQLType, GraphQLValue,
    InputValue, Registry, Value, ID,
};
use lazy_init::Lazy;
use rug::Integer;
use swipl::prelude::*;
use tdb_succinct::{Datatype, Decimal, TypedDictEntry};
use terminusdb_store_prolog::terminus_store::store::sync::SyncStoreLayer;
use terminusdb_store_prolog::terminus_store::{IdTriple, Layer, ObjectType};

use crate::consts::{RDF_FIRST, RDF_NIL, RDF_REST, RDF_TYPE, SYS_VALUE};
use crate::doc::{retrieve_all_index_ids, ArrayIterator, DocumentContext};
use crate::expanded_name::clark_to_lexical;
use crate::path::iterator::{CachedClonableIterator, ClonableIterator};
use crate::schema::RdfListIterator;
use crate::types::{transaction_instance_layer, transaction_schema_layer};
use crate::value::{
    enum_node_to_value, type_is_big_integer, type_is_bool, type_is_datetime, type_is_decimal,
    type_is_float, type_is_json, type_is_small_integer, value_to_graphql, value_to_string,
};

use super::filter::{FilterInputObject, FilterInputObjectTypeInfo};
use super::frame::*;
use super::naming::{interface_name, ordering_name, path_field_to_class, path_to_class_name};
use super::query::{run_count_query, run_filter_query};
use super::subscription::{SubscriptionResolveContext, TerminusSubscriptionRoot};

/// Trait for resolving GraphQL fields against a TerminusDB store.
///
/// Implemented by `TerminusContext` (for HTTP GraphQL queries via Juniper)
/// and `SubscriptionResolveContext` (for SSE subscription event
/// resolution outside of Juniper).
///
/// The key difference is restriction checking: `TerminusContext` calls into
/// Prolog via FFI, while `SubscriptionResolveContext` returns `Ok(None)`
/// because restriction filters are rejected at subscription registration
/// time.
pub trait TerminusResolveContext {
    /// Instance layer for document data, if available.
    fn instance(&self) -> Option<&SyncStoreLayer>;

    /// Type collection info (AllFrames) for GraphQL type resolution.
    fn type_collection(&self) -> &TerminusTypeCollectionInfo;

    /// Document context for full document retrieval.
    fn document_context(&self) -> &DocumentContext<SyncStoreLayer>;

    /// Check if a document ID matches a restriction. Returns `Ok(Some(reason))`
    /// if it matches, `Ok(None)` if it doesn't, or an error.
    ///
    /// Default implementation returns `Ok(None)` — no restriction checking.
    /// `TerminusContext` overrides this to call into Prolog.
    fn id_matches_restriction(
        &self,
        _restriction: &ShortName,
        _id: u64,
    ) -> Result<Option<String>, juniper::FieldError> {
        Ok(None)
    }

    /// Get all document IDs matching a restriction.
    ///
    /// Default implementation returns an error — restrictions are not
    /// supported in subscription contexts. `TerminusContext` overrides
    /// this to call into Prolog via FFI.
    fn ids_from_restriction(
        &self,
        _restriction: &RestrictionDefinition,
    ) -> Result<Vec<u64>, juniper::FieldError> {
        Err(juniper::FieldError::new(
            "Restriction filters are not supported in subscriptions",
            juniper::Value::null(),
        ))
    }

    /// Subscription event metadata: the change type ("added", "changed",
    /// "deleted"). Only available in subscription event resolution context.
    /// Returns `None` for regular GraphQL queries.
    fn change_type(&self) -> Option<&str> {
        None
    }

    /// Subscription event metadata: the commit ID. Only available in
    /// subscription event resolution context. Returns `None` for regular
    /// GraphQL queries.
    fn commit_id(&self) -> Option<&str> {
        None
    }

    /// Subscription event metadata: the commit timestamp (Unix epoch seconds).
    /// Only available in subscription event resolution context.
    /// Returns `None` for regular GraphQL queries.
    fn timestamp(&self) -> Option<f64> {
        None
    }

    /// Subscription event metadata: the commit timestamp as an ISO8601 string.
    /// Only available in subscription event resolution context.
    /// Returns `None` for regular GraphQL queries.
    fn datetime(&self) -> Option<&str> {
        None
    }

    /// Whether to return compressed document IDs (e.g. `Person/john`
    /// instead of `terminusdb:///data/Person/john`). Defaults to `true`
    /// to match the 12.1 default behavior.
    fn compress_ids(&self) -> bool {
        true
    }

    /// Downcast to `SubscriptionResolveContext` for _ChangeSet resolution.
    /// Returns `None` for regular `TerminusContext`, `Some(self)` for
    /// `SubscriptionResolveContext`.
    fn as_subscription_context(&self) -> Option<&SubscriptionResolveContext> {
        None
    }
}

/// Subscription event metadata values carried by the resolve context.
///
/// Used by `CommitMetadata<C>` to resolve `_commit { _id _timestamp _datetime _change_type }`
/// fields. All fields are `Option` — they are `None` for regular (non-subscription)
/// GraphQL queries, and `Some` for subscription event resolution.
#[derive(Clone, Debug)]
pub struct CommitMetadataValues {
    pub id: Option<String>,
    pub timestamp: Option<f64>,
    pub datetime: Option<String>,
    pub change_type: Option<String>,
}

/// GraphQL type for the `_commit` nested object on every document type.
///
/// Exposes four fields: `_id`, `_timestamp`, `_datetime`, `_change_type`.
/// For regular (non-subscription) queries, all fields return `null`.
/// For subscription events, the values come from the `TerminusResolveContext`
/// trait methods.
pub struct CommitMetadata<C: TerminusResolveContext> {
    values: CommitMetadataValues,
    _phantom: std::marker::PhantomData<C>,
}

impl<C: TerminusResolveContext> CommitMetadata<C> {
    fn from_context(context: &C) -> Self {
        Self {
            values: CommitMetadataValues {
                id: context.commit_id().map(|s| s.to_string()),
                timestamp: context.timestamp(),
                datetime: context.datetime().map(|s| s.to_string()),
                change_type: context.change_type().map(|s| s.to_string()),
            },
            _phantom: std::marker::PhantomData,
        }
    }
}

impl<C: TerminusResolveContext> GraphQLType for CommitMetadata<C> {
    fn name(_info: &Self::TypeInfo) -> Option<&str> {
        Some("_CommitMetadata")
    }

    fn meta<'r>(
        _info: &Self::TypeInfo,
        registry: &mut juniper::Registry<'r, DefaultScalarValue>,
    ) -> juniper::meta::MetaType<'r, DefaultScalarValue>
    where
        DefaultScalarValue: 'r,
    {
        let fields = vec![
            registry.field::<String>("_id", &()),
            registry.field::<f64>("_timestamp", &()),
            registry.field::<String>("_datetime", &()),
            registry.field::<String>("_change_type", &()),
        ];
        registry
            .build_object_type::<CommitMetadata<C>>(&(), &fields)
            .into_meta()
    }
}

impl<C: TerminusResolveContext> GraphQLValue for CommitMetadata<C> {
    type Context = C;
    type TypeInfo = ();

    fn type_name<'i>(&self, _info: &'i Self::TypeInfo) -> Option<&'i str> {
        Some("_CommitMetadata")
    }

    fn resolve_field(
        &self,
        _info: &Self::TypeInfo,
        field_name: &str,
        _arguments: &juniper::Arguments,
        _executor: &juniper::Executor<Self::Context, DefaultScalarValue>,
    ) -> juniper::ExecutionResult {
        match field_name {
            "_id" => match &self.values.id {
                Some(id) => Ok(juniper::Value::Scalar(DefaultScalarValue::String(
                    id.clone(),
                ))),
                None => Ok(juniper::Value::Null),
            },
            "_timestamp" => match self.values.timestamp {
                Some(ts) => Ok(juniper::Value::Scalar(DefaultScalarValue::Float(ts))),
                None => Ok(juniper::Value::Null),
            },
            "_datetime" => match &self.values.datetime {
                Some(dt) => Ok(juniper::Value::Scalar(DefaultScalarValue::String(
                    dt.clone(),
                ))),
                None => Ok(juniper::Value::Null),
            },
            "_change_type" => match &self.values.change_type {
                Some(ct) => Ok(juniper::Value::Scalar(DefaultScalarValue::String(
                    ct.clone(),
                ))),
                None => Ok(juniper::Value::Null),
            },
            _ => Ok(juniper::Value::Null),
        }
    }
}

pub enum NodeOrValue {
    Node(IriName),
    #[allow(dead_code)]
    Value(TypedDictEntry),
}

#[derive(Clone)]
#[allow(dead_code)]
pub struct SystemInfo {
    pub user: Atom,
    pub system: SyncStoreLayer,
    pub commit: Option<SyncStoreLayer>,
    pub meta: Option<SyncStoreLayer>,
}

#[derive(Clone)]
pub struct TerminusContext<'a> {
    pub context: Rc<GenericQueryableContext<'a>>,
    pub system_transaction_term: Term<'a>,
    pub transaction_term: Term<'a>,
    pub author_term: Term<'a>,
    pub message_term: Term<'a>,
    pub system_info: SystemInfo,
    pub schema: SyncStoreLayer,
    pub instance: Option<SyncStoreLayer>,
    pub type_collection: TerminusTypeCollectionInfo,
    pub document_context: Arc<Lazy<DocumentContext<SyncStoreLayer>>>,
    pub compress_ids: bool,
}

impl<'a> TerminusContext<'a> {
    pub fn new(
        context: GenericQueryableContext<'a>,
        auth_term: &Term,
        system_term: &'a Term,
        meta_term: &Term,
        commit_term: &Term,
        transaction_term: &'a Term,
        author_term: &'a Term,
        message_term: &'a Term,
        type_collection: TerminusTypeCollectionInfo,
        compress_ids: bool,
    ) -> PrologResult<TerminusContext<'a>> {
        let user: Atom = auth_term.get_ex()?;
        let system =
            transaction_instance_layer(&context, system_term)?.expect("system layer not found");
        let meta = if meta_term.unify(atomable("none")).is_ok() {
            None
        } else {
            transaction_instance_layer(&context, meta_term).expect("Missing meta layer")
        };
        let commit = if commit_term.unify(atomable("none")).is_ok() {
            None
        } else {
            transaction_instance_layer(&context, commit_term).expect("Missing commit layer")
        };

        let schema =
            transaction_schema_layer(&context, transaction_term)?.expect("missing schema layer");
        let instance = transaction_instance_layer(&context, transaction_term)?;

        let context = Rc::new(context);

        Ok(TerminusContext {
            system_info: SystemInfo {
                user,
                system,
                meta,
                commit,
            },
            system_transaction_term: system_term.clone(),
            transaction_term: transaction_term.clone(),
            author_term: author_term.clone(),
            message_term: message_term.clone(),
            context,
            schema,
            instance,
            type_collection,
            document_context: Arc::new(Lazy::new()),
            compress_ids,
        })
    }

    pub fn document_context(&self) -> &DocumentContext<SyncStoreLayer> {
        self.document_context
            .get_or_create(|| DocumentContext::new(self.schema.clone(), self.instance.clone()))
    }
}

impl<'a> TerminusResolveContext for TerminusContext<'a> {
    fn instance(&self) -> Option<&SyncStoreLayer> {
        self.instance.as_ref()
    }

    fn type_collection(&self) -> &TerminusTypeCollectionInfo {
        &self.type_collection
    }

    fn document_context(&self) -> &DocumentContext<SyncStoreLayer> {
        self.document_context()
    }

    fn id_matches_restriction(
        &self,
        restriction: &ShortName,
        id: u64,
    ) -> Result<Option<String>, juniper::FieldError> {
        let result = pl_id_matches_restriction(self, restriction, id);
        result_to_execution_result(&self.context, result)
    }

    fn ids_from_restriction(
        &self,
        restriction: &RestrictionDefinition,
    ) -> Result<Vec<u64>, juniper::FieldError> {
        let result = pl_ids_from_restriction(self, restriction).map(|mut r| {
            r.sort();
            r.dedup();
            r
        });
        result_to_execution_result(&self.context, result)
    }

    fn compress_ids(&self) -> bool {
        self.compress_ids
    }
}

pub struct TerminusTypeCollection<C: TerminusResolveContext> {
    _phantom: std::marker::PhantomData<C>,
}

impl<C: TerminusResolveContext> Default for TerminusTypeCollection<C> {
    fn default() -> Self {
        Self {
            _phantom: std::marker::PhantomData,
        }
    }
}

pub type TerminusTypeCollectionFor<'a> = TerminusTypeCollection<TerminusContext<'a>>;

pub struct TerminusOrderingInfo {
    ordering_name: GraphQLName<'static>,
    type_name: GraphQLName<'static>,
    allframes: Arc<AllFrames>,
}

impl TerminusOrderingInfo {
    fn new(type_name: &GraphQLName, allframes: &Arc<AllFrames>) -> Self {
        Self {
            ordering_name: ordering_name(type_name),
            type_name: type_name.as_static(),
            allframes: allframes.clone(),
        }
    }
}

fn add_arguments<'r>(
    info: &TerminusTypeInfo,
    registry: &mut juniper::Registry<'r, DefaultScalarValue>,
    mut field: Field<'r, DefaultScalarValue>,
    class_definition: &ClassDefinition,
) -> Field<'r, DefaultScalarValue> {
    field = field.argument(registry.arg::<Option<ID>>("id", &()));
    field = field.argument(registry.arg::<Option<Vec<ID>>>("ids", &()));
    field = field.argument(registry.arg::<Option<bool>>("include_children", &()));
    field = field.argument(
        registry
            .arg::<Option<i32>>("offset", &())
            .description("skip N elements"),
    );
    field = field.argument(
        registry
            .arg::<Option<i32>>("limit", &())
            .description("limit results to N elements"),
    );
    field = field.argument(registry.arg::<Option<FilterInputObject>>(
        "filter",
        &FilterInputObjectTypeInfo::new(&info.class, &info.allframes),
    ));
    if must_generate_ordering(class_definition) {
        field = field.argument(
            registry
                .arg::<Option<TerminusOrderBy>>(
                    "orderBy",
                    &TerminusOrderingInfo::new(&info.class, &info.allframes),
                )
                .description("order by the given fields"),
        );
    }

    field
}

fn must_generate_ordering(class_definition: &ClassDefinition) -> bool {
    for (_, field) in class_definition.fields.iter() {
        if field.base_type().is_some() {
            return true;
        }
    }

    false
}

impl<C: TerminusResolveContext> GraphQLType for TerminusTypeCollection<C> {
    fn name(_info: &Self::TypeInfo) -> Option<&str> {
        Some("Query")
    }

    fn meta<'r>(
        info: &Self::TypeInfo,
        registry: &mut juniper::Registry<'r, DefaultScalarValue>,
    ) -> juniper::meta::MetaType<'r, DefaultScalarValue>
    where
        DefaultScalarValue: 'r,
    {
        let mut fields: Vec<_> = info
            .allframes
            .frames
            .iter()
            .filter_map(|(name, typedef)| {
                if let TypeDefinition::Class(c) = typedef {
                    let newinfo = TerminusTypeInfo {
                        class: name.as_static(),
                        allframes: info.allframes.clone(),
                    };
                    let field = TerminusType::<C>::register_link_field(
                        registry,
                        name.as_str(),
                        name,
                        FieldKind::Set,
                        &info.allframes,
                    );

                    Some(add_arguments(&newinfo, registry, field, c))
                } else {
                    None
                }
            })
            .collect();
        let restriction_fields: Vec<_> = info
            .allframes
            .restrictions
            .iter()
            .map(|(name, restrictiondef)| {
                let newinfo = TerminusTypeInfo {
                    class: restrictiondef.on.to_owned(),
                    allframes: info.allframes.clone(),
                };
                let field = TerminusType::<C>::register_link_field(
                    registry,
                    name.as_str(),
                    &restrictiondef.on,
                    FieldKind::Set,
                    &info.allframes,
                );
                let class_def;
                if let TypeDefinition::Class(c) = info
                    .allframes
                    .frames
                    .get(&restrictiondef.on)
                    .expect("Restriction not on known class")
                {
                    class_def = c;
                } else {
                    panic!("Restriction not on a class");
                }

                add_arguments(&newinfo, registry, field, class_def)
            })
            .collect();

        fields.extend(restriction_fields);

        fields.extend(standard_collection_operators(registry));

        // Add _count field with dynamic model arguments
        // Each model name becomes an argument that accepts its filter type
        let mut count_field = registry.field::<i32>("_count", &());
        for (name, typedef) in info.allframes.frames.iter() {
            if let TypeDefinition::Class(_) = typedef {
                count_field = count_field.argument(registry.arg::<Option<FilterInputObject>>(
                    name.as_str(),
                    &FilterInputObjectTypeInfo::new(name, &info.allframes),
                ));
            }
        }
        fields.push(count_field);

        // _ChangeSet — batched changes per commit (Query root)
        let cs_field = registry.field::<ChangeSet<C>>("_ChangeSet", info);
        let cs_field = cs_field.argument(registry.arg::<Option<bool>>("include_children", &()));
        fields.push(cs_field);

        /*
        fields.push(registry.field::<System>("_system", &()));
        */
        registry
            .build_object_type::<TerminusTypeCollection<C>>(info, &fields)
            .into_meta()
    }
}

fn standard_collection_operators<'r>(
    registry: &mut juniper::Registry<'r, DefaultScalarValue>,
) -> impl Iterator<Item = Field<'r, DefaultScalarValue>> {
    vec![registry
        .field::<GraphQLJSON>("_getDocument", &())
        .argument(registry.arg::<String>("id", &()))]
    .into_iter()
}

fn standard_type_operators<'r, C: TerminusResolveContext>(
    registry: &mut juniper::Registry<'r, DefaultScalarValue>,
) -> impl Iterator<Item = Field<'r, DefaultScalarValue>> {
    let _ = std::marker::PhantomData::<C>;
    vec![
        registry.field::<ID>("_id", &()),
        registry.field::<ID>("_type", &()),
        registry.field::<GraphQLJSON>("_json", &()),
        registry.field::<CommitMetadata<C>>("_CommitMetadata", &()),
    ]
    .into_iter()
}

#[derive(Clone)]
#[clone_blob("terminus_type_collection_info", defaults)]
pub struct TerminusTypeCollectionInfo {
    pub allframes: Arc<AllFrames>,
}

pub fn result_to_execution_result<C: QueryableContextType, T>(
    context: &Context<C>,
    result: PrologResult<T>,
) -> Result<T, juniper::FieldError> {
    result_to_string_result(context, result).map_err(|e| match e {
        PrologStringError::Failure => juniper::FieldError::new("prolog call failed", Value::Null),
        PrologStringError::Exception(e) => juniper::FieldError::new(e, Value::Null),
    })
}

fn pl_ids_from_restriction(
    context: &TerminusContext,
    restriction: &RestrictionDefinition,
) -> PrologResult<Vec<u64>> {
    let mut result = Vec::new();
    let prolog_context = &context.context;
    let frame = prolog_context.open_frame();
    let [restriction_term, id_term, reason_term] = frame.new_term_refs();
    restriction_term.unify(restriction.original_id.as_str())?;
    let open_call = frame.open(
        pred!("query:ids_for_restriction/4"),
        [
            &context.transaction_term,
            &restriction_term,
            &id_term,
            &reason_term,
        ],
    );
    while attempt_opt(open_call.next_solution())?.is_some() {
        let id: u64 = id_term.get_ex()?;
        result.push(id);
    }

    Ok(result)
}

fn pl_id_matches_restriction(
    context: &TerminusContext,
    restriction: &ShortName,
    id: u64,
) -> PrologResult<Option<String>> {
    let prolog_context = &context.context;
    let frame = prolog_context.open_frame();
    let [restriction_term, id_term, reason_term] = frame.new_term_refs();
    restriction_term.unify(restriction.as_str())?;
    id_term.unify(id)?;
    let open_call = frame.open(
        pred!("query:ids_for_restriction/4"),
        [
            &context.transaction_term,
            &restriction_term,
            &id_term,
            &reason_term,
        ],
    );
    if attempt_opt(open_call.next_solution())?.is_some() {
        let reason: String = reason_term.get_ex()?;
        Ok(Some(reason))
    } else {
        Ok(None)
    }
}

pub fn id_matches_restriction<C: TerminusResolveContext>(
    context: &C,
    restriction: &ShortName,
    id: u64,
) -> Result<Option<String>, juniper::FieldError> {
    context.id_matches_restriction(restriction, id)
}

impl<C: TerminusResolveContext> GraphQLValue for TerminusTypeCollection<C> {
    type Context = C;

    type TypeInfo = TerminusTypeCollectionInfo;

    fn type_name<'i>(&self, _info: &'i Self::TypeInfo) -> Option<&'i str> {
        Some("TerminusTypeCollection")
    }

    fn concrete_type_name(&self, _context: &Self::Context, info: &Self::TypeInfo) -> String {
        <Self as GraphQLType>::name(info).unwrap().to_string()
    }

    fn resolve_field(
        &self,
        info: &Self::TypeInfo,
        resolve_field_name: &str,
        arguments: &juniper::Arguments<DefaultScalarValue>,
        executor: &juniper::Executor<Self::Context, DefaultScalarValue>,
    ) -> juniper::ExecutionResult<DefaultScalarValue> {
        let field_name = GraphQLName(resolve_field_name.into());
        match resolve_field_name {
            "_getDocument" => {
                let context = executor.context();
                let document_context = context.document_context();
                let id: String = arguments.get("id").unwrap();
                let id: NodeVariety = node_variety(&id);
                let expanded_id = context
                    .type_collection()
                    .allframes
                    .context
                    .expand_instance(&id);
                let doc = document_context.get_document(expanded_id.as_str(), true, true)?;
                match doc {
                    Some(doc) => {
                        let json_string =
                            serde_json::to_string_pretty(&serde_json::Value::Object(doc)).unwrap();

                        Ok(Value::Scalar(DefaultScalarValue::String(json_string)))
                    }
                    None => Err("No such document".into()),
                }
            }
            "_count" => {
                let context = executor.context();
                let instance = match context.instance() {
                    Some(i) => i,
                    None => return Ok(Value::scalar(0)),
                };

                // Find which model filter was provided
                for (name, typedef) in info.allframes.frames.iter() {
                    if let TypeDefinition::Class(_) = typedef {
                        if let Some(filter) = arguments.get::<FilterInputObject>(name.as_str()) {
                            let count =
                                run_count_query(context, instance, &filter, name, &info.allframes)?;
                            return Ok(Value::scalar(count));
                        }
                    }
                }

                Err("_count requires exactly one model filter argument".into())
            }
            "_ChangeSet" => {
                let change_set = ChangeSet::<C>::new();
                executor.resolve(info, &change_set)
            }
            _ => {
                let zero_iter;
                let type_name;
                if let Some(restriction) = info.allframes.restrictions.get(&field_name) {
                    // This is a restriction. We're gonna have to call into prolog to get an iri list and turn it into an iterator over ids to use as a zero iter
                    type_name = &restriction.on;
                    let id_list = executor.context().ids_from_restriction(restriction)?;
                    zero_iter = Some(ClonableIterator::new(id_list.into_iter()));
                } else {
                    type_name = &field_name;
                    zero_iter = None;
                }
                let objects = match executor.context().instance() {
                    Some(instance) => run_filter_query(
                        executor.context(),
                        instance,
                        arguments,
                        type_name,
                        &info.allframes,
                        zero_iter,
                    )?,
                    None => vec![],
                };

                resolve_documents(objects, type_name, &info.allframes, executor)
            }
        }
    }
}

pub struct TerminusTypeInfo {
    class: GraphQLName<'static>,
    allframes: Arc<AllFrames>,
}

pub struct TerminusType<C: TerminusResolveContext> {
    id: u64,
    _phantom: std::marker::PhantomData<C>,
}

impl<C: TerminusResolveContext> TerminusType<C> {
    fn new(id: u64) -> Self {
        Self {
            id,
            _phantom: std::marker::PhantomData,
        }
    }

    fn type_iri(&self, instance: &SyncStoreLayer) -> Option<String> {
        instance
            .predicate_id(RDF_TYPE)
            .and_then(|pid| instance.single_triple_sp(self.id, pid))
            .and_then(|t| instance.id_object_node(t.object))
    }

    fn register_field<'r, T: GraphQLType>(
        registry: &mut Registry<'r, DefaultScalarValue>,
        field_name: &str,
        type_info: &T::TypeInfo,
        kind: FieldKind,
    ) -> Field<'r, DefaultScalarValue> {
        match kind {
            FieldKind::Required => registry.field::<T>(field_name, type_info),
            FieldKind::Optional => registry.field::<Option<T>>(field_name, type_info),
            FieldKind::Array => registry.field::<Vec<Option<T>>>(field_name, type_info),
            _ => registry.field::<Vec<T>>(field_name, type_info),
        }
    }

    /// Register a document link field. When the range class has
    /// subclasses the field is typed as the generated `Class_Possible`
    /// interface so that `... on Subclass` fragments are valid;
    /// otherwise it is typed as the concrete class object.
    fn register_link_field<'r>(
        registry: &mut Registry<'r, DefaultScalarValue>,
        field_name: &str,
        class: &GraphQLName,
        kind: FieldKind,
        allframes: &Arc<AllFrames>,
    ) -> Field<'r, DefaultScalarValue> {
        if allframes.subsumed(class).len() > 1 {
            Self::register_field::<TerminusInterface<C>>(
                registry,
                field_name,
                &TerminusInterfaceInfo {
                    class: class.as_static(),
                    interface_name: interface_name(class),
                    allframes: allframes.clone(),
                },
                kind,
            )
        } else {
            Self::register_field::<TerminusType<C>>(
                registry,
                field_name,
                &TerminusTypeInfo {
                    class: class.as_static(),
                    allframes: allframes.clone(),
                },
                kind,
            )
        }
    }

    fn generate_class_type<'r>(
        class_name: &GraphQLName,
        d: &ClassDefinition,
        info: &<Self as GraphQLValue>::TypeInfo,
        registry: &mut juniper::Registry<'r, DefaultScalarValue>,
    ) -> juniper::meta::MetaType<'r, DefaultScalarValue>
    where
        DefaultScalarValue: 'r,
    {
        let fields = Self::generate_class_fields(class_name, d, info, registry);
        let interface_types: Vec<_> = info
            .allframes
            .ancestors_of(class_name)
            .iter()
            .filter(|ancestor| info.allframes.subsumed(ancestor).len() > 1)
            .map(|ancestor| {
                registry.get_type::<TerminusInterface<C>>(&TerminusInterfaceInfo {
                    class: ancestor.as_static(),
                    interface_name: interface_name(ancestor),
                    allframes: info.allframes.clone(),
                })
            })
            .collect();
        registry
            .build_object_type::<TerminusType<C>>(info, &fields)
            .interfaces(&interface_types)
            .into_meta()
    }

    fn generate_class_fields<'r>(
        class_name: &GraphQLName,
        d: &ClassDefinition,
        info: &<Self as GraphQLValue>::TypeInfo,
        registry: &mut juniper::Registry<'r, DefaultScalarValue>,
    ) -> Vec<Field<'r, DefaultScalarValue>>
    where
        DefaultScalarValue: 'r,
    {
        let frames = &info.allframes;
        let mut fields: Vec<_> = d
            .fields()
            .iter()
            .map(|(field_name, field_definition)| {
                if let Some(document_type) = field_definition.document_type(frames) {
                    let field = Self::register_link_field(
                        registry,
                        field_name.as_str(),
                        document_type,
                        field_definition.kind(),
                        frames,
                    );

                    if field_definition.kind().is_collection() {
                        let class_definition =
                            info.allframes.frames[document_type].as_class_definition();
                        let new_info = TerminusTypeInfo {
                            class: document_type.as_static(),
                            allframes: info.allframes.clone(),
                        };
                        add_arguments(&new_info, registry, field, class_definition)
                    } else {
                        field
                    }
                } else if let Some(base_type) = field_definition.base_type() {
                    if type_is_bool(base_type) {
                        Self::register_field::<bool>(
                            registry,
                            field_name.as_str(),
                            &(),
                            field_definition.kind(),
                        )
                    } else if type_is_small_integer(base_type) {
                        Self::register_field::<i32>(
                            registry,
                            field_name.as_str(),
                            &(),
                            field_definition.kind(),
                        )
                    } else if type_is_big_integer(base_type) {
                        Self::register_field::<BigInt>(
                            registry,
                            field_name.as_str(),
                            &(),
                            field_definition.kind(),
                        )
                    } else if type_is_float(base_type) {
                        Self::register_field::<f64>(
                            registry,
                            field_name.as_str(),
                            &(),
                            field_definition.kind(),
                        )
                    } else if type_is_datetime(base_type) {
                        Self::register_field::<DateTime>(
                            registry,
                            field_name.as_str(),
                            &(),
                            field_definition.kind(),
                        )
                    } else if type_is_decimal(base_type) {
                        Self::register_field::<BigFloat>(
                            registry,
                            field_name.as_str(),
                            &(),
                            field_definition.kind(),
                        )
                    } else if type_is_json(base_type) {
                        Self::register_field::<GraphQLJSON>(
                            registry,
                            field_name.as_str(),
                            &(),
                            field_definition.kind(),
                        )
                    } else {
                        // assume stringy
                        Self::register_field::<String>(
                            registry,
                            field_name.as_str(),
                            &(),
                            field_definition.kind(),
                        )
                    }
                } else if let Some(enum_type) = field_definition.enum_type(frames) {
                    Self::register_field::<TerminusEnum>(
                        registry,
                        field_name.as_str(),
                        &(enum_type.as_static(), frames.clone()),
                        field_definition.kind(),
                    )
                } else {
                    Self::register_field::<ID>(
                        registry,
                        field_name.as_str(),
                        &(),
                        field_definition.kind(),
                    )
                }
            })
            .collect();

        let mut inverted_fields: Vec<_> = Vec::new();
        let database_class_name = &info.class;
        if let Some(inverted_type) = &frames.inverted.classes.get(database_class_name) {
            for (field_name, ifd) in inverted_type.domain.iter() {
                let class = &ifd.class;
                if !info.allframes.frames[class].is_document_type() {
                    continue;
                }
                let class_definition = info.allframes.frames[class].as_class_definition();
                let new_info = TerminusTypeInfo {
                    class: class.as_static(),
                    allframes: frames.clone(),
                };
                let field = Self::register_link_field(
                    registry,
                    field_name.as_str(),
                    class,
                    FieldKind::Set,
                    frames,
                );
                let field = add_arguments(&new_info, registry, field, class_definition);

                inverted_fields.push(field);
            }
        }
        fields.append(&mut inverted_fields);

        let mut path_fields: Vec<_> = Vec::new();
        for class in frames.frames.keys() {
            if !info.allframes.frames[class].is_document_type() {
                continue;
            }
            let field_name = path_to_class_name(class);
            let class_definition = info.allframes.frames[class].as_class_definition();
            let new_info = TerminusTypeInfo {
                class: class.as_static(),
                allframes: frames.clone(),
            };
            let field = Self::register_link_field(
                registry,
                field_name.as_str(),
                class,
                FieldKind::Set,
                frames,
            );
            let field = add_arguments(&new_info, registry, field, class_definition);
            let field = field.argument(registry.arg::<String>("path", &()));
            path_fields.push(field);
        }

        fields.append(&mut path_fields);

        let mut applicable_restrictions = Vec::new();
        for restriction in frames.restrictions.values() {
            if restriction.on == *class_name {
                applicable_restrictions.push(restriction.id.to_owned());
            }
        }

        if !applicable_restrictions.is_empty() {
            let enum_name = GraphQLName(format!("{class_name}_Restriction").into());
            let type_info = GeneratedEnumTypeInfo {
                name: enum_name.as_static(),
                values: applicable_restrictions,
            };

            let restriction_field = registry
                .field::<Option<GraphQLJSON>>("_restriction", &())
                .argument(registry.arg::<GeneratedEnum>("name", &type_info));

            fields.push(restriction_field);
        }

        fields.extend(standard_type_operators::<C>(registry));

        fields
    }
}

impl<C: TerminusResolveContext> GraphQLType for TerminusType<C> {
    fn name(info: &Self::TypeInfo) -> Option<&str> {
        Some(info.class.as_str())
    }

    fn meta<'r>(
        info: &Self::TypeInfo,
        registry: &mut juniper::Registry<'r, DefaultScalarValue>,
    ) -> juniper::meta::MetaType<'r, DefaultScalarValue>
    where
        DefaultScalarValue: 'r,
    {
        let class = &info.class;
        let allframes = &info.allframes;
        let frame = &allframes.frames[class];
        match frame {
            TypeDefinition::Class(d) => Self::generate_class_type(class, d, info, registry),
            TypeDefinition::Enum(_) => panic!("no enum expected here"),
        }
    }
}

fn rewind_rdf_list(instance: &dyn Layer, cons_id: u64) -> Option<u64> {
    if let Some(rdf_rest) = instance.predicate_id(RDF_REST) {
        let mut cons = Some(cons_id);
        while let Some(id) = cons {
            let res = instance
                .triples_o(id)
                .filter(|t| t.predicate == rdf_rest)
                .map(|t| t.subject)
                .next();
            if res.is_none() {
                return cons;
            } else {
                cons = res
            }
        }
        cons
    } else {
        None
    }
}

fn subject_has_type(instance: &dyn Layer, subject_id: u64, class: &str) -> bool {
    if let Some(rdf_type_id) = instance.predicate_id(RDF_TYPE) {
        if let Some(class_id) = instance.object_node_id(class) {
            instance.triple_exists(subject_id, rdf_type_id, class_id)
        } else {
            false
        }
    } else {
        false
    }
}

impl<C: TerminusResolveContext> GraphQLValue for TerminusType<C> {
    type Context = C;

    type TypeInfo = TerminusTypeInfo;

    fn type_name<'i>(&self, info: &'i Self::TypeInfo) -> Option<&'i str> {
        Some(info.class.as_str())
    }

    fn concrete_type_name(&self, context: &Self::Context, info: &Self::TypeInfo) -> String {
        let instance = context
            .instance()
            .expect("documents are only resolved when an instance layer exists");
        let type_iri = self
            .type_iri(instance)
            .expect("document instance should have an rdf:type");
        info.allframes
            .iri_to_graphql_name(&IriName(type_iri))
            .to_string()
    }

    fn resolve_into_type(
        &self,
        info: &Self::TypeInfo,
        type_name: &str,
        selection_set: Option<&[juniper::Selection<DefaultScalarValue>]>,
        executor: &juniper::Executor<Self::Context, DefaultScalarValue>,
    ) -> juniper::ExecutionResult<DefaultScalarValue> {
        if self.type_name(info) == Some(type_name)
            || self.concrete_type_name(executor.context(), info) == type_name
        {
            self.resolve(info, selection_set, executor)
        } else {
            panic!("GraphQLValue::resolve_into_type() must be implemented by unions and interfaces")
        }
    }

    fn resolve_field(
        &self,
        info: &Self::TypeInfo,
        field_name: &str,
        arguments: &juniper::Arguments,
        executor: &juniper::Executor<Self::Context, DefaultScalarValue>,
    ) -> juniper::ExecutionResult {
        let field_name = GraphQLName(field_name.into());
        let get_info = || {
            // TODO: should this really be with a `?`? having an id,
            // we should always have had this instance layer at some
            // point. not having it here would be a weird bug.
            let instance = executor.context().instance()?;
            // For deleted documents in _ChangeSet, the data may only exist
            // in the parent layer. Fall back to parent_instance if the
            // current instance doesn't have this subject.
            // Only check when we have a subscription context (ChangeSet);
            // skip for regular queries to avoid unnecessary I/O.
            let instance = if let Some(sub_ctx) = executor.context().as_subscription_context() {
                if let Some(parent) = sub_ctx.parent_instance() {
                    if !instance.triples_s(self.id).next().is_some() {
                        parent
                    } else {
                        instance
                    }
                } else {
                    instance
                }
            } else {
                instance
            };
            if field_name.as_str() == "_id" {
                let full_id = instance.id_subject(self.id)?;
                let id = if executor.context().compress_ids() {
                    executor
                        .context()
                        .document_context()
                        .compress_instance_id(&full_id)
                } else {
                    full_id
                };
                return Some(Ok(Value::Scalar(DefaultScalarValue::String(id))));
            }
            if field_name.as_str() == "_json" {
                // For deleted documents in _ChangeSet, the document may only
                // exist in the parent layer. Use a DocumentContext built from
                // the parent instance if the current instance doesn't have
                // this subject.
                let parent_doc_context;
                let document_context = if let Some(sub_ctx) =
                    executor.context().as_subscription_context()
                {
                    if let Some(parent) = sub_ctx.parent_instance() {
                        if !instance.triples_s(self.id).next().is_some() {
                            parent_doc_context =
                                DocumentContext::new(sub_ctx.schema.clone(), Some(parent.clone()));
                            &parent_doc_context
                        } else {
                            executor.context().document_context()
                        }
                    } else {
                        executor.context().document_context()
                    }
                } else {
                    executor.context().document_context()
                };
                let doc = document_context.get_id_document(self.id, true, true);
                match doc {
                    Ok(Some(doc)) => {
                        let json_string =
                            serde_json::to_string_pretty(&serde_json::Value::Object(doc)).unwrap();

                        return Some(Ok(Value::Scalar(DefaultScalarValue::String(json_string))));
                    }
                    Ok(None) => panic!("document lookup failed unexpectedly"),
                    Err(e) => return Some(Err(e.into())),
                }
            }

            let allframes = &info.allframes;
            let class = &info.class;

            if field_name.as_str() == "_type" {
                return self.type_iri(instance).map(|ty| {
                    let small_ty = allframes.iri_to_graphql_name(&IriName(ty));
                    Ok(Value::Scalar(DefaultScalarValue::String(
                        small_ty.to_string(),
                    )))
                });
            }

            // Subscription metadata: _CommitMetadata is a nested object type.
            // Construct a CommitMetadata from the context and resolve it
            // via the executor. For regular queries, all fields return null.
            if field_name.as_str() == "_CommitMetadata" {
                let commit_metadata = CommitMetadata::<C>::from_context(executor.context());
                return Some(executor.resolve(&(), &commit_metadata).map(|r| r));
            }

            if let Some(reverse_link) = allframes.reverse_link(class, &field_name) {
                let property = &reverse_link.property;
                let domain = &reverse_link.class;
                let kind = &reverse_link.kind;
                let property_iri: IriName = allframes
                    .graphql_property_to_iri(domain, property)
                    .unwrap()
                    .clone();
                let domain_iri: IriName = allframes.graphql_to_iri_name(domain);
                let field_id = instance.predicate_id(property_iri.as_str())?;
                // List and array are special since they are *deep* objects
                match kind {
                    FieldKind::List => {
                        let instance1 = instance.clone();
                        let instance2 = instance.clone();
                        let instance3 = instance.clone();
                        let object_ids = instance
                            .triples_o(self.id)
                            .flat_map(move |t| {
                                instance1
                                    .predicate_id(RDF_FIRST)
                                    .filter(|rdf_first| t.predicate == *rdf_first)
                                    .map(|_| t.subject)
                            })
                            .flat_map(move |cons| rewind_rdf_list(&instance2, cons))
                            .flat_map(move |o| {
                                instance3
                                    .triples_o(o)
                                    .filter(|t| {
                                        t.predicate == field_id
                                            && subject_has_type(
                                                &instance3,
                                                t.subject,
                                                domain_iri.as_str(),
                                            )
                                    })
                                    .map(|t| t.subject)
                                    .next()
                            });
                        collect_into_graphql_list(
                            ListElementType {
                                doc_type: Some(domain),
                                enum_type: None,
                                is_json: false,
                            },
                            executor,
                            info,
                            arguments,
                            ClonableIterator::new(CachedClonableIterator::new(object_ids)),
                            instance,
                        )
                    }
                    FieldKind::Array => {
                        let instance1 = instance.clone();
                        let instance2 = instance.clone();
                        let instance3 = instance.clone();
                        let object_ids = instance
                            .triples_o(self.id)
                            .flat_map(move |t| {
                                instance1
                                    .predicate_id(SYS_VALUE)
                                    .filter(|sys_value| t.predicate == *sys_value)
                                    .map(|_| t.subject)
                            })
                            .flat_map(move |o| {
                                instance2
                                    .triples_o(o)
                                    .filter(|t| {
                                        t.predicate == field_id
                                            && subject_has_type(
                                                &instance3,
                                                t.subject,
                                                domain_iri.as_str(),
                                            )
                                    })
                                    .map(|t| t.subject)
                                    .next()
                            });
                        collect_into_graphql_list(
                            ListElementType {
                                doc_type: Some(domain),
                                enum_type: None,
                                is_json: false,
                            },
                            executor,
                            info,
                            arguments,
                            ClonableIterator::new(CachedClonableIterator::new(object_ids)),
                            instance,
                        )
                    }
                    _ => {
                        let instance1 = instance.clone();
                        let object_ids = instance
                            .triples_o(self.id)
                            .filter(move |t| {
                                t.predicate == field_id
                                    && subject_has_type(&instance1, t.subject, domain_iri.as_str())
                            })
                            .map(|t| t.subject);
                        collect_into_graphql_list(
                            ListElementType {
                                doc_type: Some(domain),
                                enum_type: None,
                                is_json: false,
                            },
                            executor,
                            info,
                            arguments,
                            ClonableIterator::new(CachedClonableIterator::new(object_ids)),
                            instance,
                        )
                    }
                }
            } else if let Some(class) = path_field_to_class(&field_name) {
                let ids = vec![self.id].into_iter();
                collect_into_graphql_list(
                    ListElementType {
                        doc_type: Some(&class),
                        enum_type: None,
                        is_json: false,
                    },
                    executor,
                    info,
                    arguments,
                    ClonableIterator::new(CachedClonableIterator::new(ids)),
                    instance,
                )
            } else if field_name.as_str() == "_restriction" {
                // fetch argument
                let restriction_enum_value: GeneratedEnum = arguments.get("name")?;
                let original_restriction = &allframes
                    .class_renaming
                    .get_by_left(&restriction_enum_value.value)
                    .unwrap();

                let result =
                    id_matches_restriction(executor.context(), original_restriction, self.id);

                match result {
                    Ok(Some(reason)) => Some(Ok(graphql_value!(reason))),
                    Ok(None) => Some(Ok(graphql_value!(None))),
                    Err(e) => Some(Err(e)),
                }
            } else {
                let frame = &allframes.frames[&info.class];
                let field_name_expanded: &IriName;
                let doc_type;
                let enum_type;
                let kind;
                let is_json;
                match frame {
                    TypeDefinition::Class(c) => {
                        let field = &c.resolve_field(&field_name);
                        field_name_expanded =
                            c.graphql_to_iri_name(&allframes.context, &field_name);

                        doc_type = field.document_type(allframes);
                        enum_type = field.enum_type(allframes);
                        kind = field.kind();
                        is_json = field.is_json_type();
                    }
                    _ => panic!("expected only a class at this level"),
                }
                let field_id_opt = instance.predicate_id(field_name_expanded.as_str());
                if field_id_opt.is_none() {
                    match kind {
                        FieldKind::Array
                        | FieldKind::List
                        | FieldKind::Cardinality
                        | FieldKind::Set => return Some(Ok(graphql_value!([]))),
                        _ => return None,
                    }
                };
                let field_id = field_id_opt.unwrap();
                match kind {
                    FieldKind::Required => {
                        let object_id = instance.single_triple_sp(self.id, field_id)?.object;
                        extract_fragment(
                            executor, info, instance, object_id, doc_type, enum_type, is_json,
                        )
                    }
                    FieldKind::Optional => {
                        let object_id = instance
                            .single_triple_sp(self.id, field_id)
                            .map(|t| t.object);
                        match object_id {
                            Some(object_id) => extract_fragment(
                                executor, info, instance, object_id, doc_type, enum_type, is_json,
                            ),
                            None => Some(Ok(Value::Null)),
                        }
                    }
                    FieldKind::Set => {
                        let object_ids = ClonableIterator::new(CachedClonableIterator::new(
                            instance.triples_sp(self.id, field_id).map(|t| t.object),
                        ));
                        collect_into_graphql_list(
                            ListElementType {
                                doc_type,
                                enum_type,
                                is_json,
                            },
                            executor,
                            info,
                            arguments,
                            object_ids,
                            instance,
                        )
                    }
                    FieldKind::Cardinality => {
                        // pretty much a set actually
                        let object_ids = ClonableIterator::new(CachedClonableIterator::new(
                            instance.triples_sp(self.id, field_id).map(|t| t.object),
                        ));
                        collect_into_graphql_list(
                            ListElementType {
                                doc_type,
                                enum_type,
                                is_json,
                            },
                            executor,
                            info,
                            arguments,
                            object_ids,
                            instance,
                        )
                    }
                    FieldKind::List => match instance.single_triple_sp(self.id, field_id) {
                        Some(list_triple) => {
                            let list_id = list_triple.object;
                            let object_ids = ClonableIterator::new(CachedClonableIterator::new(
                                RdfListIterator {
                                    layer: instance,
                                    cur: list_id,
                                    rdf_first_id: instance.predicate_id(RDF_FIRST),
                                    rdf_rest_id: instance.predicate_id(RDF_REST),
                                    rdf_nil_id: instance.subject_id(RDF_NIL),
                                },
                            ));
                            collect_into_graphql_list(
                                ListElementType {
                                    doc_type,
                                    enum_type,
                                    is_json,
                                },
                                executor,
                                info,
                                arguments,
                                object_ids,
                                instance,
                            )
                        }
                        None => Some(Ok(graphql_value!([]))),
                    },
                    FieldKind::Array => {
                        let array_element_ids: Box<dyn Iterator<Item = IdTriple> + Send> =
                            Box::new(instance.triples_sp(self.id, field_id));
                        let sys_index_ids = retrieve_all_index_ids(instance);
                        let array_iterator = SimpleArrayIterator(ArrayIterator {
                            layer: instance,
                            it: array_element_ids.peekable(),
                            subject: self.id,
                            predicate: field_id,
                            last_index: None,
                            sys_index_ids: &sys_index_ids,
                            sys_value_id: instance.predicate_id(SYS_VALUE),
                        });

                        let mut elements: Vec<_> = array_iterator.collect();
                        elements.sort();
                        let elements_iterator = ClonableIterator::new(CachedClonableIterator::new(
                            elements.into_iter().map(|(_, elt)| elt),
                        ));
                        collect_into_graphql_list(
                            ListElementType {
                                doc_type,
                                enum_type,
                                is_json,
                            },
                            executor,
                            info,
                            arguments,
                            elements_iterator,
                            instance,
                        )
                    }
                }
            }
        };

        let x: Option<Result<_, juniper::FieldError<_>>> = get_info();
        match x {
            Some(r) => r,
            None => Ok(Value::Null),
        }
    }
}

fn extract_fragment<C: TerminusResolveContext>(
    executor: &juniper::Executor<C, DefaultScalarValue>,
    info: &TerminusTypeInfo,
    instance: &SyncStoreLayer,
    object_id: u64,
    doc_type: Option<&GraphQLName<'_>>,
    enum_type: Option<&GraphQLName<'_>>,
    is_json: bool,
) -> Option<Result<juniper::Value, juniper::FieldError>> {
    if let Some(doc_type) = doc_type {
        if info.allframes.subsumed(doc_type).len() > 1 {
            Some(executor.resolve(
                &TerminusInterfaceInfo {
                    class: doc_type.as_static(),
                    interface_name: interface_name(doc_type),
                    allframes: info.allframes.clone(),
                },
                &TerminusInterface::<C>::new(object_id),
            ))
        } else {
            Some(executor.resolve(
                &TerminusTypeInfo {
                    class: doc_type.as_static(),
                    allframes: info.allframes.clone(),
                },
                &TerminusType::<C>::new(object_id),
            ))
        }
    } else if let Some(enum_type) = enum_type {
        let value = extract_enum_fragment(info, instance, object_id, enum_type);
        Some(Ok(value))
    } else if is_json {
        let val = extract_json_fragment(instance, object_id);
        Some(val)
    } else {
        let obj = instance.id_object(object_id)?;
        match obj {
            ObjectType::Node(n) => Some(Ok(n.into())),
            ObjectType::Value(v) => Some(Ok(match v.datatype() {
                Datatype::QName | Datatype::SQName => {
                    juniper::Value::Scalar(DefaultScalarValue::String(clark_to_lexical(
                        &value_to_string(&v),
                        &crate::doc::prefix::get_layer_reverse_prefix_map(instance),
                    )))
                }
                _ => value_to_graphql(&v),
            })),
        }
    }
}

pub fn enum_type_and_node_to_iri_name(enum_type: &IriName, enum_uri: &IriName) -> IriName {
    IriName(enum_node_to_value(enum_type.as_str(), enum_uri.as_str()))
}

fn extract_enum_fragment(
    info: &TerminusTypeInfo,
    instance: &SyncStoreLayer,
    object_id: u64,
    enum_type: &GraphQLName<'_>,
) -> juniper::Value {
    let enum_uri = IriName(instance.id_object_node(object_id).unwrap());
    let qualified_enum_type = info.allframes.graphql_to_iri_name(enum_type);
    let enum_value = enum_type_and_node_to_iri_name(&qualified_enum_type, &enum_uri);
    let enum_definition = info.allframes.frames[enum_type].as_enum_definition();
    juniper::Value::Scalar(DefaultScalarValue::String(
        enum_definition.name_value(&enum_value).to_string(),
    ))
}

fn extract_json_fragment(
    instance: &SyncStoreLayer,
    object_id: u64,
) -> Result<juniper::Value, juniper::FieldError> {
    // TODO this should really not just recreate a context, but it's cheap enough since it is schema independent.
    let context = DocumentContext::new_json(Some(instance.clone()));
    let doc = context.get_id_document(object_id, true, true)?;
    if let Some(mut doc) = doc {
        // Check if this is a sys:JSON primitive/array with @value wrapper
        // Primitives and arrays have @value key (and possibly only @value)
        // Objects have actual field keys without @value wrapper
        let is_primitive_or_array = doc.contains_key("@value") && doc.len() <= 2;

        let json = if is_primitive_or_array {
            // For primitives and arrays, extract just the @value content
            doc.remove("@value").unwrap()
        } else {
            // For objects, serialize the whole document
            serde_json::Value::Object(doc)
        };
        Ok(juniper::Value::Scalar(DefaultScalarValue::String(
            json.to_string(),
        )))
    } else {
        panic!("could not extract json fragment");
    }
}

/// An enum type that is generated dynamically
pub struct GeneratedEnumTypeInfo {
    pub name: GraphQLName<'static>,
    pub values: Vec<GraphQLName<'static>>,
}

/// An enum value that is generated dynamically
pub struct GeneratedEnum {
    pub value: GraphQLName<'static>,
}

impl GraphQLValue for GeneratedEnum {
    type Context = ();

    type TypeInfo = GeneratedEnumTypeInfo;

    fn type_name<'i>(&self, info: &'i Self::TypeInfo) -> Option<&'i str> {
        Some(info.name.as_str())
    }
}

impl GraphQLType for GeneratedEnum {
    fn name(info: &Self::TypeInfo) -> Option<&str> {
        Some(info.name.as_str())
    }

    fn meta<'r>(
        info: &Self::TypeInfo,
        registry: &mut Registry<'r, DefaultScalarValue>,
    ) -> juniper::meta::MetaType<'r, DefaultScalarValue>
    where
        DefaultScalarValue: 'r,
    {
        let values: Vec<_> = info
            .values
            .iter()
            .map(|v| EnumValue {
                name: v.to_string(),
                description: None,
                deprecation_status: DeprecationStatus::Current,
            })
            .collect();
        registry
            .build_enum_type::<GeneratedEnum>(info, &values)
            .into_meta()
    }
}

impl FromInputValue for GeneratedEnum {
    fn from_input_value(v: &InputValue<DefaultScalarValue>) -> Option<Self> {
        match v {
            InputValue::Enum(value) => Some(Self {
                value: GraphQLName(Cow::Owned(value.into())),
            }),
            InputValue::Scalar(DefaultScalarValue::String(value)) => Some(Self {
                value: GraphQLName(Cow::Owned(value.into())),
            }),
            _ => None,
        }
    }
}

pub struct TerminusEnum {
    pub value: GraphQLName<'static>,
}

impl GraphQLType for TerminusEnum {
    fn name(info: &Self::TypeInfo) -> Option<&str> {
        Some(info.0.as_str())
    }

    fn meta<'r>(
        info: &Self::TypeInfo,
        registry: &mut juniper::Registry<'r, DefaultScalarValue>,
    ) -> juniper::meta::MetaType<'r, DefaultScalarValue>
    where
        DefaultScalarValue: 'r,
    {
        if let TypeDefinition::Enum(e) = &info.1.frames[&info.0] {
            let values: Vec<_> = e
                .values
                .iter()
                .map(|v| -> EnumValue {
                    EnumValue {
                        name: v.to_string(),
                        description: None,
                        deprecation_status: DeprecationStatus::Current,
                    }
                })
                .collect();

            registry
                .build_enum_type::<TerminusEnum>(info, &values)
                .into_meta()
        } else {
            panic!("tried to build meta for enum but this is not an enum");
        }
    }
}

impl FromInputValue for TerminusEnum {
    fn from_input_value(v: &InputValue<DefaultScalarValue>) -> Option<Self> {
        match v {
            InputValue::Enum(value) => Some(Self {
                value: GraphQLName(value.to_string().into()),
            }),
            InputValue::Scalar(DefaultScalarValue::String(value)) => Some(Self {
                value: GraphQLName(value.to_string().into()),
            }),
            _ => None,
        }
    }
}

impl GraphQLValue for TerminusEnum {
    type Context = ();

    type TypeInfo = (GraphQLName<'static>, Arc<AllFrames>);

    fn type_name<'i>(&self, _info: &'i Self::TypeInfo) -> Option<&'i str> {
        Some("TerminusEnum")
    }
}

/// TypeInfo for the generated `Class_Possible` interface. `class` is the
/// declared base class used for field generation; `interface_name` is the
/// name the interface is registered under.
pub struct TerminusInterfaceInfo {
    pub class: GraphQLName<'static>,
    pub interface_name: GraphQLName<'static>,
    pub allframes: Arc<AllFrames>,
}

/// A document id typed at a base class position whose range class has
/// subclasses. Field and fragment resolution delegate to `TerminusType`
/// with the document's concrete class so subclass fields resolve.
pub struct TerminusInterface<C: TerminusResolveContext> {
    id: u64,
    _phantom: std::marker::PhantomData<C>,
}

impl<C: TerminusResolveContext> TerminusInterface<C> {
    fn new(id: u64) -> Self {
        Self {
            id,
            _phantom: std::marker::PhantomData,
        }
    }

    /// TerminusTypeInfo for the declared base class.
    fn object_info(info: &TerminusInterfaceInfo) -> TerminusTypeInfo {
        TerminusTypeInfo {
            class: info.class.as_static(),
            allframes: info.allframes.clone(),
        }
    }
}

impl<C: TerminusResolveContext> GraphQLType for TerminusInterface<C> {
    fn name(info: &Self::TypeInfo) -> Option<&str> {
        Some(info.interface_name.as_str())
    }

    fn meta<'r>(
        info: &Self::TypeInfo,
        registry: &mut juniper::Registry<'r, DefaultScalarValue>,
    ) -> juniper::meta::MetaType<'r, DefaultScalarValue>
    where
        DefaultScalarValue: 'r,
    {
        let allframes = &info.allframes;
        let frame = &allframes.frames[&info.class];
        match frame {
            TypeDefinition::Class(d) => {
                let obj_info = Self::object_info(info);
                let fields =
                    TerminusType::<C>::generate_class_fields(&info.class, d, &obj_info, registry);
                registry
                    .build_interface_type::<TerminusInterface<C>>(info, &fields)
                    .into_meta()
            }
            TypeDefinition::Enum(_) => panic!("no enum expected here"),
        }
    }
}

impl<C: TerminusResolveContext> GraphQLValue for TerminusInterface<C> {
    type Context = C;

    type TypeInfo = TerminusInterfaceInfo;

    fn type_name<'i>(&self, info: &'i Self::TypeInfo) -> Option<&'i str> {
        Some(info.interface_name.as_str())
    }

    fn concrete_type_name(&self, context: &Self::Context, info: &Self::TypeInfo) -> String {
        TerminusType::<C>::new(self.id).concrete_type_name(context, &Self::object_info(info))
    }

    fn resolve_into_type(
        &self,
        info: &Self::TypeInfo,
        type_name: &str,
        selection_set: Option<&[juniper::Selection<DefaultScalarValue>]>,
        executor: &juniper::Executor<Self::Context, DefaultScalarValue>,
    ) -> juniper::ExecutionResult<DefaultScalarValue> {
        // Juniper calls this only when `type_name` is the document's
        // concrete class, so resolve the selection with that class's
        // TypeInfo — its object meta carries the fragment's fields.
        let concrete = TerminusTypeInfo {
            class: GraphQLName(type_name.to_string().into()),
            allframes: info.allframes.clone(),
        };
        TerminusType::<C>::new(self.id).resolve(&concrete, selection_set, executor)
    }

    fn resolve_field(
        &self,
        info: &Self::TypeInfo,
        field_name: &str,
        arguments: &juniper::Arguments,
        executor: &juniper::Executor<Self::Context, DefaultScalarValue>,
    ) -> juniper::ExecutionResult {
        // Interface positions only expose base-class fields, all of
        // which the base class definition carries, so resolve with the
        // declared class info — no concrete rdf:type read needed here.
        TerminusType::<C>::new(self.id).resolve_field(
            &Self::object_info(info),
            field_name,
            arguments,
            executor,
        )
    }
}

struct SimpleArrayIterator<'a, L: Layer>(ArrayIterator<'a, L>);

impl<'a, L: Layer> Iterator for SimpleArrayIterator<'a, L> {
    type Item = (Vec<usize>, u64);

    fn next(&mut self) -> Option<Self::Item> {
        let result = self.0.next();
        match result {
            None => None,
            Some(element) => {
                let mut index = None;
                std::mem::swap(&mut index, &mut self.0.last_index);

                Some((index.unwrap(), element))
            }
        }
    }
}

struct ListElementType<'a> {
    doc_type: Option<&'a GraphQLName<'a>>,
    enum_type: Option<&'a GraphQLName<'a>>,
    is_json: bool,
}

/// Resolve document ids against `class`. When the class has subclasses
/// the values are `TerminusInterface` resolved against the `Class_Possible`
/// interface; otherwise they are `TerminusType` objects.
fn resolve_documents<C: TerminusResolveContext>(
    object_ids: Vec<u64>,
    class: &GraphQLName,
    allframes: &Arc<AllFrames>,
    executor: &juniper::Executor<C>,
) -> juniper::ExecutionResult<DefaultScalarValue> {
    if allframes.subsumed(class).len() > 1 {
        let objects: Vec<_> = object_ids
            .into_iter()
            .map(TerminusInterface::<C>::new)
            .collect();
        executor.resolve(
            &TerminusInterfaceInfo {
                class: class.as_static(),
                interface_name: interface_name(class),
                allframes: allframes.clone(),
            },
            &objects,
        )
    } else {
        let objects: Vec<_> = object_ids.into_iter().map(TerminusType::<C>::new).collect();
        executor.resolve(
            &TerminusTypeInfo {
                class: class.as_static(),
                allframes: allframes.clone(),
            },
            &objects,
        )
    }
}

fn collect_into_graphql_list<'a, C: TerminusResolveContext>(
    element_type: ListElementType<'a>,
    executor: &'a juniper::Executor<C>,
    info: &'a TerminusTypeInfo,
    arguments: &'a juniper::Arguments,
    object_ids: ClonableIterator<'a, u64>,
    instance: &'a SyncStoreLayer,
) -> Option<Result<Value, juniper::FieldError>> {
    let ListElementType {
        doc_type,
        enum_type,
        is_json,
    } = element_type;
    if let Some(doc_type) = doc_type {
        let object_ids = match executor.context().instance() {
            Some(instance) => match run_filter_query(
                executor.context(),
                instance,
                arguments,
                doc_type,
                &info.allframes,
                Some(object_ids),
            ) {
                Ok(object_ids) => object_ids,
                Err(error) => return Some(Err(error)),
            },
            None => vec![],
        };
        Some(resolve_documents(
            object_ids,
            doc_type,
            &info.allframes,
            executor,
        ))
    } else if let Some(enum_type) = enum_type {
        let vals: Vec<_> = object_ids
            .map(|o| extract_enum_fragment(info, instance, o, enum_type))
            .collect();
        Some(Ok(Value::List(vals)))
    } else if is_json {
        let mut vals: Vec<_> = Vec::new();
        for o in object_ids {
            let fragment = extract_json_fragment(instance, o);
            if fragment.is_err() {
                return Some(fragment);
            }
            let fragment = fragment.unwrap();
            vals.push(fragment);
        }
        Some(Ok(Value::List(vals)))
    } else {
        let vals: Vec<_> = object_ids
            .map(|o| match instance.id_object(o).unwrap() {
                ObjectType::Node(n) => graphql_value!(n),
                ObjectType::Value(v) => match v.datatype() {
                    Datatype::QName | Datatype::SQName => {
                        juniper::Value::Scalar(DefaultScalarValue::String(clark_to_lexical(
                            &value_to_string(&v),
                            &crate::doc::prefix::get_layer_reverse_prefix_map(instance),
                        )))
                    }
                    _ => value_to_graphql(&v),
                },
            })
            .collect();
        Some(Ok(Value::List(vals)))
    }
}

#[derive(GraphQLEnum, Clone, Copy)]
pub enum TerminusOrdering {
    Asc,
    Desc,
}

pub struct TerminusOrderBy {
    pub fields: Vec<(GraphQLName<'static>, TerminusOrdering)>,
}

impl FromInputValue for TerminusOrderBy {
    fn from_input_value(v: &InputValue<DefaultScalarValue>) -> Option<Self> {
        if let InputValue::Object(o) = v {
            let fields: Vec<_> = o
                .iter()
                .map(|(k, v)| {
                    (
                        GraphQLName(Cow::Owned(k.item.to_owned())),
                        TerminusOrdering::from_input_value(&v.item).unwrap(),
                    )
                })
                .collect();

            Some(Self { fields })
        } else {
            None
        }
    }
}

impl GraphQLType for TerminusOrderBy {
    fn name(info: &Self::TypeInfo) -> Option<&str> {
        Some(info.ordering_name.as_str())
    }

    fn meta<'r>(
        info: &Self::TypeInfo,
        registry: &mut Registry<'r, DefaultScalarValue>,
    ) -> juniper::meta::MetaType<'r, DefaultScalarValue>
    where
        DefaultScalarValue: 'r,
    {
        let frames = &info.allframes;
        if let TypeDefinition::Class(d) = &frames.frames[&info.type_name] {
            let arguments: Vec<_> = d
                .fields
                .iter()
                .filter_map(|(field_name, field_definition)| {
                    if field_definition.base_type().is_some() {
                        Some(registry.arg::<Option<TerminusOrdering>>(field_name.as_str(), &()))
                    } else {
                        None
                    }
                })
                .collect();

            registry
                .build_input_object_type::<TerminusOrderBy>(info, &arguments)
                .into_meta()
        } else {
            panic!("shouldn't be here");
        }
    }
}

impl GraphQLValue for TerminusOrderBy {
    type Context = ();

    type TypeInfo = TerminusOrderingInfo;

    fn type_name<'i>(&self, info: &'i Self::TypeInfo) -> Option<&'i str> {
        Some(info.ordering_name.as_str())
    }

    fn resolve_field(
        &self,
        _info: &Self::TypeInfo,
        _field_name: &str,
        _arguments: &juniper::Arguments<DefaultScalarValue>,
        _executor: &juniper::Executor<Self::Context, DefaultScalarValue>,
    ) -> juniper::ExecutionResult<DefaultScalarValue> {
        panic!("GraphQLValue::resolve_field() must be implemented by objects and interfaces");
    }
}

#[derive(Debug, Clone)]
pub struct BigInt(pub String);

#[juniper::graphql_scalar(
    name = "BigInt",
    description = "The `BigInt` scalar type represents non-fractional signed whole numeric values."
)]
impl<S> GraphQLScalar for BigInt
where
    S: juniper::ScalarValue,
{
    fn resolve(&self) -> juniper::Value {
        juniper::Value::scalar(self.0.to_owned())
    }

    fn from_input_value(value: &juniper::InputValue) -> Option<Self> {
        value
            .as_string_value()
            .filter(|s| s.parse::<Integer>().is_ok())
            .map(|s| Self(s.to_owned()))
    }

    fn from_str<'a>(value: ScalarToken<'a>) -> juniper::ParseScalarResult<'a, S> {
        match value {
            // An integer literal arrives as a string scalar so the full
            // precision survives validation as a BigInt.
            ScalarToken::Int(v) => {
                <String as juniper::ParseScalarValue<S>>::from_str(ScalarToken::String(v))
            }
            _ => <String as juniper::ParseScalarValue<S>>::from_str(value),
        }
    }
}

/// Checks if a string looks like a JSON object or array by examining its
/// first and last non-whitespace characters. This is an intentional first-pass
/// filter for the `JSON` scalar type: the `json` argument in mutations always
/// expects a document (object) or list of documents (array), so bare JSON
/// primitives like `"42"` or `"true"` are rejected at the GraphQL type layer.
/// Malformed strings that pass this check (e.g. `"{not json}"`) are caught
/// downstream by the Prolog document layer's JSON parser.
pub(crate) fn is_json_value(s: &str) -> bool {
    let trimmed = s.trim();
    (trimmed.starts_with('{') && trimmed.ends_with('}'))
        || (trimmed.starts_with('[') && trimmed.ends_with(']'))
}

#[derive(Debug, Clone)]
pub struct GraphQLJSON(pub String);

#[juniper::graphql_scalar(name = "JSON", description = "An arbitrary JSON value.")]
impl<S> GraphQLScalar for GraphQLJSON
where
    S: juniper::ScalarValue,
{
    fn resolve(&self) -> juniper::Value {
        juniper::Value::scalar(self.0.to_owned())
    }

    fn from_input_value(value: &juniper::InputValue) -> Option<Self> {
        value
            .as_string_value()
            .filter(|s| is_json_value(s))
            .map(|s| Self(s.to_owned()))
    }

    fn from_str<'a>(value: juniper::ScalarToken<'a>) -> juniper::ParseScalarResult<'a, S> {
        <String as juniper::ParseScalarValue<S>>::from_str(value)
    }
}

#[derive(Debug, Clone)]
pub struct DateTime(pub String);

#[juniper::graphql_scalar(
    name = "DateTime",
    description = "The `DateTime` scalar type represents a date encoded as a string using the RFC 3339 profile of the ISO 8601 standard for representation of dates and times using the Gregorian calendar."
)]
impl<S> GraphQLScalar for DateTime
where
    S: juniper::ScalarValue,
{
    fn resolve(&self) -> juniper::Value {
        juniper::Value::scalar(self.0.to_owned())
    }

    fn from_input_value(value: &juniper::InputValue) -> Option<Self> {
        value.as_string_value().map(|s| Self(s.to_owned()))
    }

    fn from_str<'a>(value: juniper::ScalarToken<'a>) -> juniper::ParseScalarResult<'a, S> {
        <String as juniper::ParseScalarValue<S>>::from_str(value)
    }
}

#[derive(Debug, Clone)]
pub struct BigFloat(pub String);

#[juniper::graphql_scalar(
    name = "BigFloat",
    description = "The `BigFloat` scalar type represents an arbitrary precision decimal."
)]
impl<S> GraphQLScalar for BigFloat
where
    S: juniper::ScalarValue,
{
    fn resolve(&self) -> juniper::Value {
        // Use marker for post-processing to JSON number with 20-digit precision
        let marker = format!("__TERMINUS_NUM__{}", self.0);
        juniper::Value::scalar(marker)
    }

    fn from_input_value(value: &juniper::InputValue) -> Option<Self> {
        value
            .as_string_value()
            .filter(|s| Decimal::new(s.to_string()).is_ok())
            .map(|s| Self(s.to_owned()))
    }

    fn from_str<'a>(value: ScalarToken<'a>) -> juniper::ParseScalarResult<'a, S> {
        match value {
            // Numeric literals arrive as string scalars so the written
            // precision survives validation as a BigFloat.
            ScalarToken::Int(v) | ScalarToken::Float(v) => {
                <String as juniper::ParseScalarValue<S>>::from_str(ScalarToken::String(v))
            }
            _ => <String as juniper::ParseScalarValue<S>>::from_str(value),
        }
    }
}

#[derive(GraphQLEnum, Clone, Copy, Debug, Eq, PartialEq)]
pub enum GraphType {
    InstanceGraph,
    SchemaGraph,
}

// --- ChangeSet type ---
//
// GraphQL type `_ChangeSet` — batched changes per commit.
// Exposes `{Class}_added`, `{Class}_changed`, `{Class}_deleted` fields per
// class (each returning `Vec<TerminusType<C>>`), plus a `_CommitMetadata`
// field for commit metadata. Used on both the Subscription root (for
// parsing) and the Query root (for resolution and on-demand querying).

pub struct ChangeSet<C: TerminusResolveContext> {
    _phantom: std::marker::PhantomData<C>,
}

impl<C: TerminusResolveContext> ChangeSet<C> {
    pub fn new() -> Self {
        Self {
            _phantom: std::marker::PhantomData,
        }
    }
}

impl<C: TerminusResolveContext> GraphQLType for ChangeSet<C> {
    fn name(_info: &Self::TypeInfo) -> Option<&str> {
        Some("_ChangeSet")
    }

    fn meta<'r>(
        info: &Self::TypeInfo,
        registry: &mut juniper::Registry<'r, DefaultScalarValue>,
    ) -> juniper::meta::MetaType<'r, DefaultScalarValue>
    where
        DefaultScalarValue: 'r,
    {
        let mut fields: Vec<Field<'r, DefaultScalarValue>> = Vec::new();

        for (name, typedef) in info.allframes.frames.iter() {
            if let TypeDefinition::Class(_) = typedef {
                let newinfo = TerminusTypeInfo {
                    class: name.as_static(),
                    allframes: info.allframes.clone(),
                };

                for (op_name, description) in [
                    (
                        format!("{}_added", name.as_str()),
                        "Documents of this class added in the commit",
                    ),
                    (
                        format!("{}_changed", name.as_str()),
                        "Documents of this class changed in the commit",
                    ),
                    (
                        format!("{}_deleted", name.as_str()),
                        "Documents of this class deleted in the commit",
                    ),
                ] {
                    let field = registry.field::<Vec<TerminusType<C>>>(op_name.as_str(), &newinfo);
                    let field = field.description(description);
                    let field = field.argument(registry.arg::<Option<Vec<ID>>>("ids", &()));
                    let field =
                        field.argument(registry.arg::<Option<bool>>("include_children", &()));
                    fields.push(field);
                }
            }
        }

        fields.push(registry.field::<CommitMetadata<C>>("_CommitMetadata", &()));

        registry
            .build_object_type::<ChangeSet<C>>(info, &fields)
            .into_meta()
    }
}

impl<C: TerminusResolveContext> GraphQLValue for ChangeSet<C> {
    type Context = C;
    type TypeInfo = TerminusTypeCollectionInfo;

    fn type_name<'i>(&self, _info: &'i Self::TypeInfo) -> Option<&'i str> {
        Some("_ChangeSet")
    }

    fn resolve_field(
        &self,
        info: &Self::TypeInfo,
        field_name: &str,
        arguments: &juniper::Arguments<DefaultScalarValue>,
        executor: &juniper::Executor<Self::Context, DefaultScalarValue>,
    ) -> juniper::ExecutionResult {
        if field_name == "_CommitMetadata" {
            let commit_metadata = CommitMetadata::<C>::from_context(executor.context());
            return executor.resolve(&(), &commit_metadata).map(|r| r);
        }

        // Parse "{Class}_{operation}" from field_name
        let last_underscore = match field_name.rfind('_') {
            Some(idx) => idx,
            None => return Err(format!("Unknown _ChangeSet field: {}", field_name).into()),
        };

        let class_name = &field_name[..last_underscore];
        let operation = &field_name[last_underscore + 1..];

        match operation {
            "added" | "changed" | "deleted" => {}
            _ => return Err(format!("Unknown _ChangeSet operation: {}", operation).into()),
        }

        // Get document IDs from the resolve context (set by Rust FFI)
        let sub_ctx = executor.context().as_subscription_context();

        // Determine include_children: per-field argument overrides top-level default.
        let include_children = arguments
            .get::<Option<bool>>("include_children")
            .flatten()
            .or_else(|| sub_ctx.map(|ctx| ctx.include_children_default))
            .unwrap_or(true);

        let mut ids: Vec<String> = sub_ctx
            .map(|ctx| ctx.change_set_ids_for_field(field_name))
            .unwrap_or_default();

        // When include_children is false, filter out documents whose actual
        // class doesn't match the field's class. The FFI always groups under
        // superclasses; this filters back to exact-class-only.
        if !include_children {
            if let Some(ctx) = sub_ctx {
                ids.retain(|doc_iri| {
                    ctx.doc_class(doc_iri)
                        .map(|actual_class| actual_class == class_name)
                        .unwrap_or(true)
                });
            }
        }

        if ids.is_empty() {
            return executor
                .resolve(
                    &TerminusTypeInfo {
                        class: GraphQLName(Cow::Owned(class_name.to_string())),
                        allframes: info.allframes.clone(),
                    },
                    &Vec::<TerminusType<C>>::new(),
                )
                .map(|r| r);
        }

        // For deleted documents, use the parent layer (pre-commit state).
        // For added/changed, use the current instance layer.
        let resolve_layer = if operation == "deleted" {
            sub_ctx
                .and_then(|ctx| ctx.parent_instance())
                .or_else(|| executor.context().instance())
        } else {
            executor.context().instance()
        };

        let instance = match resolve_layer {
            Some(layer) => layer,
            None => {
                return executor
                    .resolve(
                        &TerminusTypeInfo {
                            class: GraphQLName(Cow::Owned(class_name.to_string())),
                            allframes: info.allframes.clone(),
                        },
                        &Vec::<TerminusType<C>>::new(),
                    )
                    .map(|r| r);
            }
        };

        let objects: Vec<TerminusType<C>> = ids
            .iter()
            .filter_map(|id| {
                let nid = instance.subject_id(id);
                nid.map(TerminusType::<C>::new)
            })
            .collect();

        executor
            .resolve(
                &TerminusTypeInfo {
                    class: GraphQLName(Cow::Owned(class_name.to_string())),
                    allframes: info.allframes.clone(),
                },
                &objects,
            )
            .map(|r| r)
    }
}

// --- TerminusSubscriptionRoot impls ---
//
// These impls live in schema.rs (not subscription.rs) because they need
// access to TerminusTypeInfo's private fields and the private add_arguments()
// function. TerminusSubscriptionRoot itself is defined in subscription.rs.

impl<C: TerminusResolveContext> GraphQLType for TerminusSubscriptionRoot<C> {
    fn name(_info: &Self::TypeInfo) -> Option<&str> {
        Some("Subscription")
    }

    fn meta<'r>(
        info: &Self::TypeInfo,
        registry: &mut juniper::Registry<'r, DefaultScalarValue>,
    ) -> juniper::meta::MetaType<'r, DefaultScalarValue>
    where
        DefaultScalarValue: 'r,
    {
        let mut fields: Vec<_> = Vec::new();

        for (name, typedef) in info.allframes.frames.iter() {
            if let TypeDefinition::Class(class_definition) = typedef {
                let newinfo = TerminusTypeInfo {
                    class: name.as_static(),
                    allframes: info.allframes.clone(),
                };

                for (op_name, description) in [
                    (
                        format!("{}_added", name.as_str()),
                        "Fired when a document of this class is added",
                    ),
                    (
                        format!("{}_changed", name.as_str()),
                        "Fired when a document of this class is changed",
                    ),
                    (
                        format!("{}_deleted", name.as_str()),
                        "Fired when a document of this class is deleted",
                    ),
                ] {
                    let field = registry.field::<TerminusType<C>>(op_name.as_str(), &newinfo);
                    let field = field.description(description);
                    let field = add_arguments(&newinfo, registry, field, class_definition);
                    fields.push(field);
                }
            }
        }

        // _ChangeSet — batched changes per commit (Subscription root)
        let cs_field = registry.field::<ChangeSet<C>>("_ChangeSet", info);
        let cs_field = cs_field.argument(registry.arg::<Option<bool>>("include_children", &()));
        fields.push(cs_field);

        // _CommitMetadata — commit metadata as top-level subscription field
        let commit_field = registry.field::<CommitMetadata<C>>("_CommitMetadata", &());
        fields.push(commit_field);

        registry
            .build_object_type::<TerminusSubscriptionRoot<C>>(info, &fields)
            .into_meta()
    }
}

impl<C: TerminusResolveContext> GraphQLValue for TerminusSubscriptionRoot<C> {
    type Context = C;
    type TypeInfo = TerminusTypeCollectionInfo;

    fn type_name<'i>(&self, _info: &'i Self::TypeInfo) -> Option<&'i str> {
        Some("TerminusSubscriptionRoot")
    }

    fn resolve_field(
        &self,
        _info: &Self::TypeInfo,
        _field_name: &str,
        _arguments: &juniper::Arguments,
        _executor: &juniper::Executor<Self::Context, DefaultScalarValue>,
    ) -> juniper::ExecutionResult {
        // This is never called — subscription execution bypasses Juniper.
        // The GraphQLValue impl exists only for SDL generation.
        Err("Subscription resolution is not handled by Juniper".into())
    }
}
