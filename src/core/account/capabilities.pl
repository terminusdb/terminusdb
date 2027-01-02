:- module(capabilities,[
              username_user_id/3,
              user_key_user_id/4,
              username_auth/3,
              get_user/3,
              auth_action_scope/4,
              assert_auth_action_scope/4,
              assert_read_access/1,
              assert_read_access/2,
              assert_read_access/3,
              assert_read_access/4,
              assert_write_access/1,
              assert_write_access/2,
              assert_write_access/3,
              assert_write_access/4,
              authorisation_object/3,
              user_accessible_database/3,
              user_accessible_database_id/3,
              user_accessible_database/5,
              user_accessible_database_id/5,
              check_descriptor_auth/4,
              is_super_user/1,
              is_super_user/2,
              resolve_descriptor_auth/6,
              resolve_descriptor_action_auth/5
          ]).

/** <module> Capabilities
 *
 * Capability system for access control.
 *
 * We will eventually integrate a rich ontological model which
 * enables fine grained permission access to the database.
 *
 * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * *
 */

:- reexport(core(util/syntax)).
:- use_module(core(util)).
:- use_module(core(triple)).
:- use_module(core(query)).
:- use_module(core(transaction)).
:- use_module(core(document)).

:- use_module(config(terminus_config),[]).

:- use_module(library(crypto)).
:- use_module(library(lists)).
:- use_module(library(plunit)).

/**
 * username_user_id(+DB, +Username, -User_ID) is semidet.
 *
 * Username user association - goes only one way
 */
username_user_id(DB, Username, User_ID) :-
    ask(DB,
        (
            isa(User_ID,'User'),
            t(User_ID, name, Username^^xsd:string)
        ),
        [compress_prefixes(false)]
       ).


/**
 * key_user(+DB, +Username, +Key, -User_ID) is semidet.
 *
 * Key user association - goes only one way
 */
user_key_user_id(DB, Username, Key, User_ID) :-
    coerce_literal_string(Key, K),
    coerce_literal_string(Username, U),
    ask(DB,
        (
            t(User_ID, name, U^^xsd:string),
            isa(User_ID, 'User'),
            t(User_ID, key_hash, Hash^^xsd:string)
        ),
        [compress_prefixes(false)]
       ),
    atom_string(Hash_Atom, Hash),
    crypto_password_hash(K, Hash_Atom).

/**
 * get_user(+User_ID, -User) is det.
 *
 * Gets back a full user object which includes all authorities
 */
get_user(Database, User_ID, User) :-
    get_document(Database,User_ID,User).

/**
 * user_key_auth(DB, Key, Auth_URI) is det.
 *
 * Give a capabilities JSON object corresponding to the capabilities
 * of the key supplied by searching the core permissions database.
 */
user_key_auth(DB, Username, Key, User_ID) :-
    user_key_user_id(DB, Username, Key, User_ID).

/**
 * username_auth(DB, Key,Auth) is det.
 *
 * Give a capabilities JSON object corresponding to the capabilities
 * of the username supplied by searching the core permissions database.
 */
username_auth(DB, Username, User_ID) :-
    username_user_id(DB, Username, User_ID).

/*
 * auth_action_scope(Auth,Action,Scope) is nondet.
 *
 * Does Auth object have capability Action on scope Scope.
 *
 * This needs to implement some of the logical character of scope subsumption.
 */
auth_action_scope(_, Auth, _, _) :-
    atomic(Auth),
    is_super_user(Auth),
    !.
% JWT-scoped auth: Auth is jwt_scopes(ScopeList) carrying parsed scopes from JWT token.
% jwt_scopes(...) does NOT match is_super_user/1 (compound term vs URI atom).
auth_action_scope(DB, jwt_scopes(Scopes), Action, Scope_Iri) :-
    member(Scope, Scopes),
    scope_matches(DB, Scope, Scope_Iri),
    scope_role(Scope, RoleId),
    role_id_allows_action(DB, RoleId, Action),
    !.

auth_action_scope(DB, Auth, Action, Scope_Iri) :-
    % Auth is a user URI atom. Compound auth (e.g. jwt_scopes) must not
    % reach this clause: it can never be a capability subject, and the
    % triple query crashes on it instead of falling through to the
    % anonymous-capability clause.
    atomic(Auth),
    ask(DB,
        (
            t(Auth, capability, Capability),
            t(Capability, role, Role),
            t(Role, action, Action),
            t(Capability, scope, Intermediate_Scope_Iri),
            path(Intermediate_Scope_Iri, (star((p(child);p(database)))), Scope_Iri, _)
        )
       ).
auth_action_scope(DB, _Auth, Action, Scope_Iri) :-
    % For access to everything that the anonymous user has...
    % This does not allow transitive scoping to work as written, but relies on the
    % API setting up a capability for each database marked public
    ask(DB,
        (   t(Capability, scope, Scope_Iri),
            t('User/anonymous', capability, Capability),
            t(Capability, role, Role),
            t(Role, action, Action)
        )
       ).

% JWT scope matching helpers

% Organization-level scope matches any resource under the org.
% Uses same path grouping as existing auth_action_scope/4: star((p(child);p(database)))
scope_matches(DB, scope_org(Org, _), Scope_Iri) :-
    organization_name_uri(DB, Org, OrgUri),
    once((   Scope_Iri = OrgUri
    ;   ask(DB, path(OrgUri, (star((p(child);p(database)))), Scope_Iri, _)))).

% Data product-level scope matches the database
scope_matches(DB, scope_db(Org, DBName, _), Scope_Iri) :-
    organization_database_name_uri(DB, Org, DBName, Scope_Iri).

scope_role(scope_org(_, Role), Role).
scope_role(scope_db(_, _, Role), Role).

% Check if a role id grants an action.
% Scopes carry the role's short id (admin for Role/admin), not its display name.
% Fails silently (semidet) if role id doesn't exist — deny all for unknown roles.
role_id_allows_action(DB, Role_Short_Id, Action) :-
    (   atom(Role_Short_Id)
    ->  Short = Role_Short_Id
    ;   atom_string(Short, Role_Short_Id)),
    atom_concat('Role/', Short, Role_Id),
    ask(DB, (t(Role_Id, rdf:type, '@schema':'Role'),
             t(Role_Id, action, Action))).

/*
 * resource_user_path(Askable,Resource,User,Path) is nondet.
 *
 * resource_includes+
 * Note: Get the full path to a resource.

resource_user_path(Askable,Resource,User,Path) :-
    askable_no_inference(Aksable,Context),
    ask(Context,
        (
            t())).

 */


/**
 * assert_write_access(Graph_Descriptor,Context,Context) is det.
 *
 * Temporarily set the write_graph for permissions check.
 */
assert_write_access(G, Context, Context) :-
    New_Context = Context.put(write_graph,G),
    assert_write_access(New_Context, _).

write_type_access(instance,'@schema':'Action/instance_write_access').
write_type_access(schema,'@schema':'Action/schema_write_access').

is_super_user(Auth) :-
    Prefixes = _{ '@base' : 'terminusdb://system/data/' },
    is_super_user(Auth, Prefixes).

is_super_user(Auth,Prefixes) :-
    super_user_authority(URI),
    uri_eq(Auth, URI, Prefixes).

require_super_user(Context) :-
    % This allows us to shortcut looking in the database,
    % avoiding infinite regression
    is_super_user(Context.authorization, Context.prefixes),
    !.
require_super_user(Context) :-
    throw(error(not_super_user(Context))).

/**
 * assert_write_access(Context, Context) is det.
 *
 * Throws an error when access is forbidden
 *
 * Simply copies the context so it can be used as assert_write_access//0.
 */
assert_write_access(Context, Context) :-
    assert_write_access(Context).

assert_write_access(Context) :-
    is_super_user(Context.authorization, Context.prefixes),
    % This probably makes all super user checks redundant.
    !.
assert_write_access(Context) :-
    database_descriptor{
        organization_name: Organization_Name,
        database_name: Database_Name
    } :< Context.default_collection,
    !,
    Auth = (Context.authorization),
    DB = (Context.system),
    organization_database_name_uri(DB, Organization_Name, Database_Name, Scope_Iri),
    assert_auth_action_scope(DB, Auth, '@schema':'Action/meta_write_access', Scope_Iri).
assert_write_access(Context) :-
    repository_descriptor{
        database_descriptor :
        database_descriptor{
            organization_name: Organization_Name,
            database_name : Database_Name
        },
        repository_name : _Repo
    } :< Context.default_collection,
    !,
    Auth = (Context.authorization),
    DB = (Context.system),
    organization_database_name_uri(DB, Organization_Name, Database_Name, Scope_Iri),
    assert_auth_action_scope(DB, Auth, '@schema':'Action/commit_write_access', Scope_Iri).
assert_write_access(Context) :-
    branch_descriptor{
        repository_descriptor :
        repository_descriptor{
            database_descriptor :
            database_descriptor{
                organization_name: Organization_Name,
                database_name : Database_Name
            },
            repository_name : _Repo
        },
        branch_name : Branch_Name
    }:< Context.default_collection,
    !,
    Auth = (Context.authorization),
    DB = (Context.system),
    organization_database_name_uri(DB, Organization_Name, Database_Name, Scope_Iri),
    (   Branch_Name = "@logic"
    ->  assert_auth_action_scope(DB, Auth, '@schema':'Action/woql_logic_write', Scope_Iri)
    ;   WG = (Context.write_graph),
        write_type_access(WG.type,Access),
        assert_auth_action_scope(DB, Auth, Access, Scope_Iri)).
assert_write_access(Context) :-
    system_descriptor{} :< Context.default_collection,
    !,
    Auth = (Context.authorization),
    DB = (Context.system),
    assert_auth_action_scope(DB, Auth, '@schema':'Action/manage_capabilities', system).
assert_write_access(Context) :-
    commit_descriptor{} :< Context.default_collection,
    !,
    refuse_commit_write(Context.system, Context.authorization, Context.default_collection).
assert_write_access(Context) :-
    throw(error(write_access_malformed_context(Context))).

/* Associated with the resource pre-pass checking */
assert_write_access(_System, Auth, _Collection, _Filter) :-
    is_super_user(Auth),
    % This probably makes all super user checks redundant.
    !.
assert_write_access(System, Auth, Collection, _Filter) :-
    database_descriptor{
        organization_name: Organization_Name,
        database_name: Database_Name
    } :< Collection,
    !,
    organization_database_name_uri(System, Organization_Name, Database_Name, Scope_Iri),
    assert_auth_action_scope(System, Auth, '@schema':'Action/meta_write_access', Scope_Iri).
assert_write_access(System, Auth, Collection, _Filter) :-
    repository_descriptor{
        database_descriptor :
        database_descriptor{
            organization_name: Organization_Name,
            database_name : Database_Name
        },
        repository_name : _Repo
    } :< Collection,
    !,
    organization_database_name_uri(System, Organization_Name, Database_Name, Scope_Iri),
    assert_auth_action_scope(System, Auth, '@schema':'Action/commit_write_access', Scope_Iri).
assert_write_access(System, Auth, Collection, Filter) :-
    branch_descriptor{
        repository_descriptor :
        repository_descriptor{
            database_descriptor :
            database_descriptor{
                organization_name: Organization_Name,
                database_name : Database_Name
            },
            repository_name : _Repo
        },
        branch_name : Branch_Name
    }:< Collection,
    !,
    organization_database_name_uri(System, Organization_Name, Database_Name, Scope_Iri),
    (   Branch_Name = "@logic"
    ->  assert_auth_action_scope(System, Auth, '@schema':'Action/woql_logic_write', Scope_Iri)
    ;   write_type_access(Filter.type,Access),
        assert_auth_action_scope(System, Auth, Access, Scope_Iri)).
assert_write_access(System, Auth, Collection, _Filter) :-
    system_descriptor{} :< Collection,
    !,
    assert_auth_action_scope(System, Auth, '@schema':'Action/manage_capabilities', system).
assert_write_access(System, Auth, Collection, _Filter) :-
    commit_descriptor{} :< Collection,
    !,
    refuse_commit_write(System, Auth, Collection).
assert_write_access(_System, _Auth, Collection, _Filter) :-
    throw(error(write_access_malformed_collection(Collection))).

% Only a user who may write to the data product learns that the commit is there.
refuse_commit_write(System, Auth, Descriptor) :-
    check_descriptor_auth(System, Descriptor, '@schema':'Action/instance_write_access', Auth),
    throw(error(immutable_graph_update(Descriptor), _)).

auth_instance_write_access(System, Auth, Transaction) :-
    Descriptor = (Transaction.descriptor),
    catch(
        assert_write_access(System, Auth, Descriptor, filter{type: instance}),
        error(access_not_authorised(_,_,_), _),
        fail
    ).

/**
 * assert_read_access(Filter,Context,Context) is det.
 *
 * Temporarily set the filter for permissions check.
 */
assert_read_access(Filter,Context,Context) :-
    New_Context = Context.put(filter,Filter),
    assert_read_access(New_Context, _).

read_type_access(instance,'@schema':'Action/instance_read_access').
read_type_access(schema,'@schema':'Action/schema_read_access').

filter_types(type_filter{types:Types}, Types).
filter_types(type_name_filter{type : Type}, [Type]).

/**
 * assert_read_access(Context, Context) is det.
 *
 * Throws an error when access is forbidden
 *
 * Simply copies the context so it can be used as assert_read_access//0.
 */
assert_read_access(Context, Context) :-
    assert_read_access(Context).

assert_read_access(Context) :-
    is_super_user(Context.authorization, Context.prefixes),
    % This probably makes all super user checks redundant.
    !.
assert_read_access(Context) :-
    system_descriptor{} :< Context.default_collection,
    !,
    Auth = (Context.authorization),
    DB = (Context.system),
    assert_auth_action_scope(DB, Auth, '@schema':'Action/manage_capabilities', system).
assert_read_access(Context) :-
    database_descriptor{
        organization_name: Organization_Name,
        database_name : Database_Name
    } :< Context.default_collection,
    !,
    Auth = (Context.authorization),
    DB = (Context.system),
    organization_database_name_uri(DB, Organization_Name, Database_Name, Scope_Iri),
    assert_auth_action_scope(DB, Auth, '@schema':'Action/meta_read_access', Scope_Iri).
assert_read_access(Context) :-
    repository_descriptor{
        database_descriptor :
        database_descriptor{
        organization_name: Organization_Name,
        database_name : Database_Name
        },
        repository_name : _Repo
    } :< Context.default_collection,
    !,
    Auth = (Context.authorization),
    DB = (Context.system),
    organization_database_name_uri(DB, Organization_Name, Database_Name, Scope_Iri),
    assert_auth_action_scope(DB, Auth, '@schema':'Action/commit_read_access', Scope_Iri).
assert_read_access(Context) :-
    branch_descriptor{
        repository_descriptor :
        repository_descriptor{
            database_descriptor :
            database_descriptor{
                organization_name: Organization_Name,
                database_name : Database_Name
            },
            repository_name : _Repo
        },
        branch_name : Branch_Name
    } :< Context.default_collection,
    !,
    Auth = (Context.authorization),
    DB = (Context.system),
    organization_database_name_uri(DB, Organization_Name, Database_Name, Scope_Iri),
    (   Branch_Name = "@logic"
    ->  assert_auth_action_scope(DB, Auth, '@schema':'Action/woql_logic_read', Scope_Iri)
    ;   Filter = (Context.filter),
        filter_types(Filter,Types),
        forall(member(Type,Types),
               (   read_type_access(Type,Access),
                   assert_auth_action_scope(DB, Auth, Access, Scope_Iri)))).
assert_read_access(Context) :-
    commit_descriptor{
        repository_descriptor:
        repository_descriptor{
            database_descriptor:
            database_descriptor{
                organization_name: Organization_Name,
                database_name : Database_Name
            },
            repository_name : _Repo
        },
        commit_id : Commit_Id
    } :< Context.default_collection,
    !,
    Auth = (Context.authorization),
    DB = (Context.system),
    organization_database_name_uri(DB, Organization_Name, Database_Name, Scope_Iri),
    (   logic_only_commit((Context.default_collection.repository_descriptor), Commit_Id)
    ->  assert_auth_action_scope(DB, Auth, '@schema':'Action/woql_logic_read', Scope_Iri)
    ;   Filter = (Context.filter),
        filter_types(Filter,Types),
        forall(member(Type,Types),
               (   read_type_access(Type,Access),
                   assert_auth_action_scope(DB, Auth, Access, Scope_Iri)))).
assert_read_access(Context) :-
    throw(error(read_access_malformed_context(Context))).

assert_read_access(_System, Auth, _Collection, _Filter) :-
    is_super_user(Auth),
    % This probably makes all super user checks redundant.
    !.
assert_read_access(System, Auth, Collection, _Filter) :-
    database_descriptor{
        organization_name: Organization_Name,
        database_name : Database_Name
    } :< Collection,
    !,
    organization_database_name_uri(System, Organization_Name, Database_Name, Scope_Iri),
    assert_auth_action_scope(System, Auth, '@schema':'Action/meta_read_access', Scope_Iri).
assert_read_access(System, Auth, Collection, _Filter) :-
    repository_descriptor{
        database_descriptor :
        database_descriptor{
        organization_name: Organization_Name,
        database_name : Database_Name
        },
        repository_name : _Repo
    } :< Collection,
    !,
    organization_database_name_uri(System, Organization_Name, Database_Name, Scope_Iri),
    assert_auth_action_scope(System, Auth, '@schema':'Action/commit_read_access', Scope_Iri).
assert_read_access(System, Auth, Collection, Filter) :-
    branch_descriptor{
        repository_descriptor :
        repository_descriptor{
            database_descriptor :
            database_descriptor{
                organization_name: Organization_Name,
                database_name : Database_Name
            },
            repository_name : _Repo
        },
        branch_name : Branch_Name
    } :< Collection,
    !,
    organization_database_name_uri(System, Organization_Name, Database_Name, Scope_Iri),
    (   Branch_Name = "@logic"
    ->  assert_auth_action_scope(System, Auth, '@schema':'Action/woql_logic_read', Scope_Iri)
    ;   filter_types(Filter,Types),
        forall(member(Type,Types),
               (   read_type_access(Type,Access),
                   assert_auth_action_scope(System, Auth, Access, Scope_Iri)))).
assert_read_access(System, Auth, Collection, Filter) :-
    commit_descriptor{
        repository_descriptor:
        repository_descriptor{
            database_descriptor:
            database_descriptor{
                organization_name: Organization_Name,
                database_name : Database_Name
            },
            repository_name : _Repo
        },
        commit_id : Commit_Id
    } :< Collection,
    !,
    organization_database_name_uri(System, Organization_Name, Database_Name, Scope_Iri),
    (   logic_only_commit((Collection.repository_descriptor), Commit_Id)
    ->  assert_auth_action_scope(System, Auth, '@schema':'Action/woql_logic_read', Scope_Iri)
    ;   filter_types(Filter,Types),
        forall(member(Type,Types),
               (   read_type_access(Type,Access),
                   assert_auth_action_scope(System, Auth, Access, Scope_Iri)))).
assert_read_access(System, Auth, Collection, _Filter) :-
    system_descriptor{} :< Collection,
    !,
    assert_auth_action_scope(System, Auth, '@schema':'Action/manage_capabilities', system).
assert_read_access(_System, _Auth, Collection, _Filter) :-
    throw(error(read_access_malformed_collection(Collection))).


/**
 * assert_auth_action_scope(DB, Auth, Action, Scope) is det.
 *
 * Determinise auth_action_scope/4 by throwing an error on failure
 */
assert_auth_action_scope(DB, Auth, Action, Scope) :-
    (   auth_action_scope(DB, Auth, Action, Scope)
    ->  true
    ;   throw(error(access_not_authorised(Auth,Action,Scope), _))).

/**
 * authorisation_capabilities(DB,Auth_ID,Capabilities) is det.
 *
 * Finds all capabilities
 */
authorisation_object(DB, Auth_ID, Capabilities) :-
    findall(
        Capability,
        ask(DB,
            (  t(Auth_ID, capability, Capability_ID), % Some action to look at...
               get_document(Capability_ID, Capability)
            )
           ),
        Capabilities
    ).

/**
 * user_accessible_database(DB,User_ID,Database) is det.
 *
 * Finds all database objects accessible to a user.
 */
user_accessible_database(DB, User_ID, Database) :-
    ask(DB,
        (   t(User_ID, capability, Capability_ID),
            t(Capability_ID, scope, Resource_ID),
            path(Resource_ID, star(p(child);p(database)), Database_ID),
            isa(Database_ID, 'UserDatabase'),
            get_document(Database_ID, Database)
        )).

/**
 * user_accessible_database_id(DB,User_ID,Database_Uri) is det.
 *
 * Finds all database ids accessible to a user.
 */
user_accessible_database_id(DB, User_ID, Database_ID) :-
    ask(DB,
        (   t(User_ID, capability, Capability_ID),
            t(Capability_ID, scope, Resource_ID),
            path(Resource_ID, star(p(child);p(database)), Database_ID),
            isa(Database_ID, 'UserDatabase')
        )).

/**
 * user_accessible_database(DB,User_ID,Org,Name,Database) is det.
 *
 * Finds a database object accessible to a user.
 */
user_accessible_database(DB, User_ID, Org, Name, Database) :-
    (   ground(Org)
    ->  atom_string(Org, Org_S)
    ;   true),
    (   ground(Name)
    ->  atom_string(Name, Name_S)
    ;   true),
    ask(DB,
        (   t(User_ID, capability, Capability_ID),
            t(Capability_ID, scope, Resource_ID),
            path(Resource_ID, star(p(child);p(database)), Database_ID),
            isa(Database_ID, 'UserDatabase'),
            t(Database_ID, name, Name_S^^xsd:string),
            t(Org_Id, database, Database_ID),
            t(Org_Id, name, Org_S^^xsd:string),
            get_document(Database_ID, Database)
        )),
    (   var(Org)
    ->  atom_string(Org, Org_S)
    ;   true),
    (   var(Name)
    ->  atom_string(Name, Name_S)
    ;   true
    ).

/**
 * user_accessible_database_id(DB,User_ID,Org,Name,Database_ID) is det.
 *
 * Finds a database object accessible to a user.
 */
user_accessible_database_id(DB, User_ID, Org, Name, Database_ID) :-
    (   ground(Org)
    ->  atom_string(Org, Org_S)
    ;   true),
    (   ground(Name)
    ->  atom_string(Name, Name_S)
    ;   true),
    ask(DB,
        (   t(User_ID, capability, Capability_ID),
            t(Capability_ID, scope, Resource_ID),
            path(Resource_ID, star(p(child);p(database)), Database_ID),
            isa(Database_ID, 'UserDatabase'),
            t(Database_ID, name, Name_S^^xsd:string),
            t(Org_Id, database, Database_ID),
            t(Org_Id, name, Org_S^^xsd:string)
        )),
    (   var(Org)
    ->  atom_string(Org, Org_S)
    ;   true),
    (   var(Name)
    ->  atom_string(Name, Name_S)
    ;   true
    ).


check_descriptor_auth_(system_descriptor{},Action,Auth,System_DB) :-
    assert_auth_action_scope(System_DB,Auth,Action,system).
check_descriptor_auth_(database_descriptor{ database_name : Database,
                                            organization_name : Organization},
                       Action, Auth, System_DB) :-
    do_or_die(organization_database_name_uri(System_DB, Organization, Database, URI),
              error(unknown_database(Organization, Database),_)),

    assert_auth_action_scope(System_DB,Auth,Action, URI).
check_descriptor_auth_(repository_descriptor{ database_descriptor : DB,
                                              repository_name : _ }, Action, Auth, System_DB) :-
    check_descriptor_auth_(DB, Action, Auth, System_DB).
check_descriptor_auth_(branch_descriptor{ repository_descriptor : Repo,
                                          branch_name : _ }, Action, Auth, System_DB) :-
    check_descriptor_auth_(Repo, Action, Auth, System_DB).
check_descriptor_auth_(commit_descriptor{ repository_descriptor : Repo,
                                          commit_id : _ }, Action, Auth, System_DB) :-
    check_descriptor_auth_(Repo, Action, Auth, System_DB).

check_descriptor_auth(System_DB, Descriptor, Action, Auth) :-
    check_descriptor_auth_(Descriptor, Action, Auth, System_DB).

document_auth_action_type(Descriptor_Type, Graph_Type_String, ReadWrite_String, Action) :-
    atom_string(Graph_Type, Graph_Type_String),
    atom_string(ReadWrite, ReadWrite_String),

    document_auth_action_type_(Descriptor_Type, Graph_Type, ReadWrite, Action).

document_auth_action_type_(system_descriptor, _, _, '@schema':'Action/manage_capabilities').
document_auth_action_type_(database_descriptor, _, read, '@schema':'Action/meta_read_access').
document_auth_action_type_(database_descriptor, instance, write, '@schema':'Action/meta_write_access').
document_auth_action_type_(repository_descriptor, _, read, '@schema':'Action/commit_read_access').
document_auth_action_type_(repository_descriptor, instance, write, '@schema':'Action/commit_write_access').
document_auth_action_type_(branch_descriptor, instance, read, '@schema':'Action/instance_read_access').
document_auth_action_type_(branch_descriptor, instance, write, '@schema':'Action/instance_write_access').
document_auth_action_type_(branch_descriptor, schema, read, '@schema':'Action/schema_read_access').
document_auth_action_type_(branch_descriptor, schema, write, '@schema':'Action/schema_write_access').
document_auth_action_type_(commit_descriptor, instance, read, '@schema':'Action/instance_read_access').
document_auth_action_type_(commit_descriptor, schema, read, '@schema':'Action/schema_read_access').

/**
 * logic_branch_descriptor(+Descriptor) is semidet.
 *
 * The reserved `logic` branch holds stored WOQL for executable data
 * products. It is gated by woql_logic_read / woql_logic_write instead
 * of the normal instance/schema read/write actions — read and write
 * on the @logic branch are prevented by default even for users who can
 * read and write the product's data.
 */
logic_branch_descriptor(Descriptor) :-
    branch_descriptor{branch_name : "@logic"} :< Descriptor.

/**
 * logic_only_commit(+Repository_Descriptor, +Commit_Id) is semidet.
 *
 * True when Commit_Id is reachable from the @logic branch HEAD but not
 * from main — i.e. content that exists only in the @logic branch. A
 * commit descriptor for such a commit is gated by the woql_logic_*
 * actions, closing the hole where normal instance/schema actions would
 * expose logic-branch content through a commit path. Shared ancestors
 * (reachable from main) keep their normal access rules.
 */
logic_only_commit(Repository_Descriptor, Commit_Id) :-
    has_branch(Repository_Descriptor, "@logic"),
    \+ commit_in_branch_history(Repository_Descriptor, "main", Commit_Id),
    commit_in_branch_history(Repository_Descriptor, "@logic", Commit_Id),
    !.

commit_in_branch_history(Repository_Descriptor, Branch_Name, Commit_Id) :-
    has_branch(Repository_Descriptor, Branch_Name),
    branch_head_commit(Repository_Descriptor, Branch_Name, Head_Uri),
    commit_id_uri(Repository_Descriptor, Commit_Id, Commit_Uri),
    (   Head_Uri == Commit_Uri
    ->  true
    ;   commit_uri_to_history_commit_ids(Repository_Descriptor, Head_Uri, History_Ids),
        memberchk(Commit_Id, History_Ids)
    ).

/**
 * descriptor_access_action(+Descriptor, +Graph_Type, +ReadWrite,
 *                          -Action) is semidet.
 *
 * The action required for Graph_Type/ReadWrite access to Descriptor,
 * including the logic-branch carve-out.
 */
descriptor_access_action(Descriptor, _Graph_Type, ReadWrite, Action) :-
    logic_branch_descriptor(Descriptor),
    !,
    (   ReadWrite = read
    ->  Action = '@schema':'Action/woql_logic_read'
    ;   Action = '@schema':'Action/woql_logic_write').
descriptor_access_action(Descriptor, _Graph_Type, ReadWrite, Action) :-
    commit_descriptor{repository_descriptor : Repo,
                      commit_id : Commit_Id} :< Descriptor,
    logic_only_commit(Repo, Commit_Id),
    !,
    (   ReadWrite = read
    ->  Action = '@schema':'Action/woql_logic_read'
    ;   Action = '@schema':'Action/woql_logic_write').
descriptor_access_action(Descriptor, Graph_Type, ReadWrite, Action) :-
    dict_pairs(Descriptor, Descriptor_Type, _),
    document_auth_action_type(Descriptor_Type, Graph_Type, ReadWrite, Action).

resolve_descriptor_auth(ReadWrite, SystemDB, Auth, Path, Graph_Type, Descriptor) :-
    do_or_die(
        resolve_absolute_string_descriptor(Path, Descriptor),
        error(invalid_path(Path), _)),
    do_or_die(descriptor_access_action(Descriptor, Graph_Type, ReadWrite, Action),
              error(document_access_impossible(Descriptor, Graph_Type, ReadWrite), _)),
    check_descriptor_auth(SystemDB, Descriptor, Action, Auth).

/**
 * resolve_descriptor_action_auth(+Action, +SystemDB, +Auth, +Path,
 *                                -Descriptor) is det.
 *
 * Resolve Path to a descriptor and assert that Auth holds Action on the
 * descriptor's scope. Unlike resolve_descriptor_auth/6 the action is
 * supplied directly rather than derived from graph type and
 * read/write — for endpoints gated on capability actions outside the
 * read/write matrix (search, search_snippets, reindex_write).
 */
resolve_descriptor_action_auth(Action, SystemDB, Auth, Path, Descriptor) :-
    do_or_die(
        resolve_absolute_string_descriptor(Path, Descriptor),
        error(invalid_path(Path), _)),
    check_descriptor_auth(SystemDB, Descriptor, Action, Auth).


:- begin_tests(capabilities).

:- use_module(core(util/test_utils)).
:- use_module(core(account/user_management)).

test(admin_has_access_to_all_dbs, [
         setup((setup_temp_store(State),
                add_user("Gavin", some('password'), _),
                create_db_without_schema("Gavin", "test1"))
               ),
         cleanup(teardown_temp_store(State))
     ]) :-

    super_user_authority(Auth),
    resolve_absolute_string_descriptor("Gavin/test1", GavinTestDB),
    check_descriptor_auth(system_descriptor{}, GavinTestDB, system:meta_write_access, Auth),
    check_descriptor_auth(system_descriptor{}, GavinTestDB, system:commit_write_access, Auth).

test(super_user_read_access_to_system_descriptor, [
         setup((setup_temp_store(State),
                add_user("Gavin", some('password'), _),
                create_db_without_schema("Gavin", "test1"))
               ),
         cleanup(teardown_temp_store(State))
     ]) :-
    super_user_authority(Auth),
    open_descriptor(system_descriptor{}, System_DB),
    assert_read_access(System_DB, Auth, system_descriptor{}, type_filter{types:[instance,schema]}).

test(non_super_user_read_access_to_system_descriptor_rejected, [
         setup((setup_temp_store(State),
                add_user("Gavin", some('password'), _),
                create_db_without_schema("Gavin", "test1"))
               ),
         cleanup(teardown_temp_store(State))
     ]) :-
    open_descriptor(system_descriptor{}, System_DB),
    ask(System_DB, (t(Auth, name, "Gavin"^^xsd:string),
                   t(Auth, rdf:type, '@schema':'User'))),
    \+ is_super_user(Auth),
    catch(assert_read_access(System_DB, Auth, system_descriptor{}, type_filter{types:[instance,schema]}),
          error(access_not_authorised(_, '@schema':'Action/manage_capabilities', system), _),
          true).

test(super_user_write_access_to_system_descriptor, [
         setup((setup_temp_store(State),
                add_user("Gavin", some('password'), _),
                create_db_without_schema("Gavin", "test1"))
               ),
         cleanup(teardown_temp_store(State))
     ]) :-
    super_user_authority(Auth),
    open_descriptor(system_descriptor{}, System_DB),
    assert_write_access(System_DB, Auth, system_descriptor{}, filter{type: instance}).

test(non_super_user_write_access_to_system_descriptor_rejected, [
         setup((setup_temp_store(State),
                add_user("Gavin", some('password'), _),
                create_db_without_schema("Gavin", "test1"))
               ),
         cleanup(teardown_temp_store(State))
     ]) :-
    open_descriptor(system_descriptor{}, System_DB),
    ask(System_DB, (t(Auth, name, "Gavin"^^xsd:string),
                   t(Auth, rdf:type, '@schema':'User'))),
    \+ is_super_user(Auth),
    catch(assert_write_access(System_DB, Auth, system_descriptor{}, filter{type: instance}),
          error(access_not_authorised(_, '@schema':'Action/manage_capabilities', system), _),
          true).

% JWT scope parsing tests — these test the pure parsing logic without requiring a JWT server

test(jwt_scope_role_extraction_org, []) :-
    scope_role(scope_org(dfrnt, admin), admin).

test(jwt_scope_role_extraction_db, []) :-
    scope_role(scope_db(dfrnt, mydb, read), read).

test(jwt_scopes_not_super_user, []) :-
    % is_super_user/1 throws on non-atomic terms (compound jwt_scopes),
    % which means jwt_scopes is never treated as super user.
    \+ catch(is_super_user(jwt_scopes([scope_org(dfrnt, admin)])), _, false).

% auth_action_scope with JWT scopes — requires system DB with roles
test(jwt_scope_grants_action_on_matching_database, [
         setup((setup_temp_store(State),
                add_user("Gavin", some('password'), _),
                create_db_without_schema("Gavin", "test1"))
               ),
         cleanup(teardown_temp_store(State))
     ]) :-
    open_descriptor(system_descriptor{}, SystemDB),
    organization_database_name_uri(SystemDB, "Gavin", "test1", DB_Uri),
    % Role/admin should exist in system DB and grant meta_write_access
    auth_action_scope(SystemDB, jwt_scopes([scope_db("Gavin", "test1", admin)]), '@schema':'Action/meta_write_access', DB_Uri).

test(jwt_scope_denies_action_when_role_lacks_it, [
         setup((setup_temp_store(State),
                add_user("Gavin", some('password'), _),
                create_db_without_schema("Gavin", "test1"))
               ),
         cleanup(teardown_temp_store(State))
     ]) :-
    open_descriptor(system_descriptor{}, SystemDB),
    organization_database_name_uri(SystemDB, "Gavin", "test1", DB_Uri),
    % Role/consumer should not grant meta_write_access
    \+ catch(auth_action_scope(SystemDB, jwt_scopes([scope_db("Gavin", "test1", consumer)]), '@schema':'Action/meta_write_access', DB_Uri), _, fail).

test(jwt_scope_unknown_role_denies_all, [
         setup((setup_temp_store(State),
                add_user("Gavin", some('password'), _),
                create_db_without_schema("Gavin", "test1"))
               ),
         cleanup(teardown_temp_store(State))
     ]) :-
    open_descriptor(system_descriptor{}, SystemDB),
    organization_database_name_uri(SystemDB, "Gavin", "test1", DB_Uri),
    \+ catch(auth_action_scope(SystemDB, jwt_scopes([scope_db("Gavin", "test1", "nonexistent_role")]), '@schema':'Action/meta_write_access', DB_Uri), _, fail).

% Denied JWT-scoped auth must fail as access_not_authorised, not crash
% inside the triple query when the compound auth term is asked as a
% capability subject.

test(jwt_denied_returns_access_not_authorised, [
         setup((setup_temp_store(State),
                add_user("Gavin", some('password'), _),
                create_db_without_schema("Gavin", "test1"))
               ),
         cleanup(teardown_temp_store(State)),
         throws(error(access_not_authorised(_,_,_),_))
     ]) :-
    Auth = jwt_scopes([scope_db("Gavin", "otherdb", read)]),
    resolve_absolute_string_descriptor("Gavin/test1", Desc),
    check_descriptor_auth(system_descriptor{}, Desc, '@schema':'Action/instance_write_access', Auth).

% When JWT scopes deny, the auth falls back to anonymous capabilities,
% so a public database still grants read.

test(jwt_denied_falls_back_to_anonymous_access, [
         setup((setup_temp_store(State),
                add_user("Gavin", some('password'), _),
                create_public_db_without_schema("Gavin", "pubdb"))
               ),
         cleanup(teardown_temp_store(State))
     ]) :-
    Auth = jwt_scopes([scope_db("Gavin", "otherdb", read)]),
    resolve_absolute_string_descriptor("Gavin/pubdb", Desc),
    check_descriptor_auth(system_descriptor{}, Desc, '@schema':'Action/instance_read_access', Auth).

% scope_matches/3 tests — test the pure matching logic

test(scope_matches_org_level, [
         setup((setup_temp_store(State),
                add_user("Gavin", some('password'), _),
                create_db_without_schema("Gavin", "test1"))
               ),
         cleanup(teardown_temp_store(State))
     ]) :-
    open_descriptor(system_descriptor{}, SystemDB),
    organization_name_uri(SystemDB, "Gavin", OrgUri),
    scope_matches(SystemDB, scope_org("Gavin", admin), OrgUri).

test(scope_matches_org_subsumes_database, [
         setup((setup_temp_store(State),
                add_user("Gavin", some('password'), _),
                create_db_without_schema("Gavin", "test1"))
               ),
         cleanup(teardown_temp_store(State))
     ]) :-
    open_descriptor(system_descriptor{}, SystemDB),
    organization_database_name_uri(SystemDB, "Gavin", "test1", DB_Uri),
    scope_matches(SystemDB, scope_org("Gavin", admin), DB_Uri).

test(scope_matches_database_level, [
         setup((setup_temp_store(State),
                add_user("Gavin", some('password'), _),
                create_db_without_schema("Gavin", "test1"))
               ),
         cleanup(teardown_temp_store(State))
     ]) :-
    open_descriptor(system_descriptor{}, SystemDB),
    organization_database_name_uri(SystemDB, "Gavin", "test1", DB_Uri),
    scope_matches(SystemDB, scope_db("Gavin", "test1", admin), DB_Uri).

test(scope_matches_database_level_does_not_match_org, [
         setup((setup_temp_store(State),
                add_user("Gavin", some('password'), _),
                create_db_without_schema("Gavin", "test1"))
               ),
         cleanup(teardown_temp_store(State))
     ]) :-
    open_descriptor(system_descriptor{}, SystemDB),
    organization_name_uri(SystemDB, "Gavin", OrgUri),
    \+ scope_matches(SystemDB, scope_db("Gavin", "test1", admin), OrgUri).

% role_id_allows_action/3 tests

test(role_id_allows_action_for_admin_role, [
         setup((setup_temp_store(State),
                add_user("Gavin", some('password'), _),
                create_db_without_schema("Gavin", "test1"))
               ),
         cleanup(teardown_temp_store(State))
     ]) :-
    open_descriptor(system_descriptor{}, SystemDB),
    role_id_allows_action(SystemDB, admin, '@schema':'Action/meta_write_access').

test(role_id_allows_action_denies_for_unknown_role, [
         setup((setup_temp_store(State),
                add_user("Gavin", some('password'), _),
                create_db_without_schema("Gavin", "test1"))
               ),
         cleanup(teardown_temp_store(State))
     ]) :-
    open_descriptor(system_descriptor{}, SystemDB),
    \+ role_id_allows_action(SystemDB, "nonexistent_role", '@schema':'Action/meta_write_access').

% Display names (e.g. "Admin Role") are not role ids and grant nothing.
test(role_id_allows_action_denies_display_name, [
         setup((setup_temp_store(State),
                add_user("Gavin", some('password'), _),
                create_db_without_schema("Gavin", "test1"))
               ),
         cleanup(teardown_temp_store(State))
     ]) :-
    open_descriptor(system_descriptor{}, SystemDB),
    \+ role_id_allows_action(SystemDB, 'Admin Role', '@schema':'Action/meta_write_access').

% auth_action_scope with org-level JWT scopes

test(jwt_scope_org_grants_access_to_database, [
         setup((setup_temp_store(State),
                add_user("Gavin", some('password'), _),
                create_db_without_schema("Gavin", "test1"))
               ),
         cleanup(teardown_temp_store(State))
     ]) :-
    open_descriptor(system_descriptor{}, SystemDB),
    organization_database_name_uri(SystemDB, "Gavin", "test1", DB_Uri),
    auth_action_scope(SystemDB, jwt_scopes([scope_org("Gavin", admin)]), '@schema':'Action/meta_write_access', DB_Uri).

test(jwt_scope_org_denies_when_role_lacks_action, [
         setup((setup_temp_store(State),
                add_user("Gavin", some('password'), _),
                create_db_without_schema("Gavin", "test1"))
               ),
         cleanup(teardown_temp_store(State))
     ]) :-
    open_descriptor(system_descriptor{}, SystemDB),
    organization_database_name_uri(SystemDB, "Gavin", "test1", DB_Uri),
    \+ catch(auth_action_scope(SystemDB, jwt_scopes([scope_org("Gavin", consumer)]), '@schema':'Action/meta_write_access', DB_Uri), _, fail).

% Scope subsumption: org scope with admin should also work on databases under that org

test(jwt_scope_org_admin_subsumes_all_databases, [
         setup((setup_temp_store(State),
                add_user("Gavin", some('password'), _),
                create_db_without_schema("Gavin", "test1"))
               ),
         cleanup(teardown_temp_store(State))
     ]) :-
    open_descriptor(system_descriptor{}, SystemDB),
    organization_database_name_uri(SystemDB, "Gavin", "test1", DB_Uri),
    auth_action_scope(SystemDB, jwt_scopes([scope_org("Gavin", admin)]), '@schema':'Action/commit_write_access', DB_Uri).

% @logic branch carve-out tests

test(logic_branch_descriptor_detects_logic, []) :-
    resolve_absolute_string_descriptor("admin/foo/local/branch/@logic", Desc),
    logic_branch_descriptor(Desc).

test(logic_branch_descriptor_ignores_other_branches, []) :-
    resolve_absolute_string_descriptor("admin/foo/local/branch/main", Desc),
    \+ logic_branch_descriptor(Desc).

test(descriptor_access_action_logic_branch_read, []) :-
    resolve_absolute_string_descriptor("admin/foo/local/branch/@logic", Desc),
    descriptor_access_action(Desc, instance, read, '@schema':'Action/woql_logic_read'),
    descriptor_access_action(Desc, schema, read, '@schema':'Action/woql_logic_read').

test(descriptor_access_action_logic_branch_write, []) :-
    resolve_absolute_string_descriptor("admin/foo/local/branch/@logic", Desc),
    descriptor_access_action(Desc, instance, write, '@schema':'Action/woql_logic_write'),
    descriptor_access_action(Desc, schema, write, '@schema':'Action/woql_logic_write').

test(descriptor_access_action_normal_branch_unchanged, []) :-
    resolve_absolute_string_descriptor("admin/foo/local/branch/main", Desc),
    once(descriptor_access_action(Desc, instance, read, '@schema':'Action/instance_read_access')),
    once(descriptor_access_action(Desc, schema, write, '@schema':'Action/schema_write_access')).

add_test_role(Actions, Role_Id) :-
    create_context(system_descriptor{},
                   commit_info{author:"test", message:"test"},
                   Context),
    with_transaction(
        Context,
        insert_document(Context,
                        json{'@type': "Role",
                             name: "test role",
                             action: Actions},
                        Role_Id),
        _).

% Grant Username a capability carrying Role_Id on Org/DB, and return the
% user's auth URI — needed for assert_* access checks, which do not
% accept jwt_scopes(...) auth.
add_test_capability(SystemDB, Username, Role_Id, Org, DB, Auth) :-
    organization_database_name_uri(SystemDB, Org, DB, Scope_Uri),
    ask(SystemDB,
        (   t(Auth, name, Username^^xsd:string),
            t(Auth, rdf:type, '@schema':'User'))),
    create_context(system_descriptor{},
                   commit_info{author:"test", message:"test"},
                   Context),
    with_transaction(
        Context,
        (   insert_document(Context,
                            json{'@type': "Capability",
                                 scope: Scope_Uri,
                                 role: [Role_Id]},
                            Cap_Id),
            ask(Context, insert(Auth, capability, Cap_Id))),
        _).

test(logic_branch_read_denied_for_instance_read_role, [
         setup((setup_temp_store(State),
                add_user("Gavin", some('password'), _),
                add_user("Bob", some('password'), _),
                create_db_without_schema("Gavin", "test1"),
                add_test_role(["instance_read_access"], Role_Id))),
         cleanup(teardown_temp_store(State)),
         throws(error(access_not_authorised(_, '@schema':'Action/woql_logic_read', _), _))
     ]) :-
    open_descriptor(system_descriptor{}, Pre_SystemDB),
    add_test_capability(Pre_SystemDB, "Bob", Role_Id, "Gavin", "test1", Auth),
    % open after the grant — the earlier layer does not see the commit
    open_descriptor(system_descriptor{}, SystemDB),
    resolve_absolute_string_descriptor("Gavin/test1/local/branch/@logic", Desc),
    assert_read_access(SystemDB, Auth, Desc, type_filter{types:[instance]}).

test(logic_branch_read_allowed_with_woql_logic_read, [
         setup((setup_temp_store(State),
                add_user("Gavin", some('password'), _),
                add_user("Bob", some('password'), _),
                create_db_without_schema("Gavin", "test1"),
                add_test_role(["woql_logic_read"], Role_Id))),
         cleanup(teardown_temp_store(State))
     ]) :-
    open_descriptor(system_descriptor{}, Pre_SystemDB),
    add_test_capability(Pre_SystemDB, "Bob", Role_Id, "Gavin", "test1", Auth),
    % open after the grant — the earlier layer does not see the commit
    open_descriptor(system_descriptor{}, SystemDB),
    resolve_absolute_string_descriptor("Gavin/test1/local/branch/@logic", Desc),
    assert_read_access(SystemDB, Auth, Desc, type_filter{types:[instance]}).

test(logic_branch_write_denied_for_instance_write_role, [
         setup((setup_temp_store(State),
                add_user("Gavin", some('password'), _),
                add_user("Bob", some('password'), _),
                create_db_without_schema("Gavin", "test1"),
                add_test_role(["instance_write_access"], Role_Id))),
         cleanup(teardown_temp_store(State)),
         throws(error(access_not_authorised(_, '@schema':'Action/woql_logic_write', _), _))
     ]) :-
    open_descriptor(system_descriptor{}, Pre_SystemDB),
    add_test_capability(Pre_SystemDB, "Bob", Role_Id, "Gavin", "test1", Auth),
    % open after the grant — the earlier layer does not see the commit
    open_descriptor(system_descriptor{}, SystemDB),
    resolve_absolute_string_descriptor("Gavin/test1/local/branch/@logic", Desc),
    assert_write_access(SystemDB, Auth, Desc, filter{type:instance}).

test(logic_branch_write_allowed_with_woql_logic_write, [
         setup((setup_temp_store(State),
                add_user("Gavin", some('password'), _),
                add_user("Bob", some('password'), _),
                create_db_without_schema("Gavin", "test1"),
                add_test_role(["woql_logic_write"], Role_Id))),
         cleanup(teardown_temp_store(State))
     ]) :-
    open_descriptor(system_descriptor{}, Pre_SystemDB),
    add_test_capability(Pre_SystemDB, "Bob", Role_Id, "Gavin", "test1", Auth),
    % open after the grant — the earlier layer does not see the commit
    open_descriptor(system_descriptor{}, SystemDB),
    resolve_absolute_string_descriptor("Gavin/test1/local/branch/@logic", Desc),
    assert_write_access(SystemDB, Auth, Desc, filter{type:instance}).

test(logic_branch_resolve_descriptor_auth_denied, [
         setup((setup_temp_store(State),
                add_user("Gavin", some('password'), _),
                add_user("Bob", some('password'), _),
                create_db_without_schema("Gavin", "test1"),
                add_test_role(["instance_read_access"], Role_Id))),
         cleanup(teardown_temp_store(State)),
         throws(error(access_not_authorised(_, '@schema':'Action/woql_logic_read', _), _))
     ]) :-
    open_descriptor(system_descriptor{}, Pre_SystemDB),
    add_test_capability(Pre_SystemDB, "Bob", Role_Id, "Gavin", "test1", Auth),
    % open after the grant — the earlier layer does not see the commit
    open_descriptor(system_descriptor{}, SystemDB),
    resolve_descriptor_auth(read, SystemDB, Auth,
                            "Gavin/test1/local/branch/@logic", instance, _Desc).

test(consumer_role_has_search_actions, [
         setup((setup_temp_store(State),
                add_user("Gavin", some('password'), _),
                create_db_without_schema("Gavin", "test1"))),
         cleanup(teardown_temp_store(State))
     ]) :-
    open_descriptor(system_descriptor{}, SystemDB),
    role_id_allows_action(SystemDB, consumer, '@schema':'Action/search'),
    role_id_allows_action(SystemDB, consumer, '@schema':'Action/search_snippets').

test(executor_role_has_exec_and_search_only, [
         setup((setup_temp_store(State),
                add_user("Gavin", some('password'), _),
                create_db_without_schema("Gavin", "test1"))),
         cleanup(teardown_temp_store(State))
     ]) :-
    open_descriptor(system_descriptor{}, SystemDB),
    role_id_allows_action(SystemDB, executor, '@schema':'Action/woql_logic_exec'),
    role_id_allows_action(SystemDB, executor, '@schema':'Action/search'),
    \+ role_id_allows_action(SystemDB, executor, '@schema':'Action/instance_read_access'),
    \+ role_id_allows_action(SystemDB, executor, '@schema':'Action/search_snippets').

:- end_tests(capabilities).
