:- module(triple, [
              % base_type.pl
              base_type/1,
              base_type_parent/2,
              basetype_subsumption_of/2,

              % casting.pl
              typecast/3,
              typecast/4,
              typecast_switch/5,
              context_hint_for_type/3,
              context_prefix_datatype/1,
              default_type_expand/2,
              xsd_version/1,
              xsd_version_param/2,
              with_xsd_version/2,

              % database_utils.pl
              system_graph_layer/2,
              database_instance/2,
              database_inference/2,
              database_schema/2,
              organization_database_name/3,
              excluded_organization/1,
              excluded_database/1,
              error_on_excluded_organization/1,
              error_on_uncreatable_organization/1,
              error_on_excluded_database/1,

              % literals.pl
              literal_to_turtle/2,
              normalise_triple/2,
              reset_normalise_warning/0,
              object_storage/2,
              ground_object_storage/2,
              storage_object/2,
              date_string/2,
              duration_string/2,
              gyear_string/2,
              gmonth_string/2,
              gyear_month_string/2,
              gmonth_day_string/2,
              gday_string/2,
              current_xsd_date_time/1,
              uri_to_prefixed/3,
              schema_uri_to_prefixed/3,
              instance_uri_to_prefixed/3,
              prefixed_to_uri/3,
              prefixed_to_property/3,
              expanded_name_datatype/1,
              split_clark/3,
              qname_local/2,
              is_ncname/1,
              non_whitespace/1,
              lexical_to_clark/4,
              clark_to_lexical/3,
              uri_eq/3,
              add_duration_to_component/3,
              subtract_duration_from_component/3,

              % temp_graph.pl
              extend_database_with_temp_graph/6,

              % constants.pl
              system_instance_name/1,
              system_schema_name/1,
              system_inference_name/1,
              layer_ontology/1,
              repository_ontology/1,
              ref_ontology/1,
              woql_ontology/1,

              rdf_type_uri/1,
              xsd_string_type_uri/1,
              xsd_any_uri_type_uri/1,
              label_prop_uri/1,
              comment_prop_uri/1,

              database_class_uri/1,
              resource_name_property_uri/1,
              database_state_prop_uri/1,
              finalized_element_uri/1,
              deleting_element_uri/1,
              resource_includes_prop_uri/1,
              organization_database_prop_uri/1,
              allow_origin_prop_uri/1,

              layer_class_uri/1,
              layer_id_prop_uri/1,

              branch_class_uri/1,
              ref_commit_prop_uri/1,
              ref_settings_class_uri/1,
              ref_settings_base_uri_prop_uri/1,
              ref_branch_base_uri_prop_uri/1,
              ref_branch_name_prop_uri/1,

              local_repository_class_uri/1,
              remote_repository_class_uri/1,

              repository_head_prop_uri/1,
              repository_name_prop_uri/1,
              repository_remote_url_prop_uri/1,
              repo_type_document_prefix/2,

              admin_organization_uri/1,
              super_user_authority/1,

              % triplestore
              safe_graph_name_length_ok/1,
              safe_create_named_graph/3,
              safe_named_graph_exists/2,
              safe_open_named_graph/3,
              safe_open_graph_head/3,
              safe_delete_named_graph/2,
              xrdf/4,
              xquad/5,
              xrdf_db/4,
              xrdf_deleted/4,
              xrdf_added/4,
              xrdf_count/5,
              xrdf_value_range/6,
              xquad_value_range/7,
              xrdf_value_range_count/6,
              xrdf_value_range_rev/6,
              xquad_value_range_rev/7,
              xrdf_interval_relation/6,
              xquad_interval_relation/7,
              xrdf_value_next/5,
              xquad_value_next/6,
              xrdf_value_previous/5,
              xquad_value_previous/6,
              insert/5,
              delete/5,
              delete_all/1,
              unlink_object/2,
              storage/1,
              triple_store/1,
              global_triple_store/1,
              local_triple_store/1,
              set_local_triple_store/1,
              retract_local_triple_store/1,
              default_triple_store/1,
              memory_triple_store/1,
              with_triple_store/2,

              % turtle_utils.pl
              graph_to_turtle/4,
              update_turtle_graph/2,
              insert_turtle_graph/2,
              dump_turtle_graph/2,

              % check_db.pl
              get_db_version/1,
              get_db_version/2,
              set_db_version/0,
              set_db_version/1,
              set_db_version/2,
              database_version/1,
              assert_database_version_is_current/1
          ]).

:- use_module(triple/base_type).
:- use_module(triple/casting).
:- use_module(triple/database_utils).
:- use_module(triple/literals).
:- use_module(triple/temp_graph).
:- use_module(triple/constants).
:- use_module(triple/triplestore).
:- use_module(triple/turtle_utils).
:- use_module(triple/check_db).
