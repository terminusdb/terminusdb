<a href="https://terminusdb.com/?utm_source=github_terminusdb&utm_medium=readme&utm_content=logo"><img
  src="https://github.com/terminusdb/terminusdb-web-assets/blob/master/readmes/terminusdb/TerminusDB-Logo-Colour_3.png"
  alt="TerminusDB Logo"
  width="30%"
  align="center"
/></a>

<p align="center">
  <a href="https://terminusdb.com/?utm_source=github_terminusdb&utm_medium=readme&utm_content=nav-website">Website</a> ·
  <a href="https://terminusdb.com/docs/?utm_source=github_terminusdb&utm_medium=readme&utm_content=nav-docs">Docs</a> ·
  <a href="https://terminusdb.com/docs/get-started/?utm_source=github_terminusdb&utm_medium=readme&utm_content=nav-getstarted">Get started</a> ·
  <a href="https://terminusdb.com/contact/?intent=azure_waitlist&utm_source=github_terminusdb&utm_medium=readme&utm_content=nav-waitlist">Cloud waiting list</a> ·
  <a href="https://discord.gg/yTJKAma">Discord</a>
</p>

---

[![LFX Health Score](https://insights.linuxfoundation.org/api/badge/health-score?project=terminusdb-terminusdb)](https://insights.linuxfoundation.org/project/terminusdb-terminusdb)

[![Issues](https://img.shields.io/github/issues/terminusdb/terminusdb)](https://github.com/terminusdb/terminusdb/issues)
[![License](https://img.shields.io/badge/License-Apache%202.0-blue.svg)](https://opensource.org/licenses/Apache-2.0)

[![Native Build](https://github.com/terminusdb/terminusdb/actions/workflows/native-build.yml/badge.svg?branch=main&event=push)](https://github.com/terminusdb/terminusdb/actions/workflows/native-build.yml)
[![Docker Build](https://github.com/terminusdb/terminusdb/actions/workflows/docker-images-publish.yml/badge.svg?branch=main)](https://github.com/terminusdb/terminusdb/actions/workflows/docker-images-publish.yml)


## TerminusDB is a Knowledge Graph Database with Version Control

<p align="center">
  <img src="docs/images/intro-demo.gif" alt="TerminusDB CLI: clone, branch, edit, see the diff, merge, then ask Claude about the data over MCP" width="720">
</p>

Traditional labelled property and RDF knowledge graphs are way hard to understand for the rest of us because they don't process like objects do in our software.

TerminusDB is a powerful and easy to learn knowledge graph database with version control that uses the plain JSON and HTTP protocols you already know. Store one JSON document at a time.

Use the simple JSON document API. Get automatic GraphQL, Full Text Search, Vector Search and complete git-like Version Control for your graph data.

Instead of complicated graph theory and language, stitch together the JSON documents you already have, into a knowledge graph. And get all the fancy RDF, JSON-LD and more as a byproduct underneath, with or without schema! TerminusDB handles all the complicated stuff for you.

TerminusDB allows you to easily link JSON and JSON-LD documents into a graph through the powerful [document API](https://terminusdb.com/docs/document-insertion/?utm_source=github_terminusdb), and embed every document directly with vector and full text search using [automatic embeddings](https://terminusdb.com/docs/versioned-search-embedded/?utm_source=github_terminusdb).

TerminusDB is designed to work as a database system of record (ACID compliant), making data management collaborative, versioned, and queryable.

### Key Features

**TerminusDB is the open-source knowledge graph database with git-like version control for graphs and vectors. Branch, merge, diff and hybrid search any commit.**

- **Revision Control**: Commits for every update — track changes over time
- **Vector Search**: Automatic templated embeddings and vectorization from your JSON documents
- **JSON Diff and Patch**: Differences between commits can be applied as patches
- **Push/Pull/Clone**: Communicate diffs between nodes using familiar git-like operations
- **Document + Knowledge Graph**: Link JSON documents in a knowledge graph using JSON-LD
- **Multimodal**: Support for REST API, GraphQL, WOQL and using RDF semantics
- **Goal seeking**: Built in unification, path queries, and a datalog logic engine
- **Time-Travel Queries**: Query any state of the database at any historical commit

## Getting Started

The easiest way to install TerminusDB as a developer is to run the 12.1 release candidate with vectorsearch using [docker-compose](vectorsearch/docker-compose.yml). Then connect to the [admin panel on localhost:6363](http://localhost:6363). Or, follow the [10-minutes docker getting started manual](https://terminusdb.com/docs/get-started/?utm_source=github_terminusdb) with the latest [Docker TerminusDB Image](https://hub.docker.com/r/terminusdb/terminusdb-server). TerminusDB can be installed locally using [Snap](https://snapcraft.io/terminusdb) as both git-for-data client and server to perform push and pull. Docker brings the server component, and snap both the ability to try TerminusDB on the command line and to serve requests on `:6363`, for example for ML/Ops and AI use cases requiring deterministic symbolic AI processing, local vector search and processing JSON as a graph.

For a deployment that includes a local Ollama, copy the [docker-compose.yml](./vectorlink/docker-compose.yml) file from the repository.

> **Try the 12.1 release candidate:** the [vectorsearch/](./vectorsearch/) folder has a docker compose setup for `12.1-rc` with built-in vector search and local embeddings (no API key needed). It is a release candidate that is getting released very soon. See [vectorsearch/README.md](./vectorsearch/README.md).

1. Add the following to a `.env` file in the source directory:

```shell
# Database administrator's password (required)
TERMINUSDB_ADMIN_PASS=

```

Notes:
 * TERMINUSDB_ADMIN_PASS is mandatory and must be set.


1. `docker compose up`

You should be able to view TerminusDB running by default at `localhost:6363`

> If you're installing TerminusDB on Windows with Docker, follow the comprehensive guide for [TerminusDB on Windows with Docker](https://terminusdb.com/docs/install-terminusdb-docker-windows/?utm_source=github_terminusdb).

You can also install TerminusDB from [Source Code](https://terminusdb.com/docs/install-terminusdb-from-source-code/?utm_source=github_terminusdb).

## Usage

### Quick Start with CLI

Once installed, you can start using TerminusDB immediately. Here's a simple example creating a person with friends (or use the [Manual and more in-depth 15-minutes Getting Started Guide](https://terminusdb.com/docs/first-15-minutes/?utm_source=github_terminusdb)):

```shell
terminusdb db create admin/example1
terminusdb doc insert --graph_type=schema admin/example1 <<EOF
{ "@id" : "Person",
  "@type" : "Class",
  "name" : "xsd:string",
  "occupation" : "xsd:string",
  "friends" : { "@type" : "Set",
                "@class" : "Person" }}
EOF
terminusdb doc insert admin/example1 --message='adding Gavin' <<EOF
{ "@type" : "Person","name" : "Gavin", "occupation" : "Coder"}
EOF
```

### Key Resources

- **[What is TerminusDB](https://terminusdb.com/docs/terminusdb-explanation/?utm_source=github_terminusdb)**: Why TerminusDB is a unique Graph Database
- **[Getting Started Guide](https://terminusdb.com/docs/get-started/?utm_source=github_terminusdb)**: Complete onboarding tutorial
- **[Document API](https://terminusdb.com/docs/document-insertion/?utm_source=github_terminusdb)**: Working with JSON documents
- **[GraphQL Guide](https://terminusdb.com/docs/graphql-basics/?utm_source=github_terminusdb)**: Query your knowledge graph with GraphQL
- **[WOQL](https://terminusdb.com/docs/what-is-datalog/?utm_source=github_terminusdb)**: Web Object Query Language fundamentals
- **[Release Notes](docs/RELEASE_NOTES.md)**: Latest changes and version history
- **[TerminusDB Enterprise]()**: Full JSON-LD, Turtle, and RDF/XML documents, enterprise features, very fast commit history queries, higher write performance, clustering, API for data product backup and restore (beyond command line tools) 

Found an issue in the docs? Please [open an issue or pull request](https://github.com/dfrnt-labs/terminusdb-docs-static) in our documentation repo or here.

## Community

Come visit us on **[Discord](https://discord.gg/yTJKAma)** to:

- Ask questions and get help
- Share your projects and use cases
- Contribute to discussions
- Stay updated on the latest developments

### Client Libraries

TerminusDB provides official client libraries for multiple languages:

- 🐍 **[Python Client (v12)](https://pypi.org/project/terminusdb/)**: Full-featured Python library for TerminusDB
- 🌐 **[JavaScript Client (v12)](https://www.npmjs.com/package/terminusdb)**: Browser and Node.js support
- 🦀 **[Rust Client](https://github.com/ParapluOU/terminusdb-rs)**: Full-featured Rust library for TerminusDB, community contribution
- 🔮 **[Elixir Client](https://hex.pm/packages/terminusdb_client)**: An idiomatic Elixir client, community contribution

### What's New in Version 12

[TerminusDB 12](https://github.com/terminusdb/terminusdb/releases/tag/v12.0.7) is maintained by the Gettier team and used in production today by many organizations. Now engineered for financial and industrial use cases with high precision math, temporal reasoning, and enterprise support. Version 12 additions by the [Gettier](https://gettier.ai?utm_source=github_terminusdb) team include:

- **[Allen Integer Algebra and Temporal Reasoning](https://terminusdb.com/docs/woql-interval-algebra/?utm_source=github_terminusdb)**: Support for temporal reasoning and storage of XSD time datatypes including temporal interval classification, storage and life cycle management with datalog reasoning
- **[Range Queries over Succinct Data](https://terminusdb.com/docs/woql-triple-slice/?utm_source=github_terminusdb)**: Extremely fast range queries with constant time retrieval over arbitrary size ordered data, which is great for knowledge graph processing over timestamp, numeric, and interval ranges; with strong temporal reasoning and classification
- **[Raw JSON support](https://terminusdb.com/docs/raw-json/?utm_source=github_terminusdb)**: Raw JSON support for documents where each object is only stored once (deduplicated) with unlimited size (seen up to 100mb JSON document loads)
- **[JSON Git-for-Data (Linked Data)](https://terminusdb.com/docs/git-for-data-reference/?utm_source=github_terminusdb)**: Git for data for JSON, JSON-LD, XML and Turtle documents with schema control (and also for deduplicated raw JSON documents)
- **[REST API](https://terminusdb.com/docs/rest-api/?utm_source=github_terminusdb)**: Use REST API as a proper graph query language with deep link discovery, path queries and linked data
- **[Arbitrary Precision xsd:decimal](https://terminusdb.com/docs/xsd-data-types/?utm_source=github_terminusdb#xsd-decimal)**: Arbitrary rational precision xsd:decimal mathematics, including high precision JSON decimals over the wire for JSON, GraphQL and WOQL, see [ISO/IEC 21778:2017](https://www.iso.org/standard/71616.html)
- **[GraphQL Support](https://terminusdb.com/docs/graphql-basics/?utm_source=github_terminusdb)**: Use GraphQL as a proper graph query language with deep link discovery and path queries
- **[WOQL Datalog](https://terminusdb.com/docs/what-is-datalog/?utm_source=github_terminusdb)**: Use WOQL as a goal-seeking problem-solving toolbox, complete with triples across and within documents, path queries and variables unification
- **[Schema Constraints](https://terminusdb.com/docs/schema-reference-guide/?utm_source=github_terminusdb)**: Use schema constraints to enforce data quality and consistency, including for advanced typing
- **`@unfoldable` Documents**: Unfold subdocuments within a frame to add all relevant data in one place
- **`@shared` Documents with arbitrary IRI**: Load documents with arbitrary IRIs with cascading delete graph semantics
- **`@metadata` Support**: Include additional metadata in document frames, including Markdown-formatted data
## Documentation

Full documentation is available at **[https://terminusdb.com/docs](https://terminusdb.com/docs/get-started-with-terminusdb/?utm_source=github_terminusdb)**.

## Contributing

We welcome contributions from the community! Whether you're fixing bugs, adding features, or improving documentation, your help is appreciated.

### How to Contribute

1. **Fork the repository** and create your feature branch
2. **Run tests** to ensure everything works: `make dev && ./terminusdb test`
3. **Write clear commit messages** with descriptive titles
4. **Submit a Pull Request** to the main branch

### Development Setup

Quick start for contributors:

```bash
# Clone your fork
git clone git@github.com:[your_username]/terminusdb.git
cd terminusdb

# Build the project
make dev

# Start test server
./tests/terminusdb-test-server.sh start

# Run tests
npx mocha tests/test/*.js
```

For detailed development instructions, coding conventions, and testing guidelines, see **[CONTRIBUTING.md](docs/CONTRIBUTING.md)**.

### Reporting Issues

Found a bug? Have a feature request? Please [open an issue](https://github.com/terminusdb/terminusdb/issues) using the bug template, with:

- Clear description of the problem or suggestion
- Steps to reproduce (for bugs)
- Expected vs. actual behavior
- Your environment details (OS, TerminusDB version)

### Recognition

<a href="https://trendshift.io/repositories/125203?utm_source=trendshift-badge&utm_medium=badge&utm_campaign=badge-trendshift-125203" target="_blank" rel="noopener noreferrer"><img src="https://trendshift.io/api/badge/trendshift/repositories/125203/monthly?language=Prolog" alt="terminusdb/terminusdb | #1 Prolog Repository Of The Month on Trendshift" width="250" height="55"/></a>

### Join the community

The TerminusDB community hangs out on **[Discord](https://discord.gg/yTJKAma)**.

Find TerminusDB useful? Your GitHub star helps others find the project more easily ⭐

## License and copyright

Copyright (c) 2026 [Gettier](https://gettier.ai). TerminusDB is licensed under the **Apache License 2.0**.

## Star History

<a href="https://www.star-history.com/terminusdb/terminusdb#history">
 <picture>
   <source media="(prefers-color-scheme: dark)" srcset="https://api.star-history.com/chart?repos=terminusdb/terminusdb&type=Date&theme=dark" />
   <source media="(prefers-color-scheme: light)" srcset="https://api.star-history.com/chart?repos=terminusdb/terminusdb&type=Date" />
   <img alt="Star History Chart" src="https://api.star-history.com/chart?repos=terminusdb/terminusdb&type=Date" />
 </picture>
</a>
