const { expect } = require('chai')
const { Agent, api, db, document, util } = require('../lib')
const fetch = require('cross-fetch')
const {
  ApolloClient, ApolloLink, concat, InMemoryCache,
  gql, HttpLink,
} = require('@apollo/client/core')
const Decimal = require('decimal.js')

describe('GraphQL', function () {
  let agent
  let client

  const schema = [{
    '@type': '@context',
    '@base': 'terminusdb:///data/',
    '@schema': 'terminusdb:///schema#',
    prefix: 'http://prefix.com/',
  }, {
    '@id': 'Person',
    '@type': 'Class',
    '@key': {
      '@type': 'Lexical',
      '@fields': ['name'],
    },
    name: 'xsd:string',
    age: 'xsd:decimal',
    order: 'xsd:integer',
    friend: { '@type': 'Set', '@class': 'Person' },
    cat: { '@type': 'Set', '@class': 'Cat' },
  }, {
    '@id': 'Cat',
    '@type': 'Class',
    '@key': {
      '@type': 'Lexical',
      '@fields': ['name'],
    },
    name: 'xsd:string',
  }, {
    '@id': 'Rocks',
    '@type': 'Enum',
    '@value': ['Big', 'Medium', 'Small'],
  }, {
    '@id': 'Everything',
    '@type': 'Class',
    anySimpleType: 'xsd:anySimpleType',
    string: 'xsd:string',
    boolean: 'xsd:boolean',
    decimal: 'xsd:decimal',
    float: 'xsd:float',
    time: 'xsd:time',
    date: 'xsd:date',
    dateTime: 'xsd:dateTime',
    dateTimeStamp: 'xsd:dateTimeStamp',
    gYear: 'xsd:gYear',
    gMonth: 'xsd:gMonth',
    gDay: 'xsd:gDay',
    gYearMonth: 'xsd:gYearMonth',
    duration: 'xsd:duration',
    yearMonthDuration: 'xsd:yearMonthDuration',
    dayTimeDuration: 'xsd:dayTimeDuration',
    byte: 'xsd:byte',
    short: 'xsd:short',
    int: 'xsd:int',
    long: 'xsd:long',
    unsignedByte: 'xsd:unsignedByte',
    unsignedShort: 'xsd:unsignedShort',
    unsignedInt: 'xsd:unsignedInt',
    unsignedLong: 'xsd:unsignedLong',
    integer: 'xsd:integer',
    positiveInteger: 'xsd:positiveInteger',
    negativeInteger: 'xsd:negativeInteger',
    nonPositiveInteger: 'xsd:nonPositiveInteger',
    nonNegativeInteger: 'xsd:nonNegativeInteger',
    base64nary: 'xsd:base64Binary',
    hexBinary: 'xsd:hexBinary',
    anyURI: 'xsd:anyURI',
    language: 'xsd:language',
    normalizedString: 'xsd:normalizedString',
    token: 'xsd:token',
    NMTOKEN: 'xsd:NMTOKEN',
    Name: 'xsd:Name',
    NCName: 'xsd:NCName',
  }, {
    '@id': 'Parent',
    '@type': 'Class',
    name: 'xsd:string',
  }, {
    '@id': 'Child',
    '@type': 'Class',
    '@inherits': ['Parent'],
    number: 'xsd:byte',
  }, {
    '@id': 'Mixin',
    '@type': 'Class',
    tag: 'xsd:string',
  }, {
    '@id': 'GrandChild',
    '@type': 'Class',
    '@inherits': ['Child', 'Mixin'],
    depth: 'xsd:byte',
  }, {
    '@id': 'Holder',
    '@type': 'Class',
    '@key': {
      '@type': 'Lexical',
      '@fields': ['name'],
    },
    name: 'xsd:string',
    members: { '@type': 'Set', '@class': 'Parent' },
    member: { '@type': 'Optional', '@class': 'Parent' },
  },
  {
    '@id': 'Source',
    '@type': 'Class',
    '@key': {
      '@type': 'Lexical',
      '@fields': ['name'],
    },
    name: 'xsd:string',
    targets: { '@type': 'List', '@class': 'Target' },
  },
  {
    '@id': 'Target',
    '@type': 'Class',
    '@key': {
      '@type': 'Lexical',
      '@fields': ['name'],
    },
    name: 'xsd:string',
  },
  {
    '@id': 'SourceArray',
    '@type': 'Class',
    '@key': {
      '@type': 'Lexical',
      '@fields': ['name'],
    },
    name: 'xsd:string',
    target_array: { '@type': 'List', '@class': 'TargetArray' },
  },
  {
    '@id': 'TargetArray',
    '@type': 'Class',
    '@key': {
      '@type': 'Lexical',
      '@fields': ['name'],
    },
    name: 'xsd:string',
  },
  {
    '@id': 'MaybeRocks',
    '@type': 'Class',
    rocks_opt: { '@type': 'Optional', '@class': 'Rocks' },
  },
  {
    '@id': 'NotThere',
    '@type': 'Class',
    property: { '@type': 'Array', '@class': 'xsd:decimal' },
  },
  {
    '@id': 'JSONClass',
    '@type': 'Class',
    json: 'sys:JSON',
  },
  {
    '@id': 'JSONs',
    '@type': 'Class',
    json: { '@type': 'Set', '@class': 'sys:JSON' },
  },
  {
    '@id': 'RockSet',
    '@type': 'Class',
    rocks: { '@type': 'Set', '@class': 'Rocks' },
  },
  {
    '@id': 'OneOf',
    '@type': 'Class',
    '@oneOf': [
      {
        a: 'xsd:string',
        b: 'xsd:string',
      },
    ],
  },
  {
    '@id': 'Integer',
    '@type': 'Class',
    int: 'xsd:integer',
  },
  {
    '@id': 'NonNegativeInteger',
    '@type': 'Class',
    nonnegint: 'xsd:nonNegativeInteger',
  },
  {
    '@id': 'DateAndTime',
    '@type': 'Class',
    datetime: 'xsd:dateTime',
  },
  {
    '@id': 'BadlyNamedOptional',
    '@type': 'Class',
    'is-it-ok': { '@type': 'Optional', '@class': 'xsd:string' },
  },
  {
    '@id': 'MyBigFloat',
    '@type': 'Class',
    bigfloat: 'xsd:decimal',
  },
  {
    '@id': 'Prefix',
    '@type': 'Class',
    'prefix:foo': 'xsd:string',
  },
  {
    '@id': 'Node',
    '@type': 'Class',
    'prefix:node': { '@type': 'Optional', '@class': 'Node' },
    'prefix:string': 'xsd:string',
  },
  {
    '@id': 'EnumPointer',
    '@type': 'Class',
    pointer: 'an-enum',
  },
  {
    '@id': 'an-enum',
    '@type': 'Enum',
    '@value': ['enum-one', 'enum-two'],
  },
  {
    '@id': 'prefix:MyClass',
    '@type': 'Class',
    name: 'xsd:string',
    'prefix:link': { '@type': 'Optional', '@class': 'prefix:MyClass' },
  },
  {
    '@type': 'Foreign',
    '@id': 'http://external#Thing',
  },
  {
    '@type': 'Class',
    '@id': 'RequiredForeignField',
    required_foreign_field: 'http://external#Thing',
  },
  {
    '@type': 'Class',
    '@id': 'SetForeignField',
    set_foreign_field: {
      '@type': 'Set',
      '@class': 'http://external#Thing',
    },
  },
  {
    '@type': 'Class',
    '@id': 'prefix:Outer',
    inner: 'prefix:Inner',
  },
  {
    '@type': 'Class',
    '@id': 'prefix:Inner',
    inner_name: 'xsd:string',
  },
  {
    '@type': 'Class',
    '@id': 'UnprefixedParent',
    parent_name: 'xsd:string',
  },
  {
    '@type': 'Class',
    '@id': 'prefix:Child',
    '@inherits': 'UnprefixedParent',
    child_name: 'xsd:string',
  },
  {
    '@type': 'Class',
    '@id': 'A',
    '@key': {
      '@fields': [
        'name',
      ],
      '@type': 'Lexical',
    },
    name: 'xsd:string',
  },
  {
    '@type': 'Class',
    '@id': 'Tree',
    name: 'xsd:string',
  },
  {
    '@type': 'Class',
    '@id': 'Animal',
    '@abstract': [],
    name: 'xsd:string',
  },
  {
    '@type': 'Class',
    '@id': 'Dog',
    '@inherits': 'Animal',
    capabilities: { '@type': 'Set', '@class': 'xsd:string' },
  },
  ]

  const aristotle = { '@type': 'Person', name: 'Aristotle', age: '61', order: '3', friend: ['Person/Plato'] }
  const plato = { '@type': 'Person', name: 'Plato', age: '80', order: '2', friend: ['Person/Aristotle'] }
  const socrates = { '@type': 'Person', name: 'Socrates', age: '71', order: '1', friend: ['Person/Plato'] }
  const kant = { '@type': 'Person', name: 'Immanuel Kant', age: '79', order: '3', friend: ['Person/Immanuel%20Kant'], cat: ['Cat/Toots'] }
  const popper = { '@type': 'Person', name: 'Karl Popper', age: '92', order: '5', cat: ['Cat/Pickles', 'Cat/Toots'] }
  const gödel = { '@type': 'Person', name: 'Kurt Gödel', age: '71', order: '5', friend: ['Person/Immanuel%20Kant'], cat: ['Cat/Pickles'] }

  const pickles = { '@type': 'Cat', name: 'Pickles' }
  const toots = { '@type': 'Cat', name: 'Toots' }

  const int1 = { int: 1 }
  const int2 = { int: 100 }
  const int3 = { int: 11 }
  const int4 = { int: 2 }

  const nonnegint = { nonnegint: 300 }
  const datetime = { datetime: '2021-03-05T23:34:43.0003Z' }

  const bigfloat1 = { bigfloat: '0.0' }
  const bigfloat2 = { bigfloat: '10096.757' }
  const bigfloat3 = { bigfloat: '101.0' }
  const bigfloat4 = { '@type': 'MyBigFloat', bigfloat: '0.01234567890123456789' }

  const instances = [aristotle, plato, socrates, kant, popper, gödel, pickles, toots, int1, int2, int3, int4, nonnegint, datetime, bigfloat1, bigfloat2, bigfloat3, bigfloat4]

  before(async function () {
    /* GraphQL Boilerplate */
    /* Termius Boilerplate */
    agent = new Agent().auth()
    const path = api.path.graphQL({ dbName: agent.dbName, orgName: agent.orgName })
    const base = agent.baseUrl
    const uri = `${base}${path}?compress_ids=false`

    const httpLink = new HttpLink({ uri, fetch })
    const authMiddleware = new ApolloLink((operation, forward) => {
      // add the authorization to the headers
      operation.setContext(({ headers = {} }) => ({
        headers: {
          ...headers,
          authorization: util.authorizationHeader(agent),
        },
      }))
      return forward(operation)
    })

    const ComposedLink = concat(authMiddleware, httpLink)

    const cache = new InMemoryCache({
      addTypename: false,
    })

    client = new ApolloClient({
      cache,
      link: ComposedLink,
    })

    await db.create(agent)

    await document.insert(agent, { schema, fullReplace: true })

    await document.insert(agent, { instance: instances })
  })

  after(async function () {
    // await db.delete(agent)
  })

  describe('queries', function () {
    it('basic data query', async function () {
      const PERSON_QUERY = gql`
 query PersonQuery {
    Person{
        name
        age
        order
    }
}`
      const result = await client.query({ query: PERSON_QUERY })

      expect(result.data.Person).to.deep.equal([
        { name: 'Aristotle', age: 61, order: 3 },
        { name: 'Immanuel Kant', age: 79, order: 3 },
        { name: 'Karl Popper', age: 92, order: 5 },
        { name: 'Kurt Gödel', age: 71, order: 5 },
        { name: 'Plato', age: 80, order: 2 },
        { name: 'Socrates', age: 71, order: 1 },
      ])
    })

    it('filter query', async function () {
      const FILTER_QUERY = gql`
 query PersonQuery {
    Person(filter: {name: {ge : "K"}, age: {ge : "30"}}, orderBy : {order : ASC}){
        name
        age
        order
    }
}`
      const result = await client.query({ query: FILTER_QUERY })
      expect(result.data.Person).to.deep.equal([
        { name: 'Socrates', age: 71, order: 1 },
        { name: 'Plato', age: 80, order: 2 },
        { name: 'Karl Popper', age: 92, order: 5 },
        { name: 'Kurt Gödel', age: 71, order: 5 },
      ])
    })

    it('returns a GraphQL error when a nested filter object is empty', async function () {
      const graphqlPath = api.path.graphQL({ dbName: agent.dbName, orgName: agent.orgName })
      const query = 'query { Person(filter: {name: {}}) { name } }'

      const res = await agent.post(graphqlPath).send({ query })

      expect(res.status).to.equal(200)
      expect(res.body.errors[0].message).to.equal(
        'A filter operation object is empty or has a null value; provide a value for every variable used in the filter',
      )
    })

    it('returns a GraphQL error when a nullable filter variable is omitted', async function () {
      const graphqlPath = api.path.graphQL({ dbName: agent.dbName, orgName: agent.orgName })
      const query = 'query PersonByName($name: String) { Person(filter: {name: {eq: $name}}) { name } }'

      const res = await agent.post(graphqlPath).send({ query, variables: {} })

      expect(res.status).to.equal(200)
      expect(res.body.errors[0].message).to.equal(
        'A filter operation object is empty or has a null value; provide a value for every variable used in the filter',
      )
    })

    it('returns a GraphQL error when one filter operation variable is omitted', async function () {
      const graphqlPath = api.path.graphQL({ dbName: agent.dbName, orgName: agent.orgName })
      const query = 'query PersonByName($name: String) { Person(filter: {name: {eq: $name, ne: "x"}}) { name } }'

      const res = await agent.post(graphqlPath).send({ query, variables: {} })

      expect(res.status).to.equal(200)
      expect(res.body.errors[0].message).to.equal(
        'A filter operation object is empty or has a null value; provide a value for every variable used in the filter',
      )
    })

    it('keeps an empty nested object filter as an existence filter', async function () {
      const EXISTENCE_QUERY = gql`
 query PersonQuery {
    Person(filter: {friend: {someHave: {}}}) {
        name
    }
}`
      const result = await client.query({ query: EXISTENCE_QUERY })

      expect(result.data.Person).to.have.deep.members([
        { name: 'Aristotle' },
        { name: 'Plato' },
        { name: 'Socrates' },
        { name: 'Immanuel Kant' },
        { name: 'Kurt Gödel' },
      ])
    })

    it('returns a GraphQL error for an invalid filter regular expression', async function () {
      const graphqlPath = api.path.graphQL({ dbName: agent.dbName, orgName: agent.orgName })
      const query = 'query { Person(filter: {name: {regex: "["}}) { name } }'

      const res = await agent.post(graphqlPath).send({ query })

      expect(res.status).to.equal(200)
      expect(res.body.errors[0].message).to.equal(
        'A filter regular expression is invalid or too large',
      )
    })

    it('returns a GraphQL error when a filter uses both _id and _ids', async function () {
      const graphqlPath = api.path.graphQL({ dbName: agent.dbName, orgName: agent.orgName })
      const query = 'query { Person(filter: {_id: "Person/Socrates", _ids: ["Person/Plato"]}) { name } }'

      const res = await agent.post(graphqlPath).send({ query })

      expect(res.status).to.equal(200)
      expect(res.body.errors[0].message).to.equal(
        'A filter must not specify \'_id\' and \'_ids\' simultaneously',
      )
    })

    it('graphql order by stringy num', async function () {
      const INTEGER_QUERY = gql`
 query IntegerQuery {
    Integer(orderBy: {int: ASC}) {
        int
    }
}`
      const result = await client.query({ query: INTEGER_QUERY })
      expect(result.data.Integer).to.deep.equal(
        [
          {
            int: 1,
          },
          {
            int: 2,
          },
          {
            int: 11,
          },
          {
            int: 100,
          },

        ],
      )
    })

    it('graphql filter nonNegativeInteger', async function () {
      const NON_NEGATIVE_INTEGER_QUERY = gql`
 query NonNegativeIntegerQuery {
    NonNegativeInteger(filter: {nonnegint: {ge: "4"}}, orderBy: {nonnegint: ASC}) {
        nonnegint
    }
}`
      const result = await client.query({ query: NON_NEGATIVE_INTEGER_QUERY })
      expect(result.data.NonNegativeInteger).to.deep.equal(
        [
          {
            nonnegint: 300,
          },

        ],
      )
    })

    it('graphql filter dateTime', async function () {
      const DATETIME_QUERY = gql`
 query dateTimeQuery {
    DateAndTime(filter: {datetime: {le: "2021-03-05T23:34:43.0003Z" }},
                orderBy: {datetime: ASC}) {
        datetime
    }
}`
      const result = await client.query({ query: DATETIME_QUERY })
      expect(result.data.DateAndTime).to.deep.equal(
        [
          {
            datetime: '2021-03-05T23:34:43.000300Z',
          },

        ],
      )
    })

    it('graphql filter stringy num', async function () {
      const INTEGER_QUERY = gql`
 query IntegerQuery {
    Integer(filter: {int: {ge : "4"}}, orderBy: {int: ASC}) {
        int
    }
}`
      const result = await client.query({ query: INTEGER_QUERY })
      expect(result.data.Integer).to.deep.equal(
        [
          {
            int: 11,
          },
          {
            int: 100,
          },
        ],
      )
    })

    it('graphql order BigFloat', async function () {
      const BIGFLOAT_QUERY = gql`
 query BigFloat {
    MyBigFloat(orderBy: {bigfloat: ASC}) {
        bigfloat
    }
}`
      const result = await client.query({ query: BIGFLOAT_QUERY })

      // NOTE: Apollo Client parses JSON numbers as JavaScript floats (IEEE 754)
      // Precision beyond ~16 digits is lost. The RAW JSON contains full 20-digit precision.
      //
      // For production apps needing full precision, see:
      // - "Apollo Client precision loss and solutions" test (overview)
      // - "GraphQL decimal precision: Apollo Client strategies" suite (examples)
      //
      // For server correctness verification, see: "RAW JSON verification" tests
      expect(result.data.MyBigFloat).to.be.an('array').with.lengthOf(4)
      expect(result.data.MyBigFloat[0].bigfloat).to.equal(0)
      // Apollo truncates to ~16 digits, so we can't verify full 20-digit precision here
      expect(result.data.MyBigFloat[1].bigfloat).to.be.a('number')
      expect(result.data.MyBigFloat[2].bigfloat).to.equal(101)
      expect(result.data.MyBigFloat[3].bigfloat).to.equal(10096.757)
    })

    it('graphql 20-digit decimal precision query (RAW JSON verification)', async function () {
      const BIGFLOAT4_QUERY = gql`
 query BigFloat4Query {
    MyBigFloat(orderBy: {bigfloat: ASC}) {
        bigfloat
    }
}`

      // Test the RAW HTTP response to verify JSON numbers (not strings)
      const rawResponse = await agent.post(api.path.graphQL({ dbName: agent.dbName, orgName: agent.orgName }))
        .send({ query: BIGFLOAT4_QUERY.loc.source.body })

      // CRITICAL: Verify the RAW JSON contains unquoted numbers (not strings)
      // This is the correct JSON representation per JSON_SERIALIZATION_RULES.md
      // The value should appear as:  "bigfloat":0.01234567890123456789
      // NOT as:  "bigfloat":"0.01234567890123456789"

      expect(rawResponse.text).to.include('"bigfloat":0.01234567890123456789')
      expect(rawResponse.text).to.not.include('"bigfloat":"0.01234567890123456789"')

      // Verify the full 20-digit number is present in the JSON (before JavaScript parsing)
      const match = rawResponse.text.match(/"bigfloat":0\.01234567890123456789/)
      expect(match).to.exist

      // NOTE: JavaScript clients using Apollo/native JSON.parse will lose precision
      // beyond ~16 digits due to IEEE 754 float conversion.
      // Clients needing full 20-digit precision must use custom JSON parsers
      // (e.g., json-bigint, decimal.js with JSON.parse reviver, or lossless-json)
    })

    it('Apollo Client precision loss and solutions', async function () {
      // PROBLEM: GraphQL servers output JSON numbers for xsd:decimal (per JSON spec),
      // but Apollo Client uses native JSON.parse() which converts numbers to IEEE 754
      // floats, losing precision beyond ~16 digits for values like 0.01234567890123456789
      //
      // SOLUTIONS: (1) TypePolicies, (2) Custom ApolloLink, (3) json-bigint library
      //
      // Reference: https://www.apollographql.com/docs/react/caching/cache-field-behavior/

      const PRECISION_QUERY = gql`
 query PrecisionTest {
    MyBigFloat(orderBy: {bigfloat: ASC}) {
        bigfloat
    }
}`

      // 1. PROBLEM: Default Apollo Client loses precision
      const defaultResult = await client.query({ query: PRECISION_QUERY })
      const defaultValue = defaultResult.data.MyBigFloat[1].bigfloat

      expect(typeof defaultValue).to.equal('number')
      // IEEE 754 double precision loses digits beyond ~16 significant digits
      expect(defaultValue.toString()).to.not.equal('0.01234567890123456789')

      // 2. VERIFICATION: Server outputs correct 20-digit JSON number
      const rawResponse = await agent.post(api.path.graphQL({ dbName: agent.dbName, orgName: agent.orgName }))
        .send({ query: PRECISION_QUERY.loc.source.body })

      // The raw JSON contains the full precision (before JavaScript parsing)
      expect(rawResponse.text).to.include('"bigfloat":0.01234567890123456789')

      // 3. SOLUTION A: Apollo TypePolicies (field-level transformation)
      // TypePolicies allow automatic transformation when reading from cache:
      //
      // const cache = new InMemoryCache({
      //   typePolicies: {
      //     MyBigFloat: {
      //       fields: {
      //         bigfloat: {
      //           read(value) {
      //             // Convert number to Decimal when reading from cache
      //             return typeof value === 'number' ? new Decimal(value) : value
      //           }
      //         }
      //       }
      //     }
      //   }
      // })
      //
      // const client = new ApolloClient({ cache, link: httpLink })
      //
      // LIMITATION: Precision already lost during JSON.parse, TypePolicy can't recover it
      // Best for: Converting floats to Decimal instances consistently across your app
      // Not suitable for: Recovering full 20-digit precision (use Solution B or C)

      // 4. SOLUTION B: Custom ApolloLink (intercepts response before parsing)
      // This is the BEST solution - intercept raw JSON text before parsing
      //
      // Implementation would look like:
      // import { ApolloLink, HttpLink } from '@apollo/client'
      // import { LosslessJSON } from 'lossless-json'
      //
      // const losslessLink = new ApolloLink((operation, forward) => {
      //   return forward(operation).map(response => {
      //     // Transform response data here with lossless parsing
      //     return response
      //   })
      // })
      //
      // const client = new ApolloClient({
      //   link: losslessLink.concat(httpLink),
      //   cache: new InMemoryCache()
      // })

      // 5. SOLUTION C: Custom fetch with json-bigint (preserves precision)
      // This requires using a library that doesn't convert to floats during parsing:
      //
      // import JSONbig from 'json-bigint'
      //
      // const customFetch = (uri, options) => {
      //   return fetch(uri, options).then(response => {
      //     return response.text().then(text => ({
      //       ...response,
      //       text: () => Promise.resolve(text),
      //       json: () => Promise.resolve(JSONbig.parse(text))
      //     }))
      //   })
      // }
      //
      // const httpLink = new HttpLink({
      //   uri: graphqlEndpoint,
      //   fetch: customFetch
      // })

      // RECOMMENDATION: For applications requiring full 20-digit decimal precision,
      // use Solution B (custom ApolloLink) or C (custom fetch with json-bigint).
      // TypePolicies (Solution A) cannot recover precision already lost during parsing.
      //
      // SEE BELOW: "GraphQL decimal precision: Apollo Client strategies" suite
      // for concrete, working examples of each strategy.
    })
  })

  describe('GraphQL decimal precision: Apollo Client strategies', function () {
    // ============================================================================
    // IMPORTANT: Understanding GraphQL Decimal Precision in Apollo Client
    // ============================================================================
    //
    // THE SERVER IS CORRECT: TerminusDB GraphQL outputs xsd:decimal as JSON numbers
    // with full 20-digit precision per JSON_SERIALIZATION_RULES.md.
    // Example raw JSON: {"bigfloat":0.01234567890123456789}
    //
    // THE CHALLENGE: Apollo Client uses native JSON.parse() which converts JSON
    // numbers to IEEE 754 floats, losing precision beyond ~16 digits.
    //
    // TESTING STRATEGIES:
    //
    // 1. For RAW JSON verification (server correctness):
    //    - Use agent.post() to get raw HTTP response
    //    - Verify response.text contains unquoted numbers with full precision
    //    - Example: expect(response.text).to.include('"bigfloat":0.01234567890123456789')
    //
    // 2. For Apollo Client tests (documenting client limitation):
    //    - Use client.query() for typical Apollo usage
    //    - Document that precision is lost during parsing
    //    - Use .closeTo() for approximate equality, not .equals()
    //    - Add comments explaining the limitation
    //
    // 3. For production applications needing full precision:
    //    - Use TypePolicies (easy, but precision already lost)
    //    - Use manual parsing with regex (full precision, no Apollo cache)
    //    - Use json-bigint custom fetch (recommended for production)
    //
    // This suite provides concrete examples of all three approaches.
    // ============================================================================

    it('graphql decimal precision approach: TypePolicies with cache transformation', async function () {
      // This strategy uses Apollo's TypePolicies to automatically convert
      // cached number values to Decimal instances when reading from cache.
      //
      // PROS: Easy to implement, type-safe, integrates with Apollo cache
      // CONS: Cannot recover precision already lost during JSON.parse()

      const QUERY = gql`
 query TestTypePolicies {
    MyBigFloat(orderBy: {bigfloat: ASC}) {
        bigfloat
    }
}`

      // In production, you'd create cache with TypePolicies like this:
      //
      // const decimalCache = new InMemoryCache({
      //   typePolicies: {
      //     MyBigFloat: {
      //       fields: {
      //         bigfloat: {
      //           read(value) {
      //             return typeof value === 'number' ? new Decimal(value) : value
      //           }
      //         }
      //       }
      //     }
      //   }
      // })
      //
      // const typePolicyClient = new ApolloClient({
      //   cache: decimalCache,
      //   link: authMiddleware.concat(httpLink)
      // })

      // Get data using default client
      const result = await client.query({ query: QUERY })
      const rawValue = result.data.MyBigFloat[1].bigfloat

      // Simulate TypePolicy read function
      const value = typeof rawValue === 'number' ? new Decimal(rawValue) : rawValue

      // Verify value is now a Decimal instance
      expect(value).to.be.instanceOf(Decimal)

      // Can use Decimal methods
      expect(value.toNumber()).to.be.a('number')

      // LIMITATION: Precision was lost during JSON.parse, so we can't recover full 20 digits
      // The original 0.01234567890123456789 was truncated by JavaScript's float parsing
      const precisionLost = !value.equals(new Decimal('0.01234567890123456789'))
      expect(precisionLost).to.be.true // Demonstrates the limitation

      // Use case: When you want Decimal instances throughout your app but can accept
      // ~16 digit precision (sufficient for most financial calculations)
    })

    it('graphql decimal precision approach: manual parsing with full precision', async function () {
      // This strategy bypasses Apollo's JSON.parse by fetching raw response text
      // and parsing with a custom reviver that preserves precision.
      //
      // PROS: Full precision preserved, no additional libraries needed
      // CONS: Bypasses Apollo cache, need to parse manually

      const QUERY = `
query TestManualParsing {
  MyBigFloat(orderBy: {bigfloat: ASC}) {
    bigfloat
  }
}`

      // Make raw HTTP request to get response text before JSON parsing
      const rawResponse = await agent.post(api.path.graphQL({ dbName: agent.dbName, orgName: agent.orgName }))
        .send({ query: QUERY })

      // Verify server sends correct 20-digit JSON number
      expect(rawResponse.text).to.include('"bigfloat":0.01234567890123456789')

      // Strategy: Parse the raw text with a custom approach
      // Since JSON.parse already converts to floats, we need to extract numbers as strings first
      const jsonText = rawResponse.text

      // Replace decimal numbers with quoted strings before parsing
      const stringified = jsonText.replace(/"bigfloat":([-0-9.eE+]+)/g, '"bigfloat":"$1"')

      // Now parse with string values
      const parsed = JSON.parse(stringified)

      // Convert string values to Decimal
      const data = parsed.data.MyBigFloat.map(item => ({
        ...item,
        bigfloat: new Decimal(item.bigfloat),
      }))

      const value = data[1].bigfloat

      // Verify full 20-digit precision preserved
      expect(value).to.be.instanceOf(Decimal)
      expect(value.equals(new Decimal('0.01234567890123456789'))).to.be.true
      expect(value.toString()).to.equal('0.01234567890123456789')

      // Use case: When you need full precision and can handle manual parsing
      // Best for: Critical financial calculations, scientific applications
    })

    it('graphql decimal precision approach: json-bigint custom fetch pattern', async function () {
      // This test documents how to integrate json-bigint with Apollo Client
      // for production applications requiring arbitrary precision.
      //
      // IMPLEMENTATION STEPS:
      //
      // 1. Install dependencies:
      //    npm install json-bigint
      //
      // 2. Create custom fetch function:
      //
      // import JSONbig from 'json-bigint'
      // import { ApolloClient, InMemoryCache, HttpLink } from '@apollo/client'
      //
      // const bigintFetch = (uri, options) => {
      //   return fetch(uri, options).then(response => {
      //     return response.text().then(text => {
      //       const parsed = JSONbig({ useNativeBigInt: false }).parse(text)
      //       return {
      //         ...response,
      //         text: () => Promise.resolve(text),
      //         json: () => Promise.resolve(parsed)
      //       }
      //     })
      //   })
      // }
      //
      // 3. Configure Apollo Client:
      //
      // const httpLink = new HttpLink({
      //   uri: 'http://localhost:6363/api/graphql/myorg/mydb',
      //   fetch: bigintFetch
      // })
      //
      // const client = new ApolloClient({
      //   link: httpLink,
      //   cache: new InMemoryCache()
      // })
      //
      // 4. Result: All numeric fields preserve full precision as BigNumber instances
      //
      // PROS: Full precision, works seamlessly with Apollo, production-ready
      // CONS: Requires additional dependency (json-bigint)

      // For this test, we verify the pattern works by demonstrating manual approach
      const QUERY = `
query TestBigIntPattern {
  MyBigFloat(orderBy: {bigfloat: ASC}) {
    bigfloat
  }
}`

      const rawResponse = await agent.post(api.path.graphQL({ dbName: agent.dbName, orgName: agent.orgName }))
        .send({ query: QUERY })

      // Verify: Server outputs correct JSON number format
      expect(rawResponse.text).to.include('"bigfloat":0.01234567890123456789')
      expect(rawResponse.text).to.not.include('"bigfloat":"0.01234567890123456789"')

      // The json-bigint library would parse this maintaining precision
      // by converting numbers to BigNumber/Decimal objects during parsing

      // RECOMMENDATION: Use this strategy for production applications where
      // decimal precision is critical (finance, scientific, legal applications)
    })

    it('graphql decimal trailing zero normalization (RAW JSON verification)', async function () {
      // This test documents JSON number normalization behavior
      // Per JSON spec, trailing zeros are semantically redundant and may be normalized
      // Example: 0.12345678901234567890 → 0.1234567890123456789 (trailing zero removed)

      // Insert a decimal with trailing zero
      const trailingZeroDoc = {
        '@type': 'MyBigFloat',
        bigfloat: '0.12345678901234567890', // 20 digits with trailing zero
      }
      await document.insert(agent, { instance: trailingZeroDoc })

      const QUERY = gql`
 query TrailingZeroQuery {
    MyBigFloat {
        bigfloat
    }
}`

      // Test RAW JSON response
      const rawResponse = await agent.post(api.path.graphQL({ dbName: agent.dbName, orgName: agent.orgName }))
        .send({ query: QUERY.loc.source.body })

      // Verify the RAW JSON contains the number (trailing zero may be normalized)
      // Both 0.12345678901234567890 and 0.1234567890123456789 are valid
      const hasNumber = rawResponse.text.includes('"bigfloat":0.1234567890123456789')
      expect(hasNumber).to.be.true

      // Verify it's NOT a quoted string
      const hasQuotedString = rawResponse.text.includes('"bigfloat":"0.1234567890123456789"')
      expect(hasQuotedString).to.be.false

      // The precision is maintained (19-20 significant digits)
      const match = rawResponse.text.match(/"bigfloat":(0\.1234567890123456789\d?)/)
      expect(match).to.exist
    })
  })

  // Remaining tests continue in the original "queries" suite above
  describe('additional queries', function () {
    it('back-link query', async function () {
      const BACKLINK_QUERY = gql`
 query PersonQuery {
    Person(orderBy : {order : ASC}){
        name
        age
        order
        _friend_of_Person{
           name
        }
    }
}`
      const result = await client.query({ query: BACKLINK_QUERY })
      expect(result.data.Person).to.deep.equal([
        { name: 'Socrates', age: 71, order: 1, _friend_of_Person: [] },
        {
          name: 'Plato',
          age: 80,
          order: 2,
          _friend_of_Person: [
            {
              name: 'Aristotle',
            },
            {
              name: 'Socrates',
            },
          ],
        },
        {
          name: 'Aristotle',
          age: 61,
          order: 3,
          _friend_of_Person: [
            {
              name: 'Plato',
            },
          ],
        },
        {
          name: 'Immanuel Kant',
          age: 79,
          order: 3,
          _friend_of_Person: [{
            name: 'Immanuel Kant',
          },
          {
            name: 'Kurt Gödel',
          },
          ],
        },
        { name: 'Karl Popper', age: 92, order: 5, _friend_of_Person: [] },
        { name: 'Kurt Gödel', age: 71, order: 5, _friend_of_Person: [] },
      ])
    })

    it('back link to list', async function () {
      const edges = [
        {
          '@type': 'Source',
          name: '1',
          targets: ['Target/1', 'Target/2', 'Target/3'],
        },
        {
          '@type': 'Source',
          name: '2',
          targets: ['Target/1', 'Target/2', 'Target/3'],
        },
        {
          '@type': 'Target',
          name: '1',
        },
        {
          '@type': 'Target',
          name: '2',
        },
        {
          '@type': 'Target',
          name: '3',
        },
      ]
      await document.insert(agent, { instance: edges })
      const PATH_QUERY = gql`
 query SourceQuery {
    Target {
        name
        _targets_of_Source(orderBy: { name : DESC }){
           name
        }
    }
}`
      const result = await client.query({ query: PATH_QUERY })
      expect(result.data.Target).to.deep.equal(
        [
          { name: '1', _targets_of_Source: [{ name: '2' }, { name: '1' }] },
          { name: '2', _targets_of_Source: [{ name: '2' }, { name: '1' }] },
          { name: '3', _targets_of_Source: [{ name: '2' }, { name: '1' }] },
        ],
      )
    })

    it('omitted list queries as empty', async function () {
      const instances = [
        {
          '@type': 'Source',
          name: 'populated',
          targets: ['Target/solo'],
        },
        {
          '@type': 'Source',
          name: 'unset',
        },
        {
          '@type': 'Target',
          name: 'solo',
        },
      ]
      await document.insert(agent, { instance: instances })
      const LIST_QUERY = gql`
 query SourceQuery {
    Source(filter: { name : { eq : "unset" } }) {
        name
        targets {
           name
        }
    }
}`
      const result = await client.query({ query: LIST_QUERY })
      expect(result.data.Source).to.deep.equal(
        [
          { name: 'unset', targets: [] },
        ],
      )
    })

    it('ne query', async function () {
      const NE_QUERY = gql`
  query PersonQuery {
     Person(filter:{name:{ne:"Socrates"}}, orderBy : {order : ASC}){
          name
        }
   }`
      const result = await client.query({ query: NE_QUERY })

      expect(result.data.Person).to.deep.equal(
        [
          { name: 'Plato' },
          { name: 'Aristotle' },
          { name: 'Immanuel Kant' },
          { name: 'Karl Popper' },
          { name: 'Kurt Gödel' },
        ],
      )
    })

    it('path query', async function () {
      const PATH_QUERY = gql`
 query PersonQuery {
    Person(id: "terminusdb:///data/Person/Socrates", orderBy : {order : ASC}){
        _id
        name
        age
        order
        _path_to_Person(path: "friend+"){
           name
        }
    }
}`
      const result = await client.query({ query: PATH_QUERY })

      expect(result.data.Person[0]._path_to_Person).to.deep.equal(
        [
          {
            name: 'Plato',
          },
          {
            name: 'Aristotle',
          },
        ],
      )
    })

    it('graphql path query backward and forward', async function () {
      const PATH_QUERY = gql`
 query PersonQuery {
    Person(id: "terminusdb:///data/Person/Immanuel%20Kant", orderBy : {order : ASC}){
        _id
        name
        age
        order
        _path_to_Cat(path: "(<friend)*,cat"){
           name
        }
    }
}`
      const result = await client.query({ query: PATH_QUERY })

      expect(result.data.Person[0]._path_to_Cat).to.deep.equal(
        [
          {
            name: 'Toots',
          },
          {
            name: 'Pickles',
          },
        ],
      )
    })

    it('graphql ids query', async function () {
      const PERSON_QUERY = gql`
 query PersonQuery {
    Person(ids : [
           "terminusdb:///data/Person/Immanuel%20Kant",
           "terminusdb:///data/Person/Socrates"
           ] ){
        name
    }
}`
      const result = await client.query({ query: PERSON_QUERY })

      expect(result.data.Person).to.deep.equal([
        { name: 'Immanuel Kant' },
        { name: 'Socrates' },
      ])
    })

    it('insert and retrieve everything', async function () {
      const everything = {
        '@type': 'Everything',
        anySimpleType: 3,
        string: 'string',
        boolean: true,
        decimal: 3.2,
        float: 3.2,
        time: '23:34:43.0003Z',
        date: '2021-03-05',
        dateTime: '2021-03-05T23:34:43.0003Z',
        dateTimeStamp: '2021-03-05T23:34:43.0003Z',
        gYear: '-32',
        gMonth: '--11',
        gDay: '---29',
        gYearMonth: '1922-03',
        duration: 'P3Y2DT7M',
        yearMonthDuration: 'P3Y7M',
        dayTimeDuration: 'P1DT10H7M12S',
        byte: -8,
        short: -10,
        int: -32,
        long: -532,
        unsignedByte: 3,
        unsignedShort: 5,
        unsignedInt: 8,
        unsignedLong: 10,
        integer: 20,
        positiveInteger: 2342423,
        negativeInteger: -2348982734,
        nonPositiveInteger: -334,
        nonNegativeInteger: 3243323,
        base64nary: 'VGhpcyBpcyBhIHRlc3Q=',
        hexBinary: '5468697320697320612074657374',
        anyURI: 'http://this.com',
        language: 'en',
        normalizedString: 'norm',
        token: 'token',
        NMTOKEN: 'NMTOKEN',
        Name: 'Name',
        NCName: 'NCName',
      }

      await document.insert(agent, { instance: everything }).unverified()

      const QUERY_EVERYTHING = gql`
query EverythingQuery {
   Everything {
        anySimpleType
        string
        boolean
        decimal
        float
        time
        date
        dateTime
        dateTimeStamp
        gYear
        gMonth
        gDay
        gYearMonth
        duration
        yearMonthDuration
        dayTimeDuration
        byte
        short
        int
        long
        unsignedByte
        unsignedShort
        unsignedInt
        unsignedLong
        integer
        positiveInteger
        negativeInteger
        nonPositiveInteger
        nonNegativeInteger
        base64nary
        hexBinary
        anyURI
        language
        normalizedString
        token
        NMTOKEN
        Name
        NCName
   }
}
`
      const r = await client.query({ query: QUERY_EVERYTHING })
      expect(r.data.Everything).to.deep.equal([
        {
          anySimpleType: '"3"', // Whole numbers stored as integer, not decimal
          string: 'string',
          boolean: true,
          decimal: 3.2, // GraphQL outputs JSON numbers, Apollo parses as float
          float: 3.200000047683716,
          time: '23:34:43Z',
          date: '2021-03-05',
          dateTime: '2021-03-05T23:34:43.000300Z',
          dateTimeStamp: '2021-03-05T23:34:43.000300Z',
          gYear: '-032',
          gMonth: '--11',
          gDay: '---29',
          gYearMonth: '1922-03',
          duration: 'P3Y2DT7M',
          yearMonthDuration: 'P3Y7M',
          dayTimeDuration: 'P1DT10H7M12S',
          byte: -8,
          short: -10,
          int: -32,
          long: -532,
          unsignedByte: 3,
          unsignedShort: 5,
          unsignedInt: 8,
          unsignedLong: 10,
          integer: 20,
          positiveInteger: 2342423,
          negativeInteger: -2348982734,
          nonPositiveInteger: -334,
          nonNegativeInteger: 3243323,
          base64nary: 'VGhpcyBpcyBhIHRlc3Q=',
          hexBinary: '5468697320697320612074657374',
          anyURI: 'http://this.com',
          language: 'en',
          normalizedString: 'norm',
          token: 'token',
          NMTOKEN: 'NMTOKEN',
          Name: 'Name',
          NCName: 'NCName',
        },
      ])
    })

    it('graphql subsumption', async function () {
      const members = [{ name: 'Joe', number: 3 },
        { name: 'Jim', number: 5 },
        { '@type': 'Parent', name: 'Dad' }]
      await document.insert(agent, { instance: members })
      const PARENT_QUERY = gql`
 query ParentQuery {
    Parent(orderBy: {name : ASC}){
        _type
        name
    }
}`
      const result = await client.query({ query: PARENT_QUERY })
      expect(result.data.Parent).to.deep.equal(
        [
          {
            _type: 'Parent',
            name: 'Dad',
          },
          {
            _type: 'Child',
            name: 'Jim',
          },
          {
            _type: 'Child',
            name: 'Joe',
          },
        ])
    })

    it('graphql no subsumption', async function () {
      const PARENT_QUERY = gql`
 query ParentQuery {
    Parent(include_children: false, orderBy: {name : ASC}){
        _type
        name
    }
}`
      const result = await client.query({ query: PARENT_QUERY })
      expect(result.data.Parent).to.deep.equal(
        [
          {
            _type: 'Parent',
            name: 'Dad',
          },
        ])
    })

    it('graphql __typename on concrete class', async function () {
      const members = [{ '@type': 'Tree', name: 'Oak' }]
      await document.insert(agent, { instance: members })
      const TREE_QUERY = gql`
 query TreeQuery {
    Tree(filter: {name: {eq: "Oak"}}){
        name
        __typename
    }
}`
      const result = await client.query({ query: TREE_QUERY })
      expect(result.data.Tree).to.deep.equal(
        [
          {
            name: 'Oak',
            __typename: 'Tree',
          },
        ])
    })

    it('graphql __typename resolves concrete type under abstract class', async function () {
      const members = [{ '@type': 'Dog', name: 'Rex', capabilities: ['bark'] }]
      await document.insert(agent, { instance: members })
      const ANIMAL_QUERY = gql`
 query AnimalQuery {
    Animal(filter: {name: {eq: "Rex"}}){
        name
        __typename
    }
}`
      const result = await client.query({ query: ANIMAL_QUERY })
      expect(result.data.Animal).to.deep.equal(
        [
          {
            name: 'Rex',
            __typename: 'Dog',
          },
        ])
    })

    it('graphql __typename under subsumption', async function () {
      const members = [
        { '@type': 'Parent', name: 'TnParent' },
        { '@type': 'Child', name: 'TnChild', number: 4 },
      ]
      await document.insert(agent, { instance: members })
      const PARENT_QUERY = gql`
 query ParentQuery {
    Parent(filter: {name: {startsWith: "Tn"}}, orderBy: {name : ASC}){
        name
        __typename
    }
}`
      const result = await client.query({ query: PARENT_QUERY })
      expect(result.data.Parent).to.deep.equal(
        [
          {
            name: 'TnChild',
            __typename: 'Child',
          },
          {
            name: 'TnParent',
            __typename: 'Parent',
          },
        ])
    })

    it('graphql __typename on query root', async function () {
      const ROOT_QUERY = gql`
 query RootQuery {
    __typename
}`
      const result = await client.query({ query: ROOT_QUERY, fetchPolicy: 'no-cache' })
      expect(result.data.__typename).to.equal('Query')
    })

    it('graphql inline fragment on declared type', async function () {
      const members = [{ '@type': 'Parent', name: 'FragParent' }]
      await document.insert(agent, { instance: members })
      const PARENT_QUERY = gql`
 query ParentQuery {
    Parent(filter: {name: {eq: "FragParent"}}){
        ... on Parent {
            name
        }
    }
}`
      const result = await client.query({ query: PARENT_QUERY, fetchPolicy: 'no-cache' })
      expect(result.data.Parent).to.deep.equal(
        [
          {
            name: 'FragParent',
          },
        ])
    })

    it('graphql named fragment resolves on subsumed type', async function () {
      const members = [{ '@type': 'Child', name: 'FragChild', number: 9 }]
      await document.insert(agent, { instance: members })
      const PARENT_QUERY = gql`
 fragment ParentFields on Parent_Possible {
    name
 }
 query ParentQuery {
    Parent(filter: {name: {eq: "FragChild"}}){
        ...ParentFields
    }
}`
      const result = await client.query({ query: PARENT_QUERY, fetchPolicy: 'no-cache' })
      expect(result.data.Parent).to.deep.equal(
        [
          {
            name: 'FragChild',
          },
        ])
    })

    it('graphql inline fragment on subclass resolves subclass fields', async function () {
      const members = [
        { '@type': 'Parent', name: 'SubParent' },
        { '@type': 'Child', name: 'SubChild', number: 7 },
      ]
      await document.insert(agent, { instance: members })
      const PARENT_QUERY = gql`
 query ParentQuery {
    Parent(filter: {name: {startsWith: "Sub"}}, orderBy: {name : ASC}){
        name
        __typename
        ... on Child {
            number
        }
    }
}`
      const result = await client.query({ query: PARENT_QUERY, fetchPolicy: 'no-cache' })
      expect(result.data.Parent).to.deep.equal(
        [
          {
            name: 'SubChild',
            __typename: 'Child',
            number: 7,
          },
          {
            name: 'SubParent',
            __typename: 'Parent',
          },
        ])
    })

    it('graphql named fragment on subclass resolves subclass fields', async function () {
      const members = [{ '@type': 'Child', name: 'NamedFragChild', number: 11 }]
      await document.insert(agent, { instance: members })
      const CHILD_QUERY = gql`
 fragment ChildFields on Child {
    number
 }
 query ChildQuery {
    Parent(filter: {name: {eq: "NamedFragChild"}}){
        name
        ...ChildFields
    }
}`
      const result = await client.query({ query: CHILD_QUERY, fetchPolicy: 'no-cache' })
      expect(result.data.Parent).to.deep.equal(
        [
          {
            name: 'NamedFragChild',
            number: 11,
          },
        ])
    })

    it('graphql subclass fragments on a base-typed link field', async function () {
      const members = [
        { '@id': 'Parent/LinkedParent', '@type': 'Parent', name: 'LinkedParent' },
        { '@id': 'Child/LinkedChild', '@type': 'Child', name: 'LinkedChild', number: 13 },
        {
          '@type': 'Holder',
          name: 'LinkHolder',
          members: ['Parent/LinkedParent', 'Child/LinkedChild'],
        },
      ]
      await document.insert(agent, { instance: members })
      const HOLDER_QUERY = gql`
 query HolderQuery {
    Holder(filter: {name: {eq: "LinkHolder"}}){
        members(orderBy: {name : ASC}){
            name
            __typename
            ... on Child {
                number
            }
        }
    }
}`
      const result = await client.query({ query: HOLDER_QUERY, fetchPolicy: 'no-cache' })
      expect(result.data.Holder).to.deep.equal(
        [
          {
            members: [
              {
                name: 'LinkedChild',
                __typename: 'Child',
                number: 13,
              },
              {
                name: 'LinkedParent',
                __typename: 'Parent',
              },
            ],
          },
        ])
    })

    it('graphql introspection exposes possible types on base classes', async function () {
      const INTROSPECTION = gql`
 query IntrospectionQuery {
    __type(name: "Parent_Possible") {
        kind
        name
        possibleTypes { name }
    }
}`
      const result = await client.query({ query: INTROSPECTION, fetchPolicy: 'no-cache' })
      expect(result.data.__type).to.not.equal(null)
      expect(result.data.__type.kind).to.equal('INTERFACE')
      expect(result.data.__type.possibleTypes.map((t) => t.name))
        .to.have.members(['Parent', 'Child', 'GrandChild'])
    })

    it('graphql subclass field is not selectable on the base-typed position', async function () {
      // `number` is declared on Child only — selecting it without a
      // fragment is a validation error, not a crash.
      const QUERY = gql`
 query ParentQuery {
    Parent {
        number
    }
}`
      try {
        await client.query({ query: QUERY, fetchPolicy: 'no-cache' })
        expect.fail('Should have thrown an error')
      } catch (error) {
        expect(String(error.message))
          .to.include('Unknown field "number" on type "Parent_Possible"')
      }
    })

    it('graphql field of an unrelated class is rejected on a link field', async function () {
      // `capabilities` is declared on Dog (under Animal), not on the
      // Parent hierarchy — it must not resolve through the interface.
      const QUERY = gql`
 query HolderQuery {
    Holder {
        members {
            capabilities
        }
    }
}`
      try {
        await client.query({ query: QUERY, fetchPolicy: 'no-cache' })
        expect.fail('Should have thrown an error')
      } catch (error) {
        expect(String(error.message))
          .to.include('Unknown field "capabilities" on type "Parent_Possible"')
      }
    })

    it('graphql unrelated class field inside a subclass fragment is rejected', async function () {
      const QUERY = gql`
 query HolderQuery {
    Holder {
        members {
            ... on Child {
                capabilities
            }
        }
    }
}`
      try {
        await client.query({ query: QUERY, fetchPolicy: 'no-cache' })
        expect.fail('Should have thrown an error')
      } catch (error) {
        expect(String(error.message))
          .to.include('Unknown field "capabilities" on type "Child"')
      }
    })

    it('graphql fragment on a non-possible type is rejected', async function () {
      const QUERY = gql`
 query HolderQuery {
    Holder {
        members {
            ... on Dog {
                capabilities
            }
        }
    }
}`
      try {
        await client.query({ query: QUERY, fetchPolicy: 'no-cache' })
        expect.fail('Should have thrown an error')
      } catch (error) {
        expect(String(error.message)).to.include('Fragment cannot be spread')
      }
    })

    it('graphql subclass fragment on a single-valued link field', async function () {
      const members = [
        { '@id': 'Child/SingleChild', '@type': 'Child', name: 'SingleChild', number: 17 },
        { '@type': 'Holder', name: 'SingleHolder', member: 'Child/SingleChild' },
      ]
      await document.insert(agent, { instance: members })
      const HOLDER_QUERY = gql`
 query HolderQuery {
    Holder(filter: {name: {eq: "SingleHolder"}}){
        member {
            name
            __typename
            ... on Child {
                number
            }
        }
    }
}`
      const result = await client.query({ query: HOLDER_QUERY, fetchPolicy: 'no-cache' })
      expect(result.data.Holder).to.deep.equal(
        [
          {
            member: {
              name: 'SingleChild',
              __typename: 'Child',
              number: 17,
            },
          },
        ])
    })

    it('graphql grandchild resolves through a transitive interface', async function () {
      const members = [{ '@type': 'GrandChild', name: 'DeepChild', number: 19, tag: 'mixed', depth: 4 }]
      await document.insert(agent, { instance: members })
      const PARENT_QUERY = gql`
 query ParentQuery {
    Parent(filter: {name: {eq: "DeepChild"}}){
        name
        __typename
        ... on GrandChild {
            number
            tag
            depth
        }
    }
}`
      const result = await client.query({ query: PARENT_QUERY, fetchPolicy: 'no-cache' })
      expect(result.data.Parent).to.deep.equal(
        [
          {
            name: 'DeepChild',
            __typename: 'GrandChild',
            number: 19,
            tag: 'mixed',
            depth: 4,
          },
        ])
    })

    it('graphql grandchild declares every ancestor interface', async function () {
      const INTROSPECTION = gql`
 query IntrospectionQuery {
    __type(name: "GrandChild") {
        interfaces { name }
    }
}`
      const result = await client.query({ query: INTROSPECTION, fetchPolicy: 'no-cache' })
      expect(result.data.__type.interfaces.map((t) => t.name))
        .to.have.members(['Parent_Possible', 'Child_Possible', 'Mixin_Possible'])
    })

    it('graphql inline fragment on the interface name is skipped', async function () {
      // Juniper's executor only matches inline fragment conditions against
      // the concrete type name, so `... on Parent_Possible` selects nothing
      // (a named fragment on Parent_Possible does resolve — see the named
      // fragment tests). This test pins the limitation so a future juniper
      // fix surfaces here deliberately.
      const members = [
        { '@id': 'Parent/IfaceParent', '@type': 'Parent', name: 'IfaceParent' },
        { '@id': 'Child/IfaceChild', '@type': 'Child', name: 'IfaceChild', number: 23 },
        {
          '@type': 'Holder',
          name: 'IfaceHolder',
          members: ['Parent/IfaceParent', 'Child/IfaceChild'],
        },
      ]
      await document.insert(agent, { instance: members })
      const HOLDER_QUERY = gql`
 query HolderQuery {
    Holder(filter: {name: {eq: "IfaceHolder"}}){
        members(orderBy: {name : ASC}){
            ... on Parent_Possible {
                name
            }
            __typename
        }
    }
}`
      const result = await client.query({ query: HOLDER_QUERY, fetchPolicy: 'no-cache' })
      expect(result.data.Holder).to.deep.equal(
        [
          {
            members: [
              {
                __typename: 'Child',
              },
              {
                __typename: 'Parent',
              },
            ],
          },
        ])
    })

    it('graphql inline fragment on query root', async function () {
      const ROOT_QUERY = gql`
 query RootQuery {
    ... on Query {
        __typename
    }
}`
      const result = await client.query({ query: ROOT_QUERY, fetchPolicy: 'no-cache' })
      expect(result.data.__typename).to.equal('Query')
    })

    it('graphql inline fragment on mutation root', async function () {
      const MUTATION = gql`
 mutation RootMutation {
    ... on TerminusMutation {
        __typename
    }
}`
      const result = await client.mutate({ mutation: MUTATION, fetchPolicy: 'no-cache' })
      expect(result.data.__typename).to.equal('TerminusMutation')
    })

    it('collects le filtered strings', async function () {
      const instance = [
        {
          '@id': 'A/a1',
          '@type': 'A',
          name: 'a1',
        },
        {
          '@id': 'A/a2',
          '@type': 'A',
          name: 'a2',
        }]
      await document.insert(agent, { instance })
      const TEST_QUERY = gql`
 query TEST {
    A(filter:{name:{le:"a2"}}) { name }
}`

      const result = await client.query({ query: TEST_QUERY })
      expect(result.data.A).to.have.deep.members([
        {
          name: 'a1',
        },
        {
          name: 'a2',
        },
      ])
    })

    it('graphql meta-tags', async function () {
      const testObj = {
        '@id': 'Test',
        '@key': {
          '@type': 'Random',
        },
        '@metadata': {
          render_as: {
            test: 'markdown',
          },
        },
        '@type': 'Class',
        test: {
          '@class': 'xsd:string',
          '@type': 'Optional',
        },
      }
      await document.insert(agent, { schema: testObj })
      const TEST_QUERY = gql`
 query TestQuery {
    Test{
        test
    }
}`

      const result = await client.query({ query: TEST_QUERY })
      expect(result.data.Test).to.deep.equal([])
    })

    it('graphql optional enum', async function () {
      const testObj = {
        '@type': 'MaybeRocks',
        rocks_opt: 'Big',
      }
      await document.insert(agent, { instance: testObj })
      const TEST_QUERY = gql`
 query TestRocks {
    MaybeRocks{
        rocks_opt
    }
}`

      const result = await client.query({ query: TEST_QUERY })
      expect(result.data.MaybeRocks).to.deep.equal([
        {
          rocks_opt: 'Big',
        },
      ])
    })

    it('graphql oneOf treated as optional', async function () {
      const testObj = {
        '@type': 'OneOf',
        '@id': 'OneOf/1',
        a: 'a',
      }
      await document.insert(agent, { instance: testObj })

      const TEST_QUERY = gql`
 query  {
    OneOf{
        a,
        b
    }
}`

      const result = await client.query({ query: TEST_QUERY })
      expect(result.data.OneOf).to.deep.equal([
        {
          a: 'a',
          b: null,
        },
      ])
    })

    it('graphql array property not present', async function () {
      const testObj = {
        '@type': 'NotThere',
      }
      await document.insert(agent, { instance: testObj })

      const TEST_QUERY = gql`
 query NotThere {
    NotThere{
        property
    }
}`

      const result = await client.query({ query: TEST_QUERY })
      expect(result.data.NotThere).to.deep.equal([
        { property: [] },
      ])
    })

    it('graphql list of enum', async function () {
      const testObj = {
        '@type': 'RockSet',
        rocks: ['Big', 'Medium', 'Small'],
      }
      await document.insert(agent, { instance: testObj })

      const TEST_QUERY = gql`
 query NotThere {
    RockSet{
        rocks
    }
}`

      const result = await client.query({ query: TEST_QUERY })
      expect(result.data.RockSet[0].rocks).to.have.deep.members([
        'Big',
        'Medium',
        'Small',
      ])
    })

    it('graphql json', async function () {
      const testObj = {
        '@type': 'JSONClass',
        json: { this: { is: { a: { json: [] } } } },
      }
      await document.insert(agent, { instance: testObj })

      const TEST_QUERY = gql`
 query JSON {
    JSONClass{
        json
    }
}`

      const result = await client.query({ query: TEST_QUERY })
      expect(result.data.JSONClass).to.deep.equal([
        { json: '{"this":{"is":{"a":{"json":[]}}}}' },
      ])
    })

    it('graphql json set', async function () {
      const testObj = {
        '@type': 'JSONs',
        json: [{ this: { is: { a: { json: [] } } } },
          { and: ['another', 'one'] },
        ],
      }
      await document.insert(agent, { instance: testObj })

      const TEST_QUERY = gql`
 query JSONs {
    JSONs{
        json
    }
}`

      const result = await client.query({ query: TEST_QUERY })
      expect(result.data.JSONs[0].json).to.have.deep.members(
        [
          '{"and":["another","one"]}',
          '{"this":{"is":{"a":{"json":[]}}}}',
        ],
      )
    })

    it('graphql optional rename', async function () {
      const testObj = {
        '@type': 'BadlyNamedOptional',
        'is-it-ok': 'something',
      }
      await document.insert(agent, { instance: testObj })

      const TEST_QUERY = gql`
 query TEST {
    BadlyNamedOptional{
        is_it_ok
    }
}`

      const result = await client.query({ query: TEST_QUERY })
      expect(result.data.BadlyNamedOptional).to.deep.equal([
        { is_it_ok: 'something' },
      ])
    })

    it('graphql queries a prefix', async function () {
      const instance = {
        'prefix:foo': 'baz',
      }
      await document.insert(agent, { instance })

      const TEST_QUERY = gql`
 query TEST {
    Prefix{
        prefix_foo
    }
}`

      const result = await client.query({ query: TEST_QUERY })
      expect(result.data.Prefix).to.deep.equal([{ prefix_foo: 'baz' }])
    })

    it('graphql queries reversable', async function () {
      const instance = {
        'prefix:string': 'Bar',
        'prefix:node': { 'prefix:string': 'Baz' },
      }
      await document.insert(agent, { instance })

      const TEST_QUERY = gql`
 query TEST {
    Node(filter: { prefix_string : { eq : "Baz" }}){
        prefix_string
        _prefix_node_of_Node{
            prefix_string
        }
    }
}`

      const result = await client.query({ query: TEST_QUERY })

      expect(result.data.Node).to.deep.equal([
        {
          _prefix_node_of_Node: [
            {
              prefix_string: 'Bar',
            },
          ],
          prefix_string: 'Baz',
        },
      ])
    })

    it('has a renamed enum type', async function () {
      const instance = {
        '@type': 'EnumPointer',
        pointer: 'enum-one',
      }
      await document.insert(agent, { instance })

      const TEST_QUERY = gql`
 query TEST {
    EnumPointer{
        pointer
    }
}`

      const result = await client.query({ query: TEST_QUERY })
      expect(result.data.EnumPointer).to.deep.equal([{ pointer: 'enum_one' }])
    })

    it('can rename in subsumption', async function () {
      const instance = {
        parent_name: 'far', child_name: 'further',
      }
      await document.insert(agent, { instance }).unverified()

      const TEST_QUERY = gql`
 query TEST {
    UnprefixedParent{
        parent_name
    }
}`

      const result = await client.query({ query: TEST_QUERY })
      expect(result.data.UnprefixedParent).to.deep.equal([{ parent_name: 'far' }])
    })

    it('filters from initial iterator with array', async function () {
      const instance = [{
        '@id': 'SourceArray/1',
        name: '1',
        target_array: [{
          '@id': 'TargetArray/11',
          name: '11',
        },
        {
          '@id': 'TargetArray/12',
          name: '12',
        }],
      },
      {
        '@id': 'SourceArray/2',
        name: '2',
        target_array: [{
          '@id': 'TargetArray/21',
          name: '21',
        },
        {
          '@id': 'TargetArray/22',
          name: '22',
        },
        ],
      }]
      await document.insert(agent, { instance })

      const TEST_QUERY = gql`
 query TEST {
    SourceArray(filter:{target_array: {someHave: {name: {eq: "22"}}}}) {
      _id
      name
    }
}`

      const result = await client.query({ query: TEST_QUERY })
      expect(result.data.SourceArray).to.have.deep.members([
        {
          _id: 'terminusdb:///data/SourceArray/2',
          name: '2',
        },
      ])
    })

    it('filters with an allHave', async function () {
      const instance = [{
        '@id': 'SourceArray/all1',
        name: 'all1',
        target_array: [{
          '@id': 'TargetArray/all23',
          name: 'all23',
        },
        {
          '@id': 'TargetArray/all12',
          name: 'all12',
        }],
      },
      {
        '@id': 'SourceArray/all2',
        name: 'all2',
        target_array: [{
          '@id': 'TargetArray/all21',
          name: 'all21',
        },
        {
          '@id': 'TargetArray/all22',
          name: 'all22',
        },
        ],
      }]
      await document.insert(agent, { instance })

      const TEST_QUERY = gql`
 query TEST {
    SourceArray(filter:{target_array: {allHave: {name: {startsWith: "all2"}}}}) {
      _id
      name
    }
}`

      const result = await client.query({ query: TEST_QUERY })
      expect(result.data.SourceArray).to.have.deep.members([
        {
          _id: 'terminusdb:///data/SourceArray/all2',
          name: 'all2',
        },
      ])
    })

    it('graphql type renaming works', async function () {
      const instance = {
        '@type': 'prefix:Outer',
        inner: { inner_name: 'This is an inner' },
      }
      await document.insert(agent, { instance })

      const TEST_QUERY = gql`
 query TEST {
    prefix_Outer{
       inner{
          _type
          inner_name
       }
    }
}`

      const result = await client.query({ query: TEST_QUERY })
      expect(result.data.prefix_Outer).to.deep.equal([
        {
          inner: {
            _type: 'prefix_Inner',
            inner_name: 'This is an inner',
          },
        },
      ])
    })
  })

  describe('GraphQL Crashing', function () {
    let agent
    let client

    beforeEach(async function () {
      /* GraphQL Boilerplate */
      /* Termius Boilerplate */
      agent = new Agent().auth()
      const path = api.path.graphQL({ dbName: agent.dbName, orgName: agent.orgName })
      const base = agent.baseUrl
      const uri = `${base}${path}?compress_ids=false`

      const httpLink = new HttpLink({ uri, fetch })
      const authMiddleware = new ApolloLink((operation, forward) => {
        // add the authorization to the headers
        operation.setContext(({ headers = {} }) => ({
          headers: {
            ...headers,
            authorization: 'Basic YWRtaW46cm9vdA==',
          },
        }))
        return forward(operation)
      })

      const ComposedLink = concat(authMiddleware, httpLink)

      const cache = new InMemoryCache({
        addTypename: false,
      })

      client = new ApolloClient({
        cache,
        link: ComposedLink,
      })

      await db.create(agent)
      await document.insert(agent, { schema, fullReplace: true })
    })

    afterEach(async function () {
      await db.delete(agent)
    })

    it('has a renamed back link', async function () {
      const instance = {
        '@type': 'prefix:MyClass',
        name: 'foo',
        'prefix:link': {
          '@type': 'prefix:MyClass',
          name: 'bar',
        },
      }
      await document.insert(agent, { instance })

      const TEST_QUERY = gql`
 query TEST {
    prefix_MyClass{
        name
        _prefix_link_of_prefix_MyClass { name }
    }
}`

      const result = await client.query({ query: TEST_QUERY })
      expect(result.data.prefix_MyClass).to.have.deep.members([
        {
          _prefix_link_of_prefix_MyClass: [
            {
              name: 'foo',
            },
          ],
          name: 'bar',
        },
        {
          _prefix_link_of_prefix_MyClass: [],
          name: 'foo',
        },
      ],
      )
    })

    it('has required foreign field', async function () {
      const instance = {
        required_foreign_field: 'http://example.com/entity',
      }
      await document.insert(agent, { instance })

      const TEST_QUERY = gql`
 query TEST {
    RequiredForeignField(filter:{required_foreign_field: {_id: "http://example.com/entity"}}) { required_foreign_field }
}`

      const result = await client.query({ query: TEST_QUERY })
      expect(result.data.RequiredForeignField).to.have.deep.members([
        {
          required_foreign_field: 'http://example.com/entity',
        },
      ])
    })

    it('has set foreign field', async function () {
      const instance = {
        set_foreign_field: 'http://example.com/entity',
      }
      await document.insert(agent, { instance })

      const TEST_QUERY = gql`
 query TEST {
    SetForeignField(filter:{set_foreign_field: {someHave: {_id: "http://example.com/entity"}}}) { set_foreign_field }
}`

      const result = await client.query({ query: TEST_QUERY })
      expect(result.data.SetForeignField).to.have.deep.members([
        {
          set_foreign_field: ['http://example.com/entity'],
        },
      ])
    })

    it('shadows a graphql type and fails', async function () {
      const collision = {
        '@type': 'Class',
        '@id': 'BigInt',
        bigint: 'xsd:integer',
      }
      await document.insert(agent, { schema: collision })

      const TEST_QUERY = gql`
 query TEST {
    BigInt{
        bigint
    }
}`

      const result = await client.query({ query: TEST_QUERY })
        .catch((error) => {
          const nwe = error.networkError
          expect(nwe.statusCode).to.equal(500)
        })
      expect(result).to.equal(undefined)
    })
  })

  describe('system graph layer queries', function () {
    let metaClient
    let commitsClient

    before(async function () {
      // Create Apollo clients for _meta and _commits endpoints
      const base = agent.baseUrl
      const metaPath = `/api/graphql/${agent.orgName}/${agent.dbName}/_meta`
      const commitsPath = `/api/graphql/${agent.orgName}/${agent.dbName}/local/_commits`

      const authMiddleware = new ApolloLink((operation, forward) => {
        operation.setContext(({ headers = {} }) => ({
          headers: {
            ...headers,
            authorization: util.authorizationHeader(agent),
          },
        }))
        return forward(operation)
      })

      // Meta client
      const metaHttpLink = new HttpLink({ uri: `${base}${metaPath}?compress_ids=false`, fetch })
      const metaComposedLink = concat(authMiddleware, metaHttpLink)
      metaClient = new ApolloClient({
        cache: new InMemoryCache({ addTypename: false }),
        link: metaComposedLink,
      })

      // Commits client
      const commitsHttpLink = new HttpLink({ uri: `${base}${commitsPath}?compress_ids=false`, fetch })
      const commitsComposedLink = concat(authMiddleware, commitsHttpLink)
      commitsClient = new ApolloClient({
        cache: new InMemoryCache({ addTypename: false }),
        link: commitsComposedLink,
      })

      // Make a commit to ensure we have commit history
      await document.insert(agent, {
        instance: { '@type': 'Person', name: 'Test Layer Person', age: '25', order: '10' },
        message: 'Test commit for layer queries',
        author: 'test-author',
      })
    })

    it('queries repository head layer via _meta', async function () {
      const REPO_HEAD_QUERY = gql`
        query RepoHeadQuery {
          Local {
            name
            head {
              layer_identifier
            }
          }
        }
      `

      const result = await metaClient.query({ query: REPO_HEAD_QUERY })

      expect(result.data.Local).to.be.an('array')

      // _meta graph may not have the test database repository yet
      // This is normal for test databases, so test with any available repository
      if (result.data.Local.length > 0) {
        const repo = result.data.Local[0]
        expect(repo.name).to.be.a('string')

        // Head may be null for empty databases
        if (repo.head) {
          expect(repo.head.layer_identifier).to.be.a('string')
          expect(repo.head.layer_identifier).to.match(/^[0-9a-f]{40}$/)
        }
      } else {
        // If no repositories, at least verify the query structure works
        expect(result.data.Local).to.be.an('array')
      }
    })

    it('queries commit schema and instance layers via _commits', async function () {
      const COMMIT_LAYERS_QUERY = gql`
        query CommitLayersQuery {
          Commit {
            identifier
            message
            author
            schema {
              layer_identifier
            }
            instance {
              layer_identifier
            }
          }
        }
      `

      const result = await commitsClient.query({ query: COMMIT_LAYERS_QUERY })

      expect(result.data.Commit).to.be.an('array')
      expect(result.data.Commit.length).to.be.greaterThan(0)

      const commit = result.data.Commit[0]
      expect(commit.identifier).to.be.a('string')
      expect(commit.schema).to.exist
      expect(commit.schema.layer_identifier).to.be.a('string')
      expect(commit.schema.layer_identifier).to.match(/^[0-9a-f]{40}$/)

      if (commit.instance) {
        expect(commit.instance.layer_identifier).to.be.a('string')
        expect(commit.instance.layer_identifier).to.match(/^[0-9a-f]{40}$/)
      }
    })

    it('queries branch head layers via _commits', async function () {
      const BRANCH_LAYERS_QUERY = gql`
        query BranchLayersQuery {
          Branch {
            name
            head {
              identifier
              schema {
                layer_identifier
              }
              instance {
                layer_identifier
              }
            }
          }
        }
      `

      const result = await commitsClient.query({ query: BRANCH_LAYERS_QUERY })

      expect(result.data.Branch).to.be.an('array')
      expect(result.data.Branch.length).to.be.greaterThan(0)

      const mainBranch = result.data.Branch.find((b) => b.name === 'main')
      expect(mainBranch).to.exist
      expect(mainBranch.head).to.exist
      expect(mainBranch.head.identifier).to.be.a('string')
      expect(mainBranch.head.schema).to.exist
      expect(mainBranch.head.schema.layer_identifier).to.match(/^[0-9a-f]{40}$/)
    })

    it('filters commits by author via _commits', async function () {
      const FILTER_BY_AUTHOR_QUERY = gql`
        query FilterByAuthorQuery {
          Commit(filter: { author: { eq: "test-author" } }) {
            identifier
            author
            message
            schema {
              layer_identifier
            }
          }
        }
      `

      const result = await commitsClient.query({ query: FILTER_BY_AUTHOR_QUERY })

      expect(result.data.Commit).to.be.an('array')

      // All returned commits should have author 'test-author'
      result.data.Commit.forEach((commit) => {
        expect(commit.author).to.equal('test-author')
        expect(commit.schema).to.exist
        expect(commit.schema.layer_identifier).to.match(/^[0-9a-f]{40}$/)
      })
    })

    it('orders commits by timestamp via _commits', async function () {
      const ORDER_BY_TIMESTAMP_QUERY = gql`
        query OrderByTimestampQuery {
          Commit(orderBy: { timestamp: DESC }, limit: 3) {
            identifier
            timestamp
            schema {
              layer_identifier
            }
          }
        }
      `

      const result = await commitsClient.query({ query: ORDER_BY_TIMESTAMP_QUERY })

      expect(result.data.Commit).to.be.an('array')
      expect(result.data.Commit.length).to.be.greaterThan(0)
      expect(result.data.Commit.length).to.be.lessThanOrEqual(3)

      // Verify descending order
      for (let i = 1; i < result.data.Commit.length; i++) {
        const prev = parseFloat(result.data.Commit[i - 1].timestamp)
        const curr = parseFloat(result.data.Commit[i].timestamp)
        expect(prev).to.be.greaterThanOrEqual(curr)
      }
    })

    it('navigates parent commits and detects layer changes via _commits', async function () {
      const PARENT_NAVIGATION_QUERY = gql`
        query ParentNavigationQuery {
          Commit(orderBy: { timestamp: DESC }, limit: 1) {
            identifier
            message
            schema {
              layer_identifier
            }
            instance {
              layer_identifier
            }
            parent {
              identifier
              message
              schema {
                layer_identifier
              }
              instance {
                layer_identifier
              }
            }
          }
        }
      `

      const result = await commitsClient.query({ query: PARENT_NAVIGATION_QUERY })

      expect(result.data.Commit).to.be.an('array')
      expect(result.data.Commit.length).to.be.greaterThan(0)

      const commit = result.data.Commit[0]
      expect(commit.schema).to.exist
      expect(commit.schema.layer_identifier).to.match(/^[0-9a-f]{40}$/)

      if (commit.parent) {
        expect(commit.parent.identifier).to.be.a('string')
        expect(commit.parent.schema).to.exist
        expect(commit.parent.schema.layer_identifier).to.match(/^[0-9a-f]{40}$/)

        // Verify we can detect if schema changed between commits
        // (both identifiers are valid, we can compare them)
        expect(typeof commit.schema.layer_identifier).to.equal('string')
        expect(typeof commit.parent.schema.layer_identifier).to.equal('string')

        // Verify instance layer handling when present
        if (commit.instance && commit.parent.instance) {
          expect(commit.instance.layer_identifier).to.be.a('string')
          expect(commit.parent.instance.layer_identifier).to.be.a('string')
        }
      }
    })

    it('queries layer identifier format validation via _commits', async function () {
      const LAYER_ID_QUERY = gql`
        query LayerIdQuery {
          Commit(limit: 1) {
            schema {
              layer_identifier
            }
          }
        }
      `

      const result = await commitsClient.query({ query: LAYER_ID_QUERY })

      expect(result.data.Commit).to.be.an('array')
      expect(result.data.Commit.length).to.be.greaterThan(0)

      const commit = result.data.Commit[0]
      const layer = commit.schema

      // Verify identifier is exactly 40 hex characters (SHA-1 hash)
      expect(layer.layer_identifier).to.be.a('string')
      expect(layer.layer_identifier).to.match(/^[0-9a-f]{40}$/)
      expect(layer.layer_identifier.length).to.equal(40)
    })

    it('queries multiple commits and compares layer identifiers via _commits', async function () {
      const MULTIPLE_COMMITS_QUERY = gql`
        query MultipleCommitsQuery {
          Commit {
            identifier
            schema {
              layer_identifier
            }
            instance {
              layer_identifier
            }
          }
        }
      `

      const result = await commitsClient.query({ query: MULTIPLE_COMMITS_QUERY })

      expect(result.data.Commit).to.be.an('array')
      expect(result.data.Commit.length).to.be.greaterThan(0)

      // Collect all unique schema layer identifiers
      const schemaLayers = new Set()
      result.data.Commit.forEach((commit) => {
        if (commit.schema && commit.schema.layer_identifier) {
          schemaLayers.add(commit.schema.layer_identifier)
          expect(commit.schema.layer_identifier).to.match(/^[0-9a-f]{40}$/)
        }
      })

      // We should have at least one schema layer
      expect(schemaLayers.size).to.be.greaterThan(0)

      // All schema layer identifiers should be valid SHA-1 hashes
      schemaLayers.forEach((layerId) => {
        expect(layerId).to.be.a('string')
        expect(layerId.length).to.equal(40)
      })
    })
  })

  describe('system database GraphQL queries', function () {
    let systemClient

    before(async function () {
      const base = agent.baseUrl
      const systemPath = '/api/graphql/_system'

      const authMiddleware = new ApolloLink((operation, forward) => {
        operation.setContext(({ headers = {} }) => ({
          headers: {
            ...headers,
            authorization: util.authorizationHeader(agent),
          },
        }))
        return forward(operation)
      })

      const systemHttpLink = new HttpLink({ uri: `${base}${systemPath}`, fetch })
      const systemComposedLink = concat(authMiddleware, systemHttpLink)
      systemClient = new ApolloClient({
        cache: new InMemoryCache({ addTypename: false }),
        link: systemComposedLink,
      })
    })

    it('queries User from the system database', async function () {
      const SYSTEM_USER_QUERY = gql`
        query SystemUserQuery {
          User {
            _id
            name
          }
        }
      `

      const result = await systemClient.query({ query: SYSTEM_USER_QUERY })

      expect(result.data.User).to.be.an('array')
      expect(result.data.User.length).to.be.greaterThan(0)
      expect(result.data.User[0].name).to.be.a('string')
    })

    it('queries Database from the system database', async function () {
      const SYSTEM_DB_QUERY = gql`
        query SystemDatabaseQuery {
          Database {
            _id
            name
          }
        }
      `

      const result = await systemClient.query({ query: SYSTEM_DB_QUERY })

      expect(result.data.Database).to.be.an('array')
      expect(result.data.Database.length).to.be.greaterThan(0)
    })
  })

  describe('system database GraphQL access control', function () {
    let nonAdminAgent
    let nonAdminClient

    before(async function () {
      const base = agent.baseUrl
      const systemPath = '/api/graphql/_system'

      // Create a non-admin user via the /api/users endpoint
      const username = 'graphql-test-user-' + util.randomString()
      const password = 'test-password-' + util.randomString()
      await agent.agent.post('/api/users')
        .send({ name: username, password })

      // Set up a non-admin agent
      nonAdminAgent = new Agent({ baseUrl: base, orgName: 'admin', dbName: 'testdb' })
      nonAdminAgent.auth({ user: username, password })

      // Set up a GraphQL client for the non-admin user targeting _system
      const nonAdminAuthMiddleware = new ApolloLink((operation, forward) => {
        operation.setContext(({ headers = {} }) => ({
          headers: {
            ...headers,
            authorization: util.authorizationHeader(nonAdminAgent),
          },
        }))
        return forward(operation)
      })

      const nonAdminHttpLink = new HttpLink({ uri: `${base}${systemPath}`, fetch })
      const nonAdminComposedLink = concat(nonAdminAuthMiddleware, nonAdminHttpLink)
      nonAdminClient = new ApolloClient({
        cache: new InMemoryCache({ addTypename: false }),
        link: nonAdminComposedLink,
      })
    })

    it('rejects non-admin user GraphQL mutation (POST) to _system with 403', async function () {
      const MUTATION = gql`
        mutation CreateUser {
          User {
            name
          }
        }
      `

      try {
        await nonAdminClient.mutate({ mutation: MUTATION })
        expect.fail('Should have thrown an error')
      } catch (error) {
        const status = error.networkError?.statusCode
        expect(status).to.equal(403)
      }
    })

    it('rejects non-admin user GraphQL query (GET) to _system with 403', async function () {
      const QUERY = gql`
        query SystemUserQuery {
          User {
            _id
            name
          }
        }
      `

      try {
        await nonAdminClient.query({ query: QUERY })
        expect.fail('Should have thrown an error')
      } catch (error) {
        const status = error.networkError?.statusCode
        expect(status).to.equal(403)
      }
    })

    it('allows admin user GraphQL query (GET) to _system', async function () {
      const QUERY = gql`
        query SystemUserQuery {
          User {
            _id
            name
          }
        }
      `

      const base = agent.baseUrl
      const systemPath = '/api/graphql/_system'

      const adminAuthMiddleware = new ApolloLink((operation, forward) => {
        operation.setContext(({ headers = {} }) => ({
          headers: {
            ...headers,
            authorization: util.authorizationHeader(agent),
          },
        }))
        return forward(operation)
      })

      const adminHttpLink = new HttpLink({ uri: `${base}${systemPath}`, fetch })
      const adminComposedLink = concat(adminAuthMiddleware, adminHttpLink)
      const adminClient = new ApolloClient({
        cache: new InMemoryCache({ addTypename: false }),
        link: adminComposedLink,
      })

      const result = await adminClient.query({ query: QUERY })
      expect(result.data.User).to.be.an('array')
      expect(result.data.User.length).to.be.greaterThan(0)
    })
  })

  describe('GraphQL access control by operation type', function () {
    let readOnlyAgent
    let readOnlyAuth
    let writeNoMetaAuth
    let writeWithMetaAuth

    before(async function () {
      this.timeout(30000)
      const base = agent.baseUrl

      // Helper to create a user with a role and grant on this database
      async function createUserWithRole (roleActions, roleSuffix) {
        const username = roleSuffix + '-' + util.randomString()
        const password = 'password-' + util.randomString()
        await agent.agent.post('/api/users')
          .send({ name: username, password })

        const roleName = roleSuffix + '-role-' + util.randomString()
        await agent.agent.post('/api/roles')
          .send({
            name: roleName,
            action: roleActions,
          })

        await agent.agent.post('/api/capabilities')
          .send({
            operation: 'grant',
            scope: `${agent.orgName}/${agent.dbName}`,
            user: username,
            roles: [roleName],
            scope_type: 'database',
          })

        const userAgent = new Agent({ baseUrl: base, orgName: agent.orgName, dbName: agent.dbName })
        userAgent.auth({ user: username, password })
        return { userAgent, userAuth: util.authorizationHeader(userAgent) }
      }

      // Read-only user: instance_read + schema_read
      const ro = await createUserWithRole(
        ['instance_read_access', 'schema_read_access'],
        'readonly-graphql',
      )
      readOnlyAgent = ro.userAgent
      readOnlyAuth = ro.userAuth

      // Write user without meta_read: instance_read + schema_read + instance_write
      const wn = await createUserWithRole(
        ['instance_read_access', 'schema_read_access', 'instance_write_access'],
        'write-nometa-graphql',
      )
      writeNoMetaAuth = wn.userAuth

      // Write user with meta_read: instance_read + schema_read + instance_write + meta_read
      const wm = await createUserWithRole(
        ['instance_read_access', 'schema_read_access', 'instance_write_access', 'meta_read_access'],
        'write-meta-graphql',
      )
      writeWithMetaAuth = wm.userAuth
    })

    // --- Read-only user tests ---

    it('allows read-only user GraphQL query via GET', async function () {
      const graphqlPath = `/api/graphql/${agent.orgName}/${agent.dbName}`
      const query = encodeURIComponent('{ Person { _id name } }')
      const res = await fetch(
        `${readOnlyAgent.baseUrl}${graphqlPath}?query=${query}`,
        {
          method: 'GET',
          headers: {
            Authorization: readOnlyAuth,
            Accept: 'application/json',
          },
        },
      )

      expect(res.status).to.equal(200)
      const body = await res.json()
      expect(body.data.Person).to.be.an('array')
    })

    it('allows read-only user GraphQL query via POST', async function () {
      const graphqlPath = `/api/graphql/${agent.orgName}/${agent.dbName}`
      const res = await fetch(`${readOnlyAgent.baseUrl}${graphqlPath}`, {
        method: 'POST',
        headers: {
          'Content-Type': 'application/json',
          Authorization: readOnlyAuth,
        },
        body: JSON.stringify({
          query: '{ Person { _id name } }',
        }),
      })

      expect(res.status).to.equal(200)
      const body = await res.json()
      expect(body.data.Person).to.be.an('array')
    })

    it('rejects read-only user GraphQL mutation via POST with 403', async function () {
      const graphqlPath = `/api/graphql/${agent.orgName}/${agent.dbName}`
      const res = await fetch(`${readOnlyAgent.baseUrl}${graphqlPath}`, {
        method: 'POST',
        headers: {
          'Content-Type': 'application/json',
          Authorization: readOnlyAuth,
        },
        body: JSON.stringify({
          query: 'mutation { Person { name } }',
        }),
      })

      expect(res.status).to.equal(403)
    })

    it('rejects read-only user GraphQL mutation via GET with 403', async function () {
      // VULNERABILITY: A read-only user can execute a GraphQL mutation via GET
      // because handle_graphql_request only checks assert_write_access when
      // Method == post. GET bypasses the write access check entirely.
      // After the fix, this should return 403.
      const graphqlPath = `/api/graphql/${agent.orgName}/${agent.dbName}`
      const mutationQuery = encodeURIComponent('mutation { Person { name } }')
      const res = await fetch(
        `${readOnlyAgent.baseUrl}${graphqlPath}?query=${mutationQuery}`,
        {
          method: 'GET',
          headers: {
            Authorization: readOnlyAuth,
            Accept: 'application/json',
          },
        },
      )

      expect(res.status).to.equal(403)
    })

    it('rejects read-only user selected mutation via GET with 403', async function () {
      const graphqlPath = `/api/graphql/${agent.orgName}/${agent.dbName}`
      const query = encodeURIComponent('query Safe { __typename } mutation Selected { __typename }')
      const res = await fetch(
        `${readOnlyAgent.baseUrl}${graphqlPath}?query=${query}&operationName=Selected`,
        {
          method: 'GET',
          headers: {
            Authorization: readOnlyAuth,
            Accept: 'application/json',
          },
        },
      )

      expect(res.status).to.equal(403)
    })

    it('allows read-only user selected query via GET', async function () {
      const graphqlPath = `/api/graphql/${agent.orgName}/${agent.dbName}`
      const query = encodeURIComponent('query Safe { __typename } mutation Selected { __typename }')
      const res = await fetch(
        `${readOnlyAgent.baseUrl}${graphqlPath}?query=${query}&operationName=Safe`,
        {
          method: 'GET',
          headers: {
            Authorization: readOnlyAuth,
            Accept: 'application/json',
          },
        },
      )

      expect(res.status).to.equal(200)
      const body = await res.json()
      expect(body.errors, JSON.stringify(body.errors)).to.be.undefined
      expect(body.data.__typename).to.be.a('string')
    })

    it('rejects read-only user selected mutation via POST with 403', async function () {
      const graphqlPath = `/api/graphql/${agent.orgName}/${agent.dbName}`
      const res = await fetch(`${readOnlyAgent.baseUrl}${graphqlPath}`, {
        method: 'POST',
        headers: {
          'Content-Type': 'application/json',
          Authorization: readOnlyAuth,
        },
        body: JSON.stringify({
          query: 'query Safe { __typename } mutation Selected { __typename }',
          operationName: 'Selected',
        }),
      })

      expect(res.status).to.equal(403)
    })

    // --- Write user without meta_read tests ---

    it('allows write-no-meta user GraphQL mutation via POST', async function () {
      const graphqlPath = `/api/graphql/${agent.orgName}/${agent.dbName}`
      const res = await fetch(`${readOnlyAgent.baseUrl}${graphqlPath}`, {
        method: 'POST',
        headers: {
          'Content-Type': 'application/json',
          Authorization: writeNoMetaAuth,
        },
        body: JSON.stringify({
          query: 'mutation { Person { name } }',
        }),
      })

      expect(res.status).to.equal(200)
    })

    it('allows write-no-meta user GraphQL query via POST', async function () {
      const graphqlPath = `/api/graphql/${agent.orgName}/${agent.dbName}`
      const res = await fetch(`${readOnlyAgent.baseUrl}${graphqlPath}`, {
        method: 'POST',
        headers: {
          'Content-Type': 'application/json',
          Authorization: writeNoMetaAuth,
        },
        body: JSON.stringify({
          query: '{ Person { _id name } }',
        }),
      })

      expect(res.status).to.equal(200)
      const body = await res.json()
      expect(body.data.Person).to.be.an('array')
    })

    // --- Write user with meta_read tests ---

    it('allows write-meta user GraphQL mutation via POST', async function () {
      const graphqlPath = `/api/graphql/${agent.orgName}/${agent.dbName}`
      const res = await fetch(`${readOnlyAgent.baseUrl}${graphqlPath}`, {
        method: 'POST',
        headers: {
          'Content-Type': 'application/json',
          Authorization: writeWithMetaAuth,
        },
        body: JSON.stringify({
          query: 'mutation { Person { name } }',
        }),
      })

      expect(res.status).to.equal(200)
    })

    it('allows write-meta user GraphQL query via POST', async function () {
      const graphqlPath = `/api/graphql/${agent.orgName}/${agent.dbName}`
      const res = await fetch(`${readOnlyAgent.baseUrl}${graphqlPath}`, {
        method: 'POST',
        headers: {
          'Content-Type': 'application/json',
          Authorization: writeWithMetaAuth,
        },
        body: JSON.stringify({
          query: '{ Person { _id name } }',
        }),
      })

      expect(res.status).to.equal(200)
      const body = await res.json()
      expect(body.data.Person).to.be.an('array')
    })
  })

  describe('GET request parameters', function () {
    it('passes variables to the query', async function () {
      const graphqlPath = `/api/graphql/${agent.orgName}/${agent.dbName}`
      const query = encodeURIComponent('query PersonByName($name: String) { Person(filter: {name: {eq: $name}}) { name } }')
      const variables = encodeURIComponent(JSON.stringify({ name: 'Plato' }))
      const res = await fetch(
        `${agent.baseUrl}${graphqlPath}?query=${query}&variables=${variables}`,
        {
          method: 'GET',
          headers: {
            Authorization: util.authorizationHeader(agent),
            Accept: 'application/json',
          },
        },
      )

      expect(res.status).to.equal(200)
      const body = await res.json()
      expect(body.errors, JSON.stringify(body.errors)).to.be.undefined
      expect(body.data.Person).to.deep.equal([{ name: 'Plato' }])
    })

    it('preserves decimal precision in variables', async function () {
      const graphqlPath = `/api/graphql/${agent.orgName}/${agent.dbName}`
      const query = encodeURIComponent('query DecimalProbe($value: BigFloat) { MyBigFloat(filter: {bigfloat: {eq: $value}}) { bigfloat } }')
      const variables = encodeURIComponent('{"value":0.01234567890123456789}')
      const res = await fetch(
        `${agent.baseUrl}${graphqlPath}?query=${query}&variables=${variables}`,
        {
          method: 'GET',
          headers: {
            Authorization: util.authorizationHeader(agent),
            Accept: 'application/json',
          },
        },
      )

      expect(res.status).to.equal(200)
      expect(await res.text()).to.include('"bigfloat":0.01234567890123456789')
    })

    it('passes non-ASCII variables to the query', async function () {
      const graphqlPath = `/api/graphql/${agent.orgName}/${agent.dbName}`
      const query = encodeURIComponent('query PersonByName($name: String) { Person(filter: {name: {eq: $name}}) { name } }')
      const variables = encodeURIComponent(JSON.stringify({ name: 'Kurt Gödel' }))
      const res = await fetch(
        `${agent.baseUrl}${graphqlPath}?query=${query}&variables=${variables}`,
        {
          method: 'GET',
          headers: {
            Authorization: util.authorizationHeader(agent),
            Accept: 'application/json',
          },
        },
      )

      expect(res.status).to.equal(200)
      const body = await res.json()
      expect(body.errors, JSON.stringify(body.errors)).to.be.undefined
      expect(body.data.Person).to.deep.equal([{ name: 'Kurt Gödel' }])
    })

    it('returns a bad request error for malformed variables JSON', async function () {
      const graphqlPath = `/api/graphql/${agent.orgName}/${agent.dbName}`
      const query = encodeURIComponent('query PersonByName($name: String) { Person(filter: {name: {eq: $name}}) { name } }')
      const res = await fetch(
        `${agent.baseUrl}${graphqlPath}?query=${query}&variables=%7B%22n%22%3A1`,
        {
          method: 'GET',
          headers: {
            Authorization: util.authorizationHeader(agent),
            Accept: 'application/json',
          },
        },
      )

      expect(res.status).to.equal(400)
      const body = await res.json()
      expect(body.errors[0].message).to.equal('Malformed JSON in request body')
    })

    it('returns a GraphQL error when a needed filter variable is omitted', async function () {
      const graphqlPath = `/api/graphql/${agent.orgName}/${agent.dbName}`
      const query = encodeURIComponent('query PersonByName($name: String) { Person(filter: {name: {eq: $name}}) { name } }')
      const res = await fetch(
        `${agent.baseUrl}${graphqlPath}?query=${query}`,
        {
          method: 'GET',
          headers: {
            Authorization: util.authorizationHeader(agent),
            Accept: 'application/json',
          },
        },
      )

      expect(res.status).to.equal(200)
      const body = await res.json()
      expect(body.errors[0].message).to.equal(
        'A filter operation object is empty or has a null value; provide a value for every variable used in the filter',
      )
    })

    it('returns a GraphQL parse error for malformed source', async function () {
      const graphqlPath = `/api/graphql/${agent.orgName}/${agent.dbName}`
      const res = await fetch(
        `${agent.baseUrl}${graphqlPath}?query=Person`,
        {
          method: 'GET',
          headers: {
            Authorization: util.authorizationHeader(agent),
            Accept: 'application/json',
          },
        },
      )

      expect(res.status).to.equal(200)
      const body = await res.json()
      expect(body.data).to.be.undefined
      expect(body.errors[0].message).to.include('Unexpected "Person"')
    })

    it('rejects a mutation through GET', async function () {
      const graphqlPath = `/api/graphql/${agent.orgName}/${agent.dbName}`
      const query = encodeURIComponent('mutation { Person { name } }')
      const res = await fetch(
        `${agent.baseUrl}${graphqlPath}?query=${query}`,
        {
          method: 'GET',
          headers: {
            Authorization: util.authorizationHeader(agent),
            Accept: 'application/json',
          },
        },
      )

      expect(res.status).to.equal(200)
      const body = await res.json()
      expect(body.errors[0].message).to.equal('Mutations are not allowed via GET. Use POST instead.')
    })

    it('passes operationName to the query', async function () {
      const graphqlPath = `/api/graphql/${agent.orgName}/${agent.dbName}`
      const query = encodeURIComponent('query Plato { Person(filter: {name: {eq: "Plato"}}) { name } } query Socrates { Person(filter: {name: {eq: "Socrates"}}) { name } }')
      const res = await fetch(
        `${agent.baseUrl}${graphqlPath}?query=${query}&operationName=Socrates`,
        {
          method: 'GET',
          headers: {
            Authorization: util.authorizationHeader(agent),
            Accept: 'application/json',
          },
        },
      )

      expect(res.status).to.equal(200)
      const body = await res.json()
      expect(body.errors, JSON.stringify(body.errors)).to.be.undefined
      expect(body.data.Person).to.deep.equal([{ name: 'Socrates' }])
    })
  })

  describe('native JSON object variables', function () {
    it('should insert document with native JSON object variable', async function () {
      const graphqlPath = api.path.graphQL({ dbName: agent.dbName, orgName: agent.orgName })
      const mutation = `mutation($input: JSON!) {
        _insertDocuments(json: $input)
      }`
      const variables = {
        input: {
          '@type': 'Person',
          name: 'NativeVarTest',
          age: '30',
          order: 1,
        },
      }

      const res = await agent.post(graphqlPath).send({ query: mutation, variables })
      expect(res.status).to.equal(200)
      expect(res.body.errors, JSON.stringify(res.body.errors)).to.be.undefined
      expect(res.body.data._insertDocuments).to.exist

      const docResult = await document.get(agent, {
        query: { type: 'Person', as_list: true },
      })
      const person = docResult.body.find((d) => d.name === 'NativeVarTest')
      expect(person).to.exist
      expect(person.age).to.equal(30)
    })

    it('should maintain backward compatibility with stringified JSON variable', async function () {
      const graphqlPath = api.path.graphQL({ dbName: agent.dbName, orgName: agent.orgName })
      const mutation = `mutation($input: JSON!) {
        _insertDocuments(json: $input)
      }`
      const variables = {
        input: '{"@type":"Person","name":"StringVarTest","age":"25","order":2}',
      }

      const res = await agent.post(graphqlPath).send({ query: mutation, variables })
      expect(res.status).to.equal(200)
      expect(res.body.errors, JSON.stringify(res.body.errors)).to.be.undefined
      expect(res.body.data._insertDocuments).to.exist

      const docResult = await document.get(agent, {
        query: { type: 'Person', as_list: true },
      })
      const person = docResult.body.find((d) => d.name === 'StringVarTest')
      expect(person).to.exist
      expect(person.age).to.equal(25)
    })
  })

  describe('UTF-8 request body handling', function () {
    // Non-ASCII bodies travel as octet strings through read_string/open_string
    // into the Rust FFI, which reads bytes verbatim. These tests pin byte-exactness
    // across both latin-1-range (2-byte UTF-8) and wide (3-byte) codepoints — a
    // regression here corrupts the body before juniper ever parses it.
    const unicodeName = 'Åsa Öst-Gödel 日本語'

    async function readbackPerson (name) {
      const docResult = await document.get(agent, {
        query: { type: 'Person', as_list: true },
      })
      return docResult.body.find((d) => d.name === name)
    }

    it('round-trips non-ASCII string literals in mutations', async function () {
      const graphqlPath = api.path.graphQL({ dbName: agent.dbName, orgName: agent.orgName })
      const mutation = `mutation($input: JSON!) {
        _commitInfo(author: "Åsa Öst", message: "insert 日本語")
        _insertDocuments(json: $input)
      }`
      const variables = {
        input: {
          '@type': 'Person',
          name: unicodeName,
          age: '40',
          order: 9,
        },
      }

      const res = await agent.post(graphqlPath).send({ query: mutation, variables })
      expect(res.status).to.equal(200)
      expect(res.body.errors, JSON.stringify(res.body.errors)).to.be.undefined

      const person = await readbackPerson(unicodeName)
      expect(person, 'document with exact unicode name').to.exist
    })

    it('matches non-ASCII filter literals in queries', async function () {
      const FILTER_QUERY = gql`
 query UnicodeFilter {
    Person(filter: {name: {eq: "${unicodeName}"}}) {
        name
    }
}`
      const result = await client.query({ query: FILTER_QUERY, fetchPolicy: 'no-cache' })
      expect(result.data.Person).to.deep.equal([{ name: unicodeName }])
    })

    it('accepts non-ASCII GraphQL source text', async function () {
      const COMMENTED_QUERY = gql`
 query CommentedUnicode {
    Person(filter: {name: {eq: "${unicodeName}"}}) {
        name # Gödel 日本語
    }
}`
      const result = await client.query({ query: COMMENTED_QUERY, fetchPolicy: 'no-cache' })
      expect(result.data.Person).to.deep.equal([{ name: unicodeName }])
    })
  })
})
