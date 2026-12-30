const { expect } = require('chai')
const { Agent, db, document, woql } = require('../lib')

const optional = (cls) => ({ '@type': 'Optional', '@class': cls })
const lexical = { '@type': 'Lexical', '@fields': ['name'] }
const node = (iri) => ({ '@type': 'NodeValue', node: iri })
const text = (value) => ({ '@type': 'Value', data: { '@type': 'xsd:string', '@value': value } })
const addTriple = (subject, predicate, object) => ({
  '@type': 'AddTriple', subject: node(subject), predicate: node(predicate), object,
})
const addSchemaTriple = (subject, predicate, object) => ({
  ...addTriple(subject, predicate, { '@type': 'Value', node: object }), graph: 'schema',
})

const Colour = { '@type': 'Enum', '@id': 'Colour', '@value': ['red', 'green'] }
const Other = { '@type': 'Class', '@id': 'Other', '@key': lexical, name: 'xsd:string', note: optional('xsd:string') }
const Part = { '@type': 'Class', '@id': 'Part', '@subdocument': [], '@key': lexical, name: 'xsd:string' }
const Parent = { '@type': 'Class', '@id': 'Parent', '@key': lexical, name: 'xsd:string' }
const Child = { '@type': 'Class', '@id': 'Child', '@inherits': ['Parent'], extra: 'xsd:string' }
const Plain = { '@type': 'Class', '@id': 'Plain', '@key': lexical, name: 'xsd:string' }
const Empty = { '@type': 'Class', '@id': 'Empty', '@key': { '@type': 'Random' } }
const Choice = { ...Plain, '@id': 'Choice', '@oneOf': [{ i: 'xsd:integer', j: 'xsd:string' }] }
const Thing = {
  '@type': 'Class',
  '@id': 'Thing',
  '@key': lexical,
  name: 'xsd:string',
  number: optional('xsd:integer'),
  colour: optional('Colour'),
  other: optional('Other'),
  tags: { '@type': 'Set', '@class': 'xsd:string' },
  list: { '@type': 'List', '@class': 'xsd:string' },
  array: { '@type': 'Array', '@class': 'xsd:integer' },
  part: optional('Part'),
  json: optional('sys:JSON'),
  unit: optional('sys:Unit'),
}
const schema = [Colour, Other, Part, Parent, Child, Plain, Empty, Choice, Thing]

const instances = [
  { '@type': 'Other', name: 'touched', note: 'n' },
  { '@type': 'Other', name: 'linked' },
  {
    '@type': 'Thing',
    name: 'old',
    number: 5,
    colour: 'green',
    other: 'Other/linked',
    tags: ['a', 'b'],
    list: ['p', 'q'],
    array: [1, 2],
    part: { '@type': 'Part', name: 'part' },
    json: { a: [1, { b: null }] },
    unit: [],
  },
  { '@type': 'Child', name: 'child', extra: 'e' },
  { '@type': 'Plain', name: 'plain' },
  { '@type': 'Empty', '@id': 'Empty/1' },
  { '@type': 'Choice', name: 'choice', i: 1 },
]

describe('schema-check-stored-documents', function () {
  let agent
  let path

  beforeEach(async function () {
    agent = new Agent().auth()
    await db.create(agent)
    path = `${agent.orgName}/${agent.dbName}`
    await document.insert(agent, { schema })
    await document.insert(agent, { instance: instances })
  })

  afterEach(async function () {
    await db.delete(agent)
  })

  const post = async (operation, body, resource = path) => {
    const r = await agent.post(`/api/${operation}/${resource}`).send(body)
    expect(r.status, r.text).to.equal(200)
    return r
  }
  const deleteTouched = () => document.delete(agent, { query: { id: 'Other/touched' } })
  const insertOther = (name) => document.insert(agent, { instance: { '@type': 'Other', name } })
  const head = async () => (await agent.get(`/api/log/${path}`)).body[0].identifier
  const resetTo = (commit) => post('reset', { commit_descriptor: `${path}/local/commit/${commit}` })

  const commits = {
    'no other commit': async () => {},
    'an insert': () => insertOther('new'),
    'a deletion': deleteTouched,
    'a replacement': () => document.replace(agent, {
      instance: { '@id': 'Other/touched', '@type': 'Other', name: 'touched', note: 'changed' },
    }),
    'a deletion and an insert': async () => {
      await deleteTouched()
      await insertOther('new')
    },
    'WOQL DeleteTriple': () => woql.post(agent, {
      ...addTriple('Other/touched', '@schema:note', text('n')), '@type': 'DeleteTriple',
    }),
    'WOQL DeleteDocument': () => woql.post(agent, {
      '@type': 'DeleteDocument', identifier: node('Other/touched'),
    }),
    'a reset to a deletion': async () => {
      await deleteTouched()
      const commit = await head()
      await insertOther('new')
      await resetTo(commit)
    },
    'a rebase of a deletion': async () => {
      await post('branch', { origin: `${path}/local/branch/main` }, `${path}/local/branch/work`)
      const r = await agent.delete(`/api/document/${path}/local/branch/work`)
        .query({ author: 'a', message: 'm', id: 'Other/touched' })
      expect(r.status).to.equal(204)
      await insertOther('new')
      await post('rebase', { author: 'a', rebase_from: `${path}/local/branch/work` })
    },
    'a squash and an insert': async () => {
      await deleteTouched()
      const r = await post('squash', { commit_info: { author: 'a', message: 'm' } })
      await post('reset', { commit_descriptor: r.body['api:commit'] })
      await insertOther('new')
    },
    'a deletion and an optimize': async () => {
      await deleteTouched()
      await post('optimize', {})
    },
  }

  const replaceSchema = (cls) => () => document.replace(agent, { schema: cls }).unverified()
  const deleteClass = (id) => () => document.delete(agent, { query: { graph_type: 'schema', id } }).unverified()

  const misfits = {
    'a new required property': [replaceSchema({ ...Thing, size: 'xsd:integer' }), 'instance_not_cardinality_one'],
    'a new property with at least one value': [
      replaceSchema({ ...Plain, some: { '@type': 'Cardinality', '@class': 'xsd:string', '@min_cardinality': 1 } }),
      'instance_has_wrong_cardinality',
    ],
    'an Optional made required': [replaceSchema({ ...Other, note: 'xsd:string' }), 'instance_not_cardinality_one'],
    'a changed type': [replaceSchema({ ...Thing, number: optional('xsd:boolean') }), 'instance_not_of_class'],
    'a changed List type': [
      replaceSchema({ ...Thing, list: { '@type': 'List', '@class': 'xsd:integer' } }), 'list_element_of_wrong_type',
    ],
    'a changed Array type': [
      replaceSchema({ ...Thing, array: { '@type': 'Array', '@class': 'xsd:boolean' } }), 'array_instance_not_of_class',
    ],
    'a changed class of a link': [replaceSchema({ ...Thing, other: optional('Plain') }), 'instance_not_of_class'],
    'a removed enum value': [replaceSchema({ ...Colour, '@value': ['red'] }), 'instance_not_of_class'],
    'a lowered cardinality': [
      replaceSchema({ ...Thing, tags: { '@type': 'Cardinality', '@class': 'xsd:string', '@max_cardinality': 1 } }),
      'instance_has_wrong_cardinality',
    ],
    'a removed property': [
      replaceSchema(Object.fromEntries(Object.entries(Thing).filter(([key]) => key !== 'number'))), 'invalid_predicate',
    ],
    'a removed class': [deleteClass('Plain'), 'invalid_predicate'],
    'a removed class without properties': [deleteClass('Empty'), 'class_not_defined'],
    'a class made abstract': [replaceSchema({ ...Plain, '@abstract': [] }), 'reifying_abstract_class'],
    'a class without properties made abstract': [
      replaceSchema({ ...Empty, '@abstract': [] }), 'reifying_abstract_class',
    ],
    'a removed parent': [replaceSchema({ ...Child, '@inherits': [] }), 'invalid_predicate'],
    'a required property on the parent': [
      replaceSchema({ ...Parent, size: 'xsd:integer' }), 'instance_not_cardinality_one',
    ],
    'a required property on a subdocument': [
      replaceSchema({ ...Part, size: 'xsd:integer' }), 'instance_not_cardinality_one',
    ],
    'a new @oneOf': [
      replaceSchema({ ...Plain, '@oneOf': { i: 'xsd:integer', j: 'xsd:string' } }), 'no_choice_is_cardinality_one',
    ],
    'a second @oneOf': [
      replaceSchema({ ...Choice, '@oneOf': [...Choice['@oneOf'], { k: 'xsd:integer', l: 'xsd:string' }] }),
      'no_choice_is_cardinality_one',
    ],
    'a removed choice of a @oneOf': [
      replaceSchema({ ...Choice, '@oneOf': [{ j: 'xsd:string' }] }), 'no_choice_is_cardinality_one',
    ],
    'WOQL AddTriple in the schema': [
      () => woql.post(agent, addSchemaTriple('@schema:Plain', '@schema:size', 'xsd:integer')).unverified(),
      'instance_not_cardinality_one',
    ],
  }

  const fits = {
    'a new optional property': replaceSchema({ ...Thing, size: optional('xsd:integer') }),
    'a removed enum value that no document has': replaceSchema({ ...Colour, '@value': ['green'] }),
    'a cardinality that every document keeps': replaceSchema({
      ...Thing, tags: { '@type': 'Cardinality', '@class': 'xsd:string', '@min_cardinality': 1, '@max_cardinality': 2 },
    }),
    'a new choice of a @oneOf': replaceSchema({
      ...Choice, '@oneOf': [{ i: 'xsd:integer', j: 'xsd:string', k: 'xsd:string' }],
    }),
  }

  const everyChange = ['no other commit', 'a deletion']
  const someChanges = ['a new required property', 'a changed List type', 'a removed enum value', 'a removed class']

  for (const [commit, apply] of Object.entries(commits)) {
    describe(`after ${commit}`, function () {
      const refused = Object.entries(misfits)
        .filter(([change]) => everyChange.includes(commit) || someChanges.includes(change))
      for (const [change, [attempt, witness]] of refused) {
        it(`refuses ${change}`, async function () {
          await apply()
          const r = await attempt()
          expect(r.status, r.text).to.equal(400)
          expect(r.body['api:error']['api:witnesses'][0]['@type']).to.equal(witness)
        })
      }

      for (const [change, attempt] of Object.entries(fits)) {
        it(`accepts ${change}`, async function () {
          await apply()
          const r = await attempt()
          expect(r.status, r.text).to.equal(200)
        })
      }
    })
  }

  it('refuses a schema change through the triples endpoint', async function () {
    await deleteTouched()
    const r = await agent.put(`/api/triples/${path}/local/branch/main/schema`).send({
      commit_info: { author: 'a', message: 'm' },
      turtle: '<terminusdb:///schema#Plain> <terminusdb:///schema#size> <http://www.w3.org/2001/XMLSchema#integer> .',
    })
    expect(r.status, r.text).to.equal(400)
    expect(r.body['api:error']['api:witness']['@type']).to.equal('instance_not_cardinality_one')
  })

  it('lists every document that does not fit in a dry run', async function () {
    await document.insert(agent, { instance: [{ '@type': 'Plain', name: 'a' }, { '@type': 'Plain', name: 'b' }] })
    await deleteTouched()
    const commit = await head()
    const r = await agent.put(`/api/document/${path}`)
      .query({ author: 'a', message: 'm', graph_type: 'schema', dry_run: true })
      .send({ ...Plain, size: 'xsd:integer' })
    expect(r.status, r.text).to.equal(200)
    expect(r.body['api:valid']).to.equal(false)
    const named = r.body['api:witnesses'].map((witness) => witness.instance)
    expect(named).to.have.members(['Plain/plain', 'Plain/a', 'Plain/b'])
    expect(await head()).to.equal(commit)
  })

  it('names the document of an abstract class', async function () {
    await deleteTouched()
    const r = await misfits['a class made abstract'][0]()
    expect(r.body['api:error']['api:witnesses']).to.deep.equal([{
      '@type': 'reifying_abstract_class',
      class: 'terminusdb:///schema#Plain',
      subject: 'terminusdb:///data/Plain/plain',
    }])
  })

  for (const optimize of [false, true]) {
    describe(`one WOQL transaction that changes schema and documents, optimize ${optimize}`, function () {
      const newClass = [
        addSchemaTriple('@schema:New', 'rdf:type', 'sys:Class'),
        addSchemaTriple('@schema:New', '@schema:name', 'xsd:string'),
      ]
      const both = (triple) => agent.post(`/api/woql/${path}`).send({
        commit_info: { author: 'a', message: 'm' },
        query: { '@type': 'And', and: [...newClass, triple] },
        optimize,
      })

      it('refuses a second value for a required property', async function () {
        const r = await both(addTriple('Plain/plain', '@schema:name', text('second')))
        expect(r.status, r.text).to.equal(400)
        expect(r.body['api:error']['api:witnesses'][0]['@type']).to.equal('instance_not_cardinality_one')
      })

      it('refuses a property that the class does not have', async function () {
        const r = await both(addTriple('Plain/plain', '@schema:unknown', text('value')))
        expect(r.status, r.text).to.equal(400)
        expect(r.body['api:error']['api:witnesses'][0]['@type']).to.equal('invalid_predicate')
      })

      it('stores a change that fits', async function () {
        const r = await both(addTriple('Other/linked', '@schema:note', text('added')))
        expect(r.status, r.text).to.equal(200)
        const stored = await document.get(agent, { query: { id: 'Other/linked' } })
        expect(stored.body.note).to.equal('added')
      })
    })
  }

  const migrate = (operations) => agent.post(`/api/migration/${path}`)
    .send({ author: 'a', message: 'm', operations })
  const cast = (cls, property, type, value) => ({
    '@type': 'CastClassProperty',
    class: cls,
    property,
    type,
    default: value === undefined ? { '@type': 'Error' } : { '@type': 'Default', value },
  })
  const stored = async (id) => (await document.get(agent, { query: { id } })).body
  const atLeastOne = (cls) => ({ '@type': 'Cardinality', '@class': cls, '@min_cardinality': 1 })
  const Sized = { ...Plain, size: optional('xsd:integer'), remark: optional('xsd:string') }

  describe('with a stored document that does not fit', function () {
    // A migration without a default leaves Plain/plain without a size.
    beforeEach(async function () {
      await document.replace(agent, { schema: Sized })
      const r = await migrate([cast('Plain', 'size', 'xsd:integer')])
      expect(r.status, r.text).to.equal(200)
      expect(await stored('Plain/plain')).to.not.have.property('size')
      await insertOther('new')
    })

    const Strict = { ...Sized, size: 'xsd:integer' }

    const unconcerned = {
      'a new class': () => document.insert(agent, { schema: { '@type': 'Class', '@id': 'New', p: 'xsd:string' } }).unverified(),
      'a change of another class': replaceSchema({
        ...Thing, tags: { '@type': 'Cardinality', '@class': 'xsd:string', '@max_cardinality': 2 },
      }),
      'a removed enum value that no document has': fits['a removed enum value that no document has'],
      'a change of another property of the class': replaceSchema({ ...Strict, remark: optional('xsd:integer') }),
      'a removed property of the class that no document has': replaceSchema(
        Object.fromEntries(Object.entries(Strict).filter(([key]) => key !== 'remark')),
      ),
      'the documentation of the class': replaceSchema({ ...Strict, '@documentation': { '@comment': 'c' } }),
      'more values for the property': replaceSchema({ ...Strict, size: atLeastOne('xsd:integer') }),
      'the property made Optional again': replaceSchema(Sized),
    }
    for (const [change, attempt] of Object.entries(unconcerned)) {
      it(`accepts ${change}`, async function () {
        const r = await attempt()
        expect(r.status, r.text).to.equal(200)
      })
    }

    it('refuses the next change of the property', async function () {
      const r = await replaceSchema({ ...Strict, size: 'xsd:decimal' })()
      expect(r.status, r.text).to.equal(400)
      expect(r.body['api:error']['api:witnesses'][0].instance).to.equal('terminusdb:///data/Plain/plain')
    })

    it('lists the documents in a dry run that makes the property required again', async function () {
      await document.replace(agent, { schema: Sized })
      const r = await agent.put(`/api/document/${path}`)
        .query({ author: 'a', message: 'm', graph_type: 'schema', dry_run: true })
        .send(Strict)
      expect(r.status, r.text).to.equal(200)
      expect(r.body['api:witnesses'].map((witness) => witness.instance)).to.deep.equal(['Plain/plain'])
    })
  })

  describe('the classes that a change concerns', function () {
    const Link = { '@type': 'Class', '@id': 'Link', to: optional('Parent') }
    const Holder = { '@type': 'Class', '@id': 'Holder', colours: { '@type': 'List', '@class': 'Colour' } }
    const Heir = { '@type': 'Class', '@id': 'Heir', '@inherits': ['Holder'] }

    beforeEach(async function () {
      await document.insert(agent, { schema: [Link, Holder, Heir] })
      await document.insert(agent, {
        instance: [
          { '@type': 'Child', '@id': 'Child/linked', name: 'linked', extra: 'e' },
          { '@type': 'Link', to: 'Child/linked' },
          { '@type': 'Heir', '@id': 'Heir/1', colours: ['red'] },
        ],
      })
      await insertOther('new')
    })

    const refuses = async (attempt, witness) => {
      const r = await attempt()
      expect(r.status, r.text).to.equal(400)
      expect(r.body['api:error']['api:witnesses'].map((found) => found['@type'])).to.include(witness)
    }

    it('are the ones that link to a class that lost a parent', async function () {
      await document.insert(agent, { schema: { '@type': 'Class', '@id': 'Named', name: 'xsd:string' } })
      // Child keeps the property name, so only the link stops fitting.
      const r = await replaceSchema({ ...Child, '@inherits': ['Named'] })()
      expect(r.status, r.text).to.equal(400)
      expect(r.body['api:error']['api:witnesses'][0]).to.include({
        '@type': 'instance_not_of_class', class: 'terminusdb:///schema#Parent',
      })
    })

    it('are the heirs that hold a lost enum value', async function () {
      await document.delete(agent, { query: { id: 'Thing/old' } })
      const r = await replaceSchema({ ...Colour, '@value': ['red'] })()
      expect(r.status, r.text).to.equal(200)
      await refuses(replaceSchema({ ...Colour, '@value': ['green'] }), 'list_element_of_wrong_type')
    })

    it('are the ones that gained a parent with a required property', async function () {
      await refuses(replaceSchema({ ...Empty, '@inherits': ['Parent'] }), 'instance_not_cardinality_one')
    })

    it('are not the ones that gained a parent with the same property', async function () {
      const r = await replaceSchema({ ...Plain, '@inherits': ['Parent'] })()
      expect(r.status, r.text).to.equal(200)
    })
  })

  describe('migration', function () {
    beforeEach(async function () {
      await document.replace(agent, { schema: Sized })
      await document.insert(agent, { instance: { '@type': 'Plain', name: 'sized', size: 5 } })
      await insertOther('new')
    })

    const accepts = async (operations) => {
      const r = await migrate(operations)
      expect(r.status, r.text).to.equal(200)
    }

    it('fills the default when a cast makes a property required', async function () {
      await accepts([cast('Plain', 'size', 'xsd:integer', 9)])
      expect((await stored('Plain/plain')).size).to.equal(9)
      expect((await stored('Plain/sized')).size).to.equal(5)
    })

    it('fills the default when a cast changes the type and makes it required', async function () {
      await accepts([cast('Plain', 'size', 'xsd:string', 'none')])
      expect((await stored('Plain/plain')).size).to.equal('none')
      expect((await stored('Plain/sized')).size).to.equal('5')
    })

    it('fills no default when the property stays optional', async function () {
      await accepts([cast('Plain', 'size', optional('xsd:string'), 'none')])
      expect(await stored('Plain/plain')).to.not.have.property('size')
    })

    it('leaves a document without the value when a cast has no default', async function () {
      await accepts([cast('Plain', 'size', 'xsd:integer')])
      expect(await stored('Plain/plain')).to.not.have.property('size')
    })

    for (const value of [undefined, 'one', ['one']]) {
      it(`creates a property with a minimum and the default ${JSON.stringify(value)}`, async function () {
        await accepts([{
          '@type': 'CreateClassProperty',
          class: 'Plain',
          property: 'some',
          type: atLeastOne('xsd:string'),
          ...(value === undefined ? {} : { default: value }),
        }])
        const plain = await stored('Plain/plain')
        if (value === undefined) {
          expect(plain).to.not.have.property('some')
        } else {
          expect(plain.some).to.equal('one')
        }
      })
    }

    it('is strict for the same change sent as a schema', async function () {
      const r = await replaceSchema({ ...Sized, size: 'xsd:integer' })()
      expect(r.status, r.text).to.equal(400)
      expect(r.body['api:error']['api:witnesses'][0].instance).to.equal('terminusdb:///data/Plain/plain')
    })

    it('converts the values of heirs in a cast', async function () {
      await document.insert(agent, { schema: { '@type': 'Class', '@id': 'Heir', '@inherits': ['Plain'] } })
      await document.insert(agent, { instance: { '@type': 'Heir', '@id': 'Heir/1', name: 'heir', size: 6 } })
      await insertOther('later')
      await accepts([cast('Plain', 'size', optional('xsd:string'))])
      expect((await stored('Heir/1')).size).to.equal('6')
      expect((await stored('Plain/sized')).size).to.equal('5')
    })

    it('is replayed by a rebase as it was accepted', async function () {
      const work = `${path}/local/branch/work`
      await post('branch', { origin: `${path}/local/branch/main` }, work)
      await accepts([cast('Plain', 'size', 'xsd:integer')])
      const later = await agent.post(`/api/document/${work}`)
        .query({ author: 'a', message: 'm' }).send({ '@type': 'Plain', name: 'later' })
      expect(later.status, later.text).to.equal(200)
      const r = await agent.post(`/api/rebase/${path}`).send({ author: 'a', rebase_from: work })
      expect(r.status, r.text).to.equal(200)
      expect(await stored('Plain/later')).to.not.have.property('size')
    })
  })

  describe('rebase', function () {
    const work = () => `${path}/local/branch/work`
    const strict = { ...Plain, size: 'xsd:integer' }

    beforeEach(async function () {
      await post('branch', { origin: `${path}/local/branch/main` }, work())
      const r = await agent.post(`/api/document/${work()}`)
        .query({ author: 'a', message: 'm' })
        .send({ '@type': 'Plain', name: 'work' })
      expect(r.status).to.equal(200)
      await document.delete(agent, { query: { id: 'Plain/plain' } })
      await document.replace(agent, { schema: strict })
    })

    const rebase = () => agent.post(`/api/rebase/${path}`).send({ author: 'a', rebase_from: work() })

    it('refuses to replay a schema change onto a document that does not fit', async function () {
      const r = await rebase()
      expect(r.status, r.text).to.equal(400)
      expect(r.body['api:error']['@type']).to.equal('api:RebaseSchemaValidationError')
      expect(r.body['api:error']['api:witness'][0].instance).to.equal('terminusdb:///data/Plain/work')
    })

    it('replays the schema change when every document fits', async function () {
      const removed = await agent.delete(`/api/document/${work()}`)
        .query({ author: 'a', message: 'm', id: 'Plain/work' })
      expect(removed.status).to.equal(204)
      const r = await rebase()
      expect(r.status, r.text).to.equal(200)
    })
  })
})
