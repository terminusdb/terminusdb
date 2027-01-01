const { expect } = require('chai')
const { Agent, db, document } = require('../lib')

describe('schema-type-keys', function () {
  let agent

  before(async function () {
    agent = new Agent().auth()
    await db.create(agent)
    await document.insert(agent, { schema: { '@type': 'Class', '@id': 'Stored', name: 'xsd:string' } })
  })

  after(async function () {
    await db.delete(agent)
  })

  const generic = ['@unfold', '@mandatory']
  const keys = (own) => [...own, ...generic]
  const bounds = keys(['@class', '@cardinality', '@min_cardinality', '@max_cardinality'])
  const send = {
    insert: (cls) => document.insert(agent, { schema: { ...cls, '@id': 'New' } }).unverified(),
    replace: (cls) => document.replace(agent, { schema: { ...cls, '@id': 'Stored' } }).unverified(),
  }
  const response = { insert: 'api:InsertDocumentErrorResponse', replace: 'api:ReplaceDocumentErrorResponse' }

  for (const [operation, write] of Object.entries(send)) {
    describe(`of ${operation}`, function () {
      const refused = [
        ['Cardinality', { '@min': 0 }, bounds, 'Use @class, @cardinality, @min_cardinality, @max_cardinality, @unfold or @mandatory.'],
        ['Set', { '@max': 3 }, bounds],
        ['Array', { '@dimension': 2 }, keys(['@class', '@dimensions']), 'Use @class, @dimensions, @unfold or @mandatory.'],
        ['List', { '@comment': 'x' }, keys(['@class']), 'Use @class, @unfold or @mandatory.'],
        ['Optional', { default: 1 }, keys(['@class'])],
        ['Optional', { default: 'xsd:string' }, keys(['@class'])],
        ['List', { '@min_cardinality': 2 }, keys(['@class'])],
        ['Set', { '@dimensions': 1 }, bounds],
        ['Array', { '@cardinality': 1 }, keys(['@class', '@dimensions'])],
      ]
      for (const [family, more, keys, advice] of refused) {
        const [key] = Object.keys(more)
        it(`refuse ${key} with ${JSON.stringify(more[key])} in ${family}`, async function () {
          const r = await write({ '@type': 'Class', v: { '@type': family, '@class': 'xsd:string', ...more } })
          expect(r.status, r.text).to.equal(400)
          expect(r.body['@type']).to.equal(response[operation])
          expect(r.body['api:error']).to.deep.include({
            '@type': 'api:UnknownKeyInType', 'api:key': key, 'api:type': family, 'api:known_keys': keys,
          })
          expect(r.body['api:message']).to.contain(`The type ${family} has no key '${key}'. ${advice || ''}`)
        })
      }

      it('refuse an unknown keyword of a class', async function () {
        const r = await write({ '@type': 'Class', '@foo': 1, name: 'xsd:string' })
        expect(r.status, r.text).to.equal(400)
        expect(r.body['@type']).to.equal(response[operation])
        expect(r.body['api:error']).to.deep.include({
          '@type': 'api:AtPrefixedPropertiesNotSupported', 'api:property': '@foo',
        })
      })
    })
  }

  describe('of a migration', function () {
    const type = { '@type': 'Set', '@class': 'xsd:string', '@min': 1 }
    const operations = {
      CreateClass: { class_document: { '@type': 'Class', '@id': 'New', v: type } },
      CreateClassProperty: { class: 'Stored', property: 'v', type },
    }
    for (const [name, operation] of Object.entries(operations)) {
      it(`are refused in ${name} where the type has no such key`, async function () {
        const r = await agent.post(`/api/migration/${agent.orgName}/${agent.dbName}`)
          .send({ author: 'a', message: 'm', operations: [{ '@type': name, ...operation }] })
        expect(r.status, r.text).to.equal(400)
        expect(r.body['@type']).to.equal('api:MigrationErrorResponse')
        expect(r.body['api:error']).to.deep.include({ '@type': 'api:UnknownKeyInType', 'api:key': '@min', 'api:type': 'Set' })
      })
    }
  })

  it('take the keys of each type', async function () {
    const types = {
      a: { '@type': 'Cardinality', '@class': 'xsd:string', '@min_cardinality': 0, '@max_cardinality': 3 },
      b: { '@type': 'Array', '@class': 'xsd:string', '@dimensions': 2 },
      c: { '@type': 'List', '@class': 'xsd:string', '@mandatory': [] },
      d: { '@type': 'Set', '@class': 'Stored', '@unfold': true },
    }
    await document.replace(agent, { schema: { '@type': 'Class', '@id': 'Kept', ...types }, create: true })
    const r = await document.get(agent, { query: { graph_type: 'schema', id: 'Kept' } })
    expect(r.body).to.deep.equal({ '@type': 'Class', '@id': 'Kept', ...types })
  })
})
