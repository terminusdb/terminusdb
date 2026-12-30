const { expect } = require('chai')
const { Agent } = require('../lib')

describe('rebase-conflict-resolution', function () {
  let agent
  let dbName

  before(async function () {
    agent = new Agent().auth()
    dbName = agent.dbName
  })

  const schema = [
    {
      '@type': 'Class',
      '@id': 'Thing',
      '@key': { '@type': 'Lexical', '@fields': ['k'] },
      '@base': 'Thing/',
      k: 'xsd:string',
      label: 'xsd:string',
      tags: { '@type': 'Set', '@class': 'xsd:string' },
      payload: { '@type': 'Optional', '@class': 'sys:JSON' },
    },
  ]

  const base = {
    '@type': 'Thing',
    k: 't',
    label: 'base',
    tags: ['x'],
    payload: { object: { '@id': 'application-owned', value: 1 } },
  }

  const request = promise => promise.ok(res => true)

  const setup = async (name, otherDoc, mainDoc, initial = base) => {
    const suffix = `${name}-${Math.random().toString(36).slice(2, 8)}`
    const local = `${dbName}-${suffix}`
    await request(agent.post('/api/db/admin/' + local).send({ label: suffix }))
    await request(agent.post(`/api/document/admin/${local}/local/branch/main?author=a&message=schema&graph_type=schema`).send(schema))
    await request(agent.post(`/api/document/admin/${local}/local/branch/main?author=a&message=base`).send(initial))
    await request(agent.post(`/api/branch/admin/${local}/local/branch/other`).send({
      origin: `admin/${local}/local/branch/main`,
    }))
    await request(agent.put(`/api/document/admin/${local}/local/branch/other?author=a&message=other`).send(otherDoc))
    await request(agent.put(`/api/document/admin/${local}/local/branch/main?author=a&message=main`).send(mainDoc))
    return local
  }

  const rebase = (local, resolution) => {
    const body = {
      rebase_from: `admin/${local}/local/branch/main`,
      author: 'a',
    }
    if (resolution) body.conflict_resolution = resolution
    return request(agent.post(`/api/rebase/admin/${local}/local/branch/other`).send(body))
  }

  it('rejects divergent Set writes by default', async function () {
    this.timeout(60000)
    const local = await setup(
      'strict',
      { ...base, tags: ['x', 'y'] },
      { ...base, tags: ['x', 'z'] },
    )
    const result = await rebase(local)
    expect(result.status).to.equal(409)
    expect(result.body['api:error']['@type']).to.equal('api:RebaseMergeConflict')
    expect(result.body['api:error']['api:path']).to.deep.equal(['tags'])
    expect(result.body['api:message']).to.include('conflict_resolution')
    expect(result.body['api:error']).to.not.have.property('api:base')
    expect(result.body['api:error']).to.not.have.property('api:ours')
    expect(result.body['api:error']).to.not.have.property('api:theirs')
  })

  it('unions divergent Set writes only when merge is selected', async function () {
    this.timeout(60000)
    const local = await setup(
      'merge',
      { ...base, tags: ['x', 'y'] },
      { ...base, label: 'main label', tags: ['x', 'z'] },
    )
    const result = await rebase(local, 'merge')
    expect(result.status, `rebase status: ${JSON.stringify(result.body)}`).to.equal(200)
    const report = result.body['api:rebase_report'][0]['api:resolution_report']
    expect(report).to.deep.include({
      '@type': 'api:RebaseResolutionReport',
      'api:document': 'Thing/t',
      'api:path': ['tags'],
      'api:resolution': 'merge',
    })
    const doc = await request(agent.get(`/api/document/admin/${local}/local/branch/other?id=Thing/t`))
    expect(doc.status).to.equal(200)
    expect(doc.body.tags.slice().sort()).to.deep.equal(['x', 'y', 'z'])
    expect(doc.body.label).to.equal('main label')
  })

  it('unions additions to an initially empty Set', async function () {
    this.timeout(60000)
    const emptyBase = { ...base, tags: [] }
    const local = await setup(
      'empty-set',
      { ...base, tags: ['y'] },
      { ...base, tags: ['z'] },
      emptyBase,
    )
    const result = await rebase(local, 'merge')
    expect(result.status, `rebase status: ${JSON.stringify(result.body)}`).to.equal(200)
    const doc = await request(agent.get(`/api/document/admin/${local}/local/branch/other?id=Thing/t`))
    expect(doc.body.tags.slice().sort()).to.deep.equal(['y', 'z'])
  })

  it('preserves application-owned ids in embedded JSON', async function () {
    this.timeout(60000)
    const local = await setup(
      'json-id',
      { ...base, label: 'other label' },
      { ...base, tags: ['x', 'z'] },
    )
    const result = await rebase(local)
    expect(result.status, `rebase status: ${JSON.stringify(result.body)}`).to.equal(200)
    const doc = await request(agent.get(`/api/document/admin/${local}/local/branch/other?id=Thing/t`))
    expect(doc.body.payload).to.deep.equal(base.payload)
  })

  it('replays raw JSON document writes', async function () {
    this.timeout(60000)
    const suffix = `raw-${Math.random().toString(36).slice(2, 8)}`
    const local = `${dbName}-${suffix}`
    await request(agent.post('/api/db/admin/' + local).send({ label: suffix, schema: false }))
    const baseRaw = { '@id': 'rawdoc', '@type': 'application-type', '@custom': 1, a: 1, b: 1 }
    await request(agent.post(`/api/document/admin/${local}/local/branch/main?author=a&message=base&raw_json=true`).send(baseRaw))
    await request(agent.post(`/api/branch/admin/${local}/local/branch/other`).send({
      origin: `admin/${local}/local/branch/main`,
    }))
    await request(agent.put(`/api/document/admin/${local}/local/branch/other?author=a&message=other&raw_json=true`).send({ ...baseRaw, a: 2 }))
    await request(agent.put(`/api/document/admin/${local}/local/branch/main?author=a&message=main&raw_json=true`).send({ ...baseRaw, b: 2, '@custom': 2 }))

    const result = await rebase(local)
    expect(result.status, `rebase status: ${JSON.stringify(result.body)}`).to.equal(200)
    const doc = await request(agent.get(`/api/document/admin/${local}/local/branch/other?id=rawdoc&raw_json=true`))
    expect(doc.body.a).to.equal(2)
    expect(doc.body.b).to.equal(2)
    expect(doc.body['@type']).to.equal('application-type')
    expect(doc.body['@custom']).to.equal(2)
  })

  it('replays migrations that add fields with defaults', async function () {
    this.timeout(60000)
    const local = await setup(
      'migration',
      { ...base, label: 'other label' },
      { ...base, tags: ['x', 'z'] },
    )
    const migration = await request(agent.post(`/api/migration/admin/${local}/local/branch/main`).send({
      author: 'a',
      message: 'migration',
      operations: [{
        '@type': 'CreateClassProperty',
        class: 'Thing',
        property: 'req',
        type: { '@type': 'Mandatory', '@class': 'xsd:string' },
        default: 'dflt',
      }],
    }))
    expect(migration.status, `migration status: ${JSON.stringify(migration.body)}`).to.equal(200)

    const result = await rebase(local)
    expect(result.status, `rebase status: ${JSON.stringify(result.body)}`).to.equal(200)
    const doc = await request(agent.get(`/api/document/admin/${local}/local/branch/other?id=Thing/t`))
    expect(doc.body.req).to.equal('dflt')
    expect(doc.body.label).to.equal('other label')
  })

  it('keeps cardinality-one fields non-unionable under merge', async function () {
    this.timeout(60000)
    const local = await setup(
      'scalar',
      { ...base, label: 'other label' },
      { ...base, label: 'main label' },
    )
    const result = await rebase(local, 'merge')
    expect(result.status).to.equal(409)
    expect(result.body['api:error']['@type']).to.equal('api:RebaseMergeConflict')
    expect(result.body['api:error']['api:path']).to.deep.equal(['label'])
  })

  it('accepts per-document merge selection', async function () {
    this.timeout(60000)
    const local = await setup(
      'per-document',
      { ...base, tags: ['x', 'y'] },
      { ...base, tags: ['x', 'z'] },
    )
    const result = await rebase(local, {
      default: 'error',
      documents: { merge: ['Thing/t'] },
    })
    expect(result.status, `rebase status: ${JSON.stringify(result.body)}`).to.equal(200)
    const doc = await request(agent.get(`/api/document/admin/${local}/local/branch/other?id=Thing/t`))
    expect(doc.body.tags.slice().sort()).to.deep.equal(['x', 'y', 'z'])
  })

  describe('a replayed commit', function () {
    const Kind = (...values) => ({ '@type': 'Enum', '@id': 'Kind', '@value': values })
    const Item = {
      '@type': 'Class',
      '@id': 'Item',
      '@key': { '@type': 'Lexical', '@fields': ['name'] },
      name: 'xsd:string',
      kind: { '@type': 'Optional', '@class': 'Kind' },
      note: { '@type': 'Optional', '@class': 'xsd:string' },
    }
    const Spare = { '@type': 'Class', '@id': 'Spare', name: 'xsd:string' }
    const item = (name, more) => ({ '@type': 'Item', name, ...more })
    let path

    const where = (branch) => `/api/document/${path}/local/branch/${branch}`
    const write = async (method, branch, body, query) => {
      const r = await request(agent[method](where(branch)).query({ author: 'a', message: 'm', ...query }).send(body))
      expect(r.status, r.text).to.be.oneOf([200, 204])
    }
    const inSchema = { graph_type: 'schema' }
    const read = async (branch, query) => (await agent.get(where(branch)).query({ as_list: true, ...query })).body
    const onto = () => request(agent.post(`/api/rebase/${path}/local/branch/other`)
      .send({ author: 'a', rebase_from: `${path}/local/branch/main` }))

    beforeEach(async function () {
      path = `admin/${dbName}-${Math.random().toString(36).slice(2, 8)}`
      await request(agent.post(`/api/db/${path}`).send({ label: 'replay' }))
      await write('post', 'main', [Kind('a', 'b'), Item, Spare], inSchema)
      await write('post', 'main', [item('0', { kind: 'a' }), item('1')])
      await request(agent.post(`/api/branch/${path}/local/branch/other`).send({ origin: `${path}/local/branch/main` }))
    })

    afterEach(async function () {
      await request(agent.delete(`/api/db/${path}`))
    })

    const changes = {
      'a new value of an enum': () => write('put', 'main', Kind('a', 'b', 'c'), inSchema),
      'a property that is gone': () => write('put', 'main', { ...Item, note: undefined }, inSchema),
      'a class that is gone': () => write('delete', 'main', ['Spare'], inSchema),
    }
    for (const [name, change] of Object.entries(changes)) {
      it(`of documents keeps ${name}`, async function () {
        await change()
        await write('post', 'other', item('2', { kind: 'b' }))
        const r = await onto()
        expect(r.status, r.text).to.equal(200)
        expect(await read('other', inSchema)).to.deep.equal(await read('main', inSchema))
        expect((await read('other')).map((d) => d.name)).to.have.members(['0', '1', '2'])
      })
    }

    it('of documents is refused when a value is gone', async function () {
      await write('put', 'main', Kind('a'), inSchema)
      await write('post', 'other', item('2', { kind: 'b' }))
      const before = await read('other')
      const r = await onto()
      expect(r.status, r.text).to.equal(400)
      expect(r.text).to.contain('not_a_valid_enum')
      expect(await read('other')).to.deep.equal(before)
    })

    it('of a chain gives what the same changes give by hand', async function () {
      this.timeout(60000)
      const sized = { ...Item, size: { '@type': 'Optional', '@class': 'xsd:integer' } }
      const Extra = { '@type': 'Class', '@id': 'Extra', '@key': { '@type': 'Lexical', '@fields': ['name'] }, name: 'xsd:string', of: 'Item' }
      const chain = [
        (branch) => write('post', branch, item('2', { kind: 'b' })),
        (branch) => write('put', branch, sized, inSchema),
        (branch) => write('post', branch, item('3', { kind: 'a', size: 3 })),
        (branch) => write('put', branch, item('0', { kind: 'b', size: 1 })),
        (branch) => write('post', branch, Extra, inSchema),
        (branch) => write('post', branch, { '@type': 'Extra', name: 'e', of: 'Item/3' }),
        (branch) => write('delete', branch, ['Item/2']),
      ]
      for (const change of chain) await change('other')
      await write('put', 'main', Kind('a', 'b', 'c'), inSchema)
      await write('post', 'main', item('4', { kind: 'c' }))
      await write('delete', 'main', ['Spare'], inSchema)
      await write('delete', 'main', ['Item/1'])
      await request(agent.post(`/api/branch/${path}/local/branch/hand`).send({ origin: `${path}/local/branch/main` }))
      for (const change of chain) await change('hand')

      const r = await onto()
      expect(r.status, r.text).to.equal(200)
      expect(r.body['api:rebase_report']).to.have.length(chain.length)
      const byId = (documents) => Object.fromEntries(documents.map((d) => [d['@id'] || d['@type'], d]))
      expect(byId(await read('other', inSchema))).to.deep.equal(byId(await read('hand', inSchema)))
      const documents = byId(await read('other'))
      expect(documents).to.deep.equal(byId(await read('hand')))
      expect(Object.keys(documents)).to.have.members(['Item/0', 'Item/3', 'Item/4', 'Extra/e'])
    })

    it('of the schema keeps the documents', async function () {
      await write('delete', 'main', ['Item/1'])
      await write('put', 'main', item('0'))
      await write('put', 'other', Kind('a', 'b', 'c'), inSchema)
      const r = await onto()
      expect(r.status, r.text).to.equal(200)
      expect(await read('other')).to.deep.equal(await read('main'))
      expect((await read('other', { ...inSchema, id: 'Kind', as_list: false }))['@value']).to.deep.equal(['a', 'b', 'c'])
    })

    describe('that changes a part of the schema that the other branch changed too', function () {
      const keyed = (type) => ({ ...Item, '@key': { '@type': type } })
      const typed = (type) => ({ ...Item, note: { '@type': 'Optional', '@class': type } })
      const told = (cls, comment) => ({ ...cls, '@documentation': { '@comment': comment } })
      const tagged = (value) => ({ ...Item, '@metadata': { tag: value } })
      const Choice = (...names) => ({
        '@type': 'Class', '@id': 'Choice', '@oneOf': [Object.fromEntries(names.map((name) => [name, 'xsd:string']))],
      })
      const context = (more) => async (branch) => {
        const [now] = await read(branch, inSchema)
        await write('put', branch, { ...now, ...more }, inSchema)
      }
      const put = (cls) => (branch) => write('put', branch, cls, inSchema)

      beforeEach(async function () {
        await write('post', 'main', Choice('i', 'j'), inSchema)
        expect((await onto()).status).to.equal(200)
      })

      const conflicts = {
        'the values of an enum': [put(Kind('a', 'b', 'c')), put(Kind('a', 'b', 'd')), 'Kind', '@value'],
        'the kind of a key': [put(keyed('Random')), put(keyed('ValueHash')), 'Item', '@key'],
        'the type of a property': [put(typed('xsd:integer')), put(typed('xsd:decimal')), 'Item', 'terminusdb:///schema#note'],
        'the documentation of a class': [put(told(Item, 'other')), put(told(Item, 'main')), 'Item', '@comment'],
        'the documentation of an enum': [put(told(Kind('a', 'b'), 'other')), put(told(Kind('a', 'b'), 'main')), 'Kind', '@comment'],
        'the metadata of a class': [put(tagged(1)), put(tagged(2)), 'Item', '@metadata'],
        'one group of choices': [put(Choice('i', 'j', 'k')), put(Choice('i', 'j', 'l')), 'Choice', '@oneOf'],
        'the base of the context': [context({ '@base': 'http://other/' }), context({ '@base': 'http://main/' }), 'context', '@base'],
        'a prefix of the context': [context({ ex: 'http://other/' }), context({ ex: 'http://main/' }), 'context', 'ex'],
      }
      for (const [name, [other, main, cls, property]] of Object.entries(conflicts)) {
        it(`is refused for ${name}`, async function () {
          await other('other')
          await main('main')
          const before = await read('other', inSchema)
          const r = await onto()
          expect(r.status, r.text).to.equal(400)
          const iri = cls === 'context' ? 'terminusdb://context' : `terminusdb:///schema#${cls}`
          expect(r.body['api:error']['api:witness']).to.deep.include({
            '@type': 'schema_changed_by_both_branches', class: iri, property,
          })
          expect(r.body['api:message']).to.contain(`both branches changed ${property} of ${iri}`)
          expect(await read('other', inSchema)).to.deep.equal(before)
        })
      }

      const agreements = {
        'the same values of an enum': [put(Kind('a', 'b', 'c')), put(Kind('a', 'b', 'c')), 'Kind', Kind('a', 'b', 'c')],
        'a property each': [
          put({ ...Item, x: 'Spare' }), put({ ...Item, note: undefined }), 'Item', { ...Item, note: undefined, x: 'Spare' },
        ],
        'a parent each': [
          put({ ...Item, '@inherits': ['Spare'] }), put({ ...Item, '@inherits': ['Choice'] }), 'Item',
          { ...Item, '@inherits': ['Choice', 'Spare'] },
        ],
      }
      for (const [name, [other, main, id, expected]] of Object.entries(agreements)) {
        it(`is taken for ${name}`, async function () {
          await write('delete', 'main', ['Item/0'])
          await write('delete', 'main', ['Item/1'])
          expect((await onto()).status).to.equal(200)
          await other('other')
          await main('main')
          const r = await onto()
          expect(r.status, r.text).to.equal(200)
          const got = await read('other', { ...inSchema, id, as_list: false })
          if (got['@inherits']) got['@inherits'].sort()
          expect(got).to.deep.equal(JSON.parse(JSON.stringify(expected)))
        })
      }

      it('is taken after a choice in two groups by hand', async function () {
        const groups = [{ i: 'xsd:string', j: 'xsd:string' }, { i: 'xsd:string', k: 'xsd:string' }]
        await put({ ...Choice('i', 'j'), '@oneOf': groups })('other')
        await write('post', 'main', item('3'))
        const r = await onto()
        expect(r.status, r.text).to.equal(200)
        expect((await read('other', { ...inSchema, id: 'Choice', as_list: false }))['@oneOf']).to.have.deep.members(groups)
      })
    })

    describe('and a class or a property that one branch removes', function () {
      const Loose = (...values) => ({ '@type': 'Enum', '@id': 'Loose', '@value': values })
      const more = { ...Spare, more: { '@type': 'Optional', '@class': 'xsd:string' } }
      const note = 'terminusdb:///schema#note'
      const put = (cls) => (branch) => write('put', branch, cls, inSchema)
      const remove = (id) => (branch) => write('delete', branch, [id], inSchema)
      const move = (from, to) => async (branch) => {
        const r = await request(agent.post(`/api/migration/${path}/local/branch/${branch}`)
          .send({ author: 'a', message: 'm', operations: [{ '@type': 'MoveClass', from, to }] }))
        expect(r.status, r.text).to.equal(200)
      }

      beforeEach(async function () {
        await write('post', 'main', Loose('a', 'b'), inSchema)
        expect((await onto()).status).to.equal(200)
      })

      const deleted = 'schema_deleted_by_one_branch'
      const both = 'schema_changed_by_both_branches'
      const conflicts = {
        'a deleted class and a new property of it': [remove('Spare'), put(more), 'Spare', 'terminusdb:///schema#more', deleted],
        'a deleted class and a property less': [
          remove('Spare'), put({ '@type': 'Class', '@id': 'Spare' }), 'Spare', 'terminusdb:///schema#name', deleted,
        ],
        'a deleted enum and a new value of it': [remove('Loose'), put(Loose('a', 'b', 'c')), 'Loose', '@value', deleted],
        'a moved class and a new property of it': [move('Spare', 'Part'), put(more), 'Spare', 'terminusdb:///schema#more', deleted],
        'a moved enum and a value less': [move('Loose', 'Tight'), put(Loose('a')), 'Loose', '@value', deleted],
        'a class that becomes an enum and a new property of it': [
          put({ '@type': 'Enum', '@id': 'Spare', '@value': ['x'] }), put(more), 'Spare', 'terminusdb:///schema#more', deleted,
        ],
        'a property that is gone and its new type': [
          put({ ...Item, note: undefined }), put({ ...Item, note: { '@type': 'Optional', '@class': 'xsd:integer' } }),
          'Item', note, both,
        ],
      }
      for (const [name, [one, another, cls, property, type]] of Object.entries(conflicts)) {
        for (const [removes, changes] of [['other', 'main'], ['main', 'other']]) {
          it(`is refused for ${name}, removed on ${removes}`, async function () {
            await one(removes)
            await another(changes)
            const before = await read('other', inSchema)
            const r = await onto()
            expect(r.status, r.text).to.equal(400)
            const iri = `terminusdb:///schema#${cls}`
            expect(r.body['api:error']['api:witness']).to.deep.include({ '@type': type, class: iri, property })
            expect(r.body['api:message']).to.contain(iri).and.to.contain(property)
            expect(await read('other', inSchema)).to.deep.equal(before)
          })
        }
      }

      const agreements = {
        'the same class on both': [remove('Spare'), remove('Spare'), ['Item', 'Kind', 'Loose']],
        'the same move on both': [move('Spare', 'Part'), move('Spare', 'Part'), ['Item', 'Kind', 'Loose', 'Part']],
        'a class each': [remove('Spare'), remove('Loose'), ['Item', 'Kind']],
        'a class while the other changes another': [remove('Spare'), put(Loose('a', 'b', 'c')), ['Item', 'Kind', 'Loose']],
        'a class while the other adds one': [
          remove('Spare'), (branch) => write('post', branch, { ...Spare, '@id': 'New' }, inSchema), ['Item', 'Kind', 'Loose', 'New'],
        ],
      }
      for (const [name, [one, another, classes]] of Object.entries(agreements)) {
        for (const [removes, changes] of [['other', 'main'], ['main', 'other']]) {
          it(`goes through for ${name}, removed on ${removes}`, async function () {
            await one(removes)
            await another(changes)
            const r = await onto()
            expect(r.status, r.text).to.equal(200)
            const ids = (await read('other', inSchema)).map((d) => d['@id']).filter((id) => id)
            expect(ids).to.have.members(classes)
          })
        }
      }

      it('goes through for the same property on both', async function () {
        for (const branch of ['other', 'main']) await put({ ...Item, note: undefined })(branch)
        const r = await onto()
        expect(r.status, r.text).to.equal(200)
        expect(await read('other', { ...inSchema, id: 'Item', as_list: false })).to.not.have.property('note')
      })
    })
  })
})
