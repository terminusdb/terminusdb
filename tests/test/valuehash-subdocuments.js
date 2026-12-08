const { expect } = require('chai')
const { Agent, db, document, util, woql } = require('../lib')

const DATA_VERSION_HEADER = 'terminusdb-data-version'

async function documentHistoryLength (agent, dbName, id) {
  const response = await agent.get(`/api/history/admin/${dbName}?id=${encodeURIComponent(id)}`)
  return response.body.length
}

async function triplesContaining (agent, fragment) {
  const query = {
    '@type': 'Triple',
    subject: { '@type': 'NodeValue', variable: 'Subject' },
    predicate: { '@type': 'NodeValue', variable: 'Predicate' },
    object: { '@type': 'Value', variable: 'Object' },
  }
  const result = await woql.post(agent, query)
  return result.body.bindings.filter(binding => JSON.stringify(binding).includes(fragment))
}

describe('valuehash-subdocuments', function () {
  let agent
  let dbName

  beforeEach(function () {
    dbName = util.randomString()
    agent = new Agent({ dbName }).auth()
  })

  afterEach(async function () {
    await db.delete(agent)
  })

  async function createSchema (schema) {
    await db.create(agent)
    await document.insert(agent, { schema })
  }

  it('does not create a missing valuehash document during replacement', async function () {
    await createSchema([
      { '@type': 'Class', '@id': 'VHReplaceDoc', '@key': { '@type': 'ValueHash' }, x: 'xsd:string' },
    ])
    const instance = { '@type': 'VHReplaceDoc', x: 'missing' }

    const missing = await document.replace(agent, { instance }).unverified()
    expect(missing.status).to.equal(404)

    await document.replace(agent, { instance, create: true })
    const created = await document.get(agent, { query: { type: 'VHReplaceDoc', as_list: true } })
    expect(created.body).to.have.lengthOf(1)
  })

  describe('random-keyed subdocuments in valuehash parents', function () {
    const randomSubSchema = [
      { '@type': 'Class', '@id': 'RSub', '@subdocument': [], '@key': { '@type': 'Random' }, x: 'xsd:string' },
      { '@type': 'Class', '@id': 'VHR', '@key': { '@type': 'ValueHash' }, sub: { '@type': 'Optional', '@class': 'RSub' } },
    ]

    it('treats an identical repeat insert as a no-op for an Optional subdocument', async function () {
      await createSchema(randomSubSchema)
      const instance = { '@type': 'VHR', sub: { '@type': 'RSub', x: 'a' } }

      const firstInsert = await document.insert(agent, { instance })
      const inserted = await document.get(agent, { query: { type: 'VHR', as_list: true } })
      const commitsBefore = await documentHistoryLength(agent, dbName, inserted.body[0]['@id'])
      const secondInsert = await document.insert(agent, { instance })
      const commitsAfter = await documentHistoryLength(agent, dbName, inserted.body[0]['@id'])

      expect(firstInsert.headers[DATA_VERSION_HEADER]).to.be.a('string')
      expect(secondInsert.headers[DATA_VERSION_HEADER]).to.equal(firstInsert.headers[DATA_VERSION_HEADER])
      expect(commitsAfter).to.equal(commitsBefore)
      const result = await document.get(agent, { query: { type: 'VHR', as_list: true } })
      expect(result.body).to.have.lengthOf(1)
      expect(result.body[0].sub).to.be.an('object')
      expect(result.body[0].sub.x).to.equal('a')
    })

    it('does not grow a Set of random-keyed subdocuments on an identical repeat insert', async function () {
      await createSchema([
        { '@type': 'Class', '@id': 'RSub', '@subdocument': [], '@key': { '@type': 'Random' }, x: 'xsd:string' },
        { '@type': 'Class', '@id': 'VHRSet', '@key': { '@type': 'ValueHash' }, sub: { '@type': 'Set', '@class': 'RSub' } },
      ])
      const instance = { '@type': 'VHRSet', sub: [{ '@type': 'RSub', x: 'a' }] }

      const firstInsert = await document.insert(agent, { instance })
      const inserted = await document.get(agent, { query: { type: 'VHRSet', as_list: true } })
      const commitsBefore = await documentHistoryLength(agent, dbName, inserted.body[0]['@id'])
      const secondInsert = await document.insert(agent, { instance })
      const commitsAfter = await documentHistoryLength(agent, dbName, inserted.body[0]['@id'])

      expect(secondInsert.headers[DATA_VERSION_HEADER]).to.equal(firstInsert.headers[DATA_VERSION_HEADER])
      expect(commitsAfter).to.equal(commitsBefore)
      const result = await document.get(agent, { query: { type: 'VHRSet', as_list: true } })
      expect(result.body).to.have.lengthOf(1)
      expect(result.body[0].sub).to.have.lengthOf(1)
      expect(result.body[0].sub[0].x).to.equal('a')
    })

    it('matches every member of a repeated multi-member random subdocument set', async function () {
      await createSchema([
        { '@type': 'Class', '@id': 'RSub', '@subdocument': [], '@key': { '@type': 'Random' }, x: 'xsd:string' },
        { '@type': 'Class', '@id': 'VHMultiSet', '@key': { '@type': 'ValueHash' }, sub: { '@type': 'Set', '@class': 'RSub' } },
      ])
      const instance = { '@type': 'VHMultiSet', sub: [{ '@type': 'RSub', x: 'a' }, { '@type': 'RSub', x: 'b' }] }

      const firstInsert = await document.insert(agent, { instance })
      const inserted = await document.get(agent, { query: { type: 'VHMultiSet', as_list: true } })
      const commitsBefore = await documentHistoryLength(agent, dbName, inserted.body[0]['@id'])
      const secondInsert = await document.insert(agent, { instance })
      const commitsAfter = await documentHistoryLength(agent, dbName, inserted.body[0]['@id'])

      expect(secondInsert.headers[DATA_VERSION_HEADER]).to.equal(firstInsert.headers[DATA_VERSION_HEADER])
      expect(commitsAfter).to.equal(commitsBefore)
      const result = await document.get(agent, { query: { type: 'VHMultiSet', as_list: true } })
      expect(result.body).to.have.lengthOf(1)
      expect(result.body[0].sub).to.have.lengthOf(2)
    })

    it('uses the same valuehash id when set input order changes', async function () {
      await createSchema([
        { '@type': 'Class', '@id': 'RSub', '@subdocument': [], '@key': { '@type': 'Random' }, x: 'xsd:string' },
        { '@type': 'Class', '@id': 'VHMultiSet', '@key': { '@type': 'ValueHash' }, sub: { '@type': 'Set', '@class': 'RSub' } },
      ])
      const forward = { '@type': 'VHMultiSet', sub: [{ '@type': 'RSub', x: 'a' }, { '@type': 'RSub', x: 'b' }] }
      const reverse = { '@type': 'VHMultiSet', sub: [...forward.sub].reverse() }

      const firstInsert = await document.insert(agent, { instance: forward })
      const secondInsert = await document.insert(agent, { instance: reverse })

      expect(secondInsert.headers[DATA_VERSION_HEADER]).to.equal(firstInsert.headers[DATA_VERSION_HEADER])
      const result = await document.get(agent, { query: { type: 'VHMultiSet', as_list: true } })
      expect(result.body).to.have.lengthOf(1)
    })

    it('round-trips a multi-member set without changing the valuehash id', async function () {
      await createSchema([
        { '@type': 'Class', '@id': 'RSub', '@subdocument': [], '@key': { '@type': 'Random' }, x: 'xsd:string' },
        { '@type': 'Class', '@id': 'VHMultiSet', '@key': { '@type': 'ValueHash' }, sub: { '@type': 'Set', '@class': 'RSub' } },
      ])
      const instance = { '@type': 'VHMultiSet', sub: [{ '@type': 'RSub', x: 'a' }, { '@type': 'RSub', x: 'b' }] }

      await document.insert(agent, { instance })
      const inserted = await document.get(agent, { query: { type: 'VHMultiSet', as_list: true } })
      expect(inserted.body).to.have.lengthOf(1)
      const roundTrip = await document.insert(agent, { instance: inserted.body[0] })
      expect(roundTrip.status).to.equal(200)
      const result = await document.get(agent, { query: { type: 'VHMultiSet', as_list: true } })
      expect(result.body).to.have.lengthOf(1)
      expect(result.body[0]['@id']).to.equal(inserted.body[0]['@id'])
    })

    for (const container of ['List', 'Array']) {
      it(`does not grow a ${container} of random-keyed subdocuments on an identical repeat insert`, async function () {
        await createSchema([
          { '@type': 'Class', '@id': 'RSub', '@subdocument': [], '@key': { '@type': 'Random' }, x: 'xsd:string' },
          { '@type': 'Class', '@id': 'VHRContainer', '@key': { '@type': 'ValueHash' }, sub: { '@type': container, '@class': 'RSub' } },
        ])
        const instance = { '@type': 'VHRContainer', sub: [{ '@type': 'RSub', x: 'a' }] }

        const firstInsert = await document.insert(agent, { instance })
        const inserted = await document.get(agent, { query: { type: 'VHRContainer', as_list: true } })
        const commitsBefore = await documentHistoryLength(agent, dbName, inserted.body[0]['@id'])
        const secondInsert = await document.insert(agent, { instance })
        const commitsAfter = await documentHistoryLength(agent, dbName, inserted.body[0]['@id'])

        expect(secondInsert.headers[DATA_VERSION_HEADER]).to.equal(firstInsert.headers[DATA_VERSION_HEADER])
        expect(commitsAfter).to.equal(commitsBefore)
        const result = await document.get(agent, { query: { type: 'VHRContainer', as_list: true } })
        expect(result.body).to.have.lengthOf(1)
        expect(result.body[0].sub).to.have.lengthOf(1)
        expect(result.body[0].sub[0].x).to.equal('a')
      })
    }

    it('uses an explicitly supplied random subdocument id during replacement', async function () {
      await createSchema([
        { '@type': 'Class', '@id': 'RExplicitChild', '@subdocument': [], '@key': { '@type': 'Random' }, x: 'xsd:string' },
        { '@type': 'Class', '@id': 'LExplicitParent', '@key': { '@type': 'Lexical', '@fields': ['k'] }, k: 'xsd:string', sub: { '@type': 'Optional', '@class': 'RExplicitChild' } },
      ])
      const instance = { '@type': 'LExplicitParent', k: 'one', sub: { '@type': 'RExplicitChild', x: 'a' } }
      await document.insert(agent, { instance })
      const inserted = await document.get(agent, { query: { id: 'LExplicitParent/one' } })
      const generatedId = inserted.body.sub['@id']
      const chosenId = `${generatedId.slice(0, generatedId.lastIndexOf('/') + 1)}chosen`

      await document.replace(agent, { instance: { '@id': 'LExplicitParent/one', ...instance, sub: { '@id': chosenId, '@type': 'RExplicitChild', x: 'a' } } })

      const replaced = await document.get(agent, { query: { id: 'LExplicitParent/one' } })
      expect(replaced.body.sub['@id']).to.equal(chosenId)
      expect(await triplesContaining(agent, generatedId)).to.have.lengthOf(0)
      expect(await triplesContaining(agent, chosenId)).not.to.have.lengthOf(0)
    })

    it('keeps a round-tripped random subdocument id during replacement', async function () {
      await createSchema([
        { '@type': 'Class', '@id': 'RExplicitChild', '@subdocument': [], '@key': { '@type': 'Random' }, x: 'xsd:string' },
        { '@type': 'Class', '@id': 'LExplicitParent', '@key': { '@type': 'Lexical', '@fields': ['k'] }, k: 'xsd:string', sub: { '@type': 'Optional', '@class': 'RExplicitChild' } },
      ])
      const instance = { '@type': 'LExplicitParent', k: 'one', sub: { '@type': 'RExplicitChild', x: 'a' } }
      await document.insert(agent, { instance })
      const inserted = await document.get(agent, { query: { id: 'LExplicitParent/one' } })
      const generatedId = inserted.body.sub['@id']

      await document.replace(agent, { instance: { '@id': 'LExplicitParent/one', ...instance, sub: { '@id': generatedId, '@type': 'RExplicitChild', x: 'a' } } })

      const replaced = await document.get(agent, { query: { id: 'LExplicitParent/one' } })
      expect(replaced.body.sub['@id']).to.equal(generatedId)
    })

    it('does not collapse genuinely different subdocument content', async function () {
      await createSchema(randomSubSchema)

      await document.insert(agent, { instance: { '@type': 'VHR', sub: { '@type': 'RSub', x: 'a' } } })
      await document.insert(agent, { instance: { '@type': 'VHR', sub: { '@type': 'RSub', x: 'b' } } })

      const result = await document.get(agent, { query: { type: 'VHR', as_list: true } })
      expect(result.body).to.have.lengthOf(2)
      expect(result.body.map(doc => doc.sub.x).sort()).to.deep.equal(['a', 'b'])
    })

    it('treats an unsorted set inside a random subdocument as identical on repeat insert', async function () {
      await createSchema([
        { '@type': 'Class', '@id': 'RSetSub', '@subdocument': [], '@key': { '@type': 'Random' }, tags: { '@type': 'Set', '@class': 'xsd:string' } },
        { '@type': 'Class', '@id': 'VHSetParent', '@key': { '@type': 'ValueHash' }, sub: { '@type': 'Optional', '@class': 'RSetSub' } },
      ])
      const instance = { '@type': 'VHSetParent', sub: { '@type': 'RSetSub', tags: ['b', 'a'] } }

      await document.insert(agent, { instance })
      const inserted = await document.get(agent, { query: { type: 'VHSetParent', as_list: true } })
      const commitsBefore = await documentHistoryLength(agent, dbName, inserted.body[0]['@id'])
      await document.insert(agent, { instance })
      const commitsAfter = await documentHistoryLength(agent, dbName, inserted.body[0]['@id'])

      const result = await document.get(agent, { query: { type: 'VHSetParent', as_list: true } })
      expect(commitsAfter).to.equal(commitsBefore)
      expect(result.body).to.have.lengthOf(1)
      expect(result.body[0].sub).to.be.an('object')
      expect(result.body[0].sub.tags).to.deep.equal(['a', 'b'])
    })

    it('does not reuse a random subdocument when array shape changes', async function () {
      await createSchema([
        { '@type': 'Class', '@id': 'RArraySub', '@subdocument': [], '@key': { '@type': 'Random' }, arr: { '@type': 'Array', '@dimensions': 2, '@class': 'xsd:string' } },
        { '@type': 'Class', '@id': 'VHArrayParent', '@key': { '@type': 'ValueHash' }, sub: { '@type': 'Optional', '@class': 'RArraySub' } },
      ])
      await document.insert(agent, { instance: { '@type': 'VHArrayParent', sub: { '@type': 'RArraySub', arr: [['a', 'b']] } } })
      const inserted = await document.get(agent, { query: { type: 'VHArrayParent', as_list: true } })
      const id = inserted.body[0]['@id']

      await document.replace(agent, { instance: { '@id': id, '@type': 'VHArrayParent', sub: { '@type': 'RArraySub', arr: [['a'], ['b']] } } })

      const result = await document.get(agent, { query: { type: 'VHArrayParent', as_list: true } })
      expect(result.body[0].sub.arr).to.deep.equal([['a'], ['b']])
    })

    for (const [datatype, before, after] of [
      ['xsd:integer', 1, 2],
      ['xsd:boolean', true, false],
      ['xsd:date', '2026-01-01', '2026-01-02'],
      ['xsd:dateTime', '2026-01-01T00:00:00Z', '2026-01-02T00:00:00Z'],
      ['xsd:double', 1.5, 2.5],
    ]) {
      it(`changes an ${datatype} inside a random subdocument during replacement`, async function () {
        await createSchema([
          { '@type': 'Class', '@id': 'Reading', '@subdocument': [], '@key': { '@type': 'Random' }, value: datatype },
          { '@type': 'Class', '@id': 'Sensor', reading: 'Reading' },
        ])
        const sensor = (value) => ({ '@id': 'Sensor/one', '@type': 'Sensor', reading: { '@type': 'Reading', value } })
        await document.insert(agent, { instance: sensor(before) })

        await document.replace(agent, { instance: sensor(after) })

        const result = await document.get(agent, { query: { id: 'Sensor/one' } })
        expect(result.body.reading.value).to.equal(after)
      })
    }

    it('does not rewrite a captured random subdocument id during replacement', async function () {
      await createSchema([
        { '@type': 'Class', '@id': 'RCaptureSub', '@subdocument': [], '@key': { '@type': 'Random' }, x: 'xsd:string' },
        { '@type': 'Class', '@id': 'LCaptureParent', '@key': { '@type': 'Lexical', '@fields': ['k'] }, k: 'xsd:string', sub: { '@type': 'Optional', '@class': 'RCaptureSub' }, alias: { '@type': 'Optional', '@class': 'RCaptureSub' } },
      ])
      const instance = { '@type': 'LCaptureParent', k: 'one', sub: { '@type': 'RCaptureSub', '@capture': 'child', x: 'a' }, alias: { '@ref': 'child' } }
      await document.insert(agent, { instance })
      const inserted = await document.get(agent, { query: { type: 'LCaptureParent', as_list: true } })
      const id = inserted.body[0]['@id']

      await document.replace(agent, { instance: { '@id': id, ...instance } })

      const result = await document.get(agent, { query: { type: 'LCaptureParent', as_list: true } })
      expect(result.body).to.have.lengthOf(1)
      expect(result.body[0].sub.x).to.equal('a')
      expect(result.body[0].alias.x).to.equal('a')
    })

    it('treats an identical repeat insert with a list as a no-op', async function () {
      await createSchema([
        { '@type': 'Class', '@id': 'RListSub', '@subdocument': [], '@key': { '@type': 'Random' }, items: { '@type': 'List', '@class': 'xsd:string' } },
        { '@type': 'Class', '@id': 'VHListParent', '@key': { '@type': 'ValueHash' }, sub: { '@type': 'Optional', '@class': 'RListSub' } },
      ])
      const instance = { '@type': 'VHListParent', sub: { '@type': 'RListSub', items: ['a', 'b'] } }

      await document.insert(agent, { instance })
      const inserted = await document.get(agent, { query: { type: 'VHListParent', as_list: true } })
      const commitsBefore = await documentHistoryLength(agent, dbName, inserted.body[0]['@id'])
      await document.insert(agent, { instance })
      const commitsAfter = await documentHistoryLength(agent, dbName, inserted.body[0]['@id'])

      expect(commitsAfter).to.equal(commitsBefore)
      const result = await document.get(agent, { query: { type: 'VHListParent', as_list: true } })
      expect(result.body).to.have.lengthOf(1)
      expect(result.body[0].sub.items).to.deep.equal(['a', 'b'])
    })

    it('replaces a random subdocument containing a JSON array', async function () {
      await createSchema([
        { '@type': 'Class', '@id': 'RJsonSub', '@subdocument': [], '@key': { '@type': 'Random' }, data: 'sys:JSON' },
        { '@type': 'Class', '@id': 'LJsonParent', '@key': { '@type': 'Lexical', '@fields': ['k'] }, k: 'xsd:string', sub: { '@type': 'Optional', '@class': 'RJsonSub' } },
      ])
      const instance = { '@type': 'LJsonParent', k: 'one', sub: { '@type': 'RJsonSub', data: ['a', 'b'] } }
      await document.insert(agent, { instance })
      const inserted = await document.get(agent, { query: { type: 'LJsonParent', as_list: true } })
      const id = inserted.body[0]['@id']

      await document.replace(agent, { instance: { '@id': id, ...instance } })

      const result = await document.get(agent, { query: { type: 'LJsonParent', as_list: true } })
      expect(result.body[0].sub.data).to.deep.equal(['a', 'b'])
    })

    it('keeps a shared subdocument list intact during replacement', async function () {
      await createSchema([
        { '@type': 'Class', '@id': 'RSharedListChild', '@subdocument': [], '@key': { '@type': 'Random' }, items: { '@type': 'List', '@class': 'xsd:string' } },
        { '@type': 'Class', '@id': 'VHListGroup', '@subdocument': [], '@key': { '@type': 'ValueHash' }, children: { '@type': 'Set', '@class': 'RSharedListChild' } },
        { '@type': 'Class', '@id': 'VPListGroup', '@key': { '@type': 'Lexical', '@fields': ['k'] }, k: 'xsd:string', sub: { '@type': 'Optional', '@class': 'VHListGroup' } },
      ])
      const group = { '@type': 'VHListGroup', children: [{ '@type': 'RSharedListChild', items: ['a', 'b'] }] }
      await document.insert(agent, { instance: { '@type': 'VPListGroup', k: 'one', sub: group } })
      const inserted = await document.get(agent, { query: { id: 'VPListGroup/one' } })
      const groupId = inserted.body.sub['@id']
      await document.insert(agent, { instance: { '@type': 'VPListGroup', k: 'two', sub: { '@type': '@id', '@id': groupId } } })

      await document.replace(agent, { instance: { '@id': 'VPListGroup/one', '@type': 'VPListGroup', k: 'one', sub: group } })

      const result = await document.get(agent, { query: { type: 'VPListGroup', as_list: true } })
      expect(result.body[0].sub.children).to.have.lengthOf(1)
      expect(result.body[0].sub.children[0].items).to.deep.equal(['a', 'b'])
    })

    it('does not rewrite a nested captured random subdocument id during replacement', async function () {
      await createSchema([
        { '@type': 'Class', '@id': 'RInnerCaptureSub', '@subdocument': [], '@key': { '@type': 'Random' }, x: 'xsd:string' },
        { '@type': 'Class', '@id': 'ROuterCaptureSub', '@subdocument': [], '@key': { '@type': 'Random' }, inner: { '@type': 'Optional', '@class': 'RInnerCaptureSub' } },
        { '@type': 'Class', '@id': 'LNestedCaptureParent', '@key': { '@type': 'Lexical', '@fields': ['k'] }, k: 'xsd:string', sub: { '@type': 'Optional', '@class': 'ROuterCaptureSub' }, alias: { '@type': 'Optional', '@class': 'RInnerCaptureSub' } },
      ])
      const instance = { '@type': 'LNestedCaptureParent', k: 'one', sub: { '@type': 'ROuterCaptureSub', inner: { '@type': 'RInnerCaptureSub', '@capture': 'inner', x: 'a' } }, alias: { '@ref': 'inner' } }
      await document.insert(agent, { instance })
      const inserted = await document.get(agent, { query: { type: 'LNestedCaptureParent', as_list: true } })
      const id = inserted.body[0]['@id']

      await document.replace(agent, { instance: { '@id': id, ...instance } })

      const result = await document.get(agent, { query: { type: 'LNestedCaptureParent', as_list: true } })
      expect(result.body[0].sub.inner.x).to.equal('a')
      expect(result.body[0].alias.x).to.equal('a')
      expect(result.body[0].alias['@id']).to.equal(result.body[0].sub.inner['@id'])
    })

    it('replaces a referenced document without dropping its random child', async function () {
      await createSchema([
        { '@type': 'Class', '@id': 'RRefChild', '@subdocument': [], '@key': { '@type': 'Random' }, x: 'xsd:string' },
        { '@type': 'Class', '@id': 'LReferencedRoot', '@key': { '@type': 'Lexical', '@fields': ['k'] }, k: 'xsd:string', sub: { '@type': 'Optional', '@class': 'RRefChild' } },
        { '@type': 'Class', '@id': 'LReferrer', '@key': { '@type': 'Lexical', '@fields': ['k'] }, k: 'xsd:string', target: { '@type': 'Optional', '@class': 'LReferencedRoot' } },
      ])
      const instance = { '@type': 'LReferencedRoot', k: 'one', sub: { '@type': 'RRefChild', x: 'a' } }
      await document.insert(agent, { instance })
      await document.insert(agent, { instance: { '@type': 'LReferrer', k: 'ref', target: { '@type': '@id', '@id': 'LReferencedRoot/one' } } })

      await document.replace(agent, { instance: { '@id': 'LReferencedRoot/one', ...instance } })

      const result = await document.get(agent, { query: { id: 'LReferencedRoot/one' } })
      expect(result.body.sub.x).to.equal('a')
    })

    it('rebuilds shared subdocuments during a full replacement import', async function () {
      await createSchema([
        { '@type': 'Class', '@id': 'RFullSharedChild', '@subdocument': [], '@key': { '@type': 'Random' }, x: 'xsd:string' },
        { '@type': 'Class', '@id': 'VHFullGroup', '@subdocument': [], '@key': { '@type': 'ValueHash' }, children: { '@type': 'Set', '@class': 'RFullSharedChild' } },
        { '@type': 'Class', '@id': 'VPFullGroup', '@key': { '@type': 'Lexical', '@fields': ['k'] }, k: 'xsd:string', sub: { '@type': 'Optional', '@class': 'VHFullGroup' } },
      ])
      const group = { '@type': 'VHFullGroup', children: [{ '@type': 'RFullSharedChild', x: 'a' }] }
      await document.insert(agent, { instance: { '@type': 'VPFullGroup', k: 'one', sub: group } })
      const inserted = await document.get(agent, { query: { id: 'VPFullGroup/one' } })
      const groupId = inserted.body.sub['@id']

      await document.insert(agent, {
        instance: [
          { '@type': 'VPFullGroup', k: 'one', sub: group },
          { '@type': 'VPFullGroup', k: 'two', sub: { '@type': '@id', '@id': groupId } },
        ],
        fullReplace: true,
      })

      const result = await document.get(agent, { query: { type: 'VPFullGroup', as_list: true } })
      expect(result.body).to.have.lengthOf(2)
      expect(result.body[0].sub.children).to.have.lengthOf(1)
      expect(result.body[1].sub.children).to.have.lengthOf(1)
    })

    it('does not treat capture keys in JSON data as document captures', async function () {
      await createSchema([
        { '@type': 'Class', '@id': 'RJsonCaptureSub', '@subdocument': [], '@key': { '@type': 'Random' }, data: 'sys:JSON' },
        { '@type': 'Class', '@id': 'LJsonCaptureParent', '@key': { '@type': 'ValueHash' }, sub: { '@type': 'Set', '@class': 'RJsonCaptureSub' } },
      ])
      const instance = { '@type': 'LJsonCaptureParent', sub: [{ '@type': 'RJsonCaptureSub', data: { items: [{ '@capture': 'data', x: 'a' }] } }] }
      await document.insert(agent, { instance })

      await document.insert(agent, { instance })

      const result = await document.get(agent, { query: { type: 'LJsonCaptureParent' } })
      expect(result.body.sub).to.have.lengthOf(1)
    })

    it('treats an identical repeat insert with a typed literal as a no-op', async function () {
      await createSchema([
        { '@type': 'Class', '@id': 'RTypedSub', '@subdocument': [], '@key': { '@type': 'Random' }, n: 'xsd:integer' },
        { '@type': 'Class', '@id': 'VHTypedParent', '@key': { '@type': 'ValueHash' }, sub: { '@type': 'Optional', '@class': 'RTypedSub' } },
      ])
      const instance = { '@type': 'VHTypedParent', sub: { '@type': 'RTypedSub', n: '1' } }

      await document.insert(agent, { instance })
      const inserted = await document.get(agent, { query: { type: 'VHTypedParent', as_list: true } })
      const commitsBefore = await documentHistoryLength(agent, dbName, inserted.body[0]['@id'])
      await document.insert(agent, { instance })
      const commitsAfter = await documentHistoryLength(agent, dbName, inserted.body[0]['@id'])

      expect(commitsAfter).to.equal(commitsBefore)
    })

    it('keeps an unchanged full replacement import intact', async function () {
      await createSchema(randomSubSchema)
      const instance = { '@type': 'VHR', sub: { '@type': 'RSub', x: 'a' } }
      await document.insert(agent, { instance })
      const inserted = await document.get(agent, { query: { type: 'VHR', as_list: true } })
      const childId = inserted.body[0].sub['@id']

      await document.insert(agent, { instance, fullReplace: true })

      const result = await document.get(agent, { query: { type: 'VHR', as_list: true } })
      expect(result.body).to.have.lengthOf(1)
      expect(result.body[0].sub['@id']).to.equal(childId)
      expect(result.body[0].sub.x).to.equal('a')
    })

    it('does not duplicate random children in a shared subdocument during replacement', async function () {
      await createSchema([
        { '@type': 'Class', '@id': 'RSharedChild', '@subdocument': [], '@key': { '@type': 'Random' }, x: 'xsd:string' },
        { '@type': 'Class', '@id': 'VHGroup', '@subdocument': [], '@key': { '@type': 'ValueHash' }, children: { '@type': 'Set', '@class': 'RSharedChild' } },
        { '@type': 'Class', '@id': 'VPGroup', '@key': { '@type': 'Lexical', '@fields': ['k'] }, k: 'xsd:string', sub: { '@type': 'Optional', '@class': 'VHGroup' } },
      ])
      const group = { '@type': 'VHGroup', children: [{ '@type': 'RSharedChild', x: 'a' }] }
      await document.insert(agent, { instance: { '@type': 'VPGroup', k: 'one', sub: group } })
      const inserted = await document.get(agent, { query: { id: 'VPGroup/one' } })
      const groupId = inserted.body.sub['@id']
      expect(inserted.body.sub.children).to.have.lengthOf(1)
      await document.insert(agent, { instance: { '@type': 'VPGroup', k: 'two', sub: { '@type': '@id', '@id': groupId } } })

      await document.replace(agent, { instance: { '@id': 'VPGroup/one', '@type': 'VPGroup', k: 'one', sub: group } })

      const result = await document.get(agent, { query: { type: 'VPGroup', as_list: true } })
      expect(result.body).to.have.lengthOf(2)
      expect(result.body[0].sub.children).to.have.lengthOf(1)
      expect(result.body[1].sub.children).to.have.lengthOf(1)
    })

    it('keeps deterministic ValueHash subdocument repeat inserts as no-ops', async function () {
      await createSchema([
        { '@type': 'Class', '@id': 'VHSub', '@subdocument': [], '@key': { '@type': 'ValueHash' }, x: 'xsd:string' },
        { '@type': 'Class', '@id': 'VHD', '@key': { '@type': 'ValueHash' }, sub: { '@type': 'Optional', '@class': 'VHSub' } },
      ])
      const instance = { '@type': 'VHD', sub: { '@type': 'VHSub', x: 'a' } }

      const firstInsert = await document.insert(agent, { instance })
      const inserted = await document.get(agent, { query: { type: 'VHD', as_list: true } })
      const commitsBefore = await documentHistoryLength(agent, dbName, inserted.body[0]['@id'])
      const secondInsert = await document.insert(agent, { instance })
      const commitsAfter = await documentHistoryLength(agent, dbName, inserted.body[0]['@id'])

      expect(secondInsert.headers[DATA_VERSION_HEADER]).to.equal(firstInsert.headers[DATA_VERSION_HEADER])
      expect(commitsAfter).to.equal(commitsBefore)
      const result = await document.get(agent, { query: { type: 'VHD', as_list: true } })
      expect(result.body).to.have.lengthOf(1)
      expect(result.body[0].sub.x).to.equal('a')
    })
  })

  describe('shared valuehash subdocument removal', function () {
    const sharedSchema = [
      { '@type': 'Class', '@id': 'VHSub', '@subdocument': [], '@key': { '@type': 'ValueHash' }, name: 'xsd:string' },
      { '@type': 'Class', '@id': 'VP', '@key': { '@type': 'Lexical', '@fields': ['k'] }, k: 'xsd:string', sub: { '@type': 'Optional', '@class': 'VHSub' } },
    ]
    const sharedInstance = [
      { '@type': 'VP', k: 'one', sub: { '@type': 'VHSub', name: 'shared' } },
      { '@type': 'VP', k: 'two', sub: { '@type': 'VHSub', name: 'shared' } },
    ]

    async function insertSharedParents () {
      await createSchema(sharedSchema)
      await document.insert(agent, { instance: sharedInstance, merge_repeats: true })
      const result = await document.get(agent, { query: { type: 'VP', as_list: true } })
      expect(result.body).to.have.lengthOf(2)
      expect(result.body[0].sub['@id']).to.equal(result.body[1].sub['@id'])
      return result.body[0].sub['@id']
    }

    it('deletes one sharing parent and keeps the subdocument for the survivor', async function () {
      await insertSharedParents()

      await document.delete(agent, { query: { id: 'VP/one' } })

      const survivor = await document.get(agent, { query: { id: 'VP/two' } })
      expect(survivor.body.sub.name).to.equal('shared')
    })

    it('updates one sharing parent to drop the reference and keeps the subdocument for the survivor', async function () {
      await insertSharedParents()

      await document.replace(agent, { instance: { '@id': 'VP/one', '@type': 'VP', k: 'one' } })

      const survivor = await document.get(agent, { query: { id: 'VP/two' } })
      expect(survivor.body.sub.name).to.equal('shared')
    })

    it('removes the shared subdocument when its last reference disappears', async function () {
      const childId = await insertSharedParents()
      const childFragment = childId.split('/').pop()

      await document.delete(agent, { query: { id: 'VP/one' } })
      await document.delete(agent, { query: { id: 'VP/two' } })

      expect(await triplesContaining(agent, childFragment)).to.have.lengthOf(0)
    })

    it('removes the shared subdocument when all sharers are deleted in one transaction', async function () {
      const childId = await insertSharedParents()
      const childFragment = childId.split('/').pop()

      await document.delete(agent, { body: ['VP/one', 'VP/two'] })

      expect(await triplesContaining(agent, childFragment)).to.have.lengthOf(0)
    })

    it('removes the shared subdocument when all sharers are deleted by type', async function () {
      const childId = await insertSharedParents()
      const childFragment = childId.split('/').pop()

      await document.delete(agent, { queryString: 'type=VP&author=default_author&message=default_message' })

      expect(await triplesContaining(agent, childFragment)).to.have.lengthOf(0)
    })

    it('still cascades into an exclusively owned valuehash subdocument', async function () {
      await createSchema(sharedSchema)
      await document.insert(agent, { instance: { '@type': 'VP', k: 'one', sub: { '@type': 'VHSub', name: 'exclusive' } } })
      const inserted = await document.get(agent, { query: { id: 'VP/one' } })
      const childFragment = inserted.body.sub['@id'].split('/').pop()

      await document.delete(agent, { query: { id: 'VP/one' } })

      expect(await triplesContaining(agent, childFragment)).to.have.lengthOf(0)
    })

    it('reaps the shared subdocument when references are removed by triple-level WOQL', async function () {
      const childId = await insertSharedParents()
      const childFragment = childId.split('/').pop()

      await woql.post(agent, {
        '@type': 'And',
        and: ['VP/one', 'VP/two'].map((parent) => ({
          '@type': 'DeleteTriple',
          subject: { '@type': 'NodeValue', node: parent },
          predicate: { '@type': 'NodeValue', node: 'sub' },
          object: { '@type': 'Value', node: childId },
        })),
      })

      expect(await triplesContaining(agent, childFragment)).to.have.lengthOf(0)
    })
  })

  describe('valuehash keys and inheritance', function () {
    // Keys are not inherited: a subclass that does not redeclare @key is
    // randomly keyed even when its superclass is keyed by ValueHash. These
    // tests pin that semantics, because the orphan cascade membership relies
    // on direct key detection matching id generation.
    const inheritSchema = [
      { '@type': 'Class', '@id': 'VHBase', '@subdocument': [], '@key': { '@type': 'ValueHash' }, name: 'xsd:string' },
      { '@type': 'Class', '@id': 'VHKeyed', '@inherits': 'VHBase', '@key': { '@type': 'ValueHash' } },
      { '@type': 'Class', '@id': 'VHPlain', '@inherits': 'VHBase' },
      {
        '@type': 'Class',
        '@id': 'HP',
        '@key': { '@type': 'Lexical', '@fields': ['k'] },
        k: 'xsd:string',
        keyed_sub: { '@type': 'Optional', '@class': 'VHKeyed' },
        plain_sub: { '@type': 'Optional', '@class': 'VHPlain' },
      },
    ]

    async function insertInheritedParents (property, type) {
      await createSchema(inheritSchema)
      await document.insert(agent, {
        instance: [
          { '@type': 'HP', k: 'one', [property]: { '@type': type, name: 'same' } },
          { '@type': 'HP', k: 'two', [property]: { '@type': type, name: 'same' } },
        ],
        merge_repeats: true,
      })
      const result = await document.get(agent, { query: { type: 'HP', as_list: true } })
      expect(result.body).to.have.lengthOf(2)
      return result.body.map((doc) => doc[property]['@id'])
    }

    it('shares one node for a subclass that redeclares a ValueHash key', async function () {
      const [oneId, twoId] = await insertInheritedParents('keyed_sub', 'VHKeyed')

      expect(oneId).to.equal(twoId)
    })

    it('does not share nodes for a subclass that does not redeclare a ValueHash key', async function () {
      const [oneId, twoId] = await insertInheritedParents('plain_sub', 'VHPlain')

      expect(oneId).to.not.equal(twoId)
    })
  })
})
