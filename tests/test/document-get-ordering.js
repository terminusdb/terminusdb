const { expect } = require('chai')
const { Agent, db, document } = require('../lib')

// Regression test for https://github.com/terminusdb/terminusdb/issues/2724
//
// 12.0.8 routed schema class enumeration through answer-trie tabling, so read
// order became a hash permutation that shifted with consumption state: paged
// reads missed or duplicated classes. Stability assertions alone cannot catch
// this — a broken server is often stable for minutes at a time — so the schema
// test pins the contract itself: one commit reads in one deterministic order,
// lexicographic by class IRI, which is what the store yielded in 12.0.7.
describe('document-get-ordering', function () {
  let agent

  const classCount = 40
  const classes = []
  for (let i = 0; i < classCount; i++) {
    classes.push({
      '@id': `Class${i}`,
      '@type': 'Class',
      '@key': { '@type': 'Random' },
      value: 'xsd:string',
    })
  }

  const instances = []
  for (let c = 0; c < 8; c++) {
    for (let i = 0; i < 3; i++) {
      instances.push({ '@type': `Class${c}`, value: `v${c}_${i}` })
    }
  }

  before(async function () {
    agent = new Agent().auth()
    await db.create(agent)
    await document.insert(agent, { schema: classes })
    await document.insert(agent, { instance: instances })
  })

  after(async function () {
    await db.delete(agent)
  })

  async function fullRead (graphType) {
    const r = await document.get(agent, { query: { graph_type: graphType, as_list: true } })
    return r.body.map((doc) => doc['@id'] ?? doc['@type'])
  }

  async function pagedSweep (graphType, count) {
    const total = (await fullRead(graphType)).length
    const tiled = []
    for (let skip = 0; skip < total; skip += count) {
      const r = await document.get(agent, { query: { graph_type: graphType, as_list: true, skip, count } })
      for (const doc of r.body) tiled.push(doc['@id'] ?? doc['@type'])
    }
    return { tiled, total }
  }

  it('schema: full read orders classes lexicographically after @context', async function () {
    const ids = await fullRead('schema')
    const classIds = ids.filter((id) => id !== '@context')
    expect(classIds).to.deep.equal([...classIds].sort())
  })

  for (const graphType of ['schema', 'instance']) {
    it(`${graphType}: repeated full reads return the same order`, async function () {
      const first = await fullRead(graphType)
      for (let i = 0; i < 10; i++) {
        expect(await fullRead(graphType)).to.deep.equal(first)
      }
    })

    it(`${graphType}: concatenated count pages tile the full stream`, async function () {
      const full = await fullRead(graphType)
      for (let sweep = 0; sweep < 3; sweep++) {
        const { tiled, total } = await pagedSweep(graphType, 5)
        expect(tiled.length).to.equal(total)
        expect(tiled).to.deep.equal(full)
      }
    })
  }
})
