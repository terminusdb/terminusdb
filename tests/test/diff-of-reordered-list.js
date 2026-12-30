const { expect } = require('chai')
const { Agent, api, branch, db, document, util } = require('../lib')

// A diff that the server gives must apply to the document that it starts from.
describe('diff-of-reordered-list', function () {
  let agent
  let path

  const lists = [
    { from: ['a', 'b', 'c'], to: ['c', 'b', 'a'] },
    { from: ['a', 'b', 'c', 'd'], to: ['d', 'b', 'c', 'a'] },
    { from: ['x', 'a', 'y'], to: ['x', 'b', 'z'] },
  ]

  before(async function () {
    agent = new Agent().auth()
    path = `${agent.orgName}/${agent.dbName}`
    await db.create(agent)
    await document.insert(agent, {
      schema: { '@id': 'Thing', '@type': 'Class', list: { '@type': 'List', '@class': 'xsd:string' } },
    })
  })

  after(async function () {
    await db.delete(agent)
  })

  const newId = () => 'Thing/' + util.randomString()
  const thing = (id, list) => ({ '@id': id, '@type': 'Thing', list })
  const read = async (id) => (await document.get(agent, { query: { id } })).body
  const head = async (name) => (await agent.get(`/api/log/${path}/local/branch/${name}`)).body[0].identifier

  async function diff (before, after) {
    const r = await agent.post('/api/diff').send({ before, after })
    expect(r.status, r.text).to.equal(200)
    return r.body
  }

  for (const { from, to } of lists) {
    const name = `${from.join('')} to ${to.join('')}`

    it(`patches a document with the diff from ${name}`, async function () {
      const id = newId()
      const [before, after] = [thing(id, from), thing(id, to)]
      const r = await agent.post('/api/patch').send({ before, patch: await diff(before, after) })
      expect(r.status, r.text).to.equal(200)
      expect(r.body).to.deep.equal(after)
    })

    it(`patches a stored document with the diff from ${name}`, async function () {
      const id = newId()
      const [before, after] = [thing(id, from), thing(id, to)]
      await document.insert(agent, { instance: before })
      const r = await agent.post(`/api/patch/${path}`).send({ patch: await diff(before, after), author: 'a', message: 'm' })
      expect(r.status, r.text).to.equal(200)
      expect(await read(id)).to.deep.equal(after)
    })

    it(`merges a branch that alone changed the list from ${name}`, async function () {
      const id = newId()
      await document.insert(agent, { instance: thing(id, from) })
      const source = util.randomString()
      await branch.create(agent, source, { origin: api.path.branchOrigin(agent) })
      const start = await head(source)
      await document.replace(agent, { path: `${api.path.document(agent)}/local/branch/${source}`, instance: thing(id, to) })
      const r = await agent.post(`/api/apply/${path}`).send({
        before_commit: start,
        after_commit: await head(source),
        commit_info: { author: 'a', message: 'm' },
      })
      expect(r.status, r.text).to.equal(200)
      expect(await read(id)).to.deep.equal(thing(id, to))
    })
  }
})
