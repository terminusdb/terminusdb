const { expect } = require('chai')
const { Agent, api, db, document } = require('../lib')

// The check of the links that a commit adds asks what each added value is. A
// literal was looked up as a subject for that, which is slow in the store once
// the data product has older layers. The set below took 6 seconds, and takes
// less than half a second.
describe('literal-kind-lookup', function () {
  let agent
  const strings = Array.from({ length: 8000 }, (_, index) => `i${index}`)
  const holder = (name, property, values) => ({ '@type': 'Holder', name, list: [], set: [], array: [], [property]: values })
  const send = (method, doc) => agent[method](api.path.document(agent)).query({ author: 'a', message: 'm' }).send(doc)

  async function takesInTime (property) {
    const start = Date.now()
    const r = await send('post', holder(property, property, strings))
    const time = Date.now() - start
    expect(r.status, r.text).to.equal(200)
    expect(time, `${time} ms`).to.be.below(3000)
    const stored = (await document.get(agent, { query: { id: `Holder/${property}` } })).body
    expect(stored[property]).to.have.lengthOf(strings.length)
  }

  before(async function () {
    agent = new Agent().auth()
    await db.create(agent)
    await document.insert(agent, {
      schema: {
        '@type': 'Class',
        '@id': 'Holder',
        '@key': { '@type': 'Lexical', '@fields': ['name'] },
        name: 'xsd:string',
        list: { '@type': 'List', '@class': 'xsd:string' },
        set: { '@type': 'Set', '@class': 'xsd:string' },
        array: { '@type': 'Array', '@class': 'xsd:string' },
      },
    })
    // Three layers that hold the same strings: written, replaced and deleted.
    expect((await send('post', holder('first', 'list', strings))).status).to.equal(200)
    expect((await send('put', holder('first', 'list', [...strings, 'more']))).status).to.equal(200)
    await document.delete(agent, { query: { id: 'Holder/first' } })
  })

  after(async function () {
    await db.delete(agent)
  })

  it('takes a set of strings that older layers hold', async function () {
    await takesInTime('set')
  })

  it('takes an array of strings that older layers hold', async function () {
    await takesInTime('array')
  })
})
