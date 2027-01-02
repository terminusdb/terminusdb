const http = require('http')
const { expect } = require('chai')
const { Agent, db, document, util } = require('../lib')

describe('answer-without-delay', function () {
  const requests = 20
  let agent
  let connection

  before(async function () {
    agent = new Agent().auth()
    connection = new http.Agent({ keepAlive: true, maxSockets: 1 })
    await db.create(agent)
    const schema = { '@type': 'Class', '@id': util.randomString(), '@key': { '@type': 'Lexical', '@fields': ['name'] }, name: 'xsd:string' }
    await document.insert(agent, { schema })
    await document.insert(agent, { instance: { '@type': schema['@id'], name: 'one' } })
  })

  after(async function () {
    connection.destroy()
    await db.delete(agent)
  })

  // How long after its first part an answer is complete, in ms.
  function read (path) {
    return new Promise((resolve, reject) => {
      const headers = { Authorization: 'Basic ' + Buffer.from(`${agent.user}:${agent.password}`).toString('base64') }
      http.get(agent.baseUrl + path, { agent: connection, headers }, (response) => {
        const start = process.hrtime.bigint()
        response.resume()
        response.on('error', reject)
        response.on('end', () => resolve({
          status: response.statusCode,
          encoding: response.headers['transfer-encoding'],
          rest: Number(process.hrtime.bigint() - start) / 1e6,
        }))
      }).on('error', reject)
    })
  }

  it('ends an answer in chunks right after its last document', async function () {
    const rests = []
    for (let i = 0; i < requests; i++) {
      const answer = await read(`/api/document/${agent.orgName}/${agent.dbName}`)
      expect(answer.status).to.equal(200)
      expect(answer.encoding).to.equal('chunked')
      rests.push(answer.rest)
    }
    // An end that waits for the client comes 40 ms late in nearly every answer.
    // A busy machine delays some of them.
    rests.sort((a, b) => a - b)
    expect(rests[requests / 2], `ms after the first part: ${rests}`).to.be.below(20)
  })
})
