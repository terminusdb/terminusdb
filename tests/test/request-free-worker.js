const http = require('http')
const { expect } = require('chai')
const { Agent, db, util } = require('../lib')

// A request must go to a free worker and never wait behind a busy one.
//
// One worker is kept busy for certain: it clones from a remote that this
// test plays itself, and that holds back its answer. Then ordinary
// requests are sent one at a time, more than there are workers. All of
// them must be answered while the clone still waits. When requests were
// handed to the workers in turn, the request that came round to the busy
// worker waited until the clone had ended.
describe('request-free-worker', function () {
  const requests = 100
  let agent
  let remote
  let held
  let remoteCalled

  before(async function () {
    agent = new Agent().auth()
    await db.create(agent)
    held = []
    remoteCalled = new Promise((resolve) => {
      remote = http.createServer((request, response) => {
        held.push(response)
        resolve()
      })
    })
    await new Promise((resolve) => remote.listen(0, '127.0.0.1', resolve))
  })

  after(async function () {
    remote.closeAllConnections()
    await new Promise((resolve) => remote.close(resolve))
    await db.delete(agent)
  })

  it('answers every request while one worker is busy', async function () {
    const clone = agent.post(`/api/clone/${agent.orgName}/clone-${util.randomString()}`)
      .set('Authorization-Remote', 'Basic ' + Buffer.from('any:any').toString('base64'))
      .send({
        comment: 'A clone from a remote that does not answer yet',
        label: 'clone',
        remote_url: `http://127.0.0.1:${remote.address().port}/admin/any`,
      })
      .ok(() => true)
      .then((r) => r.status)
    await Promise.race([
      remoteCalled,
      new Promise((_resolve, reject) => {
        const timeout = setTimeout(() => reject(new Error('clone did not call the remote')), 10000)
        timeout.unref()
      }),
    ])

    const unanswered = []
    for (let i = 1; i <= requests; i++) {
      try {
        const r = await agent.get(`/api/db/${agent.orgName}/${agent.dbName}`).timeout({ deadline: 3000 })
        expect(r.status).to.equal(200)
      } catch (error) {
        unanswered.push(i)
      }
    }
    // The worker was busy the whole time: the remote has not answered.
    expect(held.every((response) => !response.writableEnded)).to.equal(true)

    for (const response of held) {
      response.statusCode = 404
      response.end()
    }
    expect(await clone).to.be.within(400, 599)
    expect(unanswered, 'the numbers of the requests that got no answer').to.deep.equal([])
  })
})
