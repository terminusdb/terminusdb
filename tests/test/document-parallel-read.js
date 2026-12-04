const { expect } = require('chai')
const { once } = require('events')
const http = require('http')
const https = require('https')
const { Agent, api, db, document, util } = require('../lib')

const documentCount = 1000
const payloadSize = 20 * 1024
const chunkSize = 100
const smallReadTimeoutMs = 15000

function delay (ms) {
  return new Promise(resolve => setTimeout(resolve, ms))
}

function requestHeaders (agent) {
  if (process.env.TERMINUSDB_ACCESS_TOKEN) {
    return { Authorization: `Bearer ${process.env.TERMINUSDB_ACCESS_TOKEN}` }
  }
  if (process.env.TERMINUSDB_INSECURE_USER_HEADER) {
    return { [process.env.TERMINUSDB_INSECURE_USER_HEADER]: agent.user }
  }
  return { Authorization: util.authorizationHeader(agent) }
}

function requestOptions (agent, query) {
  const base = new URL(agent.baseUrl)
  const transport = base.protocol === 'https:' ? https : http
  const params = new URLSearchParams(query)
  return {
    transport,
    options: {
      hostname: base.hostname,
      port: base.port || (base.protocol === 'https:' ? 443 : 80),
      path: `${api.path.document(agent)}?${params}`,
      method: 'GET',
      headers: requestHeaders(agent),
    },
  }
}

function openDocumentStream (agent, query) {
  const { transport, options } = requestOptions(agent, query)
  return new Promise((resolve, reject) => {
    const req = transport.request(options, (res) => {
      resolve({ req, res })
    })
    req.on('error', reject)
    req.end()
  })
}

function readDocument (agent, query) {
  const { transport, options } = requestOptions(agent, query)
  return new Promise((resolve, reject) => {
    const req = transport.request(options, (res) => {
      const chunks = []
      res.on('data', chunk => chunks.push(chunk))
      res.on('end', () => {
        resolve({ status: res.statusCode, body: Buffer.concat(chunks).toString() })
      })
      res.on('error', reject)
    })
    req.on('error', reject)
    req.setTimeout(smallReadTimeoutMs, () => req.destroy(new Error('small document read timed out')))
    req.end()
  })
}

async function waitForStreamStart (res) {
  await Promise.race([
    once(res, 'readable'),
    delay(smallReadTimeoutMs).then(() => {
      throw new Error('whole-document stream did not start')
    }),
  ])
  res.pause()
}

async function drain (res) {
  res.resume()
  await Promise.race([
    once(res, 'end'),
    delay(smallReadTimeoutMs).then(() => {
      res.destroy()
    }),
  ])
}

describe('document-parallel-read', function () {
  let agent

  before(async function () {
    agent = new Agent().auth()
    await db.create(agent)
    const schema = [
      util.defaultContext,
      {
        '@type': 'Class',
        '@id': 'StreamItem',
        '@key': { '@type': 'Lexical', '@fields': ['label'] },
        label: 'xsd:string',
        payload: 'xsd:string',
      },
    ]
    await document.insert(agent, { schema, fullReplace: true })

    for (let offset = 0; offset < documentCount; offset += chunkSize) {
      const instance = []
      for (let i = offset; i < Math.min(offset + chunkSize, documentCount); i++) {
        instance.push({
          '@type': 'StreamItem',
          label: `item-${i}`,
          payload: `${i}-${'x'.repeat(payloadSize)}`,
        })
      }
      await document.insert(agent, { instance })
    }
  })

  after(async function () {
    await db.delete(agent)
  })

  it('serves a small typed read while a whole typed stream is paused', async function () {
    const stream = await openDocumentStream(agent, {
      graph_type: 'instance',
      type: 'StreamItem',
      as_list: 'true',
    })

    try {
      await waitForStreamStart(stream.res)
      await delay(250)

      const small = await readDocument(agent, {
        graph_type: 'instance',
        type: 'StreamItem',
        count: '1',
        as_list: 'true',
      })
      expect(small.status).to.equal(200)
      expect(JSON.parse(small.body)).to.have.length(1)
    } finally {
      await drain(stream.res)
    }
  })
})
