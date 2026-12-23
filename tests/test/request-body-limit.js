const { expect } = require('chai')
const { spawn } = require('node:child_process')
const fs = require('node:fs')
const http = require('node:http')
const net = require('node:net')
const os = require('node:os')
const path = require('node:path')
const zlib = require('node:zlib')
const { util } = require('../lib')

const SKIP_REQUEST_BODY_LIMIT_TESTS =
  process.env.SKIP_REQUEST_BODY_LIMIT_TESTS === 'true' ||
  !!process.env.TERMINUSDB_DOCKER_CONTAINER

const CAP = 1200000
const PASSWORD = 'root'

function getFreePort () {
  return new Promise((resolve, reject) => {
    const server = net.createServer()
    server.once('error', reject)
    server.listen(0, '127.0.0.1', () => {
      const { port } = server.address()
      server.close(() => resolve(port))
    })
  })
}

function waitForServer (port, timeoutMs = 30000) {
  const deadline = Date.now() + timeoutMs
  return new Promise((resolve, reject) => {
    function poll () {
      const request = http.get(`http://127.0.0.1:${port}/api/ok`, (response) => {
        response.resume()
        if (response.statusCode === 200) {
          resolve()
        } else {
          retry()
        }
      })
      request.on('error', retry)
      request.setTimeout(1000, () => {
        request.destroy()
        retry()
      })
    }

    function retry () {
      if (Date.now() > deadline) {
        reject(new Error('server did not start in time'))
      } else {
        setTimeout(poll, 100)
      }
    }

    poll()
  })
}

function paddedJsonBody (prefix, suffix, byteLength) {
  const paddingLength = byteLength - Buffer.byteLength(prefix) - Buffer.byteLength(suffix)
  if (paddingLength < 0) throw new Error('requested body is too small')
  return Buffer.from(prefix + 'x'.repeat(paddingLength) + suffix)
}

function dbCreateBody (byteLength) {
  return paddedJsonBody('{"comment":"","label":"limit","padding":"', '"}', byteLength)
}

function woqlBody (byteLength) {
  return paddedJsonBody('{"commit_info":{"author":"a","message":"m"},"optimize":true,"query":{"@type":"Equals","left":{"@type":"True"},"right":{"@type":"True"}},"padding":"', '"}', byteLength)
}

function graphqlBody (byteLength) {
  return paddedJsonBody('{"query":"{ __typename } #', '"}', byteLength)
}

function subscriptionBody (byteLength) {
  return paddedJsonBody('{"query":"subscription { __typename } #', '"}', byteLength)
}

function postBody (port, requestPath, body, options = {}) {
  const headers = {
    Authorization: 'Basic ' + Buffer.from(`admin:${PASSWORD}`).toString('base64'),
    'Content-Type': 'application/json',
    ...options.headers,
  }
  if (!options.chunked) headers['Content-Length'] = body.length

  return new Promise((resolve, reject) => {
    const request = http.request({
      hostname: '127.0.0.1',
      port,
      path: requestPath,
      method: 'POST',
      headers,
    }, (response) => {
      const chunks = []
      response.on('data', chunk => chunks.push(chunk))
      response.on('end', () => {
        const text = Buffer.concat(chunks).toString()
        let json = null
        try { json = JSON.parse(text) } catch (e) { }
        resolve({ status: response.statusCode, json, text })
      })
    })
    request.on('error', reject)
    request.setTimeout(10000, () => request.destroy(new Error('request timeout')))
    request.write(body)
    request.end()
  })
}

/**
 * Sends most of a body, waits for the answer, and then sends the rest. Closing
 * the connection too early resets it, which shows as an error here.
 */
function postBodyPastTheAnswer (port, requestPath, body) {
  const head = [
    `POST ${requestPath} HTTP/1.1`,
    `Host: 127.0.0.1:${port}`,
    'Authorization: Basic ' + Buffer.from(`admin:${PASSWORD}`).toString('base64'),
    'Content-Type: application/json',
    `Content-Length: ${body.length}`,
    'Connection: close',
    '',
    '',
  ].join('\r\n')
  const rest = body.length - 100

  return new Promise((resolve, reject) => {
    const socket = net.connect({ port, host: '127.0.0.1', allowHalfOpen: true })
    let answer = ''
    socket.setTimeout(10000, () => socket.destroy(new Error('request timeout')))
    socket.on('error', reject)
    socket.on('data', chunk => {
      if (answer === '') {
        setTimeout(() => socket.write(body.subarray(rest), () => setTimeout(() => {
          socket.destroy()
          resolve(Number(answer.match(/^HTTP\/1\.1 (\d+)/)[1]))
        }, 100)), 200)
      }
      answer += chunk
    })
    socket.write(head)
    socket.write(body.subarray(0, rest))
  })
}

function expectAccepted (response) {
  expect(response.status, response.text).to.equal(200)
}

function expectPayloadTooLarge (response) {
  expect(response.status, response.text).to.equal(413)
  expect(response.json).to.be.an('object')
  expect(response.json['api:status']).to.equal('api:payload_too_large')
  expect(response.json['api:error']['@type']).to.equal('api:RequestBodyTooLarge')
  expect(response.json['api:error']['api:max_body_size']).to.equal(CAP)
  expect(response.json['api:message']).to.include(String(CAP))
  expect(response.json['api:message']).to.include('TERMINUSDB_MAX_BODY_SIZE')
}

function expectGraphqlPayloadTooLarge (response) {
  expect(response.status, response.text).to.equal(413)
  expect(response.json).to.be.an('object')
  expect(response.json.errors).to.be.an('array').with.lengthOf(1)
  expect(response.json.errors[0].extensions.code).to.equal('PAYLOAD_TOO_LARGE')
  expect(response.json.errors[0].message).to.include(String(CAP))
  expect(response.json.errors[0].message).to.include('TERMINUSDB_MAX_BODY_SIZE')
}

function expectSubscriptionPayloadTooLarge (response) {
  expect(response.status, response.text).to.equal(413)
  expect(response.json).to.be.an('object')
  expect(response.json.errors).to.be.an('array').with.lengthOf(1)
  expect(response.json.errors[0].extensions.code).to.equal('PAYLOAD_TOO_LARGE')
  expect(response.json.errors[0].message).to.include('1048576')
}

describe('Request body limit', function () {
  if (SKIP_REQUEST_BODY_LIMIT_TESTS) {
    // eslint-disable-next-line mocha/no-pending-tests
    it.skip('skipped: requires a local terminusdb binary', function () {})
    return
  }

  this.timeout(90000)

  for (const backend of ['rust', 'swipl']) {
    describe(`${backend} backend`, function () {
      let baseDir
      let port
      let serverProcess

      function serverEnv () {
        const projectRoot = path.resolve(__dirname, '..', '..')
        return {
          ...process.env,
          TERMINUSDB_SERVER_NAME: '127.0.0.1',
          TERMINUSDB_ADMIN_PASS: PASSWORD,
          TERMINUSDB_JWT_ENABLED: 'true',
          TERMINUSDB_ENABLE_OPTIMIZER: '0',
          TERMINUSDB_ADDON_PATH: projectRoot,
          TERMINUSDB_PLUGINS_PATH: path.join(projectRoot, 'plugins'),
          TERMINUSDB_BUILTIN_PLUGINS_PATH: path.join(projectRoot, 'builtin_plugins'),
          TERMINUSDB_SERVER_PORT: String(port),
          TERMINUSDB_SERVER_BACKEND: backend,
          TERMINUSDB_MAX_BODY_SIZE: String(CAP),
          TERMINUSDB_INDEXER_BACKEND: 'none',
          NO_PROXY: '127.0.0.1,localhost',
          no_proxy: '127.0.0.1,localhost',
        }
      }

      before(async function () {
        baseDir = fs.mkdtempSync(path.join(os.tmpdir(), 'tdb-body-limit-'))
        port = await getFreePort()
        const logPath = path.join(baseDir, `${backend}.log`)
        const logFd = fs.openSync(logPath, 'a')
        serverProcess = spawn(util.terminusdbScript(), ['serve', '--memory', PASSWORD], {
          env: serverEnv(),
          stdio: ['ignore', logFd, logFd],
        })
        fs.closeSync(logFd)
        serverProcess.expectedStop = false
        serverProcess.on('exit', (code, signal) => {
          if (!serverProcess.expectedStop) {
            process.stderr.write(`[${backend}] exited unexpectedly code=${code} signal=${signal}\n`)
          }
        })
        await waitForServer(port)
        const setupResponse = await postBody(port, `/api/db/admin/woql-${backend}`, dbCreateBody(256))
        expectAccepted(setupResponse)
      })

      after(async function () {
        if (serverProcess && serverProcess.exitCode === null && serverProcess.signalCode === null) {
          serverProcess.expectedStop = true
          serverProcess.kill('SIGTERM')
          await new Promise(resolve => serverProcess.once('exit', resolve))
        }
        fs.rmSync(baseDir, { recursive: true, force: true })
      })

      it('accepts a body at the configured limit', async function () {
        const dbName = `exact-${backend}`
        const response = await postBody(port, `/api/db/admin/${dbName}`, dbCreateBody(CAP))
        expectAccepted(response)
      })

      it('refuses one byte over the configured limit', async function () {
        const dbName = `over-${backend}`
        const response = await postBody(port, `/api/db/admin/${dbName}`, dbCreateBody(CAP + 1))
        expectPayloadTooLarge(response)
      })

      it('accepts a compressed body at the configured decompressed limit', async function () {
        const dbName = `compressed-exact-${backend}`
        const compressed = zlib.gzipSync(dbCreateBody(CAP))
        const response = await postBody(port, `/api/db/admin/${dbName}`, compressed, {
          headers: { 'Content-Encoding': 'gzip' },
        })
        expectAccepted(response)
      })

      it('accepts a chunked body at the configured limit', async function () {
        const dbName = `chunked-exact-${backend}`
        const response = await postBody(port, `/api/db/admin/${dbName}`, dbCreateBody(CAP), { chunked: true })
        expectAccepted(response)
      })

      it('refuses a chunked body over the configured limit', async function () {
        const dbName = `chunked-${backend}`
        const response = await postBody(port, `/api/db/admin/${dbName}`, dbCreateBody(CAP + 1), { chunked: true })
        expectPayloadTooLarge(response)
      })

      it('accepts a chunked WOQL body at the configured limit', async function () {
        const response = await postBody(port, `/api/woql/admin/woql-${backend}`, woqlBody(CAP), { chunked: true })
        expectAccepted(response)
      })

      it('refuses a chunked WOQL body over the configured limit', async function () {
        const response = await postBody(port, `/api/woql/admin/woql-${backend}`, woqlBody(CAP + 1), { chunked: true })
        expectPayloadTooLarge(response)
      })

      it('accepts a GraphQL body at the configured limit above the subscription ceiling', async function () {
        const response = await postBody(port, `/api/graphql/admin/woql-${backend}`, graphqlBody(CAP))
        expectAccepted(response)
      })

      it('accepts a chunked GraphQL body at the configured limit', async function () {
        const response = await postBody(port, `/api/graphql/admin/woql-${backend}`, graphqlBody(CAP), { chunked: true })
        expectAccepted(response)
      })

      it('refuses a GraphQL body over the configured limit', async function () {
        const response = await postBody(port, `/api/graphql/admin/woql-${backend}`, graphqlBody(CAP + 1))
        expectGraphqlPayloadTooLarge(response)
      })

      it('answers a client that is still sending a refused body', async function () {
        const length = CAP * 2
        expect(await postBodyPastTheAnswer(port, `/api/db/admin/past-${backend}`, dbCreateBody(length))).to.equal(413)
        expect(await postBodyPastTheAnswer(port, `/api/graphql/admin/woql-${backend}`, graphqlBody(length))).to.equal(413)
      })

      if (backend === 'rust') {
        it('accepts a finite GraphQL operation over SSE above the subscription ceiling', async function () {
          const response = await postBody(port, `/api/graphql/admin/woql-${backend}`, graphqlBody(CAP), {
            headers: { Accept: 'text/event-stream' },
          })
          expect(response.status, response.text).to.equal(200)
          expect(response.text).to.include('event: complete')
        })

        it('keeps the one MiB ceiling for GraphQL subscriptions', async function () {
          const response = await postBody(port, `/api/graphql/admin/woql-${backend}`, subscriptionBody(CAP), {
            headers: { Accept: 'text/event-stream' },
          })
          expectSubscriptionPayloadTooLarge(response)
        })
      }

      it('applies the limit after decompression', async function () {
        const dbName = `compressed-${backend}`
        const compressed = zlib.gzipSync(dbCreateBody(CAP + 1))
        const response = await postBody(port, `/api/db/admin/${dbName}`, compressed, {
          headers: { 'Content-Encoding': 'gzip' },
        })
        expectPayloadTooLarge(response)
      })
    })
  }
})
