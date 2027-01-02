const { expect } = require('chai')
const zlib = require('zlib')
const { Agent, api, db, util } = require('../lib')

describe('file-encoding', function () {
  let agent
  let woqlPath

  const rows = 'name,count\nplain,1\nBröd,2\n'
  const latin1 = (text) => Buffer.from(text, 'latin1')
  const utf16 = (text) => Buffer.from('\ufeff' + text, 'utf16le')

  before(async function () {
    agent = new Agent().auth()
    await db.create(agent)
    woqlPath = api.path.woqlResource(agent)
    const response = await agent
      .post(api.path.document(agent))
      .query({ graph_type: 'schema', author: 'a', message: 'm' })
      .send({ '@type': 'Class', '@id': 'Food', name: 'xsd:string' })
    expect(response.status, response.text).to.equal(200)
  })

  after(async function () {
    await db.delete(agent)
  })

  function getQuery (format, names) {
    return {
      '@type': 'Get',
      columns: names.map((name) => ({
        '@type': 'Column',
        indicator: { '@type': 'Indicator', name },
        variable: name,
      })),
      resource: {
        '@type': 'QueryResource',
        source: { '@type': 'Source', post: 'sent' },
        format,
      },
      has_header: format !== 'turtle',
    }
  }

  function sendForm (request, bytes, contentType = 'text/csv') {
    return agent
      .post(woqlPath)
      .attach('payload', Buffer.from(JSON.stringify(request)), { filename: 'q.json', contentType: 'application/json' })
      .attach('file', bytes, { filename: 'sent', contentType })
  }

  function sendCsv (bytes, options = {}, contentType) {
    return sendForm({ query: getQuery('csv', ['name']), ...options }, bytes, contentType)
  }

  function names (response) {
    expect(response.status, response.text).to.equal(200)
    return response.body.bindings.map((binding) => binding.name['@value'])
  }

  function expectRefused (response, line, source = {}) {
    expect(response.status, response.text).to.equal(400)
    expect(response.body['api:status']).to.equal('api:failure')
    expect(response.body['api:error']).to.deep.equal({
      '@type': 'api:NotUtf8',
      'api:line': line,
      ...source,
    })
  }

  const inFile = { 'api:file_name': 'sent' }

  async function expectNextRequestsAnswered () {
    const responses = await Promise.all(
      Array.from({ length: 8 }, () => sendCsv(Buffer.from(rows))))
    for (const response of responses) {
      expect(names(response)).to.deep.equal(['plain', 'Bröd'])
    }
  }

  describe('a file for Get that is not UTF-8', function () {
    for (const optimize of [false, true]) {
      it(`is refused with its line, optimize ${optimize}`, async function () {
        expectRefused(await sendCsv(latin1(rows), { optimize }), 3, inFile)
        await expectNextRequestsAnswered()
      })
    }

    for (const contentType of ['text/csv; charset=utf-8', 'text/csv; charset=iso-8859-1', 'application/octet-stream']) {
      it(`is refused as ${contentType}`, async function () {
        expectRefused(await sendCsv(latin1(rows), {}, contentType), 3, inFile)
        await expectNextRequestsAnswered()
      })
    }

    it('is refused when it ends inside a character', async function () {
      const bytes = Buffer.from('name\nBrö').subarray(0, -1)
      expectRefused(await sendCsv(bytes), 2, inFile)
      await expectNextRequestsAnswered()
    })

    it('is refused when only a late line is not UTF-8', async function () {
      const bytes = Buffer.concat([Buffer.from('name\n' + 'plain\n'.repeat(20000)), latin1('Bröd\n')])
      expectRefused(await sendCsv(bytes), 20002, inFile)
      await expectNextRequestsAnswered()
    })

    it('is refused in the Turtle format', async function () {
      const bytes = latin1('@prefix x: <http://example.com/> .\nx:a x:b "Bröd" .\n')
      const query = getQuery('turtle', ['s', 'p', 'o'])
      expectRefused(await sendForm({ query }, bytes, 'text/turtle'), 2, inFile)
      await expectNextRequestsAnswered()
    })

    it('is refused in the panda format', async function () {
      const bytes = latin1('{"columns": ["name"],\n"data": [["Bröd"]]}')
      const query = getQuery('panda', ['name'])
      expectRefused(await sendForm({ query }, bytes, 'application/json'), 2, inFile)
      await expectNextRequestsAnswered()
    })

    it('is refused before a streaming answer', async function () {
      expectRefused(await sendCsv(latin1(rows), { streaming: true }), 3, inFile)
      await expectNextRequestsAnswered()
    })

    it('is refused even when the query does not use the file', async function () {
      const response = await agent
        .post(woqlPath)
        .attach('payload', Buffer.from(JSON.stringify({ query: getQuery('csv', ['name']) })), { filename: 'q.json', contentType: 'application/json' })
        .attach('unused', latin1(rows), { filename: 'unused', contentType: 'text/csv' })
        .attach('file', Buffer.from(rows), { filename: 'sent', contentType: 'text/csv' })
      expectRefused(response, 3, { 'api:file_name': 'unused' })
      await expectNextRequestsAnswered()
    })

    it('is refused in many requests at the same time, beside requests that are answered', async function () {
      const responses = await Promise.all(Array.from({ length: 48 }, (_, i) => i % 2
        ? sendCsv(Buffer.from(rows))
        : sendCsv(latin1(rows))))
      responses.forEach((response, i) => {
        if (i % 2) {
          expect(names(response)).to.deep.equal(['plain', 'Bröd'])
        } else {
          expectRefused(response, 3, inFile)
        }
      })
      await expectNextRequestsAnswered()
    })
  })

  describe('a file for Get that is text', function () {
    for (const contentType of ['text/csv', 'text/csv; charset=utf-8', 'application/octet-stream']) {
      it(`keeps every character as ${contentType}`, async function () {
        const response = await sendCsv(Buffer.from(rows + '中文 😀,3\n'), {}, contentType)
        expect(names(response)).to.deep.equal(['plain', 'Bröd', '中文 😀'])
      })

      it(`keeps every character after a byte order mark as ${contentType}`, async function () {
        const response = await sendCsv(Buffer.from('\ufeff' + rows + '中文 😀,3\n'), {}, contentType)
        expect(names(response)).to.deep.equal(['plain', 'Bröd', '中文 😀'])
      })

      it(`is read as UTF-16 when its byte order mark says so, as ${contentType}`, async function () {
        const response = await sendCsv(utf16(rows), {}, contentType)
        expect(names(response)).to.deep.equal(['plain', 'Bröd'])
      })
    }
  })

  describe('a JSON text that is not UTF-8', function () {
    const query = {
      '@type': 'Equals',
      left: { '@type': 'Value', variable: 'name' },
      right: { '@type': 'Value', data: { '@type': 'xsd:string', '@value': 'Bröd' } },
    }
    const document = '{"@type": "Food",\n"name": "Bröd"}'
    const triples = JSON.stringify({ commit_info: { author: 'a', message: 'm' }, turtle: '# Bröd' })

    function sendJson (method, path, bytes, parameters = {}) {
      return agent[method](path)
        .query(parameters)
        .set('Content-Type', 'application/json')
        .serialize((data) => data)
        .send(bytes)
    }

    const commit = { author: 'a', message: 'm' }

    it('is refused as the body of a query', async function () {
      const bytes = JSON.stringify({ query }, null, 1)
      expectRefused(await sendJson('post', woqlPath, latin1(bytes)), 12)
      expect(names(await sendJson('post', woqlPath, Buffer.from(bytes)))).to.deep.equal(['Bröd'])
    })

    it('is refused as the form part with the query', async function () {
      const send = (bytes) => agent
        .post(woqlPath)
        .attach('payload', bytes, { filename: 'q.json', contentType: 'application/json' })
      const bytes = JSON.stringify({ query })
      expectRefused(await send(latin1(bytes)), 1, { 'api:form_part': 'payload' })
      expect(names(await send(Buffer.from(bytes)))).to.deep.equal(['Bröd'])
    })

    it('is refused as a form part that another endpoint reads', async function () {
      const send = (bytes) => agent
        .post(api.path.triplesBranch(agent))
        .attach('payload', bytes, { filename: 't.json', contentType: 'application/json' })
      expectRefused(await send(latin1(triples)), 1, { 'api:form_part': 'payload' })
      const response = await send(Buffer.from(triples))
      expect(response.status, response.text).to.equal(200)
    })

    it('is refused as a form field without a file name', async function () {
      const send = (bytes) => agent
        .post(api.path.triplesBranch(agent))
        .set('Content-Type', 'multipart/form-data; boundary=part')
        .serialize((data) => data)
        .send(Buffer.concat([
          Buffer.from('--part\r\nContent-Disposition: form-data; name="payload"\r\n\r\n'),
          bytes,
          Buffer.from('\r\n--part--\r\n'),
        ]))
      expectRefused(await send(latin1(triples)), 1, { 'api:form_part': 'payload' })
      const response = await send(Buffer.from(JSON.stringify({
        commit_info: { author: 'a', message: 'm' },
        turtle: '<http://example.com/a> <http://example.com/p> "Bröd 中文" .',
      })))
      expect(response.status, response.text).to.equal(200)
      const stored = await agent.get(api.path.triplesBranch(agent))
      expect(stored.body).to.contain('Bröd 中文')
    })

    it('is refused as the body of an endpoint', async function () {
      expectRefused(await sendJson('put', api.path.triplesBranch(agent), latin1(triples)), 1)
    })

    it('is refused as a document, and nothing is stored', async function () {
      const path = api.path.document(agent)
      expectRefused(await sendJson('post', path, latin1(document), commit), 2)
      expectRefused(await sendJson('put', path, latin1(document), { ...commit, create: true }), 2)
      const response = await agent.get(path).query({ as_list: true })
      expect(response.body).to.deep.equal([])
    })

    it('is refused in a compressed body', async function () {
      const send = (bytes) => sendJson('post', api.path.document(agent), zlib.gzipSync(bytes), commit)
        .set('Content-Encoding', 'gzip')
      expectRefused(await send(latin1(document)), 2)
      const response = await send(Buffer.from(document))
      expect(response.status, response.text).to.equal(200)
    })

    it('is refused as the body of a GraphQL request', async function () {
      const bytes = JSON.stringify({ query: '{ Food(filter: {name: {eq: "Bröd"}}) { name } }' })
      const response = await sendJson('post', api.path.graphQL(agent), latin1(bytes))
      expect(response.status, response.text).to.equal(400)
    })

    it('is refused where a database is created', async function () {
      const bytes = latin1('{"label": "Bröd", "comment": ""}')
      expectRefused(await sendJson('post', '/api/db/admin/' + util.randomString(), bytes), 1)
    })
  })
})
