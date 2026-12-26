const { expect } = require('chai')
const { Agent, db, util } = require('../lib')

const commitInfo = { author: 'author', message: 'message' }
const commitQuery = 'author=author&message=message'
const turtle = '<http://x/a> <http://x/b> <http://x/c> .'

const kinds = { '400': 'api:failure', '403': 'api:forbidden', '404': 'api:not_found' }

function text (res, done) {
  let data = ''
  res.setEncoding('utf8')
  res.on('data', (chunk) => { data += chunk })
  res.on('end', () => done(null, data))
}

// A broken body has to fail here, so the text is parsed as one JSON document.
async function answer (request, status) {
  const r = await request.buffer(true).parse(text)
  const body = JSON.parse(r.body)
  expect(r.status, r.body).to.equal(status)
  return { ...r, body }
}

async function refused (request, status, type) {
  const { body } = await answer(request, status)
  expect(body['api:status']).to.equal(kinds[status])
  expect(body['api:message']).to.be.a('string').that.is.not.empty
  expect(body['@type']).to.match(/^api:.*ErrorResponse$/)
  expect(body['api:error']['@type']).to.equal(type)
  return body
}

describe('error-answers', function () {
  const deleted = 'Person/eve'
  let agent
  let stranger
  let path
  let commit

  before(async function () {
    agent = new Agent().auth()
    path = `${agent.orgName}/${agent.dbName}`
    await db.create(agent)
    await agent.post(`/api/document/${path}?${commitQuery}&graph_type=schema`).send([
      { '@type': 'Class', '@id': 'Person', '@key': { '@type': 'Lexical', '@fields': ['name'] }, name: 'xsd:string' },
      { '@type': 'Class', '@id': 'Place' },
    ])
    await agent.post(`/api/document/${path}?${commitQuery}`).send([{ name: 'ann' }, { name: 'bob' }, { name: 'eve' }])
    await agent.delete(`/api/document/${path}?${commitQuery}&id=${deleted}`)
    const log = await agent.get(`/api/log/${path}`)
    commit = `${path}/local/commit/${log.body[0].identifier}`

    const user = util.randomString()
    await agent.post('/api/users').send({ name: user, password: user })
    stranger = new Agent().auth({ user, password: user, skipJwt: true })
  })

  after(async function () {
    await agent.delete(`/api/users/${stranger.user}`)
    await db.delete(agent)
  })

  describe('triples', function () {
    for (const method of ['put', 'post']) {
      it(`${method} needs a message, also when nothing changes`, async function () {
        const body = await refused(
          agent[method](`/api/triples/${path}/local/branch/main/instance`).send({ commit_info: { author: 'a' }, turtle: '' }),
          400, 'api:MissingParameter')
        expect(body['api:error']['api:parameter']).to.equal('message')
      })

      it(`${method} refuses a text that is not Turtle, and names the line`, async function () {
        const body = await refused(
          agent[method](`/api/triples/${path}/local/branch/main/instance`)
            .send({ commit_info: commitInfo, turtle: `${turtle}\nthis is not Turtle` }),
          400, 'api:TurtleSyntaxError')
        expect(body['api:error']['api:line']).to.equal(2)
        expect(body['api:message']).to.include('line 2')
      })

      it(`${method} refuses a text of one character`, async function () {
        await refused(
          agent[method](`/api/triples/${path}/local/branch/main/instance`).send({ commit_info: commitInfo, turtle: 'x' }),
          400, 'api:TurtleSyntaxError')
      })

      it(`${method} names a prefix that is not declared`, async function () {
        const body = await refused(
          agent[method](`/api/triples/${path}/local/branch/main/instance`)
            .send({ commit_info: commitInfo, turtle: 'zz:a zz:b zz:c .' }),
          400, 'api:TurtleSyntaxError')
        expect(body['api:message']).to.include('zz')
      })
    }

    const calls = {
      get: (p) => agent.get(`/api/triples/${p}`),
      put: (p) => agent.put(`/api/triples/${p}`).send({ commit_info: commitInfo, turtle }),
      post: (p) => agent.post(`/api/triples/${p}`).send({ commit_info: commitInfo, turtle }),
    }

    for (const [method, call] of Object.entries(calls)) {
      it(`${method} of an unknown database`, async function () {
        const body = await refused(call('admin/no_such_database/local/branch/main/instance'), 404, 'api:UnknownDatabase')
        expect(body['api:error']['api:database_name']).to.equal('no_such_database')
      })

      it(`${method} of an unknown graph type`, async function () {
        const body = await refused(call(`${path}/local/branch/main/inference`), 400, 'api:BadAbsoluteGraphDescriptor')
        expect(body['api:message']).to.include('inference')
      })

      it(`${method} of an unknown repository or commit`, async function () {
        await refused(call(`${path}/no_such_repository`), 404, 'api:UnresolvableAbsoluteGraphDescriptor')
        await refused(call(`${path}/local/commit/none/instance`), 404, 'api:UnresolvableAbsoluteGraphDescriptor')
      })
    }

    it('tells a user without rights nothing about the graph', async function () {
      for (const graph of ['local/commit/none/instance', 'local/branch/main/inference', 'no_such_repository']) {
        const r = await stranger.get(`/api/triples/${path}/${graph}`)
        expect(r.status).to.equal(403)
      }
    })
  })

  describe('remotes', function () {
    for (const method of ['post', 'put']) {
      it(`${method} refuses an empty name`, async function () {
        await refused(agent[method](`/api/remote/${path}`).send({ remote_name: '', remote_location: 'http://x/y' }),
          400, 'api:RemoteNameInvalid')
      })

      it(`${method} refuses an empty location`, async function () {
        const body = await refused(agent[method](`/api/remote/${path}`).send({ remote_name: 'origin', remote_location: '' }),
          400, 'api:BadParameterType')
        expect(body['api:error']['api:parameter']).to.equal('remote_location')
      })
    }

    it('stored nothing', async function () {
      const r = await agent.get(`/api/remote/${path}`)
      expect(r.body['api:remote_names']).to.deep.equal([])
    })
  })

  describe('organizations', function () {
    it('refuses a name with a slash', async function () {
      const name = util.randomString()
      for (const slash of ['/b', '%2Fb', '/']) {
        await refused(agent.post(`/api/organizations/${name}${slash}`), 400, 'api:InvalidOrganizationName')
      }
      await refused(agent.post('/api/organization').send({ organization_name: `${name}/b`, user_name: 'admin' }),
        400, 'api:InvalidOrganizationName')
      const r = await agent.get('/api/organizations')
      expect(r.body.map((o) => o.name).filter((n) => n.startsWith(name))).to.deep.equal([])
    })
  })

  describe('users of an organization', function () {
    it('refuses a user name with an encoded slash', async function () {
      for (const user of [`User%2F${stranger.user}`, 'User%2Fnobody', `User%2F${stranger.user}/databases`]) {
        await refused(agent.get(`/api/organizations/admin/users/${user}`), 400, 'api:InvalidResourcePath')
      }
    })

    it('gives a user without rights one answer for a user that exists and one that does not', async function () {
      const texts = []
      for (const user of ['admin', 'nobody']) {
        const body = await refused(stranger.get(`/api/organizations/admin/users/User%2F${user}`), 400, 'api:InvalidResourcePath')
        texts.push(JSON.stringify([body['api:error'], body['api:message']]).replaceAll(user, ''))
      }
      expect(texts[0]).to.equal(texts[1])
    })
  })

  describe('class frames', function () {
    for (const format of ['frame', 'jsonschema']) {
      it(`refuses an unknown class as ${format}`, async function () {
        const body = await refused(agent.get(`/api/schema/${path}?type=NoSuchClass&format=${format}`), 404, 'api:TypeNotFound')
        expect(body['api:message']).to.include('NoSuchClass')
      })

      it(`refuses an unknown prefix as ${format}`, async function () {
        await refused(agent.get(`/api/schema/${path}?type=zz:Person&format=${format}`), 400, 'api:ClassUriHasUnknownPrefix')
      })
    }

    it('refuses an unknown format', async function () {
      const body = await refused(agent.get(`/api/schema/${path}?type=Person&format=bogus`), 400, 'api:BadParameterValue')
      expect(body['api:error']['api:parameter']).to.equal('format')
      expect(body['api:error']['api:expected_value']).to.deep.equal(['frame', 'jsonschema'])
    })

    it('tells a user without rights nothing about the class', async function () {
      for (const type of ['Person', 'NoSuchClass']) {
        const r = await stranger.get(`/api/schema/${path}?type=${type}`)
        expect(r.status).to.equal(403)
      }
    })
  })

  describe('documents', function () {
    it('gives one 404 for a deleted id and for an id that never existed', async function () {
      for (const id of [deleted, 'Person/never']) {
        const body = await refused(agent.get(`/api/document/${path}?id=${id}`), 404, 'api:DocumentNotFound')
        expect(body['api:error']['api:document_id']).to.equal(id)
      }
    })

    const forms = ['', '&as_list=true', '&as_list=false', '&minimized=false', '&unfold=false', '&stream=true',
      '&identifiers=false', '&format=ids', '&format=markdown', '&graph_type=schema']
    // What each form shows of ann and bob, or of two classes of the schema.
    const shown = (extra) => extra.includes('schema') ? ['Person', 'Place'] : ['ann', 'bob']
    const idOf = (extra) => (name) => extra.includes('schema') ? name : `Person/${name}`

    async function list (ids, extra) {
      const answers = []
      for (const request of [
        agent.get(`/api/document/${path}?ids=${encodeURIComponent(JSON.stringify(ids))}${extra}`),
        agent.post(`/api/document/${path}?x=1${extra}`).set('X-HTTP-Method-Override', 'GET').send({ ids }),
      ]) {
        const r = await request.buffer(true).parse(text)
        answers.push({ status: r.status, body: r.body })
      }
      expect(answers[1].status).to.equal(answers[0].status)
      return answers
    }

    for (const extra of forms) {
      const [first, second] = shown(extra).map(idOf(extra))
      const names = new RegExp(shown(extra).join('|'), 'g')

      it(`answers the documents of ids that exist${extra}`, async function () {
        const all = await list([first, second], extra)
        const some = await list([idOf(extra)('x'), first, deleted, second], extra)
        for (const { status, body } of [...all, ...some]) {
          expect(status).to.equal(200)
          expect(body).to.equal(all[0].body)
          expect(new Set(body.match(names))).to.deep.equal(new Set(shown(extra)))
          expect(body).not.to.include('Status:')
        }
      })

      it(`names the ids when none of them exists${extra}`, async function () {
        for (const { status, body } of await list([idOf(extra)('x'), deleted], extra)) {
          expect(status).to.equal(404)
          const error = JSON.parse(body)
          expect(error['api:error']['@type']).to.equal('api:DocumentNotFound')
          expect(error['api:error']['api:document_ids']).to.deep.equal([idOf(extra)('x'), deleted])
        }
      })
    }

    it('answers an empty listing for no ids', async function () {
      const { body } = await answer(agent.get(`/api/document/${path}?as_list=true&ids=[]`), 200)
      expect(body).to.deep.equal([])
    })

    it('counts skip and count over the documents that exist', async function () {
      const ids = encodeURIComponent(JSON.stringify(['Person/x', 'Person/ann', 'Person/bob']))
      const { body } = await answer(agent.get(`/api/document/${path}?as_list=true&skip=1&count=1&ids=${ids}`), 200)
      expect(body.map((d) => d['@id'])).to.deep.equal(['Person/bob'])
    })

    it('refuses an unknown prefix in ids before the first document', async function () {
      const ids = encodeURIComponent(JSON.stringify(['Person/ann', 'zz:a']))
      await refused(agent.get(`/api/document/${path}?ids=${ids}`), 400, 'api:UnknownPrefixError')
    })
  })

  describe('documents without a schema', function () {
    let raw

    before(async function () {
      raw = `${agent.orgName}/${util.randomString()}`
      await answer(agent.post(`/api/db/${raw}`).send({ label: 'raw', comment: '', schema: false }), 200)
      await answer(agent.post(`/api/triples/${raw}/local/branch/main/instance`)
        .send({ commit_info: commitInfo, turtle: '<terminusdb:///data/x> <terminusdb:///schema#p> "v" .' }), 200)
    })

    after(async function () {
      await agent.delete(`/api/db/${raw}`)
    })

    it('reads a document that has no type', async function () {
      const { body } = await answer(agent.get(`/api/document/${raw}?id=x`), 200)
      expect(body.p).to.equal('v')
      const ids = await answer(agent.get(`/api/document/${raw}?ids=["x"]&format=ids&as_list=true`), 200)
      expect(ids.body).to.deep.equal(['x'])
    })

    it('refuses it where the answer cannot show it, and when it is gone', async function () {
      await refused(agent.get(`/api/document/${raw}?id=x&identifiers=false`), 404, 'api:DocumentNotFound')
      await answer(agent.post(`/api/triples/${raw}/local/branch/main/instance`).send({ commit_info: commitInfo, turtle: '' }), 200)
      await refused(agent.get(`/api/document/${raw}?id=x`), 404, 'api:DocumentNotFound')
    })
  })

  describe('templates', function () {
    it('names the property and the class of a template', async function () {
      const body = await refused(
        agent.post(`/api/document/${path}`).set('X-HTTP-Method-Override', 'GET')
          .send({ query: { '@type': 'Person', no_such_property: 'x' } }),
        400, 'api:QueryUnrecognizedPropertyForType')
      expect(body['api:message']).to.include('no_such_property').and.to.include('Person')
      expect(body['api:error']['api:property']).to.equal('no_such_property')
    })
  })

  describe('rebase', function () {
    it('answers 404 for a branch that does not exist', async function () {
      const none = `${path}/local/branch/none`
      let body = await refused(agent.post(`/api/rebase/${path}`).send({ author: 'a', rebase_from: none }),
        404, 'api:UnresolvableSourceAbsoluteDescriptor')
      expect(body['api:message']).to.include(none)
      body = await refused(agent.post(`/api/rebase/${none}`).send({ author: 'a', rebase_from: path }),
        404, 'api:UnresolvableTargetAbsoluteDescriptor')
      expect(body['api:message']).to.include(none)
    })
  })

  describe('diff', function () {
    it('answers 404 for a document that is in neither version', async function () {
      const document = { before_data_version: 'main', document_id: 'Person/nobody' }
      for (const other of [{ after_data_version: 'main' }, { after: { name: 'x' } }]) {
        const body = await refused(agent.post(`/api/diff/${path}`).send({ ...document, ...other }), 404, 'api:DocumentNotFound')
        expect(body['api:error']['api:document_id']).to.equal('Person/nobody')
      }
    })

    // The digits are compared as text, because a double cannot hold them.
    async function difference (before, after) {
      const r = await agent.post('/api/diff').type('json').send(`{"before":${before},"after":${after}}`)
        .buffer(true).parse(text)
      expect(r.status, r.body).to.equal(200)
      return r.body.replace(/\s/g, '')
    }

    it('compares numbers, and writes them as they were sent', async function () {
      for (const [before, after] of [
        ['1', '2'], ['-1', '1'], ['0', 'null'], ['null', '7'],
        ['9007199254740993', '-12345678901234567890'],
        ['1.5', '2.5'], ['-0.12345678901234567891', '12345678901234567890.125'], ['1', '1.5'],
        ['1', '"1"'], ['"1.5"', '1.5'], ['1.5', '[1.5]'], ['1', '{"a":1.5}'],
      ]) {
        const swap = `{"@after":${after},"@before":${before},"@op":"SwapValue"}`
        expect(await difference(before, after)).to.equal(swap)
        expect(await difference(`{"a":${before}}`, `{"a":${after}}`)).to.equal(`{"a":${swap}}`)
        expect(await difference(`{"a":{"b":${before}}}`, `{"a":{"b":${after}}}`)).to.equal(`{"a":{"b":${swap}}}`)
        expect(await difference(`["x",${before}]`, `["x",${after}]`)).to.include(`{"@after":${after},"@before":${before},"@op":"SwapValue"}`)
      }
    })

    it('finds no difference between equal numbers', async function () {
      for (const [before, after] of [['1', '1'], ['1.5', '1.50'], ['1', '1.0'], ['12345678901234567890', '12345678901234567890']]) {
        expect(await difference(before, after)).to.equal('"matches"')
        expect(await difference(`{"a":${before}}`, `{"a":${after}}`)).to.equal('{}')
      }
    })

    it('refuses a number after an object or a list', async function () {
      for (const [before, type] of [['{}', 'object'], ['{"a":1.5}', 'object'], ['[1.5]', 'array']]) {
        for (const number of ['1', '1.5']) {
          const body = await refused(
            agent.post('/api/diff').type('json').send(`{"before":${before},"after":${number}}`), 400, 'api:BadParameterType')
          expect(body['api:error']).to.include({ 'api:parameter': 'after', 'api:expected_type': type })
        }
      }
    })

    it('names what is missing beside before_data_version', async function () {
      await refused(agent.post(`/api/diff/${path}`).send({ before_data_version: 'main' }), 400, 'api:RequiredFieldsChoiceMissing')
      const body = await refused(agent.post('/api/diff').send({ before_data_version: 'main', after_data_version: 'main' }),
        400, 'api:MissingParameter')
      expect(body['api:error']['api:parameter']).to.equal('path')
    })
  })

  describe('request bodies', function () {
    for (const route of ['fetch', 'pull']) {
      it(`${route} treats a missing Authorization-Remote header as anonymous`, async function () {
        const remote = `origin-${route}`
        await answer(agent.post(`/api/remote/${path}`).send({ remote_name: remote, remote_location: `${agent.baseUrl}/${path}` }), 200)
        const target = route === 'fetch' ? `${path}/${remote}/_commits` : path
        const body = await refused(
          agent.post(`/api/${route}/${target}`).send({ remote, remote_branch: 'main' }), 400, 'api:RemoteConnectionFailure')
        expect(body['api:message']).to.include('Remote authentication failed')
      })
    }

    it('push treats a missing Authorization-Remote header as anonymous', async function () {
      const clone = `${agent.orgName}/${util.randomString()}`
      await answer(agent.post(`/api/clone/${clone}`)
        .set('Authorization-Remote', 'Basic ' + Buffer.from(`${agent.user}:${agent.password}`).toString('base64'))
        .send({ comment: '', label: 'clone', remote_url: `${agent.baseUrl}/${path}` }), 200)
      await agent.post(`/api/document/${clone}?${commitQuery}`).send({ name: 'zoe' })
      const body = await refused(
        agent.post(`/api/push/${clone}`).send({ remote: 'origin', remote_branch: 'main' }), 400, 'api:RemoteConnectionFailure')
      await agent.delete(`/api/db/${clone}`)
      expect(body['api:message']).to.include('Remote authentication failed')
    })

    const routes = {
      patch: ['before', 'patch'],
      'patch/{path}': ['patch'],
      'reset/{path}': ['commit_descriptor'],
      'squash/{path}': ['commit_info'],
      'clone/{new}': ['comment', 'label', 'remote_url'],
      'pull/{path}': ['remote', 'remote_branch'],
      'push/{path}': ['remote', 'remote_branch'],
      'remote/{path}': ['remote_name', 'remote_location'],
    }

    for (const [route, members] of Object.entries(routes)) {
      it(`${route} names the missing members`, async function () {
        const url = '/api/' + route.replace('{path}', path).replace('{new}', `admin/${util.randomString()}`)
        for (const send of ['{}', '[]', '{"other":1.5}']) {
          const request = agent.post(url).set('Authorization-Remote', 'Basic YTpi').type('json').send(send)
          const body = await refused(request, 400, 'api:RequiredFieldsMissing')
          expect(body['api:error']['api:expected']).to.include.members(members)
        }
      })
    }

    it('a branch request without a body creates no branch', async function () {
      await refused(agent.post(`/api/branch/${path}/local/branch/empty`), 400, 'api:RequiredFieldsMissing')
      await refused(agent.post(`/api/triples/${path}/local/branch/empty/instance`).send({ commit_info: commitInfo, turtle }),
        400, 'api:UnresolvableAbsoluteDescriptor')
    })
  })

  describe('capabilities', function () {
    it('names the operations it knows', async function () {
      const body = await refused(
        agent.post('/api/capabilities').send({ operation: 'other', scope: 'Organization/admin', user: 'User/admin', roles: [] }),
        400, 'api:BadParameterValue')
      expect(body['api:error']['api:parameter']).to.equal('operation')
      expect(body['api:message']).to.include('grant').and.to.include('revoke')
    })
  })

  describe('writes at a commit', function () {
    const writes = {
      WOQL: () => agent.post(`/api/woql/${commit}`).send({
        commit_info: commitInfo,
        query: { '@type': 'DeleteDocument', identifier: { '@type': 'NodeValue', node: 'Person/ann' } },
      }),
      triples: () => agent.post(`/api/triples/${commit}/instance`).send({
        commit_info: commitInfo,
        turtle: '<terminusdb:///data/Person/ann> <terminusdb:///schema#name> "ann" .\n<terminusdb:///data/Person/zed> a <terminusdb:///schema#Person>; <terminusdb:///schema#name> "zed" .',
      }),
      'a prefix': () => agent.post(`/api/prefix/${commit}/foo`).send({ uri: 'http://x/' }),
      'a migration': () => agent.post(`/api/migration/${commit}`).send({ ...commitInfo, operations: [] }),
      'a document': () => agent.post(`/api/document/${commit}?${commitQuery}`).send({ name: 'x' }),
    }

    for (const [name, write] of Object.entries(writes)) {
      it(`refuses ${name}`, async function () {
        const body = await refused(write(), 400, 'api:DocumentAccessImpossible')
        expect(body['api:message']).to.include(commit)
      })
    }

    it('refuses a migration of the commit graph', async function () {
      await refused(agent.post(`/api/migration/${path}/local/_commits`).send({ ...commitInfo, operations: [] }),
        400, 'api:DocumentAccessImpossible')
    })

    it('tells a user without rights nothing about the commit', async function () {
      for (const resource of [commit, `${path}/local/commit/none`]) {
        const r = await stranger.put(`/api/triples/${resource}/instance`).send({ commit_info: commitInfo, turtle })
        expect(r.status).to.equal(403)
      }
    })

    it('refuses a GraphQL mutation', async function () {
      const { body } = await answer(
        agent.post(`/api/graphql/${commit}`).send({ query: 'mutation { _deleteDocuments(ids: ["Person/ann"]) }' }), 400)
      expect(body.errors[0].message).to.include(commit)
    })
  })

  describe('history', function () {
    for (const mode of ['', '&stream=true']) {
      it(`refuses a path that is not a branch${mode}`, async function () {
        for (const resource of ['_system', commit, `${path}/_meta`]) {
          const request = agent.get(`/api/history/${resource}?id=Person/ann`)
          if (mode) request.set('Accept', 'application/x-ndjson')
          const body = await refused(request, 400, 'api:NotABranchDescriptorError')
          expect(body['api:message']).to.include(resource)
        }
      })
    }
  })

  describe('prefixes', function () {
    const calls = {
      get: (p) => agent.get(p),
      post: (p) => agent.post(p).send({ uri: 'http://x/' }),
      put: (p) => agent.put(p).send({ uri: 'http://x/' }),
      delete: (p) => agent.delete(p),
    }

    for (const [method, call] of Object.entries(calls)) {
      it(`${method} refuses a name with an encoded slash`, async function () {
        const body = await refused(call(`/api/prefix/${path}/a%2Fb`), 400, 'api:UnresolvableAbsoluteDescriptor')
        expect(body['api:message']).to.include('slash')
      })

      it(`${method} refuses a path without a data product`, async function () {
        await refused(call('/api/prefix/_system/xsd'), 400, 'api:BadDescriptorPath')
      })
    }

    it('tells a user without rights nothing about the path', async function () {
      const r = await stranger.get(`/api/prefix/${path}/a%2Fb`)
      expect(r.status).to.equal(403)
    })
  })

  describe('unknown databases', function () {
    it('changes answers 404', async function () {
      const r = await agent.get(`/api/changes/${path}`)
      expect(r.status).to.equal(200)
      const body = await refused(agent.get('/api/changes/admin/no_such_database'), 404, 'api:UnknownDatabase')
      expect(body['@type']).to.equal('api:ChangesErrorResponse')
    })

    it('GraphQL answers 404', async function () {
      for (const [resource, name] of [['admin/no_such_database', 'no_such_database'], [`${path}/local/branch/none`, 'none']]) {
        const { body } = await answer(agent.post(`/api/graphql/${resource}`).send({ query: '{ __typename }' }), 404)
        expect(body.errors[0].message).to.include(name)
        expect(body.errors[0].extensions.code).to.equal('NOT_FOUND')
      }
    })

    it('GraphQL tells a user without rights nothing about a branch', async function () {
      for (const branch of ['main', 'none']) {
        const r = await stranger.post(`/api/graphql/${path}/local/branch/${branch}`).send({ query: '{ __typename }' })
        expect(r.status).to.equal(403)
      }
    })
  })

  describe('migration targets', function () {
    it('the same data product as the target changes nothing', async function () {
      const { body } = await answer(agent.post(`/api/migration/${path}`).send({ ...commitInfo, target: path }), 200)
      expect(body).to.include({ 'api:status': 'api:success', schema_operations: 0, instance_operations: 0 })
    })

    it('refuses a branch that does not exist', async function () {
      const target = `${path}/local/branch/none`
      for (const dryRun of [true, false]) {
        const body = await refused(agent.post(`/api/migration/${path}`).send({ ...commitInfo, target, dry_run: dryRun }),
          400, 'api:UnresolvableAbsoluteDescriptor')
        expect(body['api:message']).to.include(target)
      }
    })
  })
})
