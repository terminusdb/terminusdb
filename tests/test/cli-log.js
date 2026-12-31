const fs = require('fs/promises')
const path = require('path')
const exec = require('util').promisify(require('child_process').exec)
const { expect } = require('chai')
const { util } = require('../lib')

describe('cli-log', function () {
  let dbSpec
  let dbPath
  let envs

  async function execEnv (command) {
    return exec(command, { env: envs })
  }

  before(async function () {
    this.timeout(200000)
    const testDir = path.join(__dirname, '..')
    dbPath = util.testDbPath(testDir)
    envs = { ...process.env, TERMINUSDB_SERVER_DB_PATH: dbPath }
    {
      const r = await execEnv(`${util.terminusdbScript()} store init --force`)
      expect(r.stdout).to.match(/^Successfully initialised database/)
    }
    dbSpec = `admin/${util.randomString()}`
    {
      const r = await execEnv(`${util.terminusdbScript()} db create ${dbSpec}`)
      expect(r.stdout).to.match(new RegExp(`^Database created: ${dbSpec}`))
    }
  })

  after(async function () {
    const r = await execEnv(`${util.terminusdbScript()} db delete ${dbSpec}`)
    expect(r.stdout).to.match(new RegExp(`^Database deleted: ${dbSpec}`))
    await fs.rm(dbPath, { recursive: true, force: true })
  })

  describe('checks logs', function () {
    const schema = { '@type': 'Class', negativeInteger: 'xsd:negativeInteger' }

    before(async function () {
      this.timeout(1000000)
      schema['@id'] = util.randomString()
      {
        const r = await execEnv(`${util.terminusdbScript()} doc insert ${dbSpec} --graph_type=schema --data='${JSON.stringify(schema)}'`)
        expect(r.stdout).to.match(new RegExp(`^Documents inserted:\n 1: ${schema['@id']}`))
      }
    })

    it('gets a truncated log', async function () {
      const db = `admin/${util.randomString()}`
      await execEnv(`${util.terminusdbScript()} db create ${db}`)
      const schema = {
        '@id': 'Thing',
        '@type': 'Class',
        negativeInteger: 'xsd:negativeInteger',
      }

      await execEnv(`${util.terminusdbScript()} doc insert ${db} -g schema --data='${JSON.stringify(schema)}'`)

      const instance = { '@id': `Thing/${util.randomString()}`, negativeInteger: -88 }
      const instance2 = { '@id': `Thing/${util.randomString()}`, negativeInteger: -88 }
      const instance3 = { '@id': `Thing/${util.randomString()}`, negativeInteger: -88 }
      await execEnv(`${util.terminusdbScript()} doc insert ${db} --data='${JSON.stringify(instance)}'`)
      await execEnv(`${util.terminusdbScript()} doc insert ${db} --data='${JSON.stringify(instance2)}'`)
      await execEnv(`${util.terminusdbScript()} doc insert ${db} --data='${JSON.stringify(instance3)}'`)
      const r1 = await execEnv(`${util.terminusdbScript()} log ${db} -j -s 0 -c 3`)
      const log1 = JSON.parse(r1.stdout)
      expect(log1.length).to.equal(3)

      const r2 = await execEnv(`${util.terminusdbScript()} log ${db} -j -s 2 -c 3`)
      const log2 = JSON.parse(r2.stdout)
      expect(log2.length).to.equal(2)

      await execEnv(`${util.terminusdbScript()} db delete ${db}`)
    })

    it('gets all the logs even with higher count than amount of entries', async function () {
      const db = `admin/${util.randomString()}`
      await execEnv(`${util.terminusdbScript()} db create ${db}`)
      const schema = {
        '@id': 'Thing',
        '@type': 'Class',
        negativeInteger: 'xsd:negativeInteger',
      }

      await execEnv(`${util.terminusdbScript()} doc insert ${db} -g schema --data='${JSON.stringify(schema)}'`)

      const instance = { '@id': `Thing/${util.randomString()}`, negativeInteger: -88 }
      const instance2 = { '@id': `Thing/${util.randomString()}`, negativeInteger: -88 }
      const instance3 = { '@id': `Thing/${util.randomString()}`, negativeInteger: -88 }
      await execEnv(`${util.terminusdbScript()} doc insert ${db} --data='${JSON.stringify(instance)}'`)
      await execEnv(`${util.terminusdbScript()} doc insert ${db} --data='${JSON.stringify(instance2)}'`)
      await execEnv(`${util.terminusdbScript()} doc insert ${db} --data='${JSON.stringify(instance3)}'`)
      const r1 = await execEnv(`${util.terminusdbScript()} log ${db} -j -s 0 -c 100`)
      const log1 = JSON.parse(r1.stdout)
      expect(log1.length).to.equal(4)

      await execEnv(`${util.terminusdbScript()} db delete ${db}`)
    })

    it('gets empty log list with higher start than amount of entries', async function () {
      const db = `admin/${util.randomString()}`
      await execEnv(`${util.terminusdbScript()} db create ${db}`)
      const schema = {
        '@id': 'Thing',
        '@type': 'Class',
        negativeInteger: 'xsd:negativeInteger',
      }

      await execEnv(`${util.terminusdbScript()} doc insert ${db} -g schema --data='${JSON.stringify(schema)}'`)

      const instance = { '@id': `Thing/${util.randomString()}`, negativeInteger: -88 }
      const instance2 = { '@id': `Thing/${util.randomString()}`, negativeInteger: -88 }
      const instance3 = { '@id': `Thing/${util.randomString()}`, negativeInteger: -88 }
      await execEnv(`${util.terminusdbScript()} doc insert ${db} --data='${JSON.stringify(instance)}'`)
      await execEnv(`${util.terminusdbScript()} doc insert ${db} --data='${JSON.stringify(instance2)}'`)
      await execEnv(`${util.terminusdbScript()} doc insert ${db} --data='${JSON.stringify(instance3)}'`)
      const r1 = await execEnv(`${util.terminusdbScript()} log ${db} -j -s 10 -c 100`)
      const log1 = JSON.parse(r1.stdout)
      expect(log1.length).to.equal(0)

      await execEnv(`${util.terminusdbScript()} db delete ${db}`)
    })

    it('gets empty log when count is zero', async function () {
      const db = `admin/${util.randomString()}`
      await execEnv(`${util.terminusdbScript()} db create ${db}`)
      const schema = {
        '@id': 'Thing',
        '@type': 'Class',
        negativeInteger: 'xsd:negativeInteger',
      }

      await execEnv(`${util.terminusdbScript()} doc insert ${db} -g schema --data='${JSON.stringify(schema)}'`)

      const instance = { '@id': `Thing/${util.randomString()}`, negativeInteger: -88 }
      const instance2 = { '@id': `Thing/${util.randomString()}`, negativeInteger: -88 }
      await execEnv(`${util.terminusdbScript()} doc insert ${db} --data='${JSON.stringify(instance)}'`)
      await execEnv(`${util.terminusdbScript()} doc insert ${db} --data='${JSON.stringify(instance2)}'`)
      const r1 = await execEnv(`${util.terminusdbScript()} log ${db} -j -s 1 -c 0`)
      const log1 = JSON.parse(r1.stdout)
      expect(log1.length).to.equal(0)

      await execEnv(`${util.terminusdbScript()} db delete ${db}`)
    })

    it('gets two entries when count is two', async function () {
      const db = `admin/${util.randomString()}`
      await execEnv(`${util.terminusdbScript()} db create ${db}`)
      const schema = {
        '@id': 'Thing',
        '@type': 'Class',
        negativeInteger: 'xsd:negativeInteger',
      }

      await execEnv(`${util.terminusdbScript()} doc insert ${db} -g schema --data='${JSON.stringify(schema)}'`)

      const instance = { '@id': `Thing/${util.randomString()}`, negativeInteger: -88 }
      const instance2 = { '@id': `Thing/${util.randomString()}`, negativeInteger: -88 }
      const instance3 = { '@id': `Thing/${util.randomString()}`, negativeInteger: -88 }
      await execEnv(`${util.terminusdbScript()} doc insert ${db} --data='${JSON.stringify(instance)}'`)
      await execEnv(`${util.terminusdbScript()} doc insert ${db} --data='${JSON.stringify(instance2)}'`)
      await execEnv(`${util.terminusdbScript()} doc insert ${db} --data='${JSON.stringify(instance3)}'`)
      const r1 = await execEnv(`${util.terminusdbScript()} log ${db} -j -s 0 -c 2`)
      const log1 = JSON.parse(r1.stdout)
      expect(log1.length).to.equal(2)

      await execEnv(`${util.terminusdbScript()} db delete ${db}`)
    })
    it('includes document diffs in the log with --diff', async function () {
      const db = `admin/${util.randomString()}`
      await execEnv(`${util.terminusdbScript()} db create ${db}`)
      const schema = {
        '@id': 'Thing',
        '@type': 'Class',
        negativeInteger: 'xsd:negativeInteger',
      }
      await execEnv(`${util.terminusdbScript()} doc insert ${db} -g schema --data='${JSON.stringify(schema)}'`)

      const id = `Thing/${util.randomString()}`
      await execEnv(`${util.terminusdbScript()} doc insert ${db} --data='${JSON.stringify({ '@id': id, negativeInteger: -88 })}'`)
      await execEnv(`${util.terminusdbScript()} doc replace ${db} --data='${JSON.stringify({ '@id': id, negativeInteger: -89 })}'`)

      const r = await execEnv(`${util.terminusdbScript()} log ${db} -j -c 2 --diff`)
      const log = JSON.parse(r.stdout)
      expect(log.length).to.equal(2)

      const update = log[0]
      expect(update.diff).to.be.an('array').with.lengthOf(1)
      expect(update.diff[0]['@id']).to.equal(id)
      expect(update.diff[0].negativeInteger['@op']).to.equal('SwapValue')
      expect(update.diff[0].negativeInteger['@before']).to.equal(-88)
      expect(update.diff[0].negativeInteger['@after']).to.equal(-89)

      const insert = log[1]
      expect(insert.diff).to.be.an('array').with.lengthOf(1)
      expect(insert.diff[0]['@op']).to.equal('Insert')
      expect(insert.diff[0]['@insert']['@id']).to.equal(id)

      const human = await execEnv(`${util.terminusdbScript()} log ${db} -c 1 --diff`)
      expect(human.stdout).to.include('Diff:')
      expect(human.stdout).to.include('SwapValue')

      await execEnv(`${util.terminusdbScript()} db delete ${db}`)
    })

    it('includes document diffs in the history with --diff', async function () {
      const db = `admin/${util.randomString()}`
      await execEnv(`${util.terminusdbScript()} db create ${db}`)
      const schema = {
        '@id': 'Thing',
        '@type': 'Class',
        negativeInteger: 'xsd:negativeInteger',
      }
      await execEnv(`${util.terminusdbScript()} doc insert ${db} -g schema --data='${JSON.stringify(schema)}'`)

      const id = `Thing/${util.randomString()}`
      await execEnv(`${util.terminusdbScript()} doc insert ${db} --data='${JSON.stringify({ '@id': id, negativeInteger: -88 })}'`)
      await execEnv(`${util.terminusdbScript()} doc replace ${db} --data='${JSON.stringify({ '@id': id, negativeInteger: -89 })}'`)

      const r = await execEnv(`${util.terminusdbScript()} history ${db} -i '${id}' -j --diff`)
      const history = JSON.parse(r.stdout)
      expect(history.length).to.equal(2)

      expect(history[0].diff.negativeInteger['@op']).to.equal('SwapValue')
      expect(history[0].diff.negativeInteger['@before']).to.equal(-88)
      expect(history[0].diff.negativeInteger['@after']).to.equal(-89)
      expect(history[1].diff['@op']).to.equal('Insert')

      const human = await execEnv(`${util.terminusdbScript()} history ${db} -i '${id}' --diff`)
      expect(human.stdout).to.include('Diff:')
      expect(human.stdout).to.include('SwapValue')

      await execEnv(`${util.terminusdbScript()} db delete ${db}`)
    })
  })
})
