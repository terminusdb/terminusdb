const { expect } = require('chai')
const { Agent, api, db, document, triples, woql } = require('../lib')

const key = { '@type': 'Random' }
const schemaOf = (name) => `terminusdb:///schema#${name}`
const dataOf = (name) => `terminusdb:///data/${name}`

const node = (name) => ({ '@type': 'NodeValue', node: name })
const nodeVariable = (name) => ({ '@type': 'NodeValue', variable: name })
const valueNode = (name) => ({ '@type': 'Value', node: name })
const valueVariable = (name) => ({ '@type': 'Value', variable: name })
const and = (...queries) => ({ '@type': 'And', and: queries })
const triple = (operation, subject, predicate, object) => ({
  '@type': operation,
  subject,
  predicate: node(predicate),
  object,
})

function dictionary (value) {
  if (Array.isArray(value)) {
    return { '@type': 'Value', list: value.map(dictionary) }
  }
  if (typeof value === 'object') {
    const data = Object.entries(value).map(([field, member]) => ({ '@type': 'FieldValuePair', field, value: dictionary(member) }))
    return { '@type': 'Value', dictionary: { '@type': 'DictionaryTemplate', data } }
  }
  return { '@type': 'Value', data: { '@type': 'xsd:string', '@value': value } }
}

const documentQuery = (operation, doc) => ({ '@type': operation, document: dictionary(doc) })

const alone = (target) => target
const inASet = (target) => [target]
const afterARightOne = (target) => ['Right/r', target]
const inAGrid = (target) => [['Right/r', target]]

// The class of the document, the way it holds the reference, and the witness.
const kinds = [
  ['a required property', 'Required', alone, 'instance_not_of_class'],
  ['an inherited property', 'Heir', alone, 'instance_not_of_class'],
  ['an Optional', 'WithOptional', alone, 'instance_not_of_class'],
  ['a Set', 'WithSet', inASet, 'instance_not_of_class'],
  ['a Set with a cardinality', 'WithBoundedSet', inASet, 'instance_not_of_class'],
  ['a Cardinality', 'WithCardinality', inASet, 'instance_not_of_class'],
  ['a choice of @oneOf', 'WithChoice', alone, 'instance_not_of_class'],
  ['a TaggedUnion', 'Union', alone, 'instance_not_of_class'],
  ['a List', 'WithList', afterARightOne, 'list_element_of_wrong_type'],
  ['an Array', 'WithArray', afterARightOne, 'array_instance_not_of_class'],
  ['an Array of two dimensions', 'WithGrid', inAGrid, 'array_instance_not_of_class'],
]

describe('document-range-check', function () {
  let agent

  beforeEach(async function () {
    agent = new Agent().auth()
    await db.create(agent)
    await document.insert(agent, {
      schema: [
        { '@type': 'Class', '@id': 'Right', '@key': key },
        { '@type': 'Class', '@id': 'Below', '@inherits': 'Right', '@key': key },
        { '@type': 'Class', '@id': 'Wrong', '@key': key },
        { '@type': 'Class', '@id': 'Part', '@subdocument': [], '@key': key },
        { '@type': 'Class', '@id': 'OtherPart', '@subdocument': [], '@key': key },
        { '@type': 'Enum', '@id': 'Color', '@value': ['red', 'blue'] },
        { '@type': 'Class', '@id': 'Required', '@key': key, ref: 'Right', note: { '@type': 'Optional', '@class': 'xsd:string' } },
        { '@type': 'Class', '@id': 'Heir', '@inherits': 'Required', '@key': key },
        { '@type': 'Class', '@id': 'Narrower', '@inherits': 'Required', '@key': key, ref: 'Below' },
        { '@type': 'Class', '@id': 'Reverse', '@key': key, ref: 'Wrong' },
        { '@type': 'Class', '@id': 'WithOptional', '@key': key, ref: { '@type': 'Optional', '@class': 'Right' } },
        { '@type': 'Class', '@id': 'WithSet', '@key': key, ref: { '@type': 'Set', '@class': 'Right' } },
        { '@type': 'Class', '@id': 'WithBoundedSet', '@key': key, ref: { '@type': 'Set', '@class': 'Right', '@min_cardinality': 0, '@max_cardinality': 3 } },
        { '@type': 'Class', '@id': 'WithCardinality', '@key': key, ref: { '@type': 'Cardinality', '@class': 'Right', '@min_cardinality': 1, '@max_cardinality': 3 } },
        { '@type': 'Class', '@id': 'WithChoice', '@key': key, '@oneOf': { ref: 'Right', text: 'xsd:string' } },
        { '@type': 'TaggedUnion', '@id': 'Union', '@key': key, ref: 'Right', text: 'xsd:string' },
        { '@type': 'Class', '@id': 'WithList', '@key': key, ref: { '@type': 'List', '@class': 'Right' } },
        { '@type': 'Class', '@id': 'WithArray', '@key': key, ref: { '@type': 'Array', '@class': 'Right' } },
        { '@type': 'Class', '@id': 'WithGrid', '@key': key, ref: { '@type': 'Array', '@class': 'Right', '@dimensions': 2 } },
        { '@type': 'Class', '@id': 'Whole', '@key': key, part: { '@type': 'Optional', '@class': 'Part' } },
        { '@type': 'Class', '@id': 'Painted', '@key': key, color: 'Color' },
      ],
    })
    await document.insert(agent, {
      instance: [
        { '@type': 'Right', '@id': 'Right/r' },
        { '@type': 'Below', '@id': 'Below/b' },
        { '@type': 'Wrong', '@id': 'Wrong/w' },
      ],
    })
  })

  afterEach(async function () {
    await db.delete(agent)
  })

  const insert = (doc) => agent.post(api.path.document(agent)).query({ author: 'a', message: 'm' }).send(doc)
  const replace = (doc) => agent.put(api.path.document(agent)).query({ author: 'a', message: 'm' }).send(doc)
  const run = (query) => woql.post(agent, query).unverified()
  const read = async (id) => (await document.get(agent, { query: { id } })).body
  const expectGone = async (id) => expect((await document.get(agent, { query: { type: 'Required', as_list: true } })).body.map((doc) => doc['@id'])).to.not.include(id)
  const turtle = async () => (await triples.getFromBranch(agent)).body

  function accepted (r) {
    expect(r.status, r.text).to.equal(200)
  }

  function refused (r, type) {
    expect(r.status, r.text).to.equal(400)
    const error = r.body['api:error']
    const witness = error['api:witness'] || error['api:witnesses'][0]
    expect(witness['@type'], r.text).to.equal(type)
    return witness
  }

  function namesEverything (witness, id) {
    expect(witness).to.include({
      subject: dataOf(id),
      predicate: schemaOf('ref'),
      class: schemaOf('Right'),
      actual_class: schemaOf('Wrong'),
    })
    expect(witness.instance || witness.object).to.equal(dataOf('Wrong/w'))
  }

  for (const [name, type, holding, expected] of kinds) {
    describe(`a document of another class in ${name}`, function () {
      const id = `${type}/x`
      const right = { '@type': type, '@id': id, ref: holding('Right/r') }
      const wrong = { '@type': type, '@id': id, ref: holding('Wrong/w') }

      it('is refused by a document insert, and a subclass is not', async function () {
        namesEverything(refused(await insert(wrong), expected), id)
        accepted(await insert({ ...right, ref: holding('Below/b') }))
      })

      it('is refused when the same commit inserts it', async function () {
        refused(await insert([{ ...wrong, ref: holding('Wrong/new') }, { '@type': 'Wrong', '@id': 'Wrong/new' }]), expected)
        accepted(await insert([{ ...right, ref: holding('Right/new') }, { '@type': 'Right', '@id': 'Right/new' }]))
      })

      it('is refused by a document replace, which changes nothing', async function () {
        accepted(await insert(right))
        const before = await read(id)
        namesEverything(refused(await replace(wrong), expected), id)
        expect(await read(id)).to.deep.equal(before)
      })

      it('is refused by InsertDocument and UpdateDocument', async function () {
        namesEverything(refused(await run(documentQuery('InsertDocument', wrong)), expected), id)
        accepted(await run(documentQuery('InsertDocument', right)))
        namesEverything(refused(await run(documentQuery('UpdateDocument', wrong)), expected), id)
      })

      it('is refused by a Turtle insert and a Turtle replace', async function () {
        const empty = await turtle()
        accepted(await insert(right))
        const stored = await turtle()
        const changed = stored.replace(/((?:scm:ref|sys:value|rdf:first)\s+)<Right\/r>(?![\s\S]*(?:scm:ref|sys:value|rdf:first)\s+<Right\/r>)/, '$1<Wrong/w>')
        expect(changed).to.not.equal(stored)
        namesEverything(refused(await triples.replaceIntoBranch(agent, changed).unverified(), expected), id)
        await triples.replaceIntoBranch(agent, empty)
        namesEverything(refused(await triples.insertIntoBranch(agent, changed).unverified(), expected), id)
        await triples.insertIntoBranch(agent, stored)
      })

      it('keeps the error of a document that does not exist', async function () {
        const r = await insert({ ...wrong, ref: holding('Wrong/none') })
        expect(r.status, r.text).to.equal(400)
        expect(r.body['api:error']['api:witnesses'][0]['@type']).to.match(/^references_untyped/)
      })
    })
  }

  for (const [name, type, holding] of kinds.filter(([, , , witness]) => witness === 'instance_not_of_class')) {
    it(`gives the same witness for AddTriple in ${name}`, async function () {
      const id = `${type}/x`
      accepted(await insert({ '@type': type, '@id': id, ref: holding('Right/r') }))
      const r = await run(and(
        triple('DeleteTriple', node(id), 'ref', valueNode('Right/r')),
        triple('AddTriple', node(id), 'ref', valueNode('Wrong/w')),
      ))
      namesEverything(refused(r, 'instance_not_of_class'), id)
    })
  }

  it('refuses AddTriple of another class in a cell of a List', async function () {
    accepted(await insert({ '@type': 'WithList', '@id': 'WithList/x', ref: ['Right/r', 'Right/r', 'Right/r'] }))
    const r = await run(and(
      triple('Triple', node('WithList/x'), 'ref', valueVariable('First')),
      triple('Triple', nodeVariable('First'), 'rdf:rest', valueVariable('Second')),
      triple('DeleteTriple', nodeVariable('Second'), 'rdf:first', valueNode('Right/r')),
      triple('AddTriple', nodeVariable('Second'), 'rdf:first', valueNode('Wrong/w')),
    ))
    namesEverything(refused(r, 'list_element_of_wrong_type'), 'WithList/x')
  })

  it('refuses AddTriple of another class in an Array', async function () {
    accepted(await insert({ '@type': 'WithArray', '@id': 'WithArray/x', ref: ['Right/r'] }))
    const r = await run(and(
      triple('Triple', node('WithArray/x'), 'ref', valueVariable('Entry')),
      triple('DeleteTriple', nodeVariable('Entry'), 'sys:value', valueNode('Right/r')),
      triple('AddTriple', nodeVariable('Entry'), 'sys:value', valueNode('Wrong/w')),
    ))
    namesEverything(refused(r, 'array_instance_not_of_class'), 'WithArray/x')
  })

  it('refuses a Turtle replace that adds a cell with another class to a List', async function () {
    accepted(await insert({ '@type': 'WithList', '@id': 'WithList/x', ref: ['Right/r', 'Right/r'] }))
    const longer = (member) => (stored) =>
      stored.replace('rdf:rest rdf:nil', 'rdf:rest <Cons/added>') + `\n<Cons/added> a rdf:List ; rdf:first <${member}> ; rdf:rest rdf:nil .\n`
    const stored = await turtle()
    namesEverything(refused(await triples.replaceIntoBranch(agent, longer('Wrong/w')(stored)).unverified(), 'list_element_of_wrong_type'), 'WithList/x')
    await triples.replaceIntoBranch(agent, longer('Below/b')(stored))
    expect((await read('WithList/x')).ref).to.deep.equal(['Right/r', 'Right/r', 'Below/b'])
  })

  it('refuses a document in place of a List or an Array', async function () {
    const prefixes = '@prefix scm: <terminusdb:///schema#> . @base <terminusdb:///data/> .\n'
    refused(await triples.insertIntoBranch(agent, `${prefixes}<WithList/x> a scm:WithList ; scm:ref <Right/r> .`).unverified(), 'not_a_valid_list')
    refused(await triples.insertIntoBranch(agent, `${prefixes}<WithArray/x> a scm:WithArray ; scm:ref <Right/r> .`).unverified(), 'array_instance_not_of_class')
  })

  it('refuses a node that is no member of an Enum in a Turtle insert', async function () {
    const painted = (color) => `@prefix scm: <terminusdb:///schema#> . @base <terminusdb:///data/> .\n<Painted/x> a scm:Painted ; scm:color <${schemaOf(color)}> .`
    expect(refused(await triples.insertIntoBranch(agent, painted('Color/green')).unverified(), 'instance_not_of_class'))
      .to.include({ class: schemaOf('Color'), instance: schemaOf('Color/green') })
    await triples.insertIntoBranch(agent, painted('Color/red'))
  })

  it('holds a value to the narrower range that a subclass declares', async function () {
    const witness = refused(await insert({ '@type': 'Narrower', ref: 'Right/r' }), 'instance_not_of_class')
    expect(witness).to.include({ class: schemaOf('Below'), actual_class: schemaOf('Right') })
    accepted(await insert({ '@type': 'Narrower', ref: 'Below/b' }))
  })

  it('refuses another subdocument class, given as a subdocument, a reference or a link from it', async function () {
    refused(await insert([{ '@type': 'Whole', part: 'Wrong/w' }]), 'instance_not_of_class')
    const linked = (type) => [{ '@type': 'Whole', '@capture': 'whole' }, { '@type': type, '@linked-by': { '@ref': 'whole', '@property': 'part' } }]
    expect(refused(await insert(linked('OtherPart')), 'instance_not_of_class'))
      .to.include({ predicate: schemaOf('part'), class: schemaOf('Part'), actual_class: schemaOf('OtherPart') })
    accepted(await insert(linked('Part')))
    const inside = await insert({ '@type': 'Whole', part: { '@type': 'OtherPart' } })
    expect(inside.status, inside.text).to.equal(400)
    accepted(await insert({ '@type': 'Whole', part: { '@type': 'Part' } }))
  })

  it('refuses another class for a document whose links do not fit it', async function () {
    accepted(await insert({ '@type': 'Required', '@id': 'Required/x', ref: 'Right/r' }))
    const stored = await turtle()
    const changed = stored.replace('a scm:Required', 'a scm:Reverse')
    expect(changed).to.not.equal(stored)
    expect(refused(await triples.replaceIntoBranch(agent, changed).unverified(), 'instance_not_of_class'))
      .to.include({ class: schemaOf('Wrong'), actual_class: schemaOf('Right') })
  })

  describe('a change inside a List that is stored', function () {
    const setSchema = (schema) => agent.put(api.path.db(agent)).send({ schema })
    const add = (subject, predicate, object) => triple('AddTriple', node(subject), predicate, valueNode(object))
    const remove = (subject, predicate, object) => triple('DeleteTriple', node(subject), predicate, valueNode(object))
    const cell = (id, member, rest) => [add(id, 'rdf:type', 'rdf:List'), add(id, 'rdf:first', member), add(id, 'rdf:rest', rest)]

    // The cells of a List, in order.
    async function cells (id) {
      const links = (await run(triple('Triple', nodeVariable('From'), 'rdf:rest', valueVariable('To')))).body.bindings
      const next = new Map(links.map(({ From, To }) => [From, To]))
      let at = (await run(triple('Triple', node(id), 'ref', valueVariable('Head')))).body.bindings[0].Head
      const found = []
      for (; next.has(at); at = next.get(at)) { found.push(at) }
      return found
    }

    async function store (type, id, ref) {
      accepted(await setSchema(false))
      accepted(await insert({ '@type': type, '@id': id, ref }))
      accepted(await setSchema(true))
      return cells(id)
    }

    for (const others of [false, true]) {
      describe(others ? 'with Lists of other classes in the schema' : 'with one List in the schema', function () {
        beforeEach(async function () {
          if (others) {
            await document.insert(agent, {
              schema: [
                { '@type': 'Class', '@id': 'WithNames', '@key': key, names: { '@type': 'List', '@class': 'xsd:string' } },
                { '@type': 'Class', '@id': 'WithWrongs', '@key': key, ref: { '@type': 'List', '@class': 'Wrong' } },
              ],
            })
          }
        })

        it('checks the member that takes the place of another', async function () {
          const [, second] = await store('WithList', 'WithList/x', ['Right/r', 'Right/r', 'Wrong/w'])
          const put = (member) => run(and(remove(second, 'rdf:first', 'Right/r'), add(second, 'rdf:first', member)))
          namesEverything(refused(await put('Wrong/w'), 'list_element_of_wrong_type'), 'WithList/x')
          accepted(await put('Below/b'))
          expect((await read('WithList/x')).ref).to.deep.equal(['Right/r', 'Below/b', 'Wrong/w'])
        })

        it('checks a cell that is put between two others, and not the cells after it', async function () {
          const [first, second] = await store('WithList', 'WithList/x', ['Right/r', 'Right/r', 'Wrong/w'])
          const put = (member) => run(and(remove(first, 'rdf:rest', second), add(first, 'rdf:rest', 'Cons/new'), ...cell('Cons/new', member, second)))
          namesEverything(refused(await put('Wrong/w'), 'list_element_of_wrong_type'), 'WithList/x')
          accepted(await put('Below/b'))
          expect((await read('WithList/x')).ref).to.deep.equal(['Right/r', 'Below/b', 'Right/r', 'Wrong/w'])
        })

        it('lets a cell be taken out before a wrong member that is stored', async function () {
          const [first, second, third] = await store('WithList', 'WithList/x', ['Right/r', 'Right/r', 'Wrong/w'])
          accepted(await run(and(
            remove(first, 'rdf:rest', second), remove(second, 'rdf:rest', third), remove(second, 'rdf:first', 'Right/r'), remove(second, 'rdf:type', 'rdf:List'),
            add(first, 'rdf:rest', third),
          )))
          expect((await read('WithList/x')).ref).to.deep.equal(['Right/r', 'Wrong/w'])
        })

        it('checks only the new cell at the head in a Turtle replace', async function () {
          await store('WithList', 'WithList/x', ['Right/r', 'Wrong/w'])
          const stored = await turtle()
          const withHead = (member) => stored.replace(/(<WithList\/x>[\s\S]*?scm:ref )(<[^>]+>)/, '$1<Cons/head>') +
            `\n<Cons/head> a rdf:List ; rdf:first <${member}> ; rdf:rest ${stored.match(/<WithList\/x>[\s\S]*?scm:ref (<[^>]+>)/)[1]} .\n`
          refused(await triples.replaceIntoBranch(agent, withHead('Wrong/w')).unverified(), 'list_element_of_wrong_type')
          await triples.replaceIntoBranch(agent, withHead('Below/b'))
          expect((await read('WithList/x')).ref).to.deep.equal(['Below/b', 'Right/r', 'Wrong/w'])
        })
      })
    }

    it('checks every cell that comes from the List of another property', async function () {
      await document.insert(agent, { schema: { '@type': 'Class', '@id': 'WithWrongs', '@key': key, ref: { '@type': 'List', '@class': 'Wrong' } } })
      accepted(await insert({ '@type': 'WithWrongs', '@id': 'WithWrongs/x', ref: ['Wrong/w', 'Wrong/w'] }))
      accepted(await insert({ '@type': 'WithList', '@id': 'WithList/x', ref: ['Right/r', 'Right/r'] }))
      const wrong = await cells('WithWrongs/x')
      const right = await cells('WithList/x')
      const r = await run(and(
        remove(wrong[0], 'rdf:rest', wrong[1]), add(wrong[0], 'rdf:rest', 'rdf:nil'),
        remove(right[1], 'rdf:rest', 'rdf:nil'), add(right[1], 'rdf:rest', wrong[1]),
      ))
      namesEverything(refused(r, 'list_element_of_wrong_type'), 'WithList/x')
    })
  })

  describe('a wrong link that is in the store', function () {
    const id = 'Required/old'
    const setSchema = (schema) => agent.put(api.path.db(agent)).send({ schema })

    beforeEach(async function () {
      // A data product without its schema check takes the document.
      accepted(await setSchema(false))
      accepted(await insert({ '@type': 'Required', '@id': id, ref: 'Wrong/w' }))
      accepted(await setSchema(true))
    })

    it('can be read and matched', async function () {
      expect(await read(id)).to.deep.equal({ '@id': id, '@type': 'Required', ref: 'Wrong/w' })
      const r = await run(triple('Triple', nodeVariable('Subject'), 'ref', valueNode('Wrong/w')))
      expect(r.body.bindings).to.deep.equal([{ Subject: id }])
    })

    it('does not stop a write that leaves it as it is', async function () {
      accepted(await replace({ '@type': 'Required', '@id': id, ref: 'Wrong/w', note: 'changed' }))
      accepted(await insert({ '@type': 'Required', ref: 'Right/r' }))
      expect(await read(id)).to.include({ ref: 'Wrong/w', note: 'changed' })
    })

    it('can be repaired', async function () {
      accepted(await replace({ '@type': 'Required', '@id': id, ref: 'Right/r' }))
      expect((await read(id)).ref).to.equal('Right/r')
    })

    it('can be deleted with its document', async function () {
      await document.delete(agent, { query: { id } })
      await expectGone(id)
    })

    it('can be deleted by DeleteDocument', async function () {
      accepted(await run({ '@type': 'DeleteDocument', identifier: node(id) }))
      await expectGone(id)
    })
  })
})
