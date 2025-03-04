export const waccLanguage = {
  defaultToken: 'invalid',
  tokenPostfix: '.wacc',

  keywords: [
    'true', 'false', 'null',
    'len', 'ord', 'chr',
    'int', 'bool', 'char', 'string', 'pair',
    'begin', 'end', 'is',
    'skip', 'read', 'free', 'return', 'exit', 'print', 'println',
    'if', 'then', 'else', 'fi',
    'while', 'do', 'done',
    'newpair', 'call', 'fst', 'snd'
  ],

  typeKeywords: [
    'int', 'bool', 'char', 'string', 'pair'
  ],

  operators: [
    '+', '-', '*', '/', '%',
    '>', '>=', '<', '<=', '==', '!=',
    '&&', '||', '!',
    '=',
    ';',
    ',',
    '[', ']',
    '(', ')'
  ],

  symbols: /[=><!\+\-\*\/%&\|,;\[\]\(\)]+/,

  tokenizer: {
    root: [
      // Comments
      [/#.*$/, 'comment'],

      // Keywords and identifiers
      [/[a-zA-Z_]\w*/, { cases: {
        '@typeKeywords': 'type',
        '@keywords': 'keyword',
        '@default': 'identifier'
      }}],

      // Whitespace
      { include: '@whitespace' },

      // Delimiters and operators
      [/[\[\]()]/, '@brackets'],
      [/[<>](?!@symbols)/, '@brackets'],
      [/@symbols/, { cases: { '@operators': 'operator', '@default': '' } }],

      // Numbers
      [/\d+/, 'number'],

      // Strings
      [/"([^"\\]|\\.)*$/, 'string.invalid'],
      [/"/, { token: 'string.quote', next: '@string' }],

      // Characters
      [/'[^\\']'/, 'string'],
      [/(')(@escapes)(')/, ['string', 'string.escape', 'string']],
      [/'/, 'string.invalid']
    ],

    string: [
      [/[^\\"]+/, 'string'],
      [/@escapes/, 'string.escape'],
      [/\\./, 'string.escape.invalid'],
      [/"/, { token: 'string.quote', next: '@pop' }]
    ],

    whitespace: [
      [/[ \t\r\n]+/, 'white'],
      [/#.*$/, 'comment'],
    ],
  },

  escapes: /\\(?:[abfnrtv\\"']|x[0-9A-Fa-f]{1,4}|u[0-9A-Fa-f]{4}|U[0-9A-Fa-f]{8})/,
}; 