'use client';

import { useState, useEffect } from 'react';
import Editor, { loader } from '@monaco-editor/react';
import { PlayIcon, ArrowDownTrayIcon } from '@heroicons/react/24/solid';
import { waccLanguage } from './waccLanguage';
import FileOperations from './components/FileOperations';
import type * as Monaco from 'monaco-editor';

// Example code showing ASCII table implementation
const exampleCode = `# Here is an example program:

begin
  bool printLine(int n) is
    int i = 0 ;
    while i < n do
      print "-" ;
      i = i + 1
    done ;
    println "" ;
    return true
  end

  bool printMap(int n) is
    print "|  " ;
    if n <100 then
      print " "
    else
      skip
    fi ;
    print n ;
    print " = " ;
    print chr n ;
    println "  |" ;
    return true
  end

  println "Ascii character lookup table:" ;
  bool r = call printLine(13) ;
  int num = ord ' ' ;
  while num < 127 do
    r = call printMap(num) ;
    num = num + 1
  done ;
  r = call printLine(13)
end`;

// Type definitions for hover content
interface HoverContent {
  value: string;
}

// Keyword descriptions for hover information
const keywordDescriptions: Record<string, string> = {
  // Control flow
  'begin': 'Marks the start of a program or function',
  'end': 'Marks the end of a program or function',
  'is': 'Used in function declarations',
  'if': 'Starts a conditional statement',
  'then': 'Marks the body of an if statement',
  'else': 'Alternative branch of an if statement',
  'fi': 'Ends an if statement',
  'while': 'Starts a while loop',
  'do': 'Marks the body of a while loop',
  'done': 'Ends a while loop',
  
  // Basic operations
  'skip': 'No-operation statement',
  'read': 'Reads input from stdin',
  'free': 'Frees allocated memory',
  'return': 'Returns from a function',
  'exit': 'Exits the program with a status code',
  'print': 'Prints to stdout without newline',
  'println': 'Prints to stdout with newline',
  
  // Functions and pairs
  'call': 'Calls a function',
  'newpair': 'Creates a new pair',
  'fst': 'Accesses first element of a pair',
  'snd': 'Accesses second element of a pair',
  
  // Built-in functions
  'len': 'Returns the length of an array',
  'ord': 'Returns the ASCII value of a character',
  'chr': 'Returns the character for an ASCII value',
  
  // Constants
  'true': 'Boolean constant true',
  'false': 'Boolean constant false',
  'null': 'Null reference'
};

// Type descriptions for hover information
const typeDescriptions: Record<string, string> = {
  'int': 'Integer type (32-bit signed)',
  'bool': 'Boolean type (true/false)',
  'char': 'Character type (ASCII)',
  'string': 'String type (array of chars)',
  'pair': 'Pair type (two elements)'
};

export default function Home() {
  const [code, setCode] = useState(exampleCode);
  const [output, setOutput] = useState('');
  const [assembly, setAssembly] = useState('');
  const [isRunning, setIsRunning] = useState(false);

  useEffect(() => {
    loader.init().then((monaco: typeof Monaco) => {
      // Register WACC language with syntax highlighting
      monaco.languages.register({ id: 'wacc' });
      monaco.languages.setMonarchTokensProvider('wacc', {
        ...waccLanguage,
        tokenizer: {
          root: [
            [/#.*$/, 'comment'],
            [/\b(begin|end|is|skip|read|free|return|exit|print|println|if|then|else|fi|while|do|done|newpair|call|fst|snd|null|len|ord|chr|pair)\b/, 'keyword'],
            [/\b(int|bool|char|string|pair)\b/, 'type'],
            [/\b(true|false)\b/, 'boolean'],
            [/\b\d+\b/, 'number'],
            [/'[^']*'/, 'string'],
            [/"[^"]*"/, 'string'],
            [/[+\-*\/%=!<>]=?|&&|\|\|/, 'operator'],
            [/[{}\[\]()]/, 'delimiter'],
            [/[a-zA-Z_]\w*/, 'identifier']
          ]
        }
      });
      
      // Add hover provider for showing information about code elements
      monaco.languages.registerHoverProvider('wacc', {
        provideHover: (model, position) => {
          const word = model.getWordAtPosition(position);
          if (!word) return null;

          let content = '';
          const range = {
            startLineNumber: position.lineNumber,
            endLineNumber: position.lineNumber,
            startColumn: word.startColumn,
            endColumn: word.endColumn
          };

          if (/^\d+$/.test(word.word)) {
            const num = parseInt(word.word);
            content = `**Number**: ${num}`;
            if (num >= 32 && num <= 126) {
              content += `\n\nASCII Character: '${String.fromCharCode(num)}'`;
            }
          } else if (keywordDescriptions[word.word]) {
            content = `**${word.word}** (keyword)\n\n${keywordDescriptions[word.word]}`;
          } else if (typeDescriptions[word.word]) {
            content = `**${word.word}** (type)\n\n${typeDescriptions[word.word]}`;
          }

          return content ? {
            range,
            contents: [{
              value: content,
              isTrusted: true
            }]
          } : null;
        }
      });

      // Add code completion provider for snippets and suggestions
      monaco.languages.registerCompletionItemProvider('wacc', {
        provideCompletionItems: (model, position) => {
          const word = model.getWordUntilPosition(position);
          const range = {
            startLineNumber: position.lineNumber,
            endLineNumber: position.lineNumber,
            startColumn: word.startColumn,
            endColumn: word.endColumn
          };

          // Define code snippets for common patterns
          const suggestions: Monaco.languages.CompletionItem[] = [
            {
              label: 'begin',
              kind: monaco.languages.CompletionItemKind.Keyword,
              insertText: 'begin\n  $0\nend',
              insertTextRules: monaco.languages.CompletionItemInsertTextRule.InsertAsSnippet,
              documentation: 'Program block',
              range
            },
            {
              label: 'if',
              kind: monaco.languages.CompletionItemKind.Keyword,
              insertText: 'if ${1:condition} then\n  $0\nelse\n  \nfi',
              insertTextRules: monaco.languages.CompletionItemInsertTextRule.InsertAsSnippet,
              documentation: 'If statement',
              range
            },
            {
              label: 'while',
              kind: monaco.languages.CompletionItemKind.Keyword,
              insertText: 'while ${1:condition} do\n  $0\ndone',
              insertTextRules: monaco.languages.CompletionItemInsertTextRule.InsertAsSnippet,
              documentation: 'While loop',
              range
            }
          ];

          return { suggestions };
        }
      });

      // Set editor theme with custom colors
      monaco.editor.defineTheme('wacc-dark', {
        base: 'vs-dark',
        inherit: true,
        rules: [
          { token: 'keyword', foreground: '6EE7B7' },
          { token: 'type', foreground: '93C5FD' },
          { token: 'number', foreground: 'F472B6' },
          { token: 'string', foreground: 'FDE68A' },
          { token: 'comment', foreground: '6B7280' },
          { token: 'operator', foreground: 'FF79C6' },
          { token: 'boolean', foreground: 'BD93F9' },
          { token: 'identifier', foreground: 'E5E7EB' }
        ],
        colors: {
          'editor.background': '#0A0F16',
          'editor.foreground': '#E5E7EB',
          'editor.lineHighlightBackground': '#1F2937',
          'editor.selectionBackground': '#374151',
          'editorCursor.foreground': '#6EE7B7',
          'editorLineNumber.foreground': '#4B5563',
          'editorLineNumber.activeForeground': '#9CA3AF',
          'editor.selectionHighlightBackground': '#374151',
          'editor.wordHighlightBackground': '#374151',
          'editor.wordHighlightStrongBackground': '#374151',
          'editorBracketMatch.background': '#374151',
          'editorHoverWidget.background': '#1F2937',
          'editorHoverWidget.border': '#374151',
          'editorSuggestWidget.background': '#1F2937',
          'editorSuggestWidget.border': '#374151',
          'editorSuggestWidget.selectedBackground': '#374151',
          'editorSuggestWidget.highlightForeground': '#6EE7B7'
        }
      });
      monaco.editor.setTheme('wacc-dark');
    });
  }, []);

  const runCode = async () => {
    setIsRunning(true);
    setOutput('');
    setAssembly('');
    try {
      const response = await fetch('/api/run', {
        method: 'POST',
        headers: {
          'Content-Type': 'application/json',
        },
        body: JSON.stringify({ code }),
      });
      
      const data = await response.json();
      console.log('Response data:', data);
      if (data.assembly) {
        console.log('Setting assembly:', data.assembly);
        setAssembly(data.assembly);
      }
      if (data.error) {
        setOutput(data.error);
      } else {
        setOutput(data.output || '');
      }
    } catch (error: any) {
      setOutput('Error running code: ' + error.message);
    }
    setIsRunning(false);
  };

  const downloadAssembly = () => {
    const blob = new Blob([assembly], { type: 'text/plain' });
    const url = window.URL.createObjectURL(blob);
    const a = document.createElement('a');
    a.href = url;
    a.download = 'output.s';
    document.body.appendChild(a);
    a.click();
    document.body.removeChild(a);
    window.URL.revokeObjectURL(url);
  };

  return (
    <main className="flex h-full flex-col bg-[#0A0F16]">
      <div className="flex items-center justify-between p-4 bg-[#0F1724] border-b border-[#1F2937]">
        <h1 className="text-xl font-bold text-gray-100">WACC 39 IDE</h1>
        <div className="flex items-center gap-4">
          <FileOperations onFileLoad={setCode} currentCode={code} />
          <button
            onClick={runCode}
            disabled={isRunning}
            className="flex items-center px-4 py-2 bg-emerald-600 text-white rounded-md hover:bg-emerald-700 disabled:opacity-50 transition-colors"
          >
            <PlayIcon className="h-5 w-5 mr-2" />
            {isRunning ? 'Running...' : 'Run'}
          </button>
          {assembly && (
            <button
              onClick={downloadAssembly}
              className="flex items-center px-4 py-2 bg-blue-600 text-white rounded-md hover:bg-blue-700 transition-colors"
            >
              <ArrowDownTrayIcon className="h-5 w-5 mr-2" />
              Download Assembly
            </button>
          )}
        </div>
      </div>
      
      <div className="flex flex-1 overflow-hidden">
        <div className="w-1/2 h-full">
          <Editor
            height="100%"
            defaultLanguage="wacc"
            value={code}
            onChange={value => setCode(value || '')}
            theme="wacc-dark"
            options={{
              minimap: { enabled: false },
              fontSize: 14,
              lineNumbers: 'on',
              roundedSelection: false,
              scrollBeyondLastLine: false,
              readOnly: false,
              automaticLayout: true,
              quickSuggestions: {
                other: true,
                comments: false,
                strings: false
              },
              suggestOnTriggerCharacters: true,
              acceptSuggestionOnEnter: 'on',
              tabSize: 2,
              wordBasedSuggestions: 'matchingDocuments'
            }}
          />
        </div>
        <div className="w-1/2 h-full flex flex-col">
          <div className="flex-1 overflow-auto">
            <div className="p-4 bg-[#0F1724]">
              <h2 className="text-sm font-semibold text-emerald-400 mb-2">Assembly Output</h2>
              <pre className="text-sm text-gray-300 font-mono whitespace-pre-wrap bg-[#0A0F16] p-4 rounded-md overflow-auto max-h-[calc(100vh-400px)] border border-[#1F2937]">
                {assembly || 'Run your code to see assembly...'}
              </pre>
            </div>
          </div>
          <div className="flex-1 border-t border-[#1F2937] overflow-auto">
            <div className="p-4 bg-[#0F1724]">
              <h2 className="text-sm font-semibold text-emerald-400 mb-2">Program Output</h2>
              <pre className={`text-sm font-mono whitespace-pre-wrap bg-[#0A0F16] p-4 rounded-md overflow-auto max-h-[calc(100vh-400px)] border border-[#1F2937] ${
                output.toLowerCase().includes('error') || output.toLowerCase().includes('failed') ? 'text-red-400' : 'text-gray-300'
              }`}>
                {output || 'Run your code to see output...'}
              </pre>
            </div>
          </div>
        </div>
      </div>
    </main>
  );
} 