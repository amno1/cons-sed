// 3x3-node.js --- replace quoted strings in a file, for 3x3-node.lisp
// Copyright (C) 2026  Arthur Miller
//
// Usage: node 3x3-node.js first|fixed FILE
//
// Neither pattern can match across lines, so one replace on the whole file
// gives the same result as one per line, and is Node's fastest way.

const fs = require('fs');

const patterns = {
  // the pattern the job began with, which can take exponential time
  first: /(["'`])(?:\\.|(?!\1).)*?\1/g,
  // the one that replaced it
  fixed: /(["'`])(?:(?:\\.|(?!\1)[^\\\n\r\u2028\u2029])*?\1|(?:\\.|(?!\1)[^\\\n\r\u2028\u2029])*\\\1)/g,
};

const [which, file] = process.argv.slice(2);
const text = fs.readFileSync(file, 'utf8');
process.stdout.write(text.replace(patterns[which], '<quoted>'));
