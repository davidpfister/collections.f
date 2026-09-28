/*
 @licstart  The following is the entire license notice for the JavaScript code in this file.

 The MIT License (MIT)

 Copyright (C) 1997-2020 by Dimitri van Heesch

 Permission is hereby granted, free of charge, to any person obtaining a copy of this software
 and associated documentation files (the "Software"), to deal in the Software without restriction,
 including without limitation the rights to use, copy, modify, merge, publish, distribute,
 sublicense, and/or sell copies of the Software, and to permit persons to whom the Software is
 furnished to do so, subject to the following conditions:

 The above copyright notice and this permission notice shall be included in all copies or
 substantial portions of the Software.

 THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR IMPLIED, INCLUDING
 BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY, FITNESS FOR A PARTICULAR PURPOSE AND
 NONINFRINGEMENT. IN NO EVENT SHALL THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM,
 DAMAGES OR OTHER LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
 OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE SOFTWARE.

 @licend  The above is the entire license notice for the JavaScript code in this file
*/
var NAVTREE =
[
  [ "collections.f", "index.html", [
    [ "Introduction", "index.html#autotoc_md0", [
      [ "About the Project", "index.html#autotoc_md1", null ],
      [ "Design principles", "index.html#autotoc_md2", [
        [ "Standard Fortran", "index.html#autotoc_md3", null ],
        [ "Common iterable abstraction", "index.html#autotoc_md4", null ],
        [ "Composable queries", "index.html#autotoc_md5", null ],
        [ "Strongly typed collections", "index.html#autotoc_md6", null ],
        [ "Explicit ownership", "index.html#autotoc_md7", null ],
        [ "Familiar semantics", "index.html#autotoc_md8", null ]
      ] ],
      [ "Installation", "index.html#autotoc_md9", [
        [ "Requirements", "index.html#autotoc_md10", null ],
        [ "Building", "index.html#autotoc_md11", [
          [ "Get the code", "index.html#autotoc_md12", null ],
          [ "Build with fpm", "index.html#autotoc_md13", null ]
        ] ]
      ] ],
      [ "Quick Start", "index.html#autotoc_md14", [
        [ "Creating a collection", "index.html#autotoc_md15", null ],
        [ "Iterating over a collection", "index.html#autotoc_md16", null ],
        [ "Filtering", "index.html#autotoc_md17", null ],
        [ "Transforming", "index.html#autotoc_md18", null ],
        [ "Taking and skipping elements", "index.html#autotoc_md19", null ],
        [ "Removing duplicates", "index.html#autotoc_md20", null ],
        [ "Reversing", "index.html#autotoc_md21", null ],
        [ "Concatenating collections", "index.html#autotoc_md22", null ],
        [ "Combining two sequences", "index.html#autotoc_md23", null ],
        [ "Terminal operations", "index.html#autotoc_md24", null ],
        [ "Materializing a query", "index.html#autotoc_md25", null ]
      ] ],
      [ "Collections", "index.html#autotoc_md26", [
        [ "List", "index.html#autotoc_md27", null ],
        [ "Deque", "index.html#autotoc_md28", null ],
        [ "Queue", "index.html#autotoc_md29", null ],
        [ "Stack", "index.html#autotoc_md30", null ],
        [ "Set", "index.html#autotoc_md31", null ],
        [ "Map", "index.html#autotoc_md32", null ],
        [ "Tuples", "index.html#autotoc_md33", null ]
      ] ],
      [ "Contributing", "index.html#autotoc_md34", null ],
      [ "License", "index.html#autotoc_md35", null ]
    ] ],
    [ "Documentation", "pages.html", "pages" ],
    [ "Quickstart Guide", "md__c_1_2_users_2_david_pfister_2_git_hub_2sandbox_2collections_8f_2_8dox_2articles_2quickstart.html", [
      [ "Your first collection", "md__c_1_2_users_2_david_pfister_2_git_hub_2sandbox_2collections_8f_2_8dox_2articles_2quickstart.html#autotoc_md42", null ],
      [ "Iterating over a collection", "md__c_1_2_users_2_david_pfister_2_git_hub_2sandbox_2collections_8f_2_8dox_2articles_2quickstart.html#autotoc_md43", null ],
      [ "Filtering with <span class=\"tt\">where</span>", "md__c_1_2_users_2_david_pfister_2_git_hub_2sandbox_2collections_8f_2_8dox_2articles_2quickstart.html#autotoc_md44", null ],
      [ "Transforming elements with <span class=\"tt\">select</span>", "md__c_1_2_users_2_david_pfister_2_git_hub_2sandbox_2collections_8f_2_8dox_2articles_2quickstart.html#autotoc_md45", null ],
      [ "Chaining queries", "md__c_1_2_users_2_david_pfister_2_git_hub_2sandbox_2collections_8f_2_8dox_2articles_2quickstart.html#autotoc_md46", null ],
      [ "Limiting a sequence", "md__c_1_2_users_2_david_pfister_2_git_hub_2sandbox_2collections_8f_2_8dox_2articles_2quickstart.html#autotoc_md47", null ],
      [ "Removing duplicates", "md__c_1_2_users_2_david_pfister_2_git_hub_2sandbox_2collections_8f_2_8dox_2articles_2quickstart.html#autotoc_md48", null ],
      [ "Reversing a sequence", "md__c_1_2_users_2_david_pfister_2_git_hub_2sandbox_2collections_8f_2_8dox_2articles_2quickstart.html#autotoc_md49", null ],
      [ "Concatenating sequences", "md__c_1_2_users_2_david_pfister_2_git_hub_2sandbox_2collections_8f_2_8dox_2articles_2quickstart.html#autotoc_md50", null ],
      [ "Combining two sequences with <span class=\"tt\">zip</span>", "md__c_1_2_users_2_david_pfister_2_git_hub_2sandbox_2collections_8f_2_8dox_2articles_2quickstart.html#autotoc_md51", null ],
      [ "Terminal operations", "md__c_1_2_users_2_david_pfister_2_git_hub_2sandbox_2collections_8f_2_8dox_2articles_2quickstart.html#autotoc_md52", null ],
      [ "Materializing a query", "md__c_1_2_users_2_david_pfister_2_git_hub_2sandbox_2collections_8f_2_8dox_2articles_2quickstart.html#autotoc_md53", null ],
      [ "Working with tuples", "md__c_1_2_users_2_david_pfister_2_git_hub_2sandbox_2collections_8f_2_8dox_2articles_2quickstart.html#autotoc_md54", null ],
      [ "Putting it together", "md__c_1_2_users_2_david_pfister_2_git_hub_2sandbox_2collections_8f_2_8dox_2articles_2quickstart.html#autotoc_md55", null ]
    ] ],
    [ "API", "topics.html", "topics" ],
    [ "Files", "files.html", "files" ]
  ] ]
];

var NAVTREEINDEX =
[
"_array_8f90.html"
];

const SYNCONMSG = 'click to disable panel synchronization';
const SYNCOFFMSG = 'click to enable panel synchronization';
const LISTOFALLMEMBERS = 'List of all members';