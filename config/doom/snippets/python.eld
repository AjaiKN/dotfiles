python-mode python-ts-mode python-base-mode

(__contains "def __contains__(self, el):" n> r n> "pass" %)
(__enter "def __enter__(self):" n> r n> "return self" %)
(__eq "def __eq__(self, other):" n> "return self." (p "" prop) " == other." (p prop) %)
(__exit "def __exit__(self, type, value, traceback):" n> p n> "pass" %)
;; (__getitem__ "def __len__(self):" n> p n> "pass")
(__iter "def __iter__(self):" n> "return " r %)
(__new "def __new__(mcs, name, bases, dict):" n> p n> "return type.__new__(mcs, name, bases, dict)" %)
;; (__setitem__ "__all__ = [" n> p n> "]")
;; (arg "parser.add_argument('-" p "', '--" p "'," n> p ")")
;; (arg_positional "parser.add_argument('" p "', " p ")")
;; (assert "assert " r)
;; (assertEqual "self.assertEqual(" p ", " p ")")
;; (assertFalse "self.assertFalse(" p ")")
;; (assertIn "self.assertIn(" p ", " p ")")
;; (assertNotEqual "self.assertNotEqual(" p ", " p ")")
;; (assertRaises "assertRaises(" p ", " p ")")
;; (assertRaises-with "with self.assertRaises(" p "):" n> r)
;; (assertTrue "self.assertTrue(" p ")")
;; (celery_pdb "from celery.contrib import rdb; rdb.set_trace()")
(class "class " p "(" p "):" n> r %)
(classmethod "@classmethod" n> "def " p "(cls, " p "):" n> r %)
(decorator "def " (p "" fname) "(func):" n>
           p n>
           "def _" fname "(*args, **kwargs):" n>
           p n>
           "ret = func(*args, **kwargs)" n>
           p n>
           "return ret" n
           n>
           "return _" fname %)
(def    "def " p "(" p "):" n> r %)
(defdoc "def " p "(" p "):" n> "\"\"\"" p "\"\"\"" n> r %)
(doc "\"\"\"" r "\"\"\"" %)
(doctest ">>> " p n> q %)
(for "for " p " in " p ":" n> r %)
(from "from " p " import " p %)
(if "if " p ":" n> r %)
(ife "if " p ":" n> p n> "else:" n> r %)
(ifmain "if __name__ == '__main__':" n> r %)
(ig "# type: ignore" % >)
;; (import "import " p q)
;; (init "def __init__(self" p "):" n> q)
;; (init_docstring "def __init__(self" p "):" n> "\"\"\"" p "\"\"\"" n> q)
;; (interact "import code; code.interact(local=locals())")
;; (ipdb_trace "import ipdb; ipdb.set_trace()")
(lambda "lambda " p ": " r)
(comp "[" p " for " p " in " p "]" q)
;; (logger_name "logger = logging.getLogger(__name__)")
;; (logging "logger = logging.getLogger(\"" p "\")" n> "logger.setLevel(logging." p ")")
(main "def main():" n> r)
;; (metaclass "__metaclass__ = type")
;; (method "def " p "(self" p "):" n> q)
;; (method_docstring "def " p "(self" p "):" n> "\"\"\"" p "\"\"\"" n> q)
;; (not_impl "raise NotImplementedError")
(np "import numpy as np" n> q)
;; (parse_args "def parse_arguments():" n> "parser = argparse.ArgumentParser(description='" p "')" n> p n> "return parser.parse_args()")
(pd "import pandas as pd" n> q)
(tf "import tensorflow as tf" n> q)
;; (tr & "import " p "; " p ".set_trace()" q)
;; (parser "parser = argparse.ArgumentParser(description='" p "')" n> q)
;; (pass "pass")
(print "print(" p ")")
(prop    "def " (p "foo" propname) "():"
      n>   "doc = \"\"\"" (p "Docstring") "\"\"\""
      n>   "def fget(self):"
      n>     "return self._" propname
      n>
      n>   "def fset(self, value):"
      n>     "self._" propname " = value"
      n>
      n>   "def fdel(self):"
      n>     "del self._" propname
      n>     "return locals()"
      n> propname " = property(**" propname "())")
(regex p " = re.compile(r\"" p "\")")
;; (__repr__ "def __repr__(self):" n> q)
;; (return "return " q)
;; (script "#!/usr/bin/env python" n n> "def main():" n> "pass" n n> "if __name__ == '__main__':" n> "main()")
;; (self "self." q)
;; (self_without_dot "self")
(selfassign "self." (p "" prop) " = " prop)
(setdef (p "var") ".setdefault(" (p "key") ", []).append(" (p "value") ")")
(setup "from setuptools import setup" n n> "package = '" p "'" n> "version = '" p "'" n n> "setup(name=package," n> "version=version," n> "description=\"" p "\"," n> "url='" p "'" p ")")
;; (shebang_line "#!/usr/bin/env python" n> q)
;; (size "sys.getsizeof(" p ")")
(static "@staticmethod" n> "def " p "(" p "):" n> q)
;; (__str__ "def __str__(self):" n> q)
(super "super(" (p "Class") ", self)." (p "fn") "(" (p "args") ")")
(test_class "class Test" p "(" p "):" n> q)
(test_file "import unittest" n>
           "from " p " import *" n>
           r n>
           "if __name__ == '__main__':" n>
             "unittest.main()")
;; (trace "import pdb; pdb.set_trace()")
(try "try:" n>
       R n>
     "except " p ":" n>
       q)
;; (tryelse "try:" n> p n> "except " p ":" n> p n> "else:" n> q)
;; (__unicode__ "def __unicode__(self):" n> q)
(utf8 "# -*- coding: utf-8 -*-")
(while "while " p ":" n> q)
(with "with " p p ":" n> q)
;; (with_statement "from __future__ import with_statement")

(withopn "with open(" (p "path")
                      ", encoding=\"" (p "utf-8") "\""
                      ", mode=\"" (p "r") "\""
                  ") as " (p "file") ":" n>
           r)

(impas "import " (p "lib") " as " (p "alias") n q)
