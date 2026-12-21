import unittest

from contracts import ltx_parents, lua_modules, require_function, xml_targets


class ContractTest(unittest.TestCase):
    def test_function(self):
        modules = lua_modules({'quest.script': 'function give() end\nlocal function secret() end'})
        require_function(modules, 'bar.ltx:5', 'quest.give')
        with self.assertRaisesRegex(ValueError, 'bar.ltx:5: missing function quest.secret'):
            require_function(modules, 'bar.ltx:5', 'quest.secret')

    def test_module(self):
        lua_modules({'one/a.script': '', 'two/b.script': ''})
        with self.assertRaisesRegex(ValueError, 'two/A.script: duplicate module a, also one/a.script'):
            lua_modules({'one/a.script': '', 'two/A.script': ''})

    def test_parent(self):
        source = {'weapon.ltx': '; test\n[item]:base, hud', 'items.ltx': '[base]\n[hud]'}
        ltx_parents(source)
        source['items.ltx'] = '[base]'
        with self.assertRaisesRegex(ValueError, 'weapon.ltx:2: missing parent hud'):
            ltx_parents(source)

    def test_xml(self):
        base = '<root><a id="one"/><a id="two"/></root>'
        patch = '<root><a id="one" override="replace"/></root>'
        xml_targets(base, patch, 'mod.xml')
        xml_targets(base, '<root><a id="three" override="add"/></root>', 'mod.xml')
        with self.assertRaisesRegex(ValueError, 'mod.xml:/root/a.*three.*missing target'):
            xml_targets(base, patch.replace('one', 'three'), 'mod.xml')
        with self.assertRaisesRegex(ValueError, 'ambiguous target'):
            xml_targets(base, '<root><a override="remove"/></root>', 'mod.xml')


if __name__ == '__main__':
    unittest.main()
