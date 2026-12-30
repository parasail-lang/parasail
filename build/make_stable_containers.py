#!/usr/bin/env python3
"""Write the nested packages Stable of the containers in lib/ada_rts.

RM A.18.2 (237.1/5 .. 237.7/5) and the like define Stable by the enclosing
package: it has the subprograms with a parameter or result of the container
type, except for a list of those that tamper with the container.  Nearly all
of it can so be written by a program.  Run this after changing one of the
unbounded containers, and then make_bounded_containers.py, which uses it too:

    build/make_stable_containers.py
    build/make_bounded_containers.py

The packages are written between the two lines START and STOP, both in the
specification and in the body.
"""

import os
import re
import textwrap

DIR = os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__))),
                   'lib', 'ada_rts')

START = '   --  Written by build/make_stable_containers.py; do not edit.\n'
STOP = '   --  End of the text written by make_stable_containers.py\n'

TAMPERING = ['Tampering_With_Cursors_Prohibited',
             'Tampering_With_Elements_Prohibited',
             'Reserve_Capacity', 'Move', 'Clear']
MAP_CHANGES = ['Insert', 'Include', 'Delete', 'Exclude', 'Delete_First',
               'Delete_Last']
SET_PROCEDURES = ['Union', 'Intersection', 'Difference',
                  'Symmetric_Difference']


class Unit:
    """What is particular to a container.

    omitted    Subprograms that Stable does not have
    procedures Those that are omitted if they are procedures
    reference  Expressions for the element, for each type of the parameter
               that designates it
    start      Statements that give an iterator its first element, for each
               name of a function that returns an iterator
    """

    def __init__(self, kind, short, omitted, reference, start,
                 reversible=True, procedures=(), sorting=False,
                 variable=True, access='Element_Access'):
        self.kind = kind
        self.short = short
        self.omitted = set(TAMPERING) | set(omitted)
        self.procedures = set(procedures)
        self.reference = reference
        self.start = start
        self.reversible = reversible
        self.sorting = sorting
        self.variable = variable
        self.access = access


CHECKED_CURSOR = '''\
Check_Cursor (Container.Base.all, {pos}.Outer);
'''


def table_unit(kind, ordered):
    """Return the unit for a map or set."""
    element = 'Element' if kind == 'Map' else 'Key'
    reference = {'Cursor': (CHECKED_CURSOR, f'{{pos}}.Outer.Node.{element}')}
    if kind == 'Map':
        reference['Key_Type'] = (
            '', 'Find_Key (Container.Base.all, {pos}).Element')
    start = {'Iterate': ('Iterator', '''\
Result.Inner.Data := Container.Base.Data;
''', '''\
Result.Inner.Start := Start.Outer.Node;
''')}
    omitted = list(MAP_CHANGES)
    if kind == 'Set':
        omitted += ['Replace', 'Replace_Element']
    return Unit(kind, kind, omitted, reference, start, reversible=ordered,
                procedures=SET_PROCEDURES if kind == 'Set' else (),
                variable=kind == 'Map')


UNITS = {
    'vectors': Unit(
        'Vector', 'Vector',
        ['Insert', 'Insert_Space', 'Insert_Vector', 'Append', 'Append_Vector',
         'Prepend', 'Prepend_Vector', 'Delete', 'Delete_First', 'Delete_Last',
         'Set_Length'],
        {'Cursor': (CHECKED_CURSOR,
                    'Container.Base.Data.Items ({pos}.Outer.N)'),
         'Index_Type': ('', '''\
Container.Base.Data.Items (Checked_Position (Container.Base.all, {pos}))''')},
        {'Iterate': ('Iterator', '''\
Result.Inner.Data := Container.Base.Data;
''', '''\
Result.Inner.Start := Start.Outer.N;
''')},
        sorting=True),
    'doubly_linked_lists': Unit(
        'List', 'List',
        ['Insert', 'Append', 'Prepend', 'Delete', 'Delete_First',
         'Delete_Last', 'Splice', 'Swap_Links', 'Reverse_Elements'],
        {'Cursor': (CHECKED_CURSOR, '{pos}.Outer.Ptr.Item')},
        {'Iterate': ('Iterator', '''\
Result.Inner.Data := Container.Base.Data;
''', '''\
Result.Inner.Start := Start.Outer.Ptr;
''')}),
    'multiway_trees': Unit(
        'Tree', 'Tree',
        ['Delete_Leaf', 'Delete_Subtree', 'Delete_Children', 'Insert_Child',
         'Append_Child', 'Prepend_Child', 'Copy_Subtree',
         'Copy_Local_Subtree', 'Splice_Subtree', 'Splice_Children'],
        {'Cursor': ('''\
Check_Element (Container.Base.all, {pos}.Outer);
''', '{pos}.Outer.Ptr.Item')},
        {'Iterate': ('Iterator', '''\
Result.Inner.Top := Root (Container.Base.all);
''', ''),
         'Iterate_Subtree': ('Iterator', '''\
Result.Inner.Top := Position.Outer;
''', ''),
         'Iterate_Children': ('Child_Iterator', '''\
Result.Inner.Parent := Parent.Outer;
''', '')},
        reversible=False),
    'hashed_maps': table_unit('Map', False),
    'ordered_maps': table_unit('Map', True),
    'hashed_sets': table_unit('Set', False),
    'ordered_sets': table_unit('Set', True),
}


class Subprogram:
    """A declaration in the visible part of the enclosing package."""

    def __init__(self, text):
        self.text = text
        plain = re.sub(r'\s+', ' ', text).strip()
        match = re.match(r'(?:overriding )?(function|procedure) ("[^"]+"|\w+)'
                         r' ?', plain)
        self.word, self.name = match.groups()
        rest = plain[match.end():]
        self.parameters = []  # (name, mode, subtype)
        if rest.startswith('('):
            end = closing(rest)
            for group in split(rest[1:end]):
                names, subtype = group.split(':', 1)
                subtype = subtype.split(':=')[0].strip()
                mode = ''
                for word in 'in out ', 'in ', 'out ':
                    if subtype.startswith(word):
                        mode, subtype = word.strip(), subtype[len(word):]
                        break
                for name in names.split(','):
                    self.parameters.append((name.strip(), mode, subtype))
            rest = rest[end + 1:].strip()
        match = re.match(r"return ([\w.']+)", rest)
        self.result = match.group(1) if match else None
        self.is_renaming = ' renames ' in plain
        #  An expression function is only declared in Stable
        self.declaration = re.sub(r' is\n     \(.*?\)(\n     with |;)',
                                  r'\1', text, flags=re.S)

    def uses(self, kind):
        return self.result == kind or any(
            subtype == kind for _, _, subtype in self.parameters)

    def profile(self):
        """Return the text up to the aspects."""
        text = self.declaration.split('\n     with ')[0].rstrip(';\n')
        return text.replace('overriding ', '')


def closing(text):
    """Return the index of the parenthesis that closes the first one."""
    depth = 0
    for i, char in enumerate(text):
        if char == '(':
            depth += 1
        elif char == ')':
            depth -= 1
            if depth == 0:
                return i
    raise ValueError(text)


def split(text):
    """Split parameters at semicolons that are not in parentheses."""
    parts, depth, last = [], 0, 0
    for i, char in enumerate(text):
        if char == '(':
            depth += 1
        elif char == ')':
            depth -= 1
        elif char == ';' and depth == 0:
            parts.append(text[last:i])
            last = i + 1
    return parts + [text[last:]]


def subprograms(spec):
    """Return the subprograms of the visible part."""
    visible = spec[spec.index(' tagged private\n'):]
    visible = visible[:visible.index('\nprivate\n')]
    visible = re.sub(r'\n   generic\n.*?\n   end \w+;\n', '\n', visible,
                     flags=re.S)
    visible = re.sub(r'\n *--[^\n]*', '', visible)
    result = []
    for match in re.finditer(r'\n   ((?:overriding )?(?:function|procedure) )',
                             visible):
        start = match.start(1)
        depth = 0
        for i in range(start, len(visible)):
            if visible[i] == '(':
                depth += 1
            elif visible[i] == ')':
                depth -= 1
            elif visible[i] == ';' and depth == 0:
                break
        result.append(Subprogram('   ' + visible[start:i + 1] + '\n'))
    return result


def included(unit, spec):
    """Return those that are in Stable, apart from special ones."""
    special = {'Has_Element', 'Assign', 'Copy', f'Empty_{unit.kind}',
               'Constant_Reference', 'Reference'}
    return [s for s in subprograms(spec)
            if s.uses(unit.kind) and s.name not in unit.omitted | special
            and not (s.word == 'procedure' and s.name in unit.procedures)]


def indent(text, by=3):
    return textwrap.indent(text, ' ' * by, lambda line: line.strip() != '')


def fitted(text):
    """Break the lines that have become too long by the indentation."""
    result = []
    for line in text.split('\n'):
        while len(line) > 79:
            margin = len(line) - len(line.lstrip())
            for separator, step in (('; ', None), (' (', 2), (' return ', 2),
                                    (', ', 1)):
                cut = line.rfind(separator, margin + 1, 79)
                if cut > 0:
                    break
            else:
                raise ValueError(line)
            if step is None:
                step = int(line[margin] == '(')
            cut += len(separator.rstrip()) if separator[0] != ' ' else 0
            result.append(line[:cut])
            line = ' ' * (margin + step) + line[cut:].lstrip()
        result.append(line)
    return '\n'.join(result)


def filled(first, rest, margin=9):
    """Put rest behind first, or on the next line if it is too long."""
    if len(first) + 1 + len(rest) <= 79:
        return f'{first} {rest}\n'
    line = ' ' * margin + rest
    if len(line) <= 79:
        return f'{first}\n{line}\n'
    head, tail = rest.split(' (', 1)
    line = ' ' * (margin + 2) + '(' + tail
    if len(line) <= 79:
        return f'{first}\n{" " * margin}{head}\n{line}\n'
    #  Break it at the last comma that fits
    cut = line.rindex(', ', 0, 78) + 1
    return (f'{first}\n{" " * margin}{head}\n{line[:cut]}\n'
            f'{" " * (margin + 3)}{line[cut + 1:]}\n')


def references(unit, spec):
    """Return the functions for references: name, parameter, its type."""
    return [(s.name, s.parameters[1][0], s.parameters[1][2])
            for s in subprograms(spec)
            if s.name in ('Constant_Reference', 'Reference')]


def stable_spec(unit, spec, package):
    kind = unit.kind
    interfaces = re.search(r'package (\w+_Iterator_Interfaces) is new',
                           spec).group(1)
    lines = [f'''\
package Stable is

   type {kind} (Base : not null access {package}.{kind}) is
     tagged limited private
     with Constant_Indexing => Constant_Reference,
''']
    if unit.variable:
        lines.append('''\
          Variable_Indexing => Reference,
''')
    lines.append(f'''\
          Default_Iterator  => Iterate,
          Iterator_Element  => Element_Type;
   --  A view of Base, or the owner of Base.  Either way, tampering with the
   --  elements of Base is prohibited as long as this exists.

   type Cursor is private;
   function No_Element return Cursor
     with Global => null;
   --  This is a constant in the RM

   function Has_Element (Position : Cursor) return Boolean
     with Global => in all, Use_Formal => null;
   function Has_Element
     (Container : {kind}; Position : Cursor) return Boolean
     with Global => null, Use_Formal => null;

   package {interfaces} is new
     Ada.Iterator_Interfaces (Cursor, Has_Element);

   function Empty_{kind} return {kind}
     with Global => null;
   --  This is a constant in the RM

   procedure Assign
     (Target : in out {package}.{kind}; Source : {kind});
   function Copy (Source : {package}.{kind}) return {kind};

   type Constant_Reference_Type
     (Element : not null access constant Element_Type) is
     limited private
     with Implicit_Dereference => Element;
''')
    if unit.variable:
        lines.append('''\
   type Reference_Type
     (Element : not null access Element_Type) is
     limited private
     with Implicit_Dereference => Element;
''')
    lines.append('\n')
    for name, parameter, subtype in references(unit, spec):
        mode = '' if name.startswith('Constant') else 'in out '
        lines.append(f'''\
   function {name}
     (Container : {mode}{kind}; {parameter} : {subtype})
      return {name}_Type
     with Global => null, Use_Formal => null;
''')
    lines.append('\n')
    for sub in included(unit, spec):
        lines.append(sub.declaration.replace('overriding ', ''))
    if unit.sorting:
        lines.append(f'''
   generic
      with function "<" (Left, Right : Element_Type) return Boolean is <>;
   package Generic_Sorting is
      function Is_Sorted (Container : {kind}) return Boolean;
      procedure Sort (Container : in out {kind});
   end Generic_Sorting;
''')
    lines.append(f'''
private

   type Owned_Access is access all {package}.{kind};

   type {kind} (Base : not null access {package}.{kind}) is
     new Ada.Finalization.Limited_Controlled with
   record
      Owned : Owned_Access;  --  Null for a view
      Mark  : Tampering.Mark;
   end record;
   overriding procedure Initialize (Container : in out {kind});
   overriding procedure Finalize (Container : in out {kind});

   type Cursor is record
      Outer : {package}.Cursor;
   end record;

   type Constant_Reference_Type
     (Element : not null access constant Element_Type) is
     limited null record;
''')
    if unit.variable:
        lines.append('''\
   type Reference_Type
     (Element : not null access Element_Type) is
     limited null record;
''')
    lines.append('''
end Stable;
''')
    return fitted(indent(''.join(lines)))


def iterator(name, inner, interfaces, reversible):
    """Declare an iterator that passes everything on to one of the enclosing
    package.
    """
    interface = 'Parallel_Reversible_Iterator' if reversible \
        else 'Parallel_Iterator'
    text = f'''\
   type {name} is limited new
     {interfaces}.{interface} with
   record
      Inner : {inner};
   end record;
'''
    for direction in ('First', 'Next') + (
            ('Last', 'Previous') if reversible else ()):
        if direction in ('First', 'Last'):
            text += f'''\
   overriding function {direction} (Object : {name}) return Cursor is
     (Outer => {direction} (Object.Inner));
'''
        else:
            text += f'''\
   overriding function {direction}
     (Object : {name}; Position : Cursor) return Cursor is
     (Outer => {direction} (Object.Inner, Position.Outer));
'''
    return text + f'''\
   overriding function Is_Split (Object : {name}) return Boolean is
     (Is_Split (Object.Inner));
   overriding procedure Split_Into_Chunks
     (Object     : in out {name};
      Max_Chunks : in     {interfaces}.Chunk_Index);
   overriding function Chunk_Count
     (Object : {name}) return {interfaces}.Chunk_Index is
     (Chunk_Count (Object.Inner));
   overriding function First
     (Object : {name};
      Chunk  : {interfaces}.Chunk_Index) return Cursor is
     (Outer => First (Object.Inner, Chunk));
   overriding function Next
     (Object   : {name};
      Position : Cursor;
      Chunk    : {interfaces}.Chunk_Index) return Cursor is
     (Outer => Next (Object.Inner, Position.Outer, Chunk));

   overriding procedure Split_Into_Chunks
     (Object     : in out {name};
      Max_Chunks : in     {interfaces}.Chunk_Index) is
   begin
      Split_Into_Chunks (Object.Inner, Max_Chunks);
   end Split_Into_Chunks;

'''


def iterating_function(unit, sub):
    """Return the body of a function that returns an iterator."""
    name, base, start = unit.start[sub.name]
    text = sub.profile() + '\n   is\n   begin\n'
    positions = [p for p, _, subtype in sub.parameters if subtype == 'Cursor']
    if positions:
        check = 'Check_Node' if unit.kind == 'Tree' else 'Check_Cursor'
        text += (f'      {check} '
                 f'(Container.Base.all, {positions[0]}.Outer);\n')
    text += f'      return Result : {name} do\n' + indent(base, 9)
    if positions:
        text += indent(start, 9)
    return text + f'      end return;\n   end {sub.name};\n'


def forwarding(unit, sub, package):
    """Return a body that calls the subprogram of the enclosing package."""
    arguments = []
    visit = ''
    for name, _, subtype in sub.parameters:
        if subtype == unit.kind:
            arguments.append(f'{name}.Base.all')
        elif subtype == 'Cursor':
            arguments.append(f'{name}.Outer')
        elif subtype.endswith('access procedure (Position : Cursor)'):
            arguments.append("Visit'Access")
            visit = f'''\

      procedure Visit (Position : {package}.Cursor) is
      begin
         {name} ((Outer => Position));
      end Visit;
'''
        else:
            arguments.append(name)
    call = f'{package}.{sub.name}'
    if arguments:
        call += f' ({", ".join(arguments)})'
    if sub.word == 'function':
        if sub.result == unit.kind:
            call = f'(Copy ({call}));'
        elif sub.result == 'Cursor':
            call = f'(Outer => {call});'
        else:
            call = f'({call});'
        text = sub.profile() + ' is\n'
        if len(call) + 5 <= 79:
            return text + f'     {call}\n'
        head, tail = call.rsplit(f'{sub.name} (', 1)
        first = f'     {head}{sub.name}'
        line = f'        ({tail}'
        if len(line) <= 79:
            return text + f'{first}\n{line}\n'
        cut = line.rindex(', ', 0, 78) + 1
        return text + f'{first}\n{line[:cut]}\n         {line[cut + 1:]}\n'
    text = sub.profile() + ' is\n' + visit + '   begin\n'
    text += filled('     ', call + ';', 6).replace('\n     \n', '\n')
    text = re.sub(r'begin\n {5}(\n| (?=\S))',
                  lambda m: 'begin\n' + ('' if m.group(1) == '\n'
                                         else '      '), text)
    return text + f'   end {sub.name};\n'


def stable_body(unit, spec, package):
    kind = unit.kind
    data = 'Container.Base.Data' if kind == 'Tree' \
        else 'Data_Of (Container.Base.all)'
    interfaces = re.search(r'package (\w+_Iterator_Interfaces) is new',
                           spec).group(1)
    lines = [f'''\
package body Stable is

   procedure Free is new
     Ada.Unchecked_Deallocation ({package}.{kind}, Owned_Access);

   overriding procedure Initialize (Container : in out {kind}) is
   begin
      Container.Mark.Start
        ({data}.Counts'Access, With_Elements => True);
   end Initialize;

   overriding procedure Finalize (Container : in out {kind}) is
   begin
      Container.Mark.Stop;
      if Container.Owned /= null then
         Free (Container.Owned);
      end if;
   end Finalize;

   function Copy (Source : {package}.{kind}) return {kind} is
      New_Base : constant Owned_Access :=
        new {package}.{kind}'(Source);
   begin
      return Result : {kind} (New_Base) do
         Result.Owned := New_Base;
      end return;
   end Copy;

   function Empty_{kind} return {kind} is
     (Copy ({package}.Empty_{kind}));

   procedure Assign
     (Target : in out {package}.{kind}; Source : {kind}) is
   begin
      {package}.Assign (Target, Source.Base.all);
   end Assign;

   function No_Element return Cursor is
     (Outer => {package}.No_Element);

   function Has_Element (Position : Cursor) return Boolean is
     ({package}.Has_Element (Position.Outer));

   function Has_Element
     (Container : {kind}; Position : Cursor) return Boolean is
     ({package}.Has_Element (Container.Base.all, Position.Outer));

''']
    for name, parameter, subtype in references(unit, spec):
        check, element = unit.reference[subtype]
        check = check.format(pos=parameter)
        element = element.format(pos=parameter)
        mode = '' if name.startswith('Constant') else 'in out '
        line = f'      return (Element => {element});\n'
        if len(line) > 77:
            line = f'      return\n        (Element => {element});\n'
        if max(len(part) for part in line.split('\n')) > 76:
            line = f'''\
      return
        (Element =>
           {element.replace(' (', chr(10) + ' ' * 13 + '(', 1)});
'''
        lines.append(f'''\
   function {name}
     (Container : {mode}{kind}; {parameter} : {subtype})
      return {name}_Type is
   begin
{indent(check, 6)}{line}   end {name};

''')
    inner = 'Subtree_Iterator' if kind == 'Tree' else 'Iterator'
    lines.append(iterator('Iterator', f'{package}.{inner}', interfaces,
                          unit.reversible))
    if kind == 'Tree':
        lines.append(iterator('Child_Iterator', f'{package}.Child_Iterator',
                              interfaces, True))
    for sub in included(unit, spec):
        if sub.is_renaming:
            continue
        if sub.result and sub.result.endswith("'Class"):
            lines.append(iterating_function(unit, sub) + '\n')
        else:
            lines.append(forwarding(unit, sub, package) + '\n')
    if unit.sorting:
        lines.append(f'''\
   package body Generic_Sorting is

      package Outer_Sorting is new {package}.Generic_Sorting ("<");

      function Is_Sorted (Container : {kind}) return Boolean is
        (Outer_Sorting.Is_Sorted (Container.Base.all));

      procedure Sort (Container : in out {kind}) is
      begin
         Outer_Sorting.Sort (Container.Base.all);
      end Sort;

   end Generic_Sorting;

''')
    lines.append('end Stable;\n')
    return fitted(indent(''.join(lines)))


def without_stable(text):
    """Remove what was written before."""
    if START not in text:
        return text
    before, rest = text.split(START)
    return before + rest.split(STOP + '\n')[1]


def package_name(unit):
    return '_'.join(word.capitalize() for word in unit.split('_'))


def with_stable(name, spec, body, package):
    """Return both texts with Stable for the unit with this name."""
    unit = UNITS[name]
    spec, body = without_stable(spec), without_stable(body)
    new_spec = START + '\n' + stable_spec(unit, spec, package) + '\n' + STOP
    new_body = START + '\n' + stable_body(unit, spec, package) + '\n' + STOP
    head, tail = spec.split('\nprivate\n')
    ending = f'\nend Ada.Containers.{package};'
    assert body.count(ending) == 1
    return (head + '\n' + new_spec + '\nprivate\n' + tail,
            body.replace(ending, '\n' + new_body + ending))


def main():
    import sys
    for name in sys.argv[1:] or UNITS:
        paths = [os.path.join(DIR, f'ada-containers-{name}.{suffix}')
                 for suffix in ('ads', 'adb')]
        texts = []
        for path in paths:
            with open(path, encoding='latin-1') as f:
                texts.append(f.read())
        texts = with_stable(name, *texts, package_name(name))
        for path, text in zip(paths, texts):
            for number, line in enumerate(text.split('\n'), 1):
                if len(line) > 79:
                    print(f'{path}:{number}: longer than 79 characters')
            with open(path, 'w', encoding='latin-1') as f:
                f.write(text)


if __name__ == '__main__':
    main()
