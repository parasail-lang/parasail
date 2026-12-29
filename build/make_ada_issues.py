#!/usr/bin/env python3
"""Update the table of Ada Issues in semantics/psc-ada_issues.adb.

Reads the index of the AIs on Ada 2022 from the web site of the ARG, or from
a file given on the command line, and rewrites the status, the title and the
date of the last refresh of the AIs that are in the table.  Review and commit
the result.  See design/ada_issue_status_plan.md.
"""
import datetime
import html
import os
import re
import sys
import urllib.request

URL = 'http://www.ada-auth.org/AI22-SUMMARY.HTML'
TABLE = os.path.join(os.path.dirname(os.path.abspath(__file__)),
                     '..', 'semantics', 'psc-ada_issues.adb')

# What the index calls the first !status line, in the order of the header.
# "Revision" is WG9 Approved, and the wording is in the draft of the Ada 202Y RM.
LEVELS = (
    ('Work Item', 'Proto'),
    ('ARG Approved', 'ARG'),
    ('WG9 Approved', 'Ada2Y'),
    ('Revision of Ada 2022', 'Ada2Y'),
    ('Amendment 1 for Ada 2022', 'Ada22'),
)


def read_index(text):
    """Return a dictionary from the number of an AI to its title and status."""
    result = {}
    for number, rest in re.findall(
            r'<PRE><A HREF="[^"]*">(AI22-\d{4}-\d+)</A>(.*?)</PRE>', text, re.S):
        rest = html.unescape(rest)
        title = re.match(r'/\d+\s+[\d-]+\s+--\s*(.*)', rest)
        status = re.search(r'Status:\s*(.*)', rest)
        if title and status:
            result[number] = (' '.join(title[1].split()), status[1].strip())
    return result


def level_of(number, status):
    for start, level in LEVELS:
        if status.startswith(start):
            return level
    sys.exit(f'{number} has the status "{status}": decide what it means, '
             'and add it to LEVELS')


def main():
    if len(sys.argv) > 1:
        with open(sys.argv[1], encoding='latin-1') as f:
            text = f.read()
    else:
        with urllib.request.urlopen(URL, timeout=60) as f:
            text = f.read().decode('latin-1')
    index = read_index(text)
    if len(index) < 100:
        sys.exit(f'only {len(index)} AIs found: has the format of the index '
                 'changed?')
    with open(TABLE, encoding='latin-1') as f:
        source = f.read()

    def update(match):
        number = match[2]
        if number not in index:
            sys.exit(f'{number} is not in the index')
        title, status = index[number]
        level = level_of(number, status)
        if level != match[3]:
            print(f'{number}: {match[3]} -> {level}')
        title = title.encode('ascii', 'replace').decode()
        return (f'      --  {title[:69]}\n'
                f'{match[1]}{number}"), {level},')

    begin = source.index('   --  Last refresh:')
    end = source.index('   --  End of the table')
    table = source[begin:end]
    table = re.sub(r'(?:      --  .*\n)?( +\(U \(")(AI22-\d{4}-\d+)"\), (\w+),',
                   update, table)
    table = re.sub(r'Last refresh: .*',
                   f'Last refresh: {datetime.date.today()}', table, count=1)
    with open(TABLE, 'w', encoding='latin-1') as f:
        f.write(source[:begin] + table + source[end:])


main()
