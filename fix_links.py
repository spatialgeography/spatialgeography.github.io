import os
import re

root_dir = r'f:\Geography'
notes_dir = os.path.join(root_dir, 'Notes')

note_to_page = {}
topic_pages = [f for f in os.listdir(root_dir) if f.endswith('.qmd') and f != 'index.qmd' and f != 'Theories-and-Models.qmd']
for page in topic_pages:
    with open(os.path.join(root_dir, page), 'r', encoding='utf-8') as f:
        content = f.read()
        includes = re.findall(r'\{\{< include (Notes/.*?\.md) >\}\}', content)
        for inc in includes:
            note_to_page[inc] = page

note_to_anchor = {}
for filename in os.listdir(notes_dir):
    if filename.endswith('.md'):
        filepath = os.path.join(notes_dir, filename)
        with open(filepath, 'r', encoding='utf-8') as f:
            first_line = f.readline().strip().strip('#').strip()
            if first_line:
                anchor = first_line.lower()
                anchor = re.sub(r'[^a-z0-9\s-]', '', anchor)
                anchor = re.sub(r'[\s]+', '-', anchor)
                note_to_anchor[f"Notes/{filename}"] = anchor

files_to_fix = [
    os.path.join(root_dir, 'Updates', 'Theories and Models.md'),
    os.path.join(root_dir, 'Theories-and-Models.qmd')
]

for filepath in files_to_fix:
    if os.path.exists(filepath):
        with open(filepath, 'r', encoding='utf-8') as f:
            content = f.read()
        
        def replacer(match):
            text = match.group(1)
            note_path = match.group(2)
            if note_path in note_to_page and note_path in note_to_anchor:
                page = note_to_page[note_path].replace('.qmd', '.html')
                anchor = note_to_anchor[note_path]
                return f'[{text}]({page}#{anchor})'
            return match.group(0)

        # Handle both Notes/... and ../Notes/...
        new_content = re.sub(r'\[(.*?)\]\((Notes\/.*?\.md)\)', replacer, content)
        new_content = re.sub(r'\[(.*?)\]\(\.\.\/(Notes\/.*?\.md)\)', replacer, new_content)
        
        with open(filepath, 'w', encoding='utf-8') as f:
            f.write(new_content)

print("Final anchor fix completed.")
