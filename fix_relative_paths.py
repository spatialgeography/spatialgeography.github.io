import os
import re

root_dir = r'f:\Geography'

# Files to fix
files_to_fix = [
    os.path.join(root_dir, 'Updates', 'Theories and Models.md'),
    os.path.join(root_dir, 'Theories-and-Models.qmd')
]

for filepath in files_to_fix:
    if os.path.exists(filepath):
        with open(filepath, 'r', encoding='utf-8') as f:
            content = f.read()
        
        # Replace [Text](../Notes/filename.md) with [Text](Notes/filename.md)
        # Because the files are in the root or close to it
        new_content = content.replace('../Notes/', 'Notes/')
        
        with open(filepath, 'w', encoding='utf-8') as f:
            f.write(new_content)

print("Fixed relative paths for links (removed redundant '../').")
