"""
encode_faces.py — Face Encoding Generator
==========================================
Reads photos from dataset/ subfolders.
Folder name = Student ID (e.g. 231006367)
Cross-references StudentPicsDataset.csv to map ID -> Arabic name.
Saves encodings.pkl with both the ID and the name.

Run once before starting the dashboard:
    python encode_faces.py
"""

import face_recognition
import os
import pickle
import csv

# ── Paths ──────────────────────────────────────────────────────
script_dir   = os.path.dirname(os.path.abspath(__file__))
dataset_path = os.path.join(script_dir, "dataset")       # folder of student photo subfolders
csv_path     = os.path.join(script_dir, "data", "StudentPicsDataset.csv")

# ── Load student ID -> name mapping from CSV (if available) ───
id_to_name = {}
if os.path.isfile(csv_path):
    with open(csv_path, encoding="utf-8-sig") as f:
        reader = csv.DictReader(f)
        for row in reader:
            sid  = str(row.get("Student ID", "")).strip()
            name = str(row.get("Student Name", "")).strip()
            if sid:
                id_to_name[sid] = name if name else sid
    print(f"Loaded {len(id_to_name)} student records from CSV")
else:
    print("WARNING: StudentPicsDataset.csv not found — using folder names as IDs")

# ── Validate dataset folder ────────────────────────────────────
if not os.path.isdir(dataset_path):
    print(f"ERROR: dataset folder not found at: {dataset_path}")
    print("Please create it and add one subfolder per student named by their ID.")
    print("Example:")
    print("  dataset/")
    print("  ├── 231006367/")
    print("  │   ├── photo1.jpg")
    print("  │   └── photo2.jpg")
    print("  └── 231006368/")
    print("      └── photo1.jpg")
    exit(1)

# ── Encode ────────────────────────────────────────────────────
known_encodings = []
known_names     = []   # Student IDs (used in CSV logs and recognition matching)
known_display   = []   # Arabic display names (shown on camera overlay)

print("Encoding faces...")

for folder_name in os.listdir(dataset_path):          # <-- FIXED: was wrong path
    person_folder = os.path.join(dataset_path, folder_name)
    if not os.path.isdir(person_folder):
        continue

    student_id   = folder_name.strip()
    display_name = id_to_name.get(student_id, student_id)

    encoded = 0
    for img_name in os.listdir(person_folder):
        if not img_name.lower().endswith(('.jpg', '.jpeg', '.png', '.bmp')):
            continue
        img_path = os.path.join(person_folder, img_name)
        try:
            image     = face_recognition.load_image_file(img_path)
            encodings = face_recognition.face_encodings(image)
            if len(encodings) > 0:
                known_encodings.append(encodings[0])
                known_names.append(student_id)       # ID used in CSV logs
                known_display.append(display_name)   # name shown on camera
                encoded += 1
            else:
                print(f"   WARNING: No face found in {img_name} — skipped")
        except Exception as e:
            print(f"   WARNING: Skipped {img_name}: {e}")

    if encoded > 0:
        print(f"   OK  {student_id} ({display_name}): {encoded} photo(s)")
    else:
        print(f"   FAIL {student_id}: no valid faces found")

if len(known_encodings) == 0:
    print("\nERROR: No faces encoded. Check that your dataset/ folder has photos.")
    exit(1)

print(f"\nEncoding complete — {len(known_encodings)} face(s) from "
      f"{len(set(known_names))} student(s)")

# ── Save ──────────────────────────────────────────────────────
data = {
    "encodings": known_encodings,
    "names":     known_names,     # Student IDs
    "display":   known_display    # Arabic names
}

out_path = os.path.join(script_dir, "encodings.pkl")
with open(out_path, "wb") as f:
    pickle.dump(data, f)

print(f"Saved to: {out_path}")
print("You can now run the Shiny dashboard and press START.")