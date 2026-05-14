"""
backend.py
==========
File-based detection — NO HTTP server.
Fixes:
  1. Heartbeat: updates backend_alive.txt every 30 frames so R never thinks it died
  2. Speed: YOLO at 0.5x scale, DeepFace in background thread, face_recognition
     uses small model + downscaled crops
  3. Recognition: reads photos flat from data/StudentPicsDataset/ folder,
     maps filename -> Student ID via StudentPicsDataset.csv
     CSV columns: Student ID | Student Name | Photo (filename, e.g. "231006367.jpg")

Stop: Shiny writes data/stop_signal.txt -> this script exits cleanly
"""

import os
os.environ["CUDA_VISIBLE_DEVICES"] = "-1"
os.environ["TF_CPP_MIN_LOG_LEVEL"] = "3"

import cv2
import numpy as np
from ultralytics import YOLO
from deep_sort_realtime.deepsort_tracker import DeepSort
from collections import defaultdict, deque
import face_recognition
import pickle
import os, csv, argparse, threading
from datetime import datetime

os.environ['TF_ENABLE_ONEDNN_OPTS'] = '0'

# ── Args ──────────────────────────────────────────────────────
parser = argparse.ArgumentParser()
parser.add_argument('--lecture', type=str, default='L1')
parser.add_argument('--doctor',  type=str, default='')
parser.add_argument('--run-id',  type=str, default='')
parser.add_argument('--video',   type=str, default=None)
parser.add_argument('--port',    type=int, default=8765)   # ignored, kept for R compat
args       = parser.parse_args()
LECTURE_ID = args.lecture
DOCTOR_NAME = args.doctor
RUN_ID = args.run_id

# ── Paths ─────────────────────────────────────────────────────
script_dir     = os.path.dirname(os.path.abspath(__file__))
data_dir       = os.path.join(script_dir, "data")
os.makedirs(data_dir, exist_ok=True)

CSV_PATH       = os.path.join(data_dir, "emotion_log.csv")
FRAME_PATH     = os.path.join(data_dir, "current_frame.jpg")
STOP_SIGNAL    = os.path.join(data_dir, "stop_signal.txt")
STATUS_PATH    = os.path.join(data_dir, "status.txt")
ALIVE_PATH     = os.path.join(data_dir, "backend_alive.txt")
ENCODINGS_PATH = os.path.join(script_dir, "encodings.pkl")
STUDENTS_CSV   = os.path.join(data_dir, "StudentPicsDataset.csv")
DATASET_DIR    = os.path.join(data_dir, "StudentPicsDataset")   # flat photo folder

# Remove leftover signals from previous run
for _f in [STOP_SIGNAL, FRAME_PATH, STATUS_PATH]:
    try: os.remove(_f)
    except FileNotFoundError: pass

def ensure_emotion_log_has_doctor_column():
    if not os.path.isfile(CSV_PATH):
        return
    with open(CSV_PATH, newline='', encoding='utf-8') as f:
        rows = list(csv.reader(f))
    if not rows or 'Doctor' in rows[0]:
        return
    rows[0].append('Doctor')
    for row in rows[1:]:
        row.append('')
    with open(CSV_PATH, 'w', newline='', encoding='utf-8') as f:
        csv.writer(f).writerows(rows)

ensure_emotion_log_has_doctor_column()

# ── Heartbeat helper ──────────────────────────────────────────
def write_alive():
    with open(ALIVE_PATH, "w") as _f:
        _f.write(f"alive\nlecture={LECTURE_ID}\nrun_id={RUN_ID}\nts={datetime.now().isoformat()}\n")

def should_stop():
    if not os.path.exists(STOP_SIGNAL):
        return False
    try:
        signal = open(STOP_SIGNAL, encoding="utf-8").read().strip()
    except Exception:
        return False
    if RUN_ID:
        return signal == RUN_ID
    return signal == "stop"

write_alive()   # write immediately so R knows we started

# ── CSV log ───────────────────────────────────────────────────
file_exists = os.path.isfile(CSV_PATH)
csv_file    = open(CSV_PATH, 'a', newline='', encoding='utf-8')
csv_writer  = csv.writer(csv_file)
if not file_exists:
    csv_writer.writerow(['Student_ID','Time','Emotion','Confidence','Lecture_ID','Doctor'])
    csv_file.flush()

# ── Load student name / photo map from CSV ────────────────────
id_to_name  = {}   # student_id -> preferred display name
photo_to_id = {}   # photo base  -> student_id

if os.path.isfile(STUDENTS_CSV):
    with open(STUDENTS_CSV, encoding='utf-8-sig') as f:
        reader = csv.DictReader(f)
        for row in reader:
            sid   = str(row.get('Student ID',   row.get('student_id',   ''))).strip()
            name  = str(row.get('Student Name English',
                                row.get('student_name_english',
                                row.get('Student Name',
                                row.get('student_name', ''))))).strip()
            photo = str(row.get('Photo',
                                row.get('Photo Link',
                                row.get('photo_link',   '')))).strip()
            if sid:
                id_to_name[sid] = name if name else sid
                if photo:
                    base = os.path.splitext(os.path.basename(photo))[0]
                    photo_to_id[base] = sid
    print(f"Loaded {len(id_to_name)} students from CSV")
else:
    print("WARNING: StudentPicsDataset.csv not found.")

# ── Build / load face encodings ───────────────────────────────
def build_encodings_from_flat_folder():
    """Encode all images in data/StudentPicsDataset/ (flat folder, one photo per student).
    Photo filename (no extension) is treated as Student ID unless CSV maps it."""
    if not os.path.isdir(DATASET_DIR):
        print(f"WARNING: {DATASET_DIR} not found. Recognition disabled.")
        return [], [], []

    img_exts = ('.jpg', '.jpeg', '.png', '.bmp', '.webp')
    imgs     = [f for f in os.listdir(DATASET_DIR) if f.lower().endswith(img_exts)]
    if not imgs:
        print(f"WARNING: No images in {DATASET_DIR}")
        return [], [], []

    encs, names, displays = [], [], []
    print(f"Encoding {len(imgs)} photo(s) from {DATASET_DIR} ...")
    for img_name in imgs:
        base = os.path.splitext(img_name)[0]
        sid  = photo_to_id.get(base, base)   # CSV photo column maps base->ID; fallback = base itself
        name = id_to_name.get(sid, sid)
        try:
            img = face_recognition.load_image_file(os.path.join(DATASET_DIR, img_name))
            enc = face_recognition.face_encodings(img, num_jitters=1, model="small")
            if enc:
                encs.append(enc[0])
                names.append(sid)
                displays.append(name)
                print(f"  OK   {img_name} -> {sid} ({name})")
            else:
                print(f"  SKIP {img_name}: no face detected")
        except Exception as e:
            print(f"  SKIP {img_name}: {e}")
    return encs, names, displays

# Decide whether to rebuild
rebuild = False
if os.path.isdir(DATASET_DIR):
    if not os.path.isfile(ENCODINGS_PATH):
        rebuild = True
    else:
        pkl_mtime = os.path.getmtime(ENCODINGS_PATH)
        dir_mtime = max(
            (os.path.getmtime(os.path.join(DATASET_DIR, f))
             for f in os.listdir(DATASET_DIR)),
            default=0)
        if dir_mtime > pkl_mtime:
            rebuild = True

if rebuild:
    known_encodings, known_names, known_display = build_encodings_from_flat_folder()
    if known_encodings:
        with open(ENCODINGS_PATH, 'wb') as f:
            pickle.dump({"encodings": known_encodings,
                         "names":     known_names,
                         "display":   known_display}, f)
        print(f"Saved {len(known_encodings)} encodings to encodings.pkl")
elif os.path.isfile(ENCODINGS_PATH):
    with open(ENCODINGS_PATH, 'rb') as f:
        d = pickle.load(f)
    known_encodings = d["encodings"]
    known_names     = d["names"]
    known_display   = d.get("display", d["names"])
    print(f"Loaded {len(known_encodings)} encodings from encodings.pkl")
else:
    known_encodings, known_names, known_display = [], [], []
    print("No face encodings — recognition disabled.")

# Keep cached encodings, but refresh display names from the latest CSV.
known_display = [id_to_name.get(str(sid), str(sid)) for sid in known_names]

# ── YOLO + Tracker ────────────────────────────────────────────
source = args.video if args.video else 0
cap    = cv2.VideoCapture(source, cv2.CAP_DSHOW if args.video is None else 0)
cap.set(cv2.CAP_PROP_FRAME_WIDTH,  640)
cap.set(cv2.CAP_PROP_FRAME_HEIGHT, 480)
cap.set(cv2.CAP_PROP_FPS,          30)
cap.set(cv2.CAP_PROP_BUFFERSIZE,   1)   # minimize lag

if not cap.isOpened():
    print("ERROR: Cannot open camera.")
    try: os.remove(ALIVE_PATH)
    except: pass
    exit(1)
yolo_path = os.path.join(script_dir, "yolov8n-face-lindevs.pt")
yolo      = YOLO(yolo_path)
tracker   = DeepSort(max_age=15, n_init=2, max_cosine_distance=0.4)



# ── Speed constants ───────────────────────────────────────────
YOLO_CONF          = 0.60   # lower threshold = faster
MIN_FACE_PX        = 48
RECOG_THRESHOLD    = 0.52
RECHECK_FRAMES     = 40
ANALYZE_EVERY      = 5      # queue DeepFace every N frames
EMOTION_MIN_CONF   = 28
EMOTION_MEM        = 5
LOG_EVERY_SEC      = 5
FRAME_EXPORT_EVERY = 2      # export JPEG every 2 frames (~15 fps at 30fps cam)
JPEG_QUALITY       = 65
PROCESS_SCALE      = 0.5    # downscale before YOLO

# ── Per-track state ───────────────────────────────────────────
emotion_memory = defaultdict(lambda: deque(maxlen=EMOTION_MEM))
last_emotion   = {}
last_conf      = {}
last_log_time  = {}
name_memory    = {}
frame_count    = 0

# Thread-safe DeepFace results
emotion_results = {}
pending_faces   = {}
emotion_lock    = threading.Lock()

COLOURS = {
    'happy':   (0,220,60),  'neutral': (180,180,180),
    'sad':     (80,80,200), 'angry':   (0,0,220),
    'surprise':(0,200,255), 'fear':    (160,0,200),
    'disgust': (0,180,180),
}

def get_rec(tid):
    if tid not in name_memory:
        name_memory[tid] = {"name": f"S{str(tid).zfill(3)}",
                            "student_id": "Unknown",
                            "display_name": "Unknown",
                            "confirmed": False,
                            "ever_confirmed": False,
                            "frames": 0}
    return name_memory[tid]

def ascii_safe_text(text):
    return str(text).encode("ascii", "ignore").decode("ascii").strip()

# ── Background DeepFace thread ────────────────────────────────
def emotion_worker():
    from deepface import DeepFace
    while True:
        with emotion_lock:
            items = list(pending_faces.items())
            pending_faces.clear()
        for tid, face_img in items:
            try:
                res = DeepFace.analyze(
                    cv2.cvtColor(face_img, cv2.COLOR_BGR2RGB),
                    actions=['emotion'], enforce_detection=False, silent=True)
                if isinstance(res, list): res = res[0]
                emos  = res['emotion']
                emo   = max(emos, key=emos.get)
                conf_ = emos[emo]
                if conf_ >= EMOTION_MIN_CONF:
                    with emotion_lock:
                        emotion_results[tid] = (emo, conf_)
            except Exception:
                pass
        threading.Event().wait(0.01)

threading.Thread(target=emotion_worker, daemon=True).start()

print(f"Detection running — Lecture: {LECTURE_ID}")
print("Writing frames to:", FRAME_PATH)

# ── Main loop ─────────────────────────────────────────────────
try:
    while True:
        if should_stop():
            print("Stop signal received.")
            break

        ret, frame = cap.read()
        if not ret:
            continue

        frame_count += 1

        # Heartbeat every 30 frames (every ~1 second at 30fps)
        if frame_count % 30 == 0:
            write_alive()

        h, w = frame.shape[:2]

        # Downscale for YOLO
        small   = cv2.resize(frame, (0,0), fx=PROCESS_SCALE, fy=PROCESS_SCALE)
        results = yolo(small, verbose=False, imgsz=320)

        detections = []
        for r in results:
            for box in r.boxes:
                conf = float(box.conf[0])
                if conf < YOLO_CONF: continue
                x1,y1,x2,y2 = map(int, box.xyxy[0])
                x1=int(x1/PROCESS_SCALE); y1=int(y1/PROCESS_SCALE)
                x2=int(x2/PROCESS_SCALE); y2=int(y2/PROCESS_SCALE)
                bw, bh = x2-x1, y2-y1
                if bw < MIN_FACE_PX or bh < MIN_FACE_PX: continue
                detections.append(([x1,y1,bw,bh], conf, "face"))

        tracks = tracker.update_tracks(detections, frame=frame)
        confirmed_count = 0
        status_emotions = {}

        for track in tracks:
            if not track.is_confirmed() or track.time_since_update > 1:
                continue
            confirmed_count += 1
            tid      = track.track_id
            x1,y1,x2,y2 = map(int, track.to_ltrb())
            x1,y1 = max(0,x1-6), max(0,y1-6)
            x2,y2 = min(w,x2+6), min(h,y2+6)
            face   = frame[y1:y2, x1:x2]
            if face.size==0 or face.shape[0]<40 or face.shape[1]<40:
                continue

            # Face recognition
            rec = get_rec(tid)
            rec["frames"] += 1
            if (not rec["confirmed"] or rec["frames"] % RECHECK_FRAMES == 0) \
                    and len(known_encodings) > 0:
                try:
                    small_face = cv2.resize(face, (0,0), fx=0.5, fy=0.5)
                    rgb        = cv2.cvtColor(small_face, cv2.COLOR_BGR2RGB)
                    enc        = face_recognition.face_encodings(
                                     rgb, num_jitters=1, model="small")
                    if enc:
                        dists = face_recognition.face_distance(known_encodings, enc[0])
                        bi    = int(np.argmin(dists))
                        if dists[bi] < RECOG_THRESHOLD:
                            rec["name"]           = known_names[bi]
                            rec["student_id"]     = known_names[bi]
                            rec["display_name"]   = known_display[bi] if bi < len(known_display) else known_names[bi]
                            rec["confirmed"]      = True
                            rec["ever_confirmed"] = True
                        else:
                            rec["confirmed"] = False
                except Exception:
                    pass

            # Queue emotion analysis
            if frame_count % ANALYZE_EVERY == 0:
                with emotion_lock:
                    pending_faces[tid] = face.copy()

            # Collect finished emotion result
            with emotion_lock:
                if tid in emotion_results:
                    emo, conf_ = emotion_results.pop(tid)
                    emotion_memory[tid].append(emo)
                    stable = max(set(emotion_memory[tid]),
                                 key=emotion_memory[tid].count)
                    last_emotion[tid] = stable
                    last_conf[tid]    = conf_
                    name = rec["name"]
                    status_emotions[name] = stable

                    now = datetime.now()
                    ll  = last_log_time.get(tid)
                    if ll is None or (now-ll).total_seconds() >= LOG_EVERY_SEC:
                        csv_writer.writerow([
                            name,
                            now.strftime("%Y-%m-%d %H:%M:%S"),
                            stable,
                            round(conf_/100, 4),
                            LECTURE_ID,
                            DOCTOR_NAME
                        ])
                        csv_file.flush()
                        last_log_time[tid] = now

            # Draw
            emo_lbl  = last_emotion.get(tid, "...")
            conf_lbl = last_conf.get(tid, 0)
            colour   = COLOURS.get(emo_lbl.lower(), (0,255,0))
            cv2.rectangle(frame, (x1,y1), (x2,y2), colour, 2)
            if rec["ever_confirmed"]:
                id_lbl = rec.get("student_id", rec["name"])
                name_lbl = ascii_safe_text(rec.get("display_name", rec["name"]))
                if not name_lbl:
                    name_lbl = id_lbl
            else:
                id_lbl = "Unknown"
                name_lbl = "Unknown"
            face_label = f"{id_lbl} | {name_lbl} | {emo_lbl} {conf_lbl:.0f}%"
            cv2.putText(frame, face_label,
                        (x1, y1-8), cv2.FONT_HERSHEY_SIMPLEX, 0.5, colour, 2)

        # HUD
        cv2.rectangle(frame, (0,h-24),(w,h),(20,20,20),-1)
        cv2.putText(frame,
                    f"Lecture: {LECTURE_ID}  |  Faces: {confirmed_count}  |  Frame: {frame_count}",
                    (8,h-7), cv2.FONT_HERSHEY_SIMPLEX, 0.42, (200,200,200), 1)

        # Export frame + status
        if frame_count % FRAME_EXPORT_EVERY == 0:
            cv2.imwrite(FRAME_PATH, frame, [cv2.IMWRITE_JPEG_QUALITY, JPEG_QUALITY])
            lines = [f"alive=1", f"faces={confirmed_count}",
                     f"lecture={LECTURE_ID}", f"frame={frame_count}"]
            for k,v in status_emotions.items():
                lines.append(f"emo:{k}={v}")
            with open(STATUS_PATH,"w") as sf:
                sf.write("\n".join(lines))

except KeyboardInterrupt:
    print("Interrupted.")

finally:
    cap.release()
    csv_file.close()
    for _f in [FRAME_PATH, STATUS_PATH, STOP_SIGNAL, ALIVE_PATH]:
        try: os.remove(_f)
        except: pass
    print(f"Done. Data saved to {CSV_PATH}")
