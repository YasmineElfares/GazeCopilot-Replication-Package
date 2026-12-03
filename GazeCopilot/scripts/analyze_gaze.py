import xml.etree.ElementTree as ET
import math
import statistics

# --- Thresholds ---
THRESHOLDS = {
    "fixation_duration": 241.31,
    "fixation_count_per_sec": 2.89,
    "saccade_length": 132.74  # in pixels
}
INFERENCES = {
    "fixation_duration": "long fixation durations indicating sustained attention and deep cognitive processing, suggesting higher complexity or ambiguity in the code,",
    "fixation_count_per_sec": "high fixation count suggesting low visual efficiency, increased scanning, suggesting cognitive strain in locating meaningful cues,",
    "saccade_length": "short saccades indicating novice-like behavior and linear reading patterns, reflecting difficulty in identifying key code elements,",
    "pupil_dilation": "increased pupil dilation reflecting high cognitive effort and mental workload,"
}

# --- Parse XML ---

xml_path = "" #add path to xml file

tree = ET.parse(xml_path)
root = tree.getroot()

gazes = []

def is_valid(val):
    try:
        return not math.isnan(float(val))
    except:
        return False

for gaze in root.findall(".//gaze"):
    remark = gaze.attrib.get("remark", "").lower()
    if "fail" in remark:
        continue

    timestamp = int(gaze.attrib.get("timestamp", 0))
    left = gaze.find("left_eye")
    right = gaze.find("right_eye")

    if left is not None and right is not None:
        valid_left = (
                left.attrib.get("gaze_validity") == "1" and
                is_valid(left.attrib.get("gaze_point_x")) and
                is_valid(left.attrib.get("gaze_point_y")) and
                is_valid(left.attrib.get("pupil_diameter"))
        )
        valid_right = (
                right.attrib.get("gaze_validity") == "1" and
                is_valid(right.attrib.get("gaze_point_x")) and
                is_valid(right.attrib.get("gaze_point_y")) and
                is_valid(right.attrib.get("pupil_diameter"))
        )

        if valid_left and valid_right:
            x = (float(left.attrib["gaze_point_x"]) + float(right.attrib["gaze_point_x"])) / 2
            y = (float(left.attrib["gaze_point_y"]) + float(right.attrib["gaze_point_y"])) / 2
            pupil = (float(left.attrib["pupil_diameter"]) + float(right.attrib["pupil_diameter"])) / 2
            gazes.append({"time": timestamp, "x": x, "y": y, "pupil": pupil})

# --- Fixation Detection (IDT) ---
fixations = []
if gazes:
    window = []
    for gaze in gazes:
        window.append(gaze)
        if len(window) >= 2:
            xs = [p["x"] for p in window]
            ys = [p["y"] for p in window]
            dispersion = (max(xs) - min(xs)) + (max(ys) - min(ys))
            if dispersion > 0.05:
                if len(window) >= 2:
                    fixations.append(window[:-1])
                window = window[-1:]

    if len(window) >= 2:
        fixations.append(window)

# --- Metrics ---
fixation_durations = [fix[-1]["time"] - fix[0]["time"] for fix in fixations]
fixation_duration_avg = statistics.mean(fixation_durations) if fixation_durations else 0

total_time = gazes[-1]["time"] - gazes[0]["time"] if len(gazes) > 1 else 0
fixation_count_per_sec = len(fixations) / (total_time / 1000) if total_time else 0

saccade_lengths = [
    math.hypot(gazes[i]["x"] - gazes[i-1]["x"], gazes[i]["y"] - gazes[i-1]["y"]) * 1920
    for i in range(1, len(gazes))
]
saccade_length_avg = statistics.mean(saccade_lengths) if saccade_lengths else 0

# --- Pupil Dilation (relative to baseline) ---
baseline_samples = [g["pupil"] for g in gazes if g["time"] - gazes[0]["time"] <= 60]
if len(baseline_samples) < 5:
    baseline_samples = [g["pupil"] for g in gazes[:15]]
baseline = statistics.mean(baseline_samples) if baseline_samples else 0

for g in gazes:
    g["relative_pupil"] = g["pupil"] - baseline

relative_dilations = [g["relative_pupil"] for g in gazes]
average_dilation = statistics.mean(relative_dilations) if relative_dilations else 0

# --- Print metrics ---
print("\nEye Tracking Metrics:")
print(f"  Average Fixation Duration: {fixation_duration_avg:.2f} ms")
print(f"  Fixation Count per Second: {fixation_count_per_sec:.2f}")
print(f"  Average Saccade Length: {saccade_length_avg:.2f} px")
print(f"  Average Relative Pupil Dilation: {average_dilation:.2f} mm")

# --- Generate Prompt Based on Thresholds ---
metrics = {
    "fixation_duration": fixation_duration_avg,
    "fixation_count_per_sec": fixation_count_per_sec,
    "saccade_length": saccade_length_avg,
    "pupil_dilation": average_dilation
}

prompt_lines = []
for metric, value in metrics.items():
    threshold = THRESHOLDS.get(metric)

    if metric == "saccade_length" and threshold is not None and value < threshold:
        prompt_lines.append(INFERENCES[metric])

    if metric in {"fixation_duration", "fixation_count_per_sec"} and threshold is not None and value >= threshold:
        prompt_lines.append(INFERENCES[metric])

    if metric == "pupil_dilation" and value > 0.1:
        prompt_lines.append(INFERENCES[metric])


if prompt_lines:
    prompt = f"While reading the code, the developer demonstrated {' '.join(prompt_lines)} Improve the code and return the result in 1 block."
else:
    prompt = ""

# --- Save prompt ---
output_path = "" #add output path
with open(output_path, "w") as f:
    f.write(prompt)

print("\nPrompt generated:\n")
print(prompt)
