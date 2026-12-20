# =====================================================================================================================
# Title: Gesture-pause data extraction from ELAN annotations
# Authors: Delphine Charuau
# Original date: 2026-01-12
#
# Description:
# This script extracts gesture-pause observations from annotated ELAN (.eaf) files.
#
# It identifies speech pauses, retrieves overlapping gestures, computes gesture phase overlap proportions,
# and normalises gesture phase boundaries relative to pause duration.
#
# Cases involving overlapping speech are flagged for subsequent manual validation.
#
# Input
#------------------
# A directory containing ELAN annotation files (.eaf) with the following annotation tiers:
#   - Sections: experimental sections
#   - Turns: speech turns and silent pauses
#   - Gestures_{speaker}: speaker-specific gesture annotations
#   - Gesture_Phase: gesture phase annotations
#
# Output (written to --output-dir, file names start with --output-name, default "extraction")
#------------------
# - extraction.xlsx, extraction.csv, extraction_semicolon.csv : one row per gesture-pause pair
# - extraction_all_pauses.csv : one row per pause (with or without gesture), with the number of overlapping
#                               gestures (all types / representational only)
# - extraction_LOG.csv        : processing status of each file
#
# Pause selection
#------------------
# Pauses are the intervals labelled "(no speaker)" on the Turns tier that fall entirely within the relevant
# sections. In the original annotation they correspond to silences longer than 200 ms. The script itself applies
# no minimum duration.
#
# Gesture selection
#------------------
# For each pause, only the gestures produced by the speaker(s) of the turns immediately before and/or after the
# pause are considered (tiers Gestures_{speaker}); a gesture is retained if it overlaps the pause by at least 1 ms.
# The study focuses on representational gestures (iconic, metaphoric, deictic, symbolic). Beat gestures and
# annotations labelled "N/A" are excluded (see EXCLUDED_GESTURE_TYPES).
# A gesture overlapping two pauses appears in two rows (unit = gesture-pause pair).
#
# Manual validation
#------------------
# Cases involving overlapping speech (combined speaker labels such as "P006 + P007") are flagged (to_check = True)
# for subsequent manual inspection. Manual corrections are not performed by this script.
#
# Dependencies
#------------------
# pympi-ling, pandas, openpyxl
#
# Usage
#------------------
# python extract_gesture_pause.py --input-dir <folder with .eaf files> --output-dir <output folder>
# =====================================================================================================================

import argparse
import os
from collections import defaultdict

import pandas as pd
from pympi.Elan import Eaf


# ==============================
# ANNOTATION CONFIGURATION
# ==============================

SECTIONS_TIER               =   "Sections"
TURNS_TIER                  =   "Turns"
GESTURE_TIER_PATTERN        =   "Gestures_{speaker}" #speaker-specific tier
GESTURE_PHASE_TIER_GLOBAL   =   "Gesture_Phase"      #single global tier

RELEVANT_SECTIONS = {
    "report - Introduction",
    "report - Question 1",
    "report - Question 2",
    "report - Question 3",
    "report - Queation 3", #Original ELAN spelling retained
    "report - Closing"
}

# Section labels are matched ignoring case and surrounding spaces
RELEVANT_SECTIONS_NORM = {s.strip().lower() for s in RELEVANT_SECTIONS}

# Gesture annotations that are NOT representational (compared in lower case)
EXCLUDED_GESTURE_TYPES = {"beat", "n/a"}


# ==============================
# UTILITY FUNCTIONS
# ==============================

def overlap_ms(a_start, a_end, b_start, b_end):
    """ Return the overlap in milliseconds between two intervals."""
    start   = max(a_start, b_start)
    end     = min(a_end, b_end)
    return max(0, end - start)

def normalise_phase(text):
    """Standardise phase labels while retaining unrecognised labels."""
    if text is None:
        return None
    t = text.strip().lower()
    phase_map = {
        "preparation"      : "preparation",
        "prep"             : "preparation",
        "stroke"           : "stroke",
        "hold"             : "hold",
        "post stroke hold" : "hold",
        "retraction"       : "retraction",
        "retract"          : "retraction"
    }
    return phase_map.get(t,t)

def is_representational(gesture_text):
    """False for beat gestures and "N/A" annotations, True otherwise."""
    return (gesture_text or "").strip().lower() not in EXCLUDED_GESTURE_TYPES

def ms_to_mmss(ms):
    """Convert milliseconds to a readable mm:ss.mmm timestamp."""
    if ms is None:
        return ""
    ms = int(ms)
    mm = int(ms // 60000)
    ss = int((ms % 60000) // 1000)
    mmm = ms % 1000
    return f"{mm:02d}:{ss:02d}.{mmm:03d}"

def norm(value, pause_start, pause_dur):
    """Normalise a timestamp relative to the pause boundaries.
    0 = pause onset; 1 = pause offset.
    Negative values precede the pause; values > 1 follow it."""
    if value is None or pause_dur == 0:
        return None
    return (value - pause_start) / pause_dur


# ==============================
# EXTRACTION (ONE FILE)
# ==============================

def extract_from_eaf(file_path):
    """Extract gesture-pause pairs and temporal measures from one ELAN file.

    Returns two DataFrames: (gesture-pause pairs, all pauses)."""
    elan_file       = Eaf(file_path)
    available_tiers = set(elan_file.get_tier_names())

    #Check required tiers
    if SECTIONS_TIER not in available_tiers:
        raise KeyError(f"Missing tier : {SECTIONS_TIER}")
    if TURNS_TIER not in available_tiers:
        raise KeyError(f"Missing tier : {TURNS_TIER}")
    if GESTURE_PHASE_TIER_GLOBAL not in available_tiers:
        raise KeyError(f"Missing tier : {GESTURE_PHASE_TIER_GLOBAL}")

    # Relevant sections (label matching ignores case and surrounding spaces)
    all_sections = elan_file.get_annotation_data_for_tier(SECTIONS_TIER)
    sections = [
        (s, e, txt)
        for s, e, txt in all_sections
        if (txt or "").strip().lower() in RELEVANT_SECTIONS_NORM
    ]
    # Report section labels that are NOT used, to spot spelling variants
    ignored = sorted({(txt or "") for _, _, txt in all_sections} - {txt for _, _, txt in sections})
    if ignored:
        print(f"[{os.path.basename(file_path)}] section labels not used: {ignored}")

    #Pauses within relevant sections
    pauses = []
    for start, end, text in elan_file.get_annotation_data_for_tier(TURNS_TIER):
        if text == "(no speaker)":
            for sec_start, sec_end, sec_text in sections:
                if start >= sec_start and end <= sec_end:
                    pauses.append((start, end, sec_text))

    if not pauses:
        return pd.DataFrame(), pd.DataFrame()

    #Speech turns sorted by onset
    turns_sorted = sorted(
        elan_file.get_annotation_data_for_tier(TURNS_TIER),
        key=lambda x: x[0]
    )

    #Gesture phases(global tier)
    phase_annotations = [
        (s, e, normalise_phase(t))
        for s, e, t in elan_file.get_annotation_data_for_tier(GESTURE_PHASE_TIER_GLOBAL)
    ]

    #Iterate over pauses
    rows        = []
    pause_rows  = []

    for pause_start, pause_end, section in pauses:
        pause_dur = pause_end - pause_start

        # Speaker before the pause
        speaker_before = None
        for t_start, t_end, t_text in turns_sorted:
            if t_end <= pause_start and t_text != "(no speaker)":
                speaker_before = t_text

        # Speaker after the pause
        speaker_after = None
        for t_start, t_end, t_text in turns_sorted:
            if t_start >= pause_end and t_text != "(no speaker)":
                speaker_after = t_text
                break

        # Classify pause type
        if speaker_before == speaker_after:
            pause_type = "turn-hold"
        else:
            pause_type = "turn-shift"

        #Flag combined speaker labels for manual review
        to_check = "+" in str(speaker_before) or "+" in str(speaker_after)

        # Split combined speaker labels
        speakers = []
        for sp in [speaker_before, speaker_after]:
            if sp and "+" in sp:
                speakers.extend([s.strip() for s in sp.split("+")])
            elif sp:
                speakers.append(sp)
        speakers = sorted(set(speakers))

        # Gestures overlapping the pause (all gesture types)
        gestures_all = []
        for speaker in speakers:
            gesture_tier = GESTURE_TIER_PATTERN.format(speaker=speaker)
            if gesture_tier not in available_tiers:
                continue

            for gs, ge, g_text in elan_file.get_annotation_data_for_tier(gesture_tier):
                ov = overlap_ms(pause_start, pause_end, gs, ge)
                if ov > 0:
                    if speaker in str(speaker_before):
                        gesture_role = "before"
                    elif speaker in str(speaker_after):
                        gesture_role = "after"
                    else:
                        gesture_role = "unknown"

                    gestures_all.append({
                        "speaker"       : speaker,
                        "gesture_role"  : gesture_role,
                        "gesture_type"  : g_text,
                        "gesture_start" : gs,
                        "gesture_end"   : ge,
                    })

        # Keep representational gestures only (exclude beat gestures and "N/A")
        gestures_overlapping = [g for g in gestures_all if is_representational(g["gesture_type"])]

        # One row per pause (with or without gesture)
        pause_rows.append({
            "source_file"               : os.path.basename(file_path),
            "section"                   : section,
            "pause_start"               : pause_start,
            "pause_end"                 : pause_end,
            "pause_dur_ms"              : pause_dur,
            "speaker_before"            : speaker_before,
            "speaker_after"             : speaker_after,
            "pause_type"                : pause_type,
            "to_check"                  : to_check,
            "n_gestures_all_types"      : len(gestures_all),
            "n_gestures_representational": len(gestures_overlapping),
        })

        # Compute measures for each gesture
        for gesture in gestures_overlapping:
            gs = gesture["gesture_start"]
            ge = gesture["gesture_end"]

            overlaps_by_phase       = defaultdict(int)
            phase_at_pause_start    = None
            phase_at_pause_end      = None

            # Absolute phase boundaries in milliseconds
            first_prep_start    = None
            last_prep_end       = None
            first_stroke_start  = None
            last_stroke_end     = None
            first_hold_start    = None
            last_hold_end       = None
            first_retr_start    = None
            last_retr_end       = None

            for ph_start, ph_end, phase in phase_annotations:

                # Associate phases fully contained within the gesture interval
                if ph_start >= gs and ph_end <= ge:

                    # Compute overlap with the pause
                    ov = overlap_ms(pause_start, pause_end, ph_start, ph_end)

                    if ov > 0:
                        overlaps_by_phase[phase] += ov

                    # Record all phase boundaries, regardless of pause overlap
                    if phase == "preparation":
                        if first_prep_start is None or ph_start < first_prep_start:
                            first_prep_start = ph_start
                        if last_prep_end is None or ph_end > last_prep_end:
                            last_prep_end = ph_end

                    elif phase == "stroke":
                        if first_stroke_start is None or ph_start < first_stroke_start:
                            first_stroke_start = ph_start
                        if last_stroke_end is None or ph_end > last_stroke_end:
                            last_stroke_end = ph_end

                    elif phase == "hold":
                        if first_hold_start is None or ph_start < first_hold_start:
                            first_hold_start = ph_start
                        if last_hold_end is None or ph_end > last_hold_end:
                            last_hold_end = ph_end

                    elif phase == "retraction":
                        if first_retr_start is None or ph_start < first_retr_start:
                            first_retr_start = ph_start
                        if last_retr_end is None or ph_end > last_retr_end:
                            last_retr_end = ph_end

                    # Phase active at pause onset (inclusive boundaries)
                    if ph_start <= pause_start <= ph_end:
                        phase_at_pause_start = phase

                    # Phase active at pause offset (inclusive boundaries)
                    if ph_start <= pause_end <= ph_end:
                        phase_at_pause_end = phase

            # Phase overlap proportions (not multiplied by 100)
            overlap_prep_pct    = overlaps_by_phase.get("preparation",  0) / pause_dur if pause_dur > 0 else 0
            overlap_stroke_pct  = overlaps_by_phase.get("stroke",       0) / pause_dur if pause_dur > 0 else 0
            overlap_hold_pct    = overlaps_by_phase.get("hold",         0) / pause_dur if pause_dur > 0 else 0
            overlap_retr_pct    = overlaps_by_phase.get("retraction",   0) / pause_dur if pause_dur > 0 else 0

            # Dominant phase by total overlap duration
            dominant_phase = max(overlaps_by_phase, key = overlaps_by_phase.get) if overlaps_by_phase else None

            # Normalised gesture boundaries
            gesture_onset_normalised = norm(gs, pause_start, pause_dur)
            gesture_offset_normalised = norm(ge, pause_start, pause_dur)

            # Normalised phase boundaries
            # Include all annotated phase belonging to the gesture,
            # regardless of whether they overlap with the pause.
            # 0 = pause onset; 1 = pause offset
            # Negative = before pause; values > 1 = after pause
            prep_start_norm     = norm(first_prep_start,    pause_start, pause_dur)
            prep_end_norm       = norm(last_prep_end,       pause_start, pause_dur)
            stroke_start_norm   = norm(first_stroke_start,  pause_start, pause_dur)
            stroke_end_norm     = norm(last_stroke_end,     pause_start, pause_dur)
            hold_start_norm     = norm(first_hold_start,    pause_start, pause_dur)
            hold_end_norm       = norm(last_hold_end,       pause_start, pause_dur)
            retr_start_norm     = norm(first_retr_start,    pause_start, pause_dur)
            retr_end_norm       = norm(last_retr_end,       pause_start, pause_dur)

            # Build output row
            rows.append({
                # Pause
                "source_file": os.path.basename(file_path),
                "section": section,
                "pause_start": pause_start,
                "pause_end": pause_end,
                "pause_dur_ms": pause_dur,
                "pause_dur_s": pause_dur / 1000,
                "pause_start_mmss": ms_to_mmss(pause_start),
                "pause_end_mmss": ms_to_mmss(pause_end),
                "speaker_before": speaker_before,
                "speaker_after": speaker_after,
                "pause_type": pause_type,
                "to_check": to_check,
                # Gesture
                "speaker_gesture": gesture["speaker"],
                "gesture_role": gesture["gesture_role"],
                "gesture_type": gesture["gesture_type"],
                "gesture_start": gs,
                "gesture_end": ge,
                "gesture_start_mmss": ms_to_mmss(gs),
                "gesture_end_mmss": ms_to_mmss(ge),
                "gesture_onset_normalised": gesture_onset_normalised,
                "gesture_offset_normalised": gesture_offset_normalised,
                # Phases
                "dominant_phase": dominant_phase,
                "phase_at_pause_start": phase_at_pause_start if phase_at_pause_start else "None",
                "phase_at_pause_end": phase_at_pause_end if phase_at_pause_end else "None",
                # Overlap proportions
                "overlap_prep_pct": overlap_prep_pct,
                "overlap_stroke_pct": overlap_stroke_pct,
                "overlap_hold_pct": overlap_hold_pct,
                "overlap_retr_pct": overlap_retr_pct,
                # Normalised phase boundaries
                # (relative to pause boundaries)
                "prep_start_norm": prep_start_norm,
                "prep_end_norm": prep_end_norm,
                "stroke_start_norm": stroke_start_norm,
                "stroke_end_norm": stroke_end_norm,
                "hold_start_norm": hold_start_norm,
                "hold_end_norm": hold_end_norm,
                "retr_start_norm": retr_start_norm,
                "retr_end_norm": retr_end_norm,
            })

    return pd.DataFrame(rows), pd.DataFrame(pause_rows)


# ==============================
# BATCH RUN
# ==============================

def main():
    """Process ELAN files and export intermediate data and processing log."""
    parser = argparse.ArgumentParser(description="Extract gesture-pause pairs from ELAN annotation files.")
    parser.add_argument("--input-dir", required=True, help="Directory of ELAN files")
    parser.add_argument("--output-dir", required=True, help="Directory for exports")
    parser.add_argument("--output-name", default="df_gestpause", help="Base name of the exported files")
    args = parser.parse_args()
    INPUT_FOLDER = args.input_dir
    os.makedirs(args.output_dir, exist_ok=True)
    OUTPUT_BASENAME = os.path.join(args.output_dir, args.output_name)

    all_dfs     = []
    all_pauses  = []
    log_rows    = []

    eaf_files = sorted([f for f in os.listdir(INPUT_FOLDER) if f.lower().endswith(".eaf")])

    if not eaf_files:
        raise FileNotFoundError(f"No .eaf files found in : {INPUT_FOLDER}")

    for fname in eaf_files:
        fpath = os.path.join(INPUT_FOLDER, fname)
        try:
            df_one, df_pauses = extract_from_eaf(fpath)

            # All pauses are kept, with or without gesture
            if df_pauses is not None and not df_pauses.empty:
                all_pauses.append(df_pauses)

            if df_one is None or df_one.empty:
                log_rows.append({"file": fname, "status": "skipped",
                                 "reason": "no extracted gesture–pause pairs",
                                 "n_pauses": len(df_pauses), "n_pairs": 0})
                continue
            all_dfs.append(df_one)
            log_rows.append({"file": fname, "status": "ok", "reason": "",
                             "n_pauses": len(df_pauses), "n_pairs": len(df_one)})

        except Exception as e:
            log_rows.append({"file": fname, "status": "error", "reason": str(e),
                             "n_pauses": None, "n_pairs": None})
            continue

    final_df  = pd.concat(all_dfs, ignore_index=True) if all_dfs else pd.DataFrame()
    pauses_df = pd.concat(all_pauses, ignore_index=True) if all_pauses else pd.DataFrame()
    log_df    = pd.DataFrame(log_rows)

# ==============================
# EXPORT
# ==============================

# Gesture-pause pairs
final_df.to_csv(
    OUTPUT_BASENAME + ".csv",
    index=False,
    encoding="utf-8"
)

# All pauses, with or without gestures
pauses_df.to_csv(
    os.path.join(args.output_dir, "df_all_pauses.csv"),
    index=False,
    encoding="utf-8"
)

# Processing log
log_df.to_csv(
    OUTPUT_BASENAME + "_LOG.csv",
    index=False,
    encoding="utf-8"
)

print("Done")
print(f"Gesture-pause pairs exported : {len(final_df)}")
print(f"Pauses (all)                 : {len(pauses_df)}")
print(f"CSV : {OUTPUT_BASENAME}.csv")

if __name__ == "__main__":
    main()
