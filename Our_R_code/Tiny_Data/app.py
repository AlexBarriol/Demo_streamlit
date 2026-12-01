# TinyData - Streamlit version of app.R
# Run with:  streamlit run app.py
import calendar
import datetime as dt
import os

import matplotlib.pyplot as plt
import numpy as np
import pandas as pd
import streamlit as st
from matplotlib.colors import LinearSegmentedColormap
from matplotlib.lines import Line2D
from PIL import Image, ImageOps

st.set_page_config(page_title="TinyData", layout="wide")

HERE = os.path.dirname(os.path.abspath(__file__))
SIZE = 64
MONTHS = [calendar.month_abbr[i] for i in range(1, 13)]  # "Jan", "Feb", ...
WEEK_DAYS = ["Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday", "Sunday"]


def path(*parts):
    return os.path.join(HERE, *parts)


# ------------------------------------------------------------------
# Image helpers (same steps as the magick code in app.R)
# ------------------------------------------------------------------
def fit_64(img):
    """Resize so the image fits in 64 x 64, keeping the ratio (like image_resize "64x64")."""
    w, h = img.size
    scale = min(SIZE / w, SIZE / h)
    new = (max(1, round(w * scale)), max(1, round(h * scale)))
    return img.resize(new, Image.LANCZOS)


def extent_64(img):
    """Pad with white to 64 x 64, centered (like image_extent with color = white)."""
    canvas = Image.new("L", (SIZE, SIZE), 255)
    w, h = img.size
    canvas.paste(img, ((SIZE - w) // 2, (SIZE - h) // 2))
    return canvas


def get_photo_number(source):
    """One photo -> 4,096 numbers (0 = black, 255 = white)."""
    img = Image.open(source)
    img = img.convert("L")
    img = fit_64(img)
    img = extent_64(img)
    return np.asarray(img, dtype=float).ravel()


def get_our_photo_number(source, mirror):
    """Same as above but for our own photos: the grey floor becomes white, optional mirror."""
    img = Image.open(source).convert("RGB")
    img = fit_64(img)
    img = img.convert("L")
    arr = np.asarray(img, dtype=float)
    arr = np.clip(np.round(arr / 0.75), 0, 255)  # image_level(white_point = 75)
    img = Image.fromarray(arr.astype(np.uint8))
    if mirror:
        img = ImageOps.mirror(img)  # left <-> right, toe to the left like the catalogue
    img = extent_64(img)
    return np.asarray(img, dtype=float).ravel()


# ------------------------------------------------------------------
# Data loading (cached: done once)
# ------------------------------------------------------------------
@st.cache_resource(show_spinner="Loading the 2,000 catalogue shoes and computing the PCA...")
def load_catalogue():
    csv = pd.read_csv(path("shoes_meta.csv"))
    labels = pd.read_csv(path("selfcheck", "labels.csv"))
    mX = np.zeros((len(csv), SIZE * SIZE))
    for i, shoe_id in enumerate(csv["id"]):
        mX[i] = get_photo_number(path("shoes", f"{shoe_id:04d}.png"))

    # PCA (same as prcomp(mX, center = TRUE, scale. = FALSE))
    center = mX.mean(axis=0)
    U, S, Vt = np.linalg.svd(mX - center, full_matrices=False)
    rotation = Vt.T  # 4096 x n, loadings
    scores = U * S  # n x n, pca$x
    variance = S**2 / np.sum(S**2)  # proportion of variance
    return csv, labels, mX, center, rotation, scores, variance


@st.cache_resource(show_spinner="Loading our shoes...")
def load_our_shoes():
    files = sorted(os.listdir(path("our_shoes")), key=str.lower)
    names, cats, normal, mirror = [], [], [], []
    for f in files:
        parts = f.split("_")  # "yunseo_Sandals_2.jpeg" -> "yunseo" "Sandals" "2.jpeg"
        names.append(parts[0])
        cats.append(parts[1])
        p = path("our_shoes", f)
        normal.append(get_our_photo_number(p, False))
        mirror.append(get_our_photo_number(p, True))
    return files, names, cats, np.array(normal), np.array(mirror)


@st.cache_data(show_spinner="Loading the bike data...")
def load_bike():
    bike = pd.read_csv(path("bike_summary_2020_2025.csv"))
    bike["date"] = pd.to_datetime(bike["date"]).dt.date
    bike["month_name"] = bike["month"].map(lambda m: MONTHS[m - 1])
    bike["commute"] = bike["hour"].isin([7, 8, 9, 17, 18, 19])
    return bike


csv, labels, mX, center, rotation, pca_x, variance = load_catalogue()
N = len(csv)
our_files, our_name, our_category, our_mX, our_mX_mirror = load_our_shoes()
n_our = len(our_files)
bike = load_bike()


# ------------------------------------------------------------------
# Search
# ------------------------------------------------------------------
def shoe_search(photo, K, id_excluded):
    """id_excluded is a catalogue id (1..2000), 0 = nothing excluded."""
    scores_photo = (photo - center) @ rotation[:, :K]
    distance = np.sqrt(np.sum((pca_x[:, :K] - scores_photo) ** 2, axis=1))
    if id_excluded > 0:
        distance[id_excluded - 1] = np.inf
    top5 = np.argsort(distance, kind="stable")[:5]
    table = pd.DataFrame(
        {
            "id": csv["id"].values[top5],
            "category": csv["category"].values[top5],
            "distance": np.round(distance[top5], 1),
        }
    )
    counts = table["category"].value_counts()
    # like names(which.max(table(...))): ties -> first in alphabetical order
    best = counts[counts == counts.max()].index
    prediction = sorted(best)[0]
    return {"scores": scores_photo, "top5": top5, "table": table, "prediction": prediction}


def rebuild(scores, K):
    return center + rotation[:, :K] @ scores[:K]


# ------------------------------------------------------------------
# Drawing helpers
# ------------------------------------------------------------------
def draw(ax, photo, title=None, fontsize=11):
    img = np.clip(photo, 0, 255).reshape(SIZE, SIZE)
    ax.imshow(img, cmap="gray", vmin=0, vmax=255, interpolation="nearest")
    ax.axis("off")
    if title:
        ax.set_title(title, fontsize=fontsize)


def draw_color(ax, values, title="", low="#2166ac", high="#b2182b", fontsize=11):
    lim = np.max(np.abs(values))
    cmap = LinearSegmentedColormap.from_list("div", [low, "white", high], N=101)
    ax.imshow(values.reshape(SIZE, SIZE), cmap=cmap, vmin=-lim, vmax=lim, interpolation="nearest")
    ax.axis("off")
    if title:
        ax.set_title(title, fontsize=fontsize)


def show(fig):
    st.pyplot(fig)
    plt.close(fig)


def photo_row(photos, titles, height=2.6, fontsize=10):
    n = len(photos)
    fig, axes = plt.subplots(1, n, figsize=(n * height, height + 0.4))
    axes = np.atleast_1d(axes)
    for ax, p, t in zip(axes, photos, titles):
        draw(ax, p, t, fontsize)
    fig.tight_layout()
    return fig


def go_to_top(anchor):
    st.markdown(f"<a href='#{anchor}' style='color:#337ab7;font-weight:600;'>Go to top</a>",
                unsafe_allow_html=True)


def result_text(prediction, answer):
    if answer == "Unknown":
        return f"Prediction: {prediction} | Answer: Unknown"
    return f"Prediction: {prediction} | Answer: {answer} | " + (
        "Correct" if prediction == answer else "Incorrect")


# ------------------------------------------------------------------
# Tabs
# ------------------------------------------------------------------
st.title("TinyData")
tab1, tab2, tab3, tab4, tab5 = st.tabs(["Shoe Search", "Explain PCA", "Our Shoes", "Data 1", "AI"])

# ---------------- Tab 1 : Shoe Search ----------------
with tab1:
    st.header("Shoe Search")
    side, main = st.columns([1, 3], gap="large")

    with side:
        src = st.radio("Photo", ["Catalogue", "Self-check", "Upload"], horizontal=True)
        photo, id_excluded, true_category = None, 0, "Unknown"
        if src == "Catalogue":
            cat_id = int(st.number_input("Catalogue id", 1, N, 1, step=1))
            photo = mX[cat_id - 1]
            id_excluded = cat_id
            true_category = csv["category"].iloc[cat_id - 1]
        elif src == "Self-check":
            sc_file = st.selectbox("Self-check photo", [f"selfcheck_{i:02d}.png" for i in range(1, 5)])
            photo = get_photo_number(path("selfcheck", sc_file))
            true_category = labels.loc[labels["photo"] == sc_file, "category"].iloc[0]
        else:
            up = st.file_uploader("Upload", type=["jpg", "jpeg", "png"])
            if up is not None:
                photo = get_photo_number(up)
        K = st.slider("Number of PCs (K)", 1, 100, 20)

    with main:
        if photo is None:
            st.info("Upload a photo to start.")
        else:
            result = shoe_search(photo, K, id_excluded)
            best = result["top5"][0]

            st.subheader("Best Match")
            show(photo_row(
                [photo, mX[best], rebuild(result["scores"], K), center],
                ["Your photo",
                 f"Closest: ID {csv['id'].iloc[best]} - {csv['category'].iloc[best]}",
                 f"Rebuilt with K = {K}",
                 "Average shoe"],
                fontsize=12))
            st.divider()

            st.subheader("Top 5")
            show(photo_row([mX[i] for i in result["top5"]],
                           [f"ID {csv['id'].iloc[i]} - {csv['category'].iloc[i]}" for i in result["top5"]],
                           height=2.2))
            st.dataframe(result["table"], hide_index=True)
            st.divider()

            st.subheader("Prediction")
            st.markdown(f"#### {result_text(result['prediction'], true_category)}")

# ---------------- Tab 2 : Explain PCA ----------------
with tab2:
    st.header("Explain PCA", anchor="pca-top")
    st.write("This tab shows how PCA represents the selected shoe and compares it with the catalogue.")

    if photo is None:
        st.info("Choose a photo in the Shoe Search tab first.")
    else:
        K2 = st.slider("Number of PCs (K)", 1, 100, 20, key="K_tab2")

        links = ["step1", "step2", "step3", "step4", "step5", "step6", "more"]
        labels_links = ["Step 1", "Step 2", "Step 3", "Step 4", "Step 5", "Step 6", "More"]
        btn = ("display:inline-block;padding:6px 12px;margin:0 8px 8px 0;border:1px solid #ccc;"
               "border-radius:4px;text-decoration:none;color:inherit;")
        st.markdown("".join(f"<a href='#{a}' style='{btn}'>{t}</a>" for a, t in zip(links, labels_links)),
                    unsafe_allow_html=True)

        c1, c2 = st.columns(2)
        with c1:
            st.subheader("Step 1. Average shoe", anchor="step1")
            st.write("x̄: the average image of all 2,000 catalogue shoes.")
            fig, ax = plt.subplots(figsize=(3, 3))
            draw(ax, center)
            show(fig)
        with c2:
            st.subheader("Step 2. Photo − average", anchor="step2")
            st.write("x − x̄: the difference between the selected photo and the average shoe. "
                     "Blue areas are darker than average, and red areas are brighter.")
            fig, axes = plt.subplots(1, 2, figsize=(6, 3))
            draw(axes[0], photo, "Original photo")
            draw_color(axes[1], photo - center, "Photo - average", low="#3B6EDC", high="#E45756")
            fig.tight_layout()
            show(fig)
        st.divider()

        # Step 3
        st.subheader("Step 3. Score map", anchor="step3")
        st.write("Catalogue shoes are positioned by their PC1 and PC2 scores, with the selected photo highlighted.")
        category_colors = {"Boots": "#F4A3A8", "Sandals": "#A8C66C", "Shoes": "#74C9D4", "Slippers": "#C9A0F5"}
        point_colors = csv["category"].map(category_colors).values
        pc1, pc2 = pca_x[:, 0], pca_x[:, 1]
        diff = photo - center
        p1, p2 = diff @ rotation[:, 0], diff @ rotation[:, 1]
        near = np.argsort(np.sqrt((pc1 - p1) ** 2 + (pc2 - p2) ** 2), kind="stable")[:30]

        fig, axes = plt.subplots(1, 2, figsize=(14, 5.5))
        axes[0].scatter(pc1, pc2, c=point_colors, s=10)
        axes[0].set_title("PC1 - PC2 score map")
        axes[0].legend(handles=[Line2D([], [], marker="o", ls="", color=c, label=k)
                                for k, c in category_colors.items()], loc="upper right")
        axes[1].scatter(pc1[near], pc2[near], c=point_colors[near], s=60)
        axes[1].set_title("30 nearest points")
        for ax in axes:
            ax.scatter([p1], [p2], s=200, facecolors="white", edgecolors="navy", linewidths=3, zorder=3)
            ax.annotate("Selected", (p1, p2), xytext=(10, 0), textcoords="offset points",
                        color="navy", va="center")
            ax.set_xlabel("PC1")
            ax.set_ylabel("PC2")
        fig.tight_layout()
        show(fig)
        st.divider()

        # Step 4
        st.subheader("Step 4. Eigenshoes", anchor="step4")
        st.write("PC1 to PC10 as pictures: the loadings of each PC drawn as a 64 × 64 image "
                 "(red = positive, blue = negative), with the share of variance it explains.")
        fig, axes = plt.subplots(2, 5, figsize=(13, 5.5))
        for i, ax in enumerate(axes.ravel()):
            draw_color(ax, rotation[:, i], f"PC{i + 1} ({100 * variance[i]:.1f}%)", fontsize=13)
        fig.tight_layout()
        show(fig)
        st.divider()

        # Step 5
        st.subheader("Step 5. Scores", anchor="step5")
        st.write("The selected shoe and its best match are compared using their first K PCA scores.")
        res2 = shoe_search(photo, K2, id_excluded)
        best2 = res2["top5"][0]
        nb = min(K2, 20)
        x = np.arange(nb)
        fig, ax = plt.subplots(figsize=(12, 4))
        ax.bar(x - 0.2, res2["scores"][:nb], 0.4, color="blue", label="Your photo")
        ax.bar(x + 0.2, pca_x[best2, :nb], 0.4, color="orange", label="Best match")
        ax.axhline(0, color="black", lw=1)
        ax.set_xticks(x, [f"PC{i + 1}" for i in x], rotation=90)
        ax.set_ylabel("score")
        ax.legend()
        ax.set_title(f"Distance using all K = {K2} scores : {res2['table']['distance'].iloc[0]}")
        fig.tight_layout()
        show(fig)
        score_table = pd.DataFrame([np.round(res2["scores"], 1)], columns=[f"PC{i + 1}" for i in range(K2)])
        st.dataframe(score_table, hide_index=True)
        st.divider()

        # Step 6
        st.subheader("Step 6. Rebuild", anchor="step6")
        st.write("The selected shoe is reconstructed with different numbers of principal components.")
        scores100 = (photo - center) @ rotation[:, :100]
        list_K = [2, 10, 20, 50, 100]
        show(photo_row([rebuild(scores100, k) for k in list_K], [f"K = {k}" for k in list_K], fontsize=13))
        st.divider()

        # More: scree plot (like factoextra::fviz_eig, ncp = 30)
        st.subheader("More", anchor="more")
        st.write("The scree plot shows how much variance is explained by each principal component.")
        ve = 100 * variance[:30]
        fig, ax = plt.subplots(figsize=(12, 4.5))
        ax.bar(np.arange(1, 31), ve, color="steelblue")
        ax.plot(np.arange(1, 31), ve, color="black", marker="o")
        ax.set_xticks(np.arange(1, 31))
        ax.set_xlabel("Dimensions")
        ax.set_ylabel("Percentage of explained variances")
        ax.set_title("Scree plot")
        fig.tight_layout()
        show(fig)

    go_to_top("pca-top")

# ---------------- Tab 3 : Our Shoes ----------------
with tab3:
    st.header("Our Shoes", anchor="our-top")
    st.write("Can our app recognize real shoes it has never seen? Each member photographed 3 of their own shoes.")

    our_mirror = st.session_state.get("our_mirror", False)
    our_data = our_mX_mirror if our_mirror else our_mX

    st.markdown("#### All our shoes (as the app sees them: grayscale, 64 × 64)")
    rows = int(np.ceil(n_our / 6))
    fig, axes = plt.subplots(rows, 6, figsize=(13, 2.4 * rows))
    for i, ax in enumerate(np.atleast_1d(axes).ravel()):
        if i < n_our:
            draw(ax, our_data[i], f"{our_name[i]} : {our_category[i]}", fontsize=12)
        else:
            ax.axis("off")
    fig.tight_layout()
    show(fig)
    st.divider()

    side, main = st.columns([1, 3], gap="large")
    with side:
        our_pick = st.selectbox("Choose a shoe", our_files)
        st.checkbox("Mirror the photos (toe to the left, like the catalogue)", key="our_mirror")
        our_K = st.slider("Number of PCs (K)", 1, 100, 20, key="our_K")

    i_pick = our_files.index(our_pick)
    our_photo = our_data[i_pick]
    our_res = shoe_search(our_photo, our_K, 0)
    our_best = our_res["top5"][0]

    with main:
        st.subheader("Best Match")
        c1, c2, _ = st.columns([1, 1, 2])
        with c1:
            st.markdown("#### Our photo")
            fig, ax = plt.subplots(figsize=(2.5, 2.5))
            draw(ax, our_photo)
            show(fig)
        with c2:
            st.markdown("#### Best match")
            fig, ax = plt.subplots(figsize=(2.5, 2.5))
            draw(ax, mX[our_best], f"ID {csv['id'].iloc[our_best]} - {csv['category'].iloc[our_best]}")
            show(fig)
        st.divider()

        st.subheader("Top 5")
        show(photo_row([mX[i] for i in our_res["top5"]],
                       [f"ID {csv['id'].iloc[i]} - {csv['category'].iloc[i]}" for i in our_res["top5"]],
                       height=2.2))
        st.dataframe(our_res["table"], hide_index=True)
        st.divider()

        st.subheader("Prediction")
        st.markdown(f"#### {result_text(our_res['prediction'], our_category[i_pick])}")

    st.divider()
    st.subheader("How many of our shoes did the app get right?")
    predictions = [shoe_search(our_data[i], our_K, 0)["prediction"] for i in range(n_our)]
    our_all = pd.DataFrame({
        "photo": our_files,
        "true": our_category,
        "prediction": predictions,
        "result": ["Correct" if p == t else "Incorrect" for p, t in zip(predictions, our_category)],
    })
    nb_right = int((our_all["result"] == "Correct").sum())
    st.markdown(f"#### {nb_right} out of {n_our} shoes were correctly classified with K = {our_K}")
    st.dataframe(our_all, hide_index=True)
    go_to_top("our-top")


# ---------------- Tab 4 : Data 1 ----------------
def bike_filter(years, months, days, hours):
    keep = (bike["year"].between(years[0], years[1]) & bike["month_name"].isin(months)
            & bike["weekday"].isin(days) & bike["hour"].between(hours[0], hours[1]))
    return bike[keep]


def bike_summary(data):
    days = data["date"].nunique()
    rentals = data["rental_count"].sum()
    return {
        "days": days,
        "rentals": int(rentals),
        "daily": round(rentals / days),
        "duration": round(data["total_duration"].sum() / rentals, 1),  # minutes per ride
        "distance": round(data["total_distance"].sum() / rentals / 1000, 2),  # km per ride
        "commute": round(100 * data.loc[data["commute"], "rental_count"].sum() / rentals, 1),
    }


def bike_by_group(data, group):
    values = data[group]
    if group == "weekday":
        groups = [d for d in WEEK_DAYS if d in set(values)]  # Monday to Sunday, not alphabetical
    else:
        groups = sorted(values.unique())
    lines = []
    for g in groups:
        line = bike_summary(data[values == g])
        line["group"] = MONTHS[g - 1] if group == "month" else (str(g) if group != "weekday" else g)
        lines.append(line)
    return pd.DataFrame(lines)[["group", "days", "rentals", "daily", "duration", "distance", "commute"]]


def set_all(key, values):
    st.session_state[key] = values


with tab4:
    st.header("Data 1", anchor="data-top")
    st.subheader("How does Ddareungyi usage change over time?")
    st.write("Seoul public bike rentals, 2020-2025, one line per hour for all of Seoul.")

    if "d1_month" not in st.session_state:
        st.session_state["d1_month"] = MONTHS
    if "d1_day" not in st.session_state:
        st.session_state["d1_day"] = WEEK_DAYS

    side, main = st.columns([1, 3], gap="large")
    with side:
        d1_year = st.slider("Years", 2020, 2025, (2020, 2025), step=1)
        d1_month = st.pills("Months", MONTHS, selection_mode="multi", key="d1_month")
        b1, b2 = st.columns(2)
        b1.button("Select all", key="month_all", on_click=set_all, args=("d1_month", MONTHS),
                  use_container_width=True)
        b2.button("Clear all", key="month_none", on_click=set_all, args=("d1_month", []),
                  use_container_width=True)
        d1_day = st.pills("Weekdays", WEEK_DAYS, selection_mode="multi", key="d1_day")
        b1, b2 = st.columns(2)
        b1.button("Select all", key="day_all", on_click=set_all, args=("d1_day", WEEK_DAYS),
                  use_container_width=True)
        b2.button("Clear all", key="day_none", on_click=set_all, args=("d1_day", []),
                  use_container_width=True)
        d1_hour = st.slider("Hours", 0, 23, (0, 23), step=1)
        group_labels = {"Year": "year", "Month": "month", "Weekday": "weekday", "Hour": "hour"}
        d1_group = group_labels[st.radio("Group by", list(group_labels))]
        measure_labels = {"Average daily rentals": "daily", "Average duration (min)": "duration",
                          "Average distance (km)": "distance", "Commute-hour share (%)": "commute"}
        d1_measure = measure_labels[st.radio("Show in graph", list(measure_labels))]
        st.caption("Commute hours: 07-09h and 17-19h.")

    with main:
        data = bike_filter(d1_year, d1_month or [], d1_day or [], d1_hour)
        if not d1_month or not d1_day or data.empty:
            st.info("Select at least one month and one weekday.")
        else:
            st.markdown("#### Result for the selection")
            total = pd.DataFrame([bike_summary(data)])
            total.columns = ["Days", "Total rentals", "Avg daily rentals", "Avg duration (min)",
                             "Avg distance (km)", "Commute-hour share (%)"]
            st.dataframe(total, hide_index=True)

            by_group = bike_by_group(data, d1_group)
            fig, ax = plt.subplots(figsize=(11, 4))
            ax.bar(by_group["group"].astype(str), by_group[d1_measure], color="steelblue")
            ax.set_title(f"{d1_measure} by {d1_group}")
            fig.tight_layout()
            show(fig)
            st.dataframe(by_group, hide_index=True)

    st.divider()
    st.subheader("Compare two dates")
    st.write("Rentals hour by hour for two days you choose (for example a weekday and a holiday).")
    dmin, dmax = dt.date(2020, 1, 1), dt.date(2025, 12, 31)
    c1, c2 = st.columns(2)
    date1 = c1.date_input("Date 1", dt.date(2025, 1, 1), min_value=dmin, max_value=dmax)
    date2 = c2.date_input("Date 2", dt.date(2025, 1, 2), min_value=dmin, max_value=dmax)
    hours = np.arange(24)

    def per_hour(d):
        day = bike[bike["date"] == d]
        return day.groupby("hour")["rental_count"].sum().reindex(hours, fill_value=0).values

    total1, total2 = per_hour(date1), per_hour(date2)
    fig, ax = plt.subplots(figsize=(12, 4.5))
    ax.plot(hours, total1, "o-", color="blue", label=str(date1))
    ax.plot(hours, total2, "o--", color="orange", label=str(date2))
    ax.set_xlabel("Hour")
    ax.set_ylabel("Number of rentals")
    ax.legend(loc="upper left")
    fig.tight_layout()
    show(fig)

    st.divider()
    st.markdown("#### Why it matters")
    st.write("Rentals almost doubled from 2020 to 2023 (23.7 M to 44.9 M), while the average ride became shorter "
             "(about 31 to 21 minutes) and a larger share of rides happened in commute hours (37 % to 42 %). "
             "Ddareungyi is moving from a leisure ride to a short everyday trip, which matters for where and when "
             "bikes need to be available.")
    st.markdown("#### How it helps our next analysis")
    st.write("Usage depends strongly on the hour, weekday and season. When we link the bike data to other data "
             "(air quality, satellite images or news), we should compare the same hour, weekday and month, "
             "so these patterns are not mistaken for the effect we want to measure.")
    go_to_top("data-top")

# ---------------- Tab 5 : AI ----------------
with tab5:
    st.header("AI")
    st.markdown("#### Ethics statement")
    st.write("We understand the rules on data and AI use for this project, including following the license and "
             "privacy rules of every dataset we used, understanding all of our code, and knowing that presenting "
             "AI output as our own work may be academic misconduct. We certify that we have followed all of them. "
             "Any violation is our responsibility, and we agree to receive an F in this course if we have not.")
    st.write("Signed: Alex Arnaud BARRIOL, Gayeon Seo, Yunseo Yang, Khairullina Afina")

    st.markdown("#### What AI did and what we did")
    st.table(pd.DataFrame({
        "Tab": ["Shoe Search", "Explain PCA", "Our Shoes", "Data 1"],
        "What AI did": [
            "AI helped us review and debug the Shiny code, improve the layout, and identify minor errors in the shoe search functions.",
            "AI helped us review the PCA explanations and visualizations, including the score map, eigenshoes, PCA scores, and reconstruction plots.",
            "AI helped us review the image preprocessing and matching code, fix errors, and improve how the matching and prediction results were displayed.",
            "AI helped us review the filtering and visualization code, find minor errors, and improve the wording used to explain the descriptive results.",
        ],
        "What we did": [
            "We implemented and tested the shoe search with catalogue, self-check, and uploaded photos, and decided how the results should be presented.",
            "We selected the PCA steps to show, tested the visualizations with real inputs, and checked whether the explanations matched the actual results.",
            "We photographed and labelled our own shoes, tested the matching results, adjusted the preprocessing, and evaluated the predictions.",
            "We selected the research question and variables, prepared and checked the bike dataset, chose the filters and comparisons, and interpreted the results.",
        ],
    }).set_index("Tab"))

    st.markdown("#### Reflection")
    st.table(pd.DataFrame({
        "Member": ["Alex Arnaud BARRIOL", "Gayeon Seo", "Yunseo Yang", "Khairullina, Afina"],
        "Reflection": [
            "I used AI to structure my thinking, I explained my plans and asked Claude to criticise it, so I could improve it. "
            "I also used it to do some code reviews and to understand the server part of Shiny. It was not always right, he made "
            "some critics that were not justified, and it tends to complexify a lot of things. But it was really useful to question "
            "my way of thinking, to review the code and understand some errors and test some edge cases.",
            "AI helped me find minor errors and typos that were difficult to spot. When we made the summary file of the bike usage "
            "data, AI also showed us how to check for changes we should not have made, such as adding 9 hours to every timestamp "
            "because of the difference between KST and UTC. However, AI also made mistakes. When it explained the scatter plot "
            "(score map) in the 'Explain PCA' tab, it told me that the best match can look farther away in the graph than it really "
            "is, but it was actually the opposite. This taught me that AI explanations can sound convincing even when they are "
            "wrong, so I now check its answers against the actual graph or data before I use them.",
            "I used AI mostly to review our Shiny app and to find errors in the code. It also helped me when I was not sure how to "
            "organize the layout or explain some of the PCA results. But AI was not always correct. Sometimes it misunderstood the "
            "code we already had or suggested changes that were more complicated than necessary. So I had to run the app many times "
            "and check the actual results myself. I think AI was useful for finding problems and giving ideas, but I learned that I "
            "still need to understand the code and check whether its suggestions really work.",
            "Claude wrote most of the code for my version of the three shoe tabs. My part was to run the app on my laptop, take "
            "photos of my own shoes and test them, fix the folders and files when it did not start, and put everything on my GitHub "
            "branch. The AI made mistakes that showed up only when I ran the app with the real photos. The catalogue shoes came out "
            "sideways and the titles above the pictures were missing, even though the code looked fine. So I learned that I can't "
            "trust code just because it looks finished. I have to run it, look at the result myself and be able to explain every step.",
        ],
    }).set_index("Member"))
