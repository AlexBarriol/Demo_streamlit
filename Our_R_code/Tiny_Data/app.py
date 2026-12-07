# TinyData - Streamlit version of our R Shiny app (app.R)
# Same tabs, same data, same calculations. Run with:  streamlit run app.py
import calendar
import datetime as dt
import io
import os

import matplotlib.pyplot as plt
import numpy as np
import pandas as pd
import streamlit as st
from matplotlib.colors import LinearSegmentedColormap
from PIL import Image, ImageOps

st.set_page_config(page_title="TinyData", layout="wide")

HERE = os.path.dirname(os.path.abspath(__file__))
SIZE = 64
MONTHS = [calendar.month_abbr[i] for i in range(1, 13)]  # "Jan", "Feb", ...
WEEK_DAYS = ["Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday", "Sunday"]
BLUE = "#587C9C"
PINK = "#C76B6B"
cat_cols = {"Boots": "#F4A3A8", "Sandals": "#A8C66C", "Shoes": "#74C9D4", "Slippers": "#C9A0F5"}


def path(*parts):
    return os.path.join(HERE, *parts)


# ------------------------------------------------------------------
# Image helpers (same steps as the magick code in app.R)
# ------------------------------------------------------------------
def fit_64(img):
    # resize so the image fits in 64 x 64, keeping the ratio (like image_resize "64x64")
    w, h = img.size
    scale = min(SIZE / w, SIZE / h)
    new = (max(1, round(w * scale)), max(1, round(h * scale)))
    return img.resize(new, Image.LANCZOS)


def extent_64(img):
    # pad with white to 64 x 64, centered (like image_extent with color = white)
    canvas = Image.new("L", (SIZE, SIZE), 255)
    w, h = img.size
    canvas.paste(img, ((SIZE - w) // 2, (SIZE - h) // 2))
    return canvas


def get_photo_number(source):
    # one photo -> 4,096 numbers (0 = black, 255 = white)
    img = Image.open(source).convert("L")
    img = fit_64(img)
    img = extent_64(img)
    return np.asarray(img, dtype=float).ravel()


def get_our_photo_number(source, mirror):
    # our own photos: the grey floor becomes white (image_level white_point = 75), optional mirror
    img = Image.open(source).convert("RGB")
    img = fit_64(img)
    arr = np.asarray(img, dtype=float) @ [0.2126, 0.7152, 0.0722]  # grey like ImageMagick (Rec. 709)
    arr = np.clip(np.round(arr / 0.75), 0, 255)
    img = Image.fromarray(arr.astype(np.uint8))
    if mirror:
        img = ImageOps.mirror(img)  # left <-> right, so the toe points to the left like the catalogue
    img = extent_64(img)
    return np.asarray(img, dtype=float).ravel()


# ------------------------------------------------------------------
# PCA and everything computed once (st.cache_resource = done only at the first start)
# ------------------------------------------------------------------
@st.cache_resource(show_spinner="Loading the 2,000 catalogue shoes and computing the PCA...")
def load_catalogue():
    csv = pd.read_csv(path("shoes_meta.csv"))
    labels = pd.read_csv(path("selfcheck", "labels.csv"))
    files = [path("shoes", f"{i:04d}.png") for i in csv["id"]]
    mX = np.zeros((len(csv), SIZE * SIZE))
    for i in range(len(csv)):
        mX[i] = get_photo_number(files[i])

    # PCA, same as prcomp(mX, center = TRUE, scale. = FALSE)
    center = mX.mean(axis=0)
    U, S, Vt = np.linalg.svd(mX - center, full_matrices=False)
    rotation = Vt.T  # loadings (4096 x 2000)
    scores = U * S  # pca$x
    sdev = S / np.sqrt(len(csv) - 1)
    variance = sdev**2 / np.sum(sdev**2)
    cum_var = np.cumsum(variance)

    # average rebuild error of the catalogue
    n = len(csv)
    remaining = np.sum(sdev**2) - np.cumsum(sdev**2)
    cat_rmse = np.sqrt(np.maximum(remaining[:100], 0) * (n - 1) / n / 4096)

    pca = {"center": center, "rotation": rotation, "x": scores, "sdev": sdev}
    return csv, labels, files, mX, pca, variance, cum_var, cat_rmse


csv, labels, files, mX, pca, variance, cum_var, cat_rmse = load_catalogue()
categories = csv["category"].values
cat_names = sorted(cat_cols)  # Boots, Sandals, Shoes, Slippers


def vote(top_categories):
    # most common category, ties -> first in alphabetical order (like names(which.max(table(...))))
    counts = [np.sum(top_categories == c) for c in cat_names]
    return cat_names[int(np.argmax(counts))]


# Search using already computed PCA scores (shared by all tabs).
def search_scores(scores_photo, K, id_excluded=-1):
    scores_photo = scores_photo[:K]
    distance = np.sqrt(np.sum((pca["x"][:, :K] - scores_photo) ** 2, axis=1))
    if id_excluded >= 0:
        distance[id_excluded] = np.inf  # the photo itself is not a match
    top5 = np.argsort(distance, kind="stable")[:5]
    table = pd.DataFrame({"id": csv["id"].values[top5], "category": categories[top5],
                          "distance": np.round(distance[top5], 1)})
    return {"scores": scores_photo, "top5": top5, "table": table, "prediction": vote(categories[top5])}


def get_scores(photo, K):
    return (photo - pca["center"]) @ pca["rotation"][:, :K]


def shoe_search(photo, K, id_excluded):
    return search_scores(get_scores(photo, K), K, id_excluded)


# Leave-one-out 5-NN accuracy (fixed PCA)
Ks_loo = [1, 2, 3, 5, 10, 15, 20, 30, 40, 50, 70, 100]


@st.cache_resource(show_spinner="Computing the leave-one-out accuracy...")
def load_loo():
    accuracy = []
    for K in Ks_loo:
        S = pca["x"][:, :K]
        sq = np.sum(S**2, axis=1)
        D = sq[:, None] + sq[None, :] - 2 * S @ S.T  # squared distance between every pair of shoes
        np.fill_diagonal(D, np.inf)
        top5 = np.argsort(D, axis=1, kind="stable")[:, :5]
        prediction = np.array([vote(categories[t]) for t in top5])
        accuracy.append(np.mean(prediction == categories))
    return pd.DataFrame({"K": Ks_loo, "accuracy": accuracy})


loo = load_loo()


# Our own shoes, named Name_Category_N.jpg (ex: yunseo_Sandals_2.jpeg)
@st.cache_resource(show_spinner="Loading our shoes...")
def load_our_shoes():
    our_files = [f for f in os.listdir(path("our_shoes"))
                 if f.lower().endswith((".jpg", ".jpeg", ".png"))]
    our_files = sorted(our_files, key=str.lower)
    our_name = [f.split("_")[0] for f in our_files]
    our_category = np.array([f.split("_")[1] for f in our_files])
    our_mX = np.array([get_our_photo_number(path("our_shoes", f), False) for f in our_files])
    our_mX_mirror = np.array([get_our_photo_number(path("our_shoes", f), True) for f in our_files])
    our_scores = get_scores(our_mX, 100)
    our_scores_mirror = get_scores(our_mX_mirror, 100)
    return our_files, our_name, our_category, our_mX, our_mX_mirror, our_scores, our_scores_mirror


our_files, our_name, our_category, our_mX, our_mX_mirror, our_scores, our_scores_mirror = load_our_shoes()
n_our = len(our_files)


def our_predictions(scores, K):
    return np.array([search_scores(scores[i], K)["prediction"] for i in range(n_our)])


# accuracy of our photos for several K (original and mirrored)
@st.cache_resource
def load_our_curves():
    original = [100 * np.mean(our_predictions(our_scores, K) == our_category) for K in Ks_loo]
    mirrored = [100 * np.mean(our_predictions(our_scores_mirror, K) == our_category) for K in Ks_loo]
    return pd.DataFrame({"K": Ks_loo, "Original": original, "Mirrored": mirrored})


our_curves = load_our_curves()


# ------------------------------------------------------------------
# Data 1 (bikes) and Data 2 (pollution)
# ------------------------------------------------------------------
@st.cache_data(show_spinner="Loading the bike and pollution data...")
def load_data():
    bike = pd.read_csv(path("bike_summary_2020_2025.csv"))
    bike["date"] = pd.to_datetime(bike["date"]).dt.date
    bike["month_name"] = [MONTHS[m - 1] for m in bike["month"]]
    # TRUE for a commute hour on a weekday (Mon-Fri)
    bike["commute"] = bike["hour"].isin([7, 8, 9, 17, 18, 19]) & ~bike["weekday"].isin(["Saturday", "Sunday"])

    air = pd.read_csv(path("seoul_pollution_wide.csv"), encoding="utf-8")  # one line per station
    stations = pd.read_csv(path("stations.csv"), encoding="utf-8")  # Korean name -> English name
    air = air.copy()  # one block in memory (faster)
    air["name"] = air["station"].map(dict(zip(stations["station"], stations["name"])))
    air["road"] = air["name"].str.contains(r"-ro$|-daero$")  # station next to a big road
    return bike, air


bike, air = load_data()
years = list(range(2020, 2026))
pollutants = {"PM2.5 (µg/m³)": "pm25", "PM10 (µg/m³)": "pm10", "NO2 (ppm)": "no2",
              "O3 (ppm)": "o3", "CO (ppm)": "co", "SO2 (ppm)": "so2"}
measure_names = {"daily": "Average daily rentals", "duration": "Average duration (min)",
                 "distance": "Average distance (km)", "commute": "Commute-hour share (%)"}


def pollutant_name(pollutant):
    return [name for name in pollutants if pollutants[name] == pollutant][0]


def air_columns(pollutant):
    # the columns of one pollutant (ex: "pm25" -> "pm25_20200101", ..., "pm25_20251231")
    return [c for c in air.columns if c.startswith(pollutant + "_")]


@st.cache_data
def air_daily(pollutant):
    # one value per day for all of Seoul = mean of the 49 stations
    columns = air_columns(pollutant)
    dates = pd.to_datetime([c.replace(pollutant + "_", "") for c in columns], format="%Y%m%d")
    result = pd.DataFrame({"date": dates.date, "value": air[columns].mean(axis=0).values})
    result["year"] = dates.year
    result["month"] = dates.month
    result["day"] = dates.dayofweek + 1  # 1 = Monday, ..., 7 = Sunday
    return result


@st.cache_data
def station_correlation(pollutant):
    return np.corrcoef(air[air_columns(pollutant)].values)  # 49 x 49, one line per station


@st.cache_data
def pollutant_correlation():
    # daily city means of the 6 pollutants, only the dates available for all of them
    daily = None
    for p in pollutants.values():
        one = air_daily(p)[["date", "value"]].rename(columns={"value": p})
        daily = one if daily is None else daily.merge(one, on="date")
    return np.corrcoef(daily[list(pollutants.values())].values.T), len(daily)


# bikes and PM2.5 of the same day together
daily_rentals = bike.groupby("date", as_index=False)["rental_count"].sum()
bike_air = daily_rentals.merge(air_daily("pm25"), on="date").rename(columns={"value": "pm25"})
bike_air["period"] = [d.strftime("%Y-%m") for d in bike_air["date"]]  # same month of the same year


def bike_filter(year_range, months, days, hours):
    keep = ((bike["year"] >= year_range[0]) & (bike["year"] <= year_range[1]) &
            bike["month_name"].isin(months) & bike["weekday"].isin(days) &
            (bike["hour"] >= hours[0]) & (bike["hour"] <= hours[1]))
    return bike[keep]


def bike_summary(data):
    days = data["date"].nunique()
    rentals = data["rental_count"].sum()
    return {"days": days, "rentals": rentals, "daily": round(rentals / days),
            "duration": round(data["total_duration"].sum() / rentals, 1),  # minutes per ride
            "distance": round(data["total_distance"].sum() / rentals / 1000, 2),  # km per ride
            "commute": round(100 * data.loc[data["commute"], "rental_count"].sum() / rentals, 1)}


def bike_by_group(data, group):
    if group == "weekday":
        groups = [d for d in WEEK_DAYS if d in set(data["weekday"])]  # Monday to Sunday
    else:
        groups = sorted(data[group].unique())
    lines = []
    for g in groups:
        line = bike_summary(data[data[group] == g])
        line["group"] = MONTHS[g - 1] if group == "month" else g
        lines.append(line)
    return pd.DataFrame(lines)


def sum_by_hour(data):
    # total of rentals for each hour 0 to 23
    return data.groupby("hour")["rental_count"].sum().reindex(range(24), fill_value=0).values


# ------------------------------------------------------------------
# Drawing helpers
# ------------------------------------------------------------------
def draw(ax, photo, title=None, fontsize=11, color="black"):
    ax.imshow(np.clip(photo, 0, 255).reshape(SIZE, SIZE), cmap="gray", vmin=0, vmax=255,
              interpolation="nearest")
    ax.axis("off")
    if title:
        ax.set_title(title, fontsize=fontsize, color=color)


def draw_color(ax, values, title="", fontsize=11):
    lim = np.max(np.abs(values))
    cmap = LinearSegmentedColormap.from_list("div", ["#2166ac", "white", "#b2182b"], N=101)
    ax.imshow(values.reshape(SIZE, SIZE), cmap=cmap, vmin=-lim, vmax=lim, interpolation="nearest")
    ax.axis("off")
    if title:
        ax.set_title(title, fontsize=fontsize)


def show(fig, width=None):
    # width = size in pixels on the page (None = as wide as the column)
    if width is None:
        st.pyplot(fig)
    else:
        buffer = io.BytesIO()
        fig.savefig(buffer, format="png", bbox_inches="tight", dpi=150)
        st.image(buffer, width=width)
    plt.close(fig)


def status_of(prediction, answer):
    if answer == "Unknown":
        return "Not evaluated", "#888888", "?"
    if prediction == answer:
        return "Correct", "#419675", "✓"
    return "Incorrect", "#C76B6B", "✗"


def prediction_card(prediction, answer):
    status, color, symbol = status_of(prediction, answer)
    box = "<div style='flex:1'><p style='color:#777;margin-bottom:5px'>{}</p><h3 style='margin:0;{}'>{}</h3></div>"
    st.markdown("<div style='border:1px solid #ddd;border-radius:8px;padding:16px;background:#fafafa;color:#333;display:flex;'>"
                + box.format("Predicted category", "", prediction)
                + box.format("Actual category", "", answer)
                + box.format("Result", "color:" + color, symbol + " " + status) + "</div>",
                unsafe_allow_html=True)


def top5_cards(result, width=120):
    cols = st.columns(5)
    for rank in range(5):
        i = result["top5"][rank]
        with cols[rank].container(border=True):
            st.markdown(f"**# {rank + 1}**")
            st.image(files[i], width=width)
            st.markdown(f"**{categories[i]}**  \nID: {csv['id'][i]}  \n**Distance:** {result['table']['distance'][rank]}")
            if rank == 0:
                st.markdown(":blue[**Best Match**]")


# ------------------------------------------------------------------
# Memory of the app (like reactiveVal in Shiny)
# ------------------------------------------------------------------
page_size = 24
defaults = {"catalogue_row": 0, "catalogue_page": 1, "catalogue_category": "All", "catalogue_highlight": -1,
            "open_catalogue": False, "src": "Catalogue", "K": 20, "sc_file": "selfcheck_01.png",
            "compare_K": False, "K_compare": 50}
for key in defaults:
    if key not in st.session_state:
        st.session_state[key] = defaults[key]


def catalogue_rows():
    if st.session_state.catalogue_category == "All":
        return list(range(len(csv)))
    return list(np.where(categories == st.session_state.catalogue_category)[0])


def page_count():
    return int(np.ceil(len(catalogue_rows()) / page_size))


def open_catalogue():
    st.session_state.catalogue_category = "All"
    st.session_state.catalogue_filter = "All"
    st.session_state.catalogue_highlight = -1
    st.session_state.catalogue_page = st.session_state.catalogue_row // page_size + 1
    st.session_state.open_catalogue = True


def change_filter():
    st.session_state.catalogue_category = st.session_state.catalogue_filter
    st.session_state.catalogue_page = 1
    st.session_state.catalogue_highlight = -1


def move_page(step):
    new = st.session_state.catalogue_page + step
    st.session_state.catalogue_page = min(max(new, 1), page_count())


def find_photo():
    found = np.where(csv["id"].values == st.session_state.catalogue_id_search)[0]
    if len(found) == 0:
        st.session_state.catalogue_error = True
    else:
        st.session_state.catalogue_error = False
        st.session_state.catalogue_category = "All"
        st.session_state.catalogue_filter = "All"
        st.session_state.catalogue_highlight = int(found[0])
        st.session_state.catalogue_page = int(found[0]) // page_size + 1


def reset_search():
    st.session_state.src = "Catalogue"
    st.session_state.K = 20
    st.session_state.sc_file = "selfcheck_01.png"
    st.session_state.compare_K = False
    st.session_state.K_compare = 50
    st.session_state.catalogue_row = 0
    st.session_state.catalogue_page = 1
    st.session_state.catalogue_category = "All"
    st.session_state.catalogue_highlight = -1


@st.dialog("Choose a catalogue photo", width="large")
def catalogue_dialog():
    st.write("Browse by category or find a specific photo by ID.")
    c1, c2, c3 = st.columns([5, 4, 3])
    c1.selectbox("Category", ["All"] + cat_names, key="catalogue_filter", on_change=change_filter)
    c2.number_input("Catalogue ID", int(csv["id"].min()), int(csv["id"].max()),
                    int(csv["id"][st.session_state.catalogue_row]), step=1, key="catalogue_id_search")
    c3.write("")
    c3.button("Find photo", on_click=find_photo, width="stretch")
    if st.session_state.get("catalogue_error"):
        st.error("Please enter a valid catalogue ID.")

    n1, n2, n3, n4, n5 = st.columns([2, 2, 4, 2, 2])
    n1.button("<<", on_click=move_page, args=(-10,), width="stretch")
    n2.button("<", on_click=move_page, args=(-1,), width="stretch")
    rows = catalogue_rows()
    n3.markdown(f"<div style='text-align:center;padding-top:7px'>Page {st.session_state.catalogue_page} of "
                f"{page_count()} | {len(rows)} photos</div>", unsafe_allow_html=True)
    n4.button(">", on_click=move_page, args=(1,), width="stretch")
    n5.button(">>", on_click=move_page, args=(10,), width="stretch")

    first = (st.session_state.catalogue_page - 1) * page_size
    visible_rows = rows[first:first + page_size]
    for start in range(0, len(visible_rows), 6):
        cols = st.columns(6)
        for col, i in zip(cols, visible_rows[start:start + 6]):
            with col.container(border=True):
                st.image(files[i], width=96)
                st.markdown(f"**{categories[i]}**  \nID {csv['id'][i]}")
                chosen = i == st.session_state.catalogue_highlight or i == st.session_state.catalogue_row
                if st.button("Select", key=f"pick_{i}", type="primary" if chosen else "secondary"):
                    st.session_state.catalogue_row = i
                    st.session_state.catalogue_highlight = -1
                    st.rerun()


# ------------------------------------------------------------------
# Tabs
# ------------------------------------------------------------------
st.title("TinyData")
tab_pca, tab_data1, tab_data2, tab_ai = st.tabs(["PCA", "Data 1", "Data 2", "AI"])

# ---------------- PCA: three sub-tabs ----------------
with tab_pca:
    tab1, tab2, tab3 = st.tabs(["Shoe Search", "Explain PCA", "Our Shoes"])

# ---------------- Tab 1 : Shoe Search ----------------
with tab1:
    st.header("Shoe Search")
    side, main = st.columns([1, 3])
    with side.container(border=True):
        src = st.radio("Photo", ["Catalogue", "Self-check", "Upload"], horizontal=True, key="src")
        uploaded = None
        if src == "Catalogue":
            i = st.session_state.catalogue_row
            st.image(files[i], width=140)
            st.markdown(f"**{categories[i]}**  \nCatalogue ID: {csv['id'][i]}")
            st.button("Choose a photo", on_click=open_catalogue, width="stretch")
        elif src == "Self-check":
            st.selectbox("Self-check photo", [f"selfcheck_{i:02d}.png" for i in range(1, 5)], key="sc_file")
        else:
            uploaded = st.file_uploader("Upload", type=["jpg", "jpeg", "png"])
        K = st.slider("Number of PCs (K)", 1, 100, key="K")
        st.caption("Controls how much image information is used to find similar shoes.")
        with st.expander("What is K?"):
            st.write("K is the number of principal components used to represent an image.")
            st.markdown("**Smaller K:** Uses the main features of the image and requires less computation.")
            st.markdown("**Larger K:** Retains more image information but does not necessarily improve "
                        "classification accuracy.")
            st.write("Visit Explain PCA to explore how K affects the results.")
        st.divider()
        st.button("Reset Settings", on_click=reset_search, width="stretch")

    if st.session_state.open_catalogue:
        st.session_state.open_catalogue = False
        catalogue_dialog()

    # the photo chosen on the left (used by Shoe Search and Explain PCA)
    chosen = None
    if src == "Catalogue":
        i = st.session_state.catalogue_row
        chosen = {"photo": mX[i], "id_excluded": i, "true_category": categories[i]}
    elif src == "Self-check":
        sc_file = st.session_state.sc_file
        chosen = {"photo": get_photo_number(path("selfcheck", sc_file)), "id_excluded": -1,
                  "true_category": labels.loc[labels["photo"] == sc_file, "category"].values[0]}
    elif uploaded is not None:
        chosen = {"photo": get_photo_number(uploaded), "id_excluded": -1, "true_category": "Unknown"}

    with main:
        if chosen is None:
            st.info("Upload a photo on the left to start the search.")
        else:
            result = shoe_search(chosen["photo"], K, chosen["id_excluded"])
            best = result["top5"][0]

            st.subheader("Prediction")
            prediction_card(result["prediction"], chosen["true_category"])
            st.caption("The prediction is based on the most common category among the five closest matches.")
            st.divider()

            st.subheader("Best Match")
            st.caption("The catalogue shoe with the smallest PCA distance from your selected photo.")
            fig, axes = plt.subplots(1, 2, figsize=(6, 3))
            draw(axes[0], chosen["photo"], "Your photo (64 x 64)")
            draw(axes[1], mX[best], f"Best match: ID {csv['id'][best]} - {categories[best]}")
            c, _ = st.columns([2, 1])
            with c:
                show(fig)
            st.divider()

            st.subheader("Top 5 Matches")
            st.caption("Smaller distances indicate greater similarity in PCA space.")
            top5_cards(result)
            st.divider()

            if st.checkbox("Compare with another K", key="compare_K"):
                st.markdown("#### Compare different K values")
                K_compare = st.slider("Comparison K", 1, 100, key="K_compare")
                st.caption("Compare the prediction and search rankings using different numbers of principal "
                           "components.")
                comparison = shoe_search(chosen["photo"], K_compare, chosen["id_excluded"])
                st.table(pd.DataFrame({
                    "Result": ["Prediction"] + [f"Rank {r}" for r in range(1, 6)],
                    f"K = {K} (Current)": [result["prediction"]] +
                    [f"{a} - {b}" for a, b in zip(result["table"]["id"], result["table"]["category"])],
                    f"K = {K_compare} (Comparison)": [comparison["prediction"]] +
                    [f"{a} - {b}" for a, b in zip(comparison["table"]["id"], comparison["table"]["category"])],
                }).set_index("Result"))
                st.caption("Changing K can affect the ranking and predicted category. A larger K does not always "
                           "give a better prediction.")

            if src == "Upload":
                with st.expander("View Image Preprocessing"):
                    st.write("The uploaded image is converted into a 64 x 64 grayscale image before matching.")
                    fig, axes = plt.subplots(1, 2, figsize=(6, 3))
                    axes[0].imshow(Image.open(uploaded))
                    axes[0].axis("off")
                    axes[0].set_title("Original uploaded photo")
                    draw(axes[1], chosen["photo"], "Preprocessed (64 x 64)")
                    show(fig)

# ---------------- Tab 2 : Explain PCA (PCA Explorer) ----------------
# a fragment: when one of its widgets changes, only this part is redrawn (much faster)
@st.fragment
def explain_pca_tab():
    st.header("PCA Explorer")
    st.write("How PCA turns the photo chosen in Shoe Search into K numbers, and how to choose K.")
    c, _ = st.columns([1, 2])
    K_ex = c.slider("Number of PCs (K) used in this tab", 1, 100, 20, key="K_tab2")
    st.caption("Change K to explore how dimensionality reduction affects image representation, reconstruction "
               "and classification.")
    with st.expander("What is K?"):
        st.write("Each shoe image contains 4,096 pixel values.")
        st.write("PCA represents these images using principal component scores. K determines how many scores "
                 "are retained.")
        st.write("For example, K = 20 represents an image using 20 scores instead of 4,096 pixel values.")
        st.write("This tab has its own K setting, independent of Shoe Search.")

    ex1, ex2, ex3, ex4, ex5 = st.tabs(["1. Photo to scores", "2. Score map", "3. Eigenshoes", "4. Rebuild",
                                       "5. Choosing K"])
    if chosen is None:
        st.info("Upload a photo in Shoe Search first.")
    else:
        search_ex = shoe_search(chosen["photo"], K_ex, chosen["id_excluded"])
        best = search_ex["top5"][0]
        scores100 = get_scores(chosen["photo"], 100)

        with ex1:
            st.markdown("PCA first removes the average shoe x̄. Each score is how much of one eigenshoe the photo "
                        "contains: **score_k = v_k · (x − x̄)**. Blue = darker than the average shoe, red = brighter.")
            fig, axes = plt.subplots(1, 3, figsize=(7.5, 2.8))
            draw(axes[0], chosen["photo"], "Your photo", 13)
            draw(axes[1], pca["center"], "Average shoe", 13)
            draw_color(axes[2], chosen["photo"] - pca["center"], "Photo - average", 13)
            c, _ = st.columns([2, 1])
            with c:
                show(fig)

            st.markdown("#### The K scores of your photo and of its best match")
            st.write("The search compares these numbers instead of the 4,096 pixels.")
            nb = min(K_ex, 20)  # at most 20 bars, otherwise too thin
            fig, ax = plt.subplots(figsize=(12, 3.6))
            x = np.arange(nb)
            ax.bar(x - 0.2, search_ex["scores"][:nb], 0.4, color=BLUE, label="Your photo")
            ax.bar(x + 0.2, pca["x"][best, :nb], 0.4, color="#B8C2CC", label=f"Best match: ID {csv['id'][best]}")
            ax.axhline(0, color="black", lw=0.8)
            ax.set_xticks(x, [f"PC{k}" for k in range(1, nb + 1)], rotation=90)
            ax.set_ylabel("score")
            ax.legend(frameon=False)
            ax.set_title(f"First {nb} of the K = {K_ex} scores  |  distance using all K: "
                         f"{search_ex['table']['distance'][0]}")
            show(fig)

            st.markdown("#### Score comparison for all K PCs")
            st.caption("Difference = Your photo - Best match. Scroll to see all selected PCs.")
            photo_scores = search_ex["scores"]
            best_scores = pca["x"][best, :K_ex]
            st.dataframe(pd.DataFrame({"PC": [f"PC{k}" for k in range(1, K_ex + 1)],
                                       "Your photo": photo_scores, "Best match": best_scores,
                                       "Difference": photo_scores - best_scores}).round(1),
                         height=260, hide_index=True, width="stretch")

        with ex2:
            st.write("Each point represents a shoe. Shoes with similar PCA scores appear close together on the map.")
            st.write("The blue star represents your selected photo, and the black circles highlight its five closest "
                     "matches.")
            left, middle, right = st.columns([1.2, 5, 2.3])
            px = left.selectbox("x-axis", range(1, 11), 0, format_func=lambda k: f"PC{k}", key="pc_x")
            py = left.selectbox("y-axis", range(1, 11), 1, format_func=lambda k: f"PC{k}", key="pc_y")
            left.caption("Choose a shoe ID on the right to see it on the map.")

            with right:
                st.markdown("#### Look at one shoe")
                look_id = st.number_input("Shoe ID", int(csv["id"].min()), int(csv["id"].max()),
                                          int(csv["id"][best]), step=1, key="look_id")
                look = int(np.where(csv["id"].values == look_id)[0][0])
                fig, ax = plt.subplots(figsize=(3, 3.2))
                draw(ax, mX[look], f"ID {look_id} - {categories[look]}", 14)
                show(fig, 220)
                st.write(f"Scores: ({round(pca['x'][look, px - 1])}, {round(pca['x'][look, py - 1])})")

            with middle:
                if px == py:
                    st.warning("Choose two different PCs.")
                else:
                    point_colors = [cat_cols[c] for c in categories]
                    difference = chosen["photo"] - pca["center"]
                    top = search_ex["top5"]
                    fig, ax = plt.subplots(figsize=(7, 5.6))
                    ax.scatter(pca["x"][:, px - 1], pca["x"][:, py - 1], c=point_colors, s=12, alpha=0.7)
                    ax.scatter(pca["x"][top, px - 1], pca["x"][top, py - 1], s=90, c=[point_colors[t] for t in top],
                               edgecolors="black", linewidths=2)
                    ax.scatter(difference @ pca["rotation"][:, px - 1], difference @ pca["rotation"][:, py - 1],
                               marker="*", s=350, c="navy")
                    ax.scatter(pca["x"][look, px - 1], pca["x"][look, py - 1], s=160, facecolors="none",
                               edgecolors="#d95f02", linewidths=2.5)
                    for name in cat_names:
                        ax.scatter([], [], c=cat_cols[name], label=name)
                    ax.scatter([], [], marker="*", c="navy", s=120, label="Your photo")
                    ax.scatter([], [], facecolors="white", edgecolors="black", label=f"Top 5 (K = {K_ex})")
                    ax.scatter([], [], facecolors="none", edgecolors="#d95f02", label="Shoe on the right")
                    ax.legend(frameon=False, loc="upper right")
                    ax.set_xlabel(f"PC{px} ({round(100 * variance[px - 1], 1)}% of variance)")
                    ax.set_ylabel(f"PC{py} ({round(100 * variance[py - 1], 1)}% of variance)")
                    show(fig)
            st.markdown("**Note:** The search uses all K scores, not only the two PCs on this map. Points that look "
                        "close here can still be far apart on the other PCs, so the top 5 (black circles) are not "
                        "always the nearest points on this map.")
            st.divider()

            st.subheader("Score Distribution by Category")
            st.write("The following plots separate the four shoe categories to make their distributions easier to "
                     "compare.")
            st.caption("All four plots use the same axis ranges for a fair comparison.")
            if px != py:
                x_all, y_all = pca["x"][:, px - 1], pca["x"][:, py - 1]
                fig, axes = plt.subplots(2, 2, figsize=(10, 8), sharex=True, sharey=True)
                for ax, name in zip(axes.ravel(), cat_names):
                    keep = categories == name
                    ax.scatter(x_all[keep], y_all[keep], c=cat_cols[name], s=14, alpha=0.75)
                    ax.axhline(0, color="grey", lw=0.8, ls="--")
                    ax.axvline(0, color="grey", lw=0.8, ls="--")
                    ax.set_title(f"{name} (n = {keep.sum()})")
                    ax.set_xlabel(f"PC{px}")
                    ax.set_ylabel(f"PC{py}")
                fig.tight_layout()
                show(fig)
            with st.expander("How to interpret these plots"):
                st.markdown("**Location:** Compare where each category is located in the PCA space.")
                st.markdown("**Spread:** A wider distribution indicates greater variation along the selected "
                            "principal components.")
                st.markdown("**Overlap:** Categories occupying similar regions may be more difficult to distinguish "
                            "using these two PCs alone.")

        with ex3:
            st.write("Each eigenshoe is one PC: its 4,096 loadings drawn as a 64 × 64 image (red = positive, "
                     "blue = negative). A dark shoe pixel in a blue area raises the score, and one in a red area "
                     "lowers it.")
            fig, axes = plt.subplots(2, 5, figsize=(12, 5.2))
            for k, ax in enumerate(axes.ravel()):
                draw_color(ax, pca["rotation"][:, k], f"PC{k + 1} ({round(100 * variance[k], 1)}%)", 13)
            show(fig)
            st.divider()
            c, _ = st.columns([1, 2])
            k = c.slider("Look closer at one PC", 1, 50, 1, key="pc_pick")
            st.write("Average shoe moved by −2 and +2 standard deviations along this PC: what changes when only "
                     "this score changes.")
            v = pca["rotation"][:, k - 1]
            step = 2 * pca["sdev"][k - 1]  # 2 standard deviations of the PC k scores
            fig, axes = plt.subplots(1, 4, figsize=(10, 2.9))
            draw_color(axes[0], v, f"PC{k} Loadings", 13)
            draw(axes[1], pca["center"] - step * v, "Average - 2 SD", 13)
            draw(axes[2], pca["center"], "Average", 13)
            draw(axes[3], pca["center"] + step * v, "Average + 2 SD", 13)
            show(fig)
            with st.expander("How to interpret these images"):
                st.markdown("**PC loadings:** Shows how each pixel contributes to the selected principal component.")
                st.markdown(":red[**Red:**] Positive loading.")
                st.markdown(":blue[**Blue:**] Negative loading.")
                st.markdown("**White:** Near-zero loading.")
                st.markdown("**Average - 2 SD:** Decreases the selected PC score by two standard deviations.")
                st.markdown("**Average:** The mean image of all 2,000 catalogue shoes.")
                st.markdown("**Average + 2 SD:** Increases the selected PC score by two standard deviations.")
                st.markdown("**How to interpret:** Compare the three grayscale images to identify changes in shape, "
                            "brightness, and other visual features.")
                st.caption("Only the selected PC changes. All other PC scores remain zero.")

        with ex4:
            st.markdown("The photo rebuilt from the average shoe and the first K eigenshoes: "
                        "**x̂ = x̄ + Σ score_k v_k**.")
            fig, axes = plt.subplots(1, 6, figsize=(13, 2.8))
            draw(axes[0], chosen["photo"], "Your photo", 13)
            for ax, k in zip(axes[1:], [2, 10, K_ex, 50, 100]):
                rebuild = pca["center"] + pca["rotation"][:, :k] @ scores100[:k]
                if k == K_ex:
                    draw(ax, rebuild, f"Selected K = {k}", 13, "#345675")
                else:
                    draw(ax, rebuild, f"K = {k}", 13)
            show(fig)
            st.markdown("#### Rebuild error by K")
            st.write("RMSE per pixel (0–255). The catalogue curve summarizes pooled pixel RMSE, not the error of each "
                     "individual photo. A photo the PCA never saw (Upload, self-check) usually stays higher: the "
                     "2,000 catalogue shoes cannot describe it as well.")
            difference = chosen["photo"] - pca["center"]
            # what is left after K PCs: |x - mean|^2 minus the squared scores we keep
            photo_rmse = np.sqrt(np.maximum(np.sum(difference**2) - np.cumsum(scores100**2), 0) / 4096)
            fig, ax = plt.subplots(figsize=(10, 3.6))
            ax.plot(range(1, 101), cat_rmse, lw=2, color="#666666", label="Catalogue average")
            ax.plot(range(1, 101), photo_rmse, lw=2, color="#2166ac", label="Your photo")
            ax.axvline(K_ex, color="red", ls="--")
            ax.set_ylim(0, max(cat_rmse.max(), photo_rmse.max()) * 1.04)
            ax.set_xlabel("Number of PCs (K)")
            ax.set_ylabel("RMSE per pixel (0-255)")
            ax.legend(frameon=False)
            show(fig)

        with ex5:
            st.write("Three ways to judge K. The red line is the K of this tab.")
            k80 = int(np.argmax(cum_var >= 0.80)) + 1
            k90 = int(np.argmax(cum_var >= 0.90)) + 1
            best_acc = loo["accuracy"].max()
            best_k = int(loo["K"][loo["accuracy"].idxmax()])
            k_small = int(loo["K"][loo["accuracy"] >= best_acc - 0.01].iloc[0])  # smallest K within 1 point
            c1, c2, c3 = st.columns(3)

            fig, ax = plt.subplots(figsize=(5, 4.4))
            ax.vlines(range(1, 101), 0, 100 * variance[:100], color="#999999", lw=2, label="each PC")
            ax.plot(range(1, 101), 100 * cum_var[:100], lw=2, color="#2166ac", label="cumulative")
            for h in (80, 90):
                ax.axhline(h, ls=":", color="#666666")
            ax.axvline(K_ex, color="red", ls="--")
            ax.set_ylim(0, 100)
            ax.set_xlabel("Number of PCs (K)")
            ax.set_ylabel("% of variance")
            ax.set_title("Explained variance")
            ax.legend(frameon=False, loc="center right")
            with c1:
                show(fig)

            fig, ax = plt.subplots(figsize=(5, 4.4))
            ax.plot(range(1, 101), cat_rmse, lw=2, color="#666666")
            ax.axvline(K_ex, color="red", ls="--")
            ax.set_xlabel("Number of PCs (K)")
            ax.set_ylabel("RMSE per pixel (0-255)")
            ax.set_title("Rebuild error (catalogue)")
            with c2:
                show(fig)

            baseline = 100 * csv["category"].value_counts().max() / len(csv)  # always guessing the largest category
            fig, ax = plt.subplots(figsize=(5, 4.4))
            ax.plot(loo["K"], 100 * loo["accuracy"], "o-", color="#2166ac", lw=2)
            ax.axhline(baseline, ls=":", color="#666666", label="largest category only")
            ax.axvline(K_ex, color="red", ls="--")
            ax.scatter([k_small], [100 * loo["accuracy"][loo["K"] == k_small].iloc[0]], s=220, facecolors="none",
                       edgecolors="#d95f02", linewidths=2, label="suggested K")
            ax.set_ylim(min(baseline, 100 * loo["accuracy"].min()) - 5, 100)
            ax.set_xlabel("Number of PCs (K)")
            ax.set_ylabel("accuracy (%)")
            ax.set_title("Leave-one-out 5-NN accuracy (fixed PCA)", fontsize=10)
            ax.legend(frameon=False, loc="lower right")
            with c3:
                show(fig)

            with st.container(border=True):
                st.markdown(f"#### Suggested K = {k_small}")
                st.write(f"Explained variance passes 80% at K = {k80} and 90% at K = {k90}.")
                st.write(f"Leave-one-out 5-NN accuracy (fixed PCA) is highest at K = {best_k} "
                         f"({round(100 * best_acc, 1)}%). K = {k_small} is the smallest K within 1 point of it, so "
                         "more PCs add computation but almost no accuracy.")
                st.write("K is chosen with the catalogue only. The final test uses our own shoes, photos the PCA never "
                         "saw, so the same data is not used both to choose K and to evaluate the model. PCA is fixed "
                         "during catalogue leave-one-out 5-NN evaluation.")

with tab2:
    explain_pca_tab()

# ---------------- Tab 3 : Our Shoes ----------------
@st.fragment
def our_shoes_tab():
    st.subheader("Our Shoes")
    st.write("Evaluate PCA matching on our own photos, not used to fit PCA.")
    side, main = st.columns([1, 3])
    with side.container(border=True):
        our_pick = st.selectbox("Choose a shoe", our_files, key="our_pick")
        our_mirror = st.checkbox("Mirror photos horizontally", False, key="our_mirror")
        our_K = st.slider("Number of PCs (K)", 1, 100, 20, key="our_K")
        st.caption("K and mirror settings apply to the individual and overall results.")
        st.caption("The catalogue is the reference set. Our photos are a small external test set.")

    photos = our_mX_mirror if our_mirror else our_mX
    scores = our_scores_mirror if our_mirror else our_scores
    our_results = [search_scores(scores[i], our_K) for i in range(n_our)]  # one search per shoe
    idx = our_files.index(our_pick)
    our_search = our_results[idx]
    prediction = np.array([r["prediction"] for r in our_results])
    results = pd.DataFrame({"Photo": our_files, "Actual": our_category, "Prediction": prediction,
                            "Result": np.where(prediction == our_category, "Correct", "Incorrect")})
    correct = int(np.sum(results["Result"] == "Correct"))

    with main:
        s1, s2, s3, s4 = st.tabs(["Individual Search", "Performance", "K & Mirror", "Gallery"])

        with s1:
            st.subheader("Prediction")
            prediction_card(our_search["prediction"], our_category[idx])
            st.caption("The prediction is based on the most common category among the five closest matches.")
            c1, c2 = st.columns(2)
            best = our_search["top5"][0]
            with c1:
                st.markdown("#### Our photo")
                fig, ax = plt.subplots(figsize=(2.4, 2.6))
                draw(ax, photos[idx], our_pick, 9)
                show(fig, 170)  # same size as in the R app
            with c2:
                st.markdown("#### Best match")
                fig, ax = plt.subplots(figsize=(2.4, 2.6))
                draw(ax, mX[best], f"ID {csv['id'][best]} - {categories[best]}", 9)
                show(fig, 170)
            st.markdown("#### Top 5 matches")
            top5_cards(our_search, width=90)
            votes = our_search["table"]["category"].value_counts().sort_index()
            note = "Top-5 votes: " + "; ".join(f"{name} = {n}" for name, n in votes.items()) + ". "
            if np.sum(votes == votes.max()) > 1:
                note += "Tied categories are resolved by the first category in the vote table. "
            if our_search["prediction"] != our_category[idx]:
                note += ("The winning category differs from the actual label. Pose, background or shape may "
                         "contribute; the votes alone cannot establish the cause.")
            else:
                note += "The winning category matches the actual label."
            st.caption(note)

        with s2:
            m1, m2, m3 = st.columns(3)
            m1.metric("Accuracy", f"{round(100 * correct / n_our, 1)}%")
            m2.metric("Correct", f"{correct} / {n_our}")
            m3.metric("Incorrect", f"{n_our - correct} / {n_our}")
            pct = [100 * correct / n_our, 100 * (n_our - correct) / n_our]
            fig, ax = plt.subplots(figsize=(12, 0.6))
            ax.barh(0, pct[0], color="#6BAF92")
            ax.barh(0, pct[1], left=pct[0], color="#DF9292")
            for j in range(2):
                if pct[j] >= 10:
                    ax.text(sum(pct[:j + 1]) - pct[j] / 2, 0, f"{round(pct[j], 1)}%", ha="center", va="center")
            ax.set_xlim(0, 100)
            ax.axis("off")
            show(fig)

            # confusion matrix: rows = actual, columns = predicted
            cm = pd.crosstab(pd.Categorical(results["Actual"], cat_names),
                             pd.Categorical(results["Prediction"], cat_names), dropna=False).values
            c1, c2 = st.columns([5, 7])
            with c1:
                st.markdown("#### Confusion matrix")
                fig, ax = plt.subplots(figsize=(4, 3.6))
                for a in range(4):
                    for b in range(4):
                        fill = "#f5f5f5" if cm[a, b] == 0 else ("#B9DDCC" if a == b else "#EBC1C5")
                        ax.add_patch(plt.Rectangle((b - 0.5, a - 0.5), 1, 1, color=fill, ec="white"))
                        ax.text(b, a, cm[a, b], ha="center", va="center")
                ax.set_xlim(-0.5, 3.5)
                ax.set_ylim(3.5, -0.5)
                ax.set_xticks(range(4), cat_names, rotation=90)
                ax.set_yticks(range(4), cat_names)
                ax.set_xlabel("Predicted")
                ax.set_ylabel("Actual")
                for spine in ax.spines.values():
                    spine.set_visible(False)
                ax.tick_params(length=0)
                show(fig)
                st.caption("Rows: actual category. Columns: predicted category. Green: correct predictions; red: "
                           "incorrect predictions; gray: zero counts.")
            with c2:
                st.markdown("#### Individual results")
                colored = results.style.map(
                    lambda v: "color:#419675;font-weight:600" if v == "Correct" else "color:#C76B6B;font-weight:600",
                    subset=["Result"])
                st.dataframe(colored, hide_index=True, width="stretch", height=285)
            errors = cm.copy()
            np.fill_diagonal(errors, 0)
            if errors.sum() == 0:
                st.write("No misclassifications at these settings.")
            else:
                pairs = [f"{cat_names[a]} as {cat_names[b]}" for a, b in np.argwhere(errors == errors.max())]
                st.write(f"Most frequent error: {'; '.join(pairs)} ({errors.max()} each). This describes errors in "
                         "our small photo set, not population accuracy.")

        with s3:
            other = our_scores if our_mirror else our_scores_mirror
            other_correct = int(np.sum(our_predictions(other, our_K) == our_category))
            counts = [other_correct, correct] if our_mirror else [correct, other_correct]
            mirror_acc = [100 * n / n_our for n in counts]  # Original, Mirrored
            c1, c2 = st.columns([8, 4])
            with c1:
                st.markdown("#### Accuracy across K")
                fig, ax = plt.subplots(figsize=(8, 4))
                ax.plot(our_curves["K"], our_curves["Original"], "o-", color="#508C9C", lw=2, label="Original")
                ax.plot(our_curves["K"], our_curves["Mirrored"], "^-", color="#9276B4", lw=2, label="Mirrored")
                ax.axvline(our_K, ls="--", color="grey")
                ax.set_ylim(0, 100)
                ax.set_xlabel("Number of PCs (K)")
                ax.set_ylabel("Accuracy (%)")
                ax.legend(frameon=False, loc="upper right")
                show(fig)
            with c2:
                st.markdown("#### Mirror comparison")
                fig, ax = plt.subplots(figsize=(4, 4))
                ax.bar(["Original", "Mirrored"], mirror_acc, color=["#508C9C", "#9276B4"])
                for j in range(2):
                    ax.text(j, mirror_acc[j] + 4, f"{round(mirror_acc[j], 1)}%", ha="center")
                ax.set_ylim(0, 110)
                ax.set_ylabel("Accuracy (%)")
                show(fig)
            st.write(f"K = {our_K}: mirroring changes accuracy by {round(mirror_acc[1] - mirror_acc[0], 1)} "
                     f"percentage points on our {n_our} photos.")
            st.caption("The curves use selected K values. The bars use the current slider K. These results are "
                       "descriptive; do not tune K on this test set and then claim independent test accuracy.")

        with s4:
            st.markdown("#### Our preprocessed photos")
            n_rows = int(np.ceil(n_our / 6))
            fig, axes = plt.subplots(n_rows, 6, figsize=(12, 2.3 * n_rows))
            for j, ax in enumerate(axes.ravel()):
                if j < n_our:
                    draw(ax, photos[j], f"{our_name[j]} - {our_category[j]}", 11)
                else:
                    ax.axis("off")
            show(fig)

with tab3:
    our_shoes_tab()

# ---------------- Tab 4 : Data 1 ----------------
with tab_data1:
    st.header("Data 1")
    st.subheader("How do people use Ddareungyi, and do they ride less on polluted days ?")
    st.write("Data: Seoul public bike (Ddareungyi) rentals, 2020-2025, one line per hour for all of Seoul "
             "(2,192 days, 52,586 lines). One rental = one bike taken by a user. For each hour we have the number of "
             "rentals, the total duration (minutes) and the total distance (metres, shown in km). 22 hours are "
             "missing (most of them on 26-27 Aug 2020), so these days have slightly fewer rentals.")
    d1a, d1b, d1c, d1d = st.tabs(["Explore", "Weekday vs weekend", "Pollution", "Conclusion"])

    def set_value(key, value):
        st.session_state[key] = value

    # a fragment: when one of its widgets changes, only this part is redrawn (much faster)
    @st.fragment
    def explore():
        side, main = st.columns([1, 3])
        with side.container(border=True):
            d1_year = st.slider("Years", 2020, 2025, (2020, 2025), key="d1_year")
            if "d1_month" not in st.session_state:
                st.session_state.d1_month = MONTHS
            d1_month = st.pills("Months", MONTHS, selection_mode="multi", key="d1_month")
            b1, b2 = st.columns(2)
            b1.button("Select all", key="month_all", on_click=set_value, args=("d1_month", MONTHS),
                      width="stretch")
            b2.button("Clear all", key="month_none", on_click=set_value, args=("d1_month", []),
                      width="stretch")
            if "d1_day" not in st.session_state:
                st.session_state.d1_day = WEEK_DAYS
            d1_day = st.pills("Weekdays", WEEK_DAYS, selection_mode="multi", key="d1_day")
            b1, b2 = st.columns(2)
            b1.button("Select all", key="day_all", on_click=set_value, args=("d1_day", WEEK_DAYS),
                      width="stretch")
            b2.button("Clear all", key="day_none", on_click=set_value, args=("d1_day", []),
                      width="stretch")
            d1_hour = st.slider("Hours", 0, 23, (0, 23), key="d1_hour")
            groups = {"Year": "year", "Month": "month", "Weekday": "weekday", "Hour": "hour"}
            d1_group = groups[st.radio("Group by", list(groups), key="d1_group")]
            measures = {measure_names[m]: m for m in measure_names}
            d1_measure = measures[st.radio("Show in graph", list(measures), key="d1_measure")]
            st.caption("Commute hours: 07-09h and 17-19h, Monday to Friday only. "
                       "Share = commute rides / all rides of the selection.")

        with main:
            if len(d1_month) == 0 or len(d1_day) == 0:
                st.warning("Choose at least one month and one weekday.")
            else:
                data = bike_filter(d1_year, d1_month, d1_day, d1_hour)
                st.markdown("#### Result for the selection")
                total = pd.DataFrame([bike_summary(data)])
                total.columns = ["Days", "Total rentals", "Avg daily rentals", "Avg duration (min)",
                                 "Avg distance (km)", "Commute-hour share (%)"]
                st.dataframe(total, hide_index=True)
                st.caption("All statistics and plots use the selected filters. Average daily rentals are the total "
                           "rentals within those filters divided by the number of dates represented in the selection.")
                result = bike_by_group(data, d1_group)
                fig, ax = plt.subplots(figsize=(10, 3.8))
                ax.bar([str(g) for g in result["group"]], result[d1_measure], color=BLUE)
                ax.set_title(f"{measure_names[d1_measure]} by {d1_group}")
                show(fig)
                st.dataframe(result[["group", "days", "rentals", "daily", "duration", "distance", "commute"]],
                             hide_index=True)

    with d1a:
        explore()

    @st.fragment
    def weekend():
        side, main = st.columns([1, 3])
        with side.container(border=True):  # filters only for the weekday / weekend graph
            d1w_year = st.slider("Years", 2020, 2025, (2020, 2025), key="d1w_year")
            if "d1w_month" not in st.session_state:
                st.session_state.d1w_month = MONTHS
            d1w_month = st.pills("Months", MONTHS, selection_mode="multi", key="d1w_month")
        with main:
            st.subheader("Weekday or weekend ?")
            st.write("Average rentals at each hour, on a weekday and on a weekend day. It uses the years and months "
                     "chosen on the left.")
            if len(d1w_month) == 0:
                st.warning("Choose at least one month.")
            else:
                data = bike_filter(d1w_year, d1w_month, WEEK_DAYS, (0, 23))
                weekend = data["weekday"].isin(["Saturday", "Sunday"])
                data_week = data[~weekend]
                data_end = data[weekend]
                # total for each hour divided by the number of days = average for one day
                mean_week = sum_by_hour(data_week) / data_week["date"].nunique()
                mean_end = sum_by_hour(data_end) / data_end["date"].nunique()
                fig, ax = plt.subplots(figsize=(10, 4))
                ax.plot(range(24), mean_week, "o-", lw=2, color=BLUE, label="Weekday (Mon-Fri)")
                ax.plot(range(24), mean_end, "o--", lw=2, color=PINK, label="Weekend (Sat-Sun)")
                ax.set_xlabel("Hour")
                ax.set_ylabel("Average rentals in one day")
                ax.set_title("Rentals by hour: weekday vs weekend")
                ax.legend(loc="upper left")
                show(fig)
            st.write("Across the full dataset, weekday rentals show two peaks during morning and evening commuting "
                     "hours, while weekend rentals increase more gradually until late afternoon.")

    @st.fragment
    def compare_dates():
        st.subheader("Compare two dates")
        st.write("Rentals hour by hour for two days you choose (for example a weekday and a holiday).")
        c1, c2 = st.columns(2)
        date1 = c1.date_input("Date 1", dt.date(2025, 1, 1), dt.date(2020, 1, 1), dt.date(2025, 12, 31))
        date2 = c2.date_input("Date 2", dt.date(2025, 1, 2), dt.date(2020, 1, 1), dt.date(2025, 12, 31))
        total1 = sum_by_hour(bike[bike["date"] == date1])
        total2 = sum_by_hour(bike[bike["date"] == date2])
        fig, ax = plt.subplots(figsize=(10, 4))
        ax.plot(range(24), total1, "o-", lw=2, color=BLUE, label=str(date1))
        ax.plot(range(24), total2, "o--", lw=2, color=PINK, label=str(date2))
        ax.set_xlabel("Hour")
        ax.set_ylabel("Number of rentals")
        ax.legend(loc="upper left")
        show(fig)

    with d1b:
        weekend()
        _, right = st.columns([1, 3])
        with right:
            st.divider()
            compare_dates()

    @st.fragment
    def pollution():
        st.subheader("Do people ride less on polluted days ?")
        st.write("Bike use depends strongly on the season (about 44,500 rentals a day in January, 135,000 in June), "
                 "and air pollution too. Here we put together the rentals of each day and the PM2.5 of the same day "
                 "(mean of the 49 stations, from Data 2).")
        month_pm25 = bike_air.groupby("month")["pm25"].mean().values  # 12 means, January to December
        month_rentals = bike_air.groupby("month")["rental_count"].mean().values
        fig, ax = plt.subplots(figsize=(11, 5))
        ax.plot(range(1, 13), month_rentals, "o-", lw=2, color=BLUE, label="Bike rentals (left axis)")
        ax.set_ylim(month_rentals.min(), month_rentals.max() * 1.15)  # space at the top for the legend
        ax.set_xticks(range(1, 13), MONTHS)
        ax.set_xlabel("Month")
        ax.set_ylabel("Mean rentals in one day")
        ax.set_title("Bikes and PM2.5, month by month (2020-2025)")
        ax2 = ax.twinx()  # PM2.5 on the same graph, with its own axis on the right
        ax2.plot(range(1, 13), month_pm25, "o-", lw=2, color=PINK, label="PM2.5 (right axis)")
        ax2.set_ylim(month_pm25.min(), month_pm25.max() * 1.15)
        ax2.set_ylabel("Mean PM2.5 (µg/m³)")
        fig.legend(loc="upper center", ncol=2, frameon=False, bbox_to_anchor=(0.5, 0.9))
        show(fig)
        st.write("Mean of each month over 2020-2025. At first sight, the curves go in opposite directions: more "
                 "PM2.5, fewer bikes. But look at July and August: the air is clean, yet bike use drops (probably the "
                 "heat and the rainy season). And in March, the most polluted month, bike use is already rising. "
                 "Seasonal differences may contribute to the observed association. The linear regression below "
                 "examines it. (With two axes, how close the curves look depends on the scales, so we only read the "
                 "directions.)")
        st.markdown("#### Linear regression: rentals explained by PM2.5")
        st.write("Each point is one day. The pink line is the linear regression, the straight line closest to all "
                 "the points: Its slope represents the estimated change in daily rentals associated with a 1 µg/m³ "
                 "increase in PM2.5. With \"Control for season\", each day is compared to the mean of its own month "
                 "(same month, same year), which removes differences between year-month group means.")
        if st.checkbox("Control for season", False, key="d1_season"):
            # gap between each day and the mean of its month
            x = bike_air["pm25"] - bike_air.groupby("period")["pm25"].transform("mean")
            y = bike_air["rental_count"] - bike_air.groupby("period")["rental_count"].transform("mean")
            x_name = "PM2.5 compared to the mean of its month (µg/m³)"
            y_name = "Rentals compared to the mean of its month"
        else:
            x = bike_air["pm25"]
            y = bike_air["rental_count"]
            x_name = "PM2.5 (µg/m³)"
            y_name = "Rentals in one day"
        slope, intercept = np.polyfit(x, y, 1)  # linear regression: the straight line closest to all the points
        fig, ax = plt.subplots(figsize=(11, 5))
        ax.scatter(x, y, s=12, color=BLUE, alpha=0.3)
        line_x = np.array([x.min(), x.max()])
        ax.plot(line_x, intercept + slope * line_x, color=PINK, lw=3)
        ax.set_xlabel(x_name)
        ax.set_ylabel(y_name)
        ax.set_title(f"Slope = {round(slope)} rentals per 1 µg/m³ of PM2.5")
        show(fig)
        st.write("Without control, the slope is negative (-445): more pollution, fewer bikes. With the season "
                 "controlled, it becomes positive (+562), and it is positive every year from 2020 to 2025. So the "
                 "season is a confounder: it changes both the pollution and the bike use. We cannot say that "
                 "pollution reduces bike use. Rain could explain the rest (it cleans the air and stops cyclists), but "
                 "we have no weather data to check it.")
        st.caption("Controlling for year and month does not remove all possible confounding factors, such as "
                   "temperature, rainfall and holidays.")

    with d1c:
        pollution()

    with d1d:
        st.markdown("#### Conclusion")
        st.write("On weekdays, rentals peak at 8h (about 8,900) and 18h (about 11,600): 44 % of weekday rides start "
                 "in commute hours. On weekends there is no peak, use grows slowly until 17h, and rides are longer "
                 "(27 min and 2.9 km, against 21 min and 2.4 km on weekdays). So Ddareungyi is mainly a commute tool "
                 "on weekdays and a leisure ride on weekends.")
        st.write("Rentals almost doubled until 2023 (23.7 M to 44.9 M) and rides became shorter (about 31 to 21 "
                 "minutes), then rentals dropped in 2025 (37.4 M). But the weekday commute-hour share kept growing "
                 "every year (29 % in 2020 to 35 % in 2025): the drop is smaller for commute trips than for the "
                 "other rides.")
        st.write("The raw association between PM2.5 and rentals changes direction after controlling for year and "
                 "month. This suggests that calendar-related factors matter, but does not establish a causal effect.")
        st.markdown("#### Limits")
        st.write("We only have totals for all of Seoul, hour by hour: no stations, no users and no reason for each "
                 "trip. Commute hours are an approximation (a ride at 18h on a Tuesday can be a leisure ride). 2020 "
                 "and 2021 were affected by COVID-19, and our data cannot explain the drop in 2025. We have no "
                 "weather data (rain, temperature), so other confounders remain: a regression shows a link, not a "
                 "cause.")

# ---------------- Tab 5 : Data 2 ----------------
@st.fragment
def data2_tab():
    st.header("Data 2")
    st.subheader("When and where is the air the most polluted in Seoul ?")
    st.write("Data: Seoul daily air pollution, 2020-2025, 49 measuring stations and 6 pollutants. About 1 % of the "
             "values were missing: we filled them with the usual level of the station plus the gap of the whole "
             "city that day.")
    st.write("We focus mainly on PM2.5 (fine particles smaller than 2.5 micrometres), the most dangerous pollutant "
             "here: the particles are so small that they go deep into the lungs, and the finest ones can even pass "
             "into the blood.")
    side, main = st.columns([1, 3])
    with side.container(border=True):
        pollutant = pollutants[st.selectbox("Pollutant", list(pollutants), key="d2_pollutant")]
    name = pollutant_name(pollutant)
    daily = air_daily(pollutant)

    with main:
        d2a, d2b, d2c, d2d = st.tabs(["Overview", "Time", "Location", "Conclusion"])

        with d2a:
            st.markdown("#### First look at the data")
            st.write("The value of each station on 1 January of each year (first 10 stations out of 49).")
            preview = air.loc[:9, ["name"] + [f"{pollutant}_{y}0101" for y in years]].copy()
            preview.columns = ["Station"] + [f"1 Jan {y}" for y in years]
            for column in preview.columns[1:]:
                preview[column] = [f"{v:.15g}" for v in preview[column]]  # 23 stays "23", 0.0151 stays "0.0151"
            st.dataframe(preview, hide_index=True)
            st.markdown("#### Most and least polluted days")
            st.write("For each day, we take the mean of the 49 stations, then we keep the highest and the lowest day.")
            high = daily.loc[daily["value"].idxmax()]
            low = daily.loc[daily["value"].idxmin()]
            st.dataframe(pd.DataFrame({"Day": ["Most polluted day", "Least polluted day"],
                                       "Date": [str(high["date"]), str(low["date"])],
                                       "Value": [f"{high['value']:.3g}", f"{low['value']:.3g}"]}), hide_index=True)

        with d2b:
            st.markdown("#### Month by month")
            st.write("Each coloured line shows the monthly means for one year; the thick black line summarizes the "
                     "overall pattern from 2020 to 2025. Similar patterns across years suggest recurring seasonality.")
            mean_all = daily.groupby("month")["value"].mean().values  # mean of the 6 years
            values = np.array([daily[daily["year"] == y].groupby("month")["value"].mean().values for y in years])
            colors = LinearSegmentedColormap.from_list("years", ["#B8CFE3", "#345675"])(np.linspace(0, 1, len(years)))
            fig, ax = plt.subplots(figsize=(10, 4.4))
            ax.plot(range(1, 13), mean_all, lw=3, color="black", label="Mean")
            for j in range(len(years)):
                ax.plot(range(1, 13), values[j], lw=1.5, color=colors[j], label=str(years[j]))
            ax.set_ylim(values.min(), values.max() * 1.3)
            ax.set_xticks(range(1, 13), MONTHS)
            ax.set_xlabel("Month")
            ax.set_ylabel(name)
            ax.set_title(f"Monthly mean of {name}")
            ax.legend(loc="upper center", ncol=7, frameon=False, fontsize=9)
            show(fig)
            st.write("For PM2.5, concentrations are generally highest in winter and early spring (January to March). "
                     "Heating and pollution transported by wind may contribute to this pattern, but our data alone "
                     "cannot establish these causes.")
            st.markdown("#### Day of the week")
            st.write("Mean of each day of the week, from Monday to Sunday. The weekend is in pink.")
            fig, ax = plt.subplots(figsize=(10, 3.8))
            ax.bar(WEEK_DAYS, daily.groupby("day")["value"].mean().values, color=[BLUE] * 5 + [PINK] * 2)
            ax.set_ylabel(name)
            ax.set_title(f"Mean of {name} by day of the week")
            show(fig)
            st.write("For PM2.5, the averages are similar across the days of the week. This suggests that weekday "
                     "commuting patterns alone may not explain the observed PM2.5 levels.")

        with d2c:
            st.markdown("#### Where is the air the most polluted ?")
            st.write("Mean of each station over the 6 years, from the cleanest (bottom) to the most polluted (top). "
                     "Stations next to a big road (\"-ro\" or \"-daero\") are in pink.")
            means = air[air_columns(pollutant)].mean(axis=1).values
            o = np.argsort(means, kind="stable")  # from the cleanest to the most polluted
            fig, ax = plt.subplots(figsize=(10, 12))
            ax.barh(air["name"].values[o], means[o], color=np.where(air["road"].values[o], PINK, BLUE))
            ax.set_ylim(-0.6, len(o) - 0.4)
            ax.tick_params(axis="y", labelsize=9)
            ax.set_xlabel(name)
            ax.set_title(f"Mean of {name} by station, 2020-2025")
            ax.legend(handles=[plt.Rectangle((0, 0), 1, 1, color=PINK), plt.Rectangle((0, 0), 1, 1, color=BLUE)],
                      labels=["Next to a big road", "Other station"], loc="lower right")
            show(fig)
            st.caption("Roadside stations are identified by names ending in -ro or -daero. Differences between "
                       "stations may also reflect other local environmental factors.")

            st.markdown("#### Do all neighbourhoods move together ?")
            st.write("The dataset contains 49 lines, one for each of the 49 pollution stations, and 13,152 columns, "
                     "one per day and per pollutant. There are 6 pollutants: PM2.5, PM10, NO2, O3, CO and SO2. The "
                     "data goes from 2020 to 2025, the same years as the bike dataset. So there are many more columns "
                     "than lines: the data is high-dimensional.")
            st.write("Pearson correlation ranges from -1 to +1. Values near +1 indicate a strong positive linear "
                     "relationship, values near -1 indicate a strong negative linear relationship, and values near 0 "
                     "indicate a weak linear relationship.")
            r = station_correlation(pollutant)
            pairs = r[np.triu_indices(len(r), 1)]  # each pair only once (the table is symmetric)
            low_pair = np.argwhere(r.T == r.min())[0]  # same pair as which(..., arr.ind = TRUE) in R
            st.dataframe(pd.DataFrame({
                "Measure": ["Mean correlation between two stations", "Lowest correlation between two stations"],
                "Value": [f"{round(pairs.mean(), 2)}", f"{round(pairs.min(), 2)}"],
                "Stations": ["all 1,176 pairs",
                             f"{air['name'][low_pair[1]]} and {air['name'][low_pair[0]]}"]}), hide_index=True)
            st.divider()

            st.markdown("#### Correlation Heatmap")
            st.caption("Each cell represents the Pearson correlation between two measuring stations. Blue indicates "
                       "positive correlation, while red indicates negative correlation.")
            heat_colors = LinearSegmentedColormap.from_list("cor", ["#B2182B", "white", "#2166AC"], N=100)
            fig, ax = plt.subplots(figsize=(10, 9.5))
            ax.imshow(r, cmap=heat_colors, vmin=-1, vmax=1)
            ax.set_xticks(range(len(r)), air["name"], rotation=90, fontsize=6)
            ax.set_yticks(range(len(r)), air["name"], fontsize=6)
            ax.set_title(f"Station correlations: {name}")
            show(fig)
            st.divider()

            st.markdown("#### Correlation between Pollutants")
            st.caption("Correlations between the daily city-wide averages of six pollutants. Only dates available for "
                       "all six pollutants are used. Correlation does not imply causation. Pollutants may be "
                       "correlated because they share emission sources or are affected by similar weather conditions.")
            r6, common_days = pollutant_correlation()
            short = ["PM2.5", "PM10", "NO2", "O3", "CO", "SO2"]
            fig, ax = plt.subplots(figsize=(6, 5.5))
            ax.imshow(r6, cmap=heat_colors, vmin=-1, vmax=1)
            for a in range(6):
                for b in range(6):
                    ax.text(b, a, round(r6[a, b], 2), ha="center", va="center", fontsize=11,
                            color="white" if abs(r6[a, b]) > 0.6 else "black")
            ax.set_xticks(range(6), short)
            ax.set_yticks(range(6), short)
            ax.set_title("Pollutant correlations")
            ax.set_xlabel(f"Common dates: {common_days}")
            c, _ = st.columns([2, 1])
            with c:
                show(fig)

        with d2d:
            st.markdown("#### Conclusion")
            st.write("PM2.5 pollution is mostly a winter and early spring problem. It could be explained by heating, "
                     "and also by the wind that comes from Mongolia and China.")
            st.write("Over the week, PM2.5 does not change much. On the contrary, NO2 drops by 25 % on Sundays, which "
                     "is consistent with a possible traffic-related pattern, although these data cannot establish its "
                     "cause.")
            st.write("For PM2.5, all the stations go up and down together (mean correlation of 0.94): the pollution "
                     "of the whole city moves as one. This is why in Data 1 we used the mean of all the stations: it "
                     "represents the whole city very well.")
            st.markdown("We cannot test and prove that in winter the wind brings pollution from China and Mongolia "
                        "with our data, but many articles talk about it, like [this study on the sources of PM2.5 in "
                        "Seoul (Cheong et al., 2024)](https://link.springer.com/article/10.1007/s11869-024-01584-5).")

with tab_data2:
    data2_tab()

# ---------------- Tab 6 : AI ----------------
with tab_ai:
    st.header("AI")
    st.markdown("#### Ethics statement")
    st.write("We understand the rules on data and AI use for this project, including following the license and "
             "privacy rules of every dataset we used, understanding all of our code, and knowing that presenting AI "
             "output as our own work may be academic misconduct. We certify that we have followed all of them. Any "
             "violation is our responsibility, and we agree to receive an F in this course if we have not.")
    st.write("Signed: Alex Arnaud BARRIOL, Gayeon Seo, Yunseo Yang, Khairullina Afina")

    st.markdown("#### What AI did and what we did")
    st.table(pd.DataFrame({
        "Tab": ["PCA", "Data 1", "Data 2", "Streamlit"],
        "What AI did": [
            "AI helped us write, review and debug the PCA code, improve the layout, image preprocessing, matching "
            "functions and visualizations. It also helped us improve computational efficiency.",
            "AI helped us brainstorm, wrote part of the code, and we questioned it about our choices to check if we "
            "had forgotten something. It also reviewed the code and explained errors.",
            "AI helped us brainstorm, wrote part of the code, and we questioned it about our choices to see if we had "
            "missed anything.",
            "AI translated our R Shiny app into Streamlit, as asked, and helped us deploy the app.",
        ],
        "What we did": [
            "We chose the structure and content of the PCA tab, photographed and labelled our own shoes, tested the "
            "matching and prediction results, and checked the PCA visualizations and explanations. We also tested "
            "the app and improved its usability.",
            "We chose the questions we wanted to answer (weekday vs weekend, bikes vs PM2.5 with control for season), "
            "wrote part of the code, checked every plot with the data and wrote the conclusions.",
            "We chose the questions and the direction of the analysis (time and location of pollution), so we could "
            "link it to Data 1. We also wrote part of the code, checked the results and interpreted them.",
            "We ran both apps, compared them tab by tab, fixed the differences and deployed the app.",
        ],
    }).set_index("Tab"))

    st.markdown("#### Reflection")
    st.table(pd.DataFrame({
        "Member": ["Alex Arnaud BARRIOL", "Gayeon Seo", "Yunseo Yang", "Khairullina, Afina"],
        "Reflection": [
            "I used AI mostly for brainstorming and to question our choices on Data 1 and Data 2, to see if we had "
            "forgotten something. It also wrote part of the code, reviewed it, explained errors I did not understand "
            "and helped us deploy the app. But we decided ourselves which questions to answer and which direction to "
            "take with Data 2, so we could link it to Data 1. AI was not always right. Some of its critiques were not "
            "justified, and it often made things more complicated than needed. AI is good for short tasks, but it has "
            "trouble keeping the long-term goal in mind. It sometimes proposed code that worked but did not help us "
            "reach our goal, which was to link Data 2 to Data 1. So I learned to keep the final goal in mind myself "
            "and to check that each suggestion really helps.",
            "I used AI mainly for trying new ways of data analysis before we actually start to write the code. It "
            "helped me check the anticipated result and how much computation time it would take if we apply it "
            "actually, thereby saving us much time. But sometimes the result that AI anticipated was not same as the "
            "actual result. I learned the importance of double checking from this. I also used AI for the application "
            "UI design. At first I just tried building the design just by AI but the result wasn’t satisfying. So I "
            "searched for some references and told the AI what I want. I realized that giving clear orders is "
            "important.",
            "I used AI for brainstorming, data preprocessing, statistical analysis, coding and improving the Shiny "
            "app. It was especially helpful when I worked with high-dimensional image data and tried to reduce the "
            "loading time of the app. It also helped me understand unfamiliar code, find errors and consider "
            "different ways to visualize the results. However, AI sometimes misunderstood our existing code, "
            "suggested unnecessarily complicated solutions or gave interpretations that were not fully supported by "
            "the data. While working with satellite images, I also found that some images were completely black and "
            "needed to be excluded before further analysis. Through this project, I learned that checking data "
            "quality and understanding the analytical process are more important than simply generating code with "
            "AI. I also learned that I should not accept every suggestion from AI but decide whether it is actually "
            "useful for our project.",
            "I used AI for brainstorming, coding, reviewing errors and improving the Shiny app. It helped me "
            "understand unfamiliar code and simplify CSS styling. I also used online resources to learn how CSS and "
            "Shiny styling work. However, AI sometimes misunderstood our existing code, changed more than I asked or "
            "suggested unnecessarily complicated solutions. I learned that AI suggestions should not be accepted "
            "without checking. It is important to understand the code, test the results myself and make sure that "
            "every change supports the actual goals of our project.",
        ],
    }).set_index("Member"))

    st.markdown("#### Contribution")
    st.table(pd.DataFrame({
        "Member": ["Alex Arnaud BARRIOL", "Gayeon Seo", "Yunseo Yang", "Khairullina, Afina"],
        "Contribution": [
            "At the beginning, we brainstormed with the whole team to choose the dataset, the questions we wanted to "
            "answer and the direction of every tab. Then we split the work. I worked with Afina on Data 1, Data 2 and "
            "the deployment. We worked together in calls, we wrote and reviewed the code together, chose the plots "
            "and discussed the results. We worked mostly on Data 1 (Explore, Weekday vs weekend, Pollution, "
            "Conclusion) and a bit on Data 2. We also deployed the app together.",
            "I reorganized Explain PCA into five sub-tabs. I added an interactive score map, a closer view of each "
            "eigenshoe, and a comparison of explained variance, rebuild error and leave-one-out accuracy to suggest "
            "K. I saved the PCA results as .rds files instead of recomputing them at every start to make the app "
            "faster. I wrote the CSS for the app's design. I also tried a PCA analysis of the satellite images. I "
            "subtracted the average image of the same month from each image to compare each day with its usual "
            "month. This showed a moderate relationship with PM2.5 and bike rentals, but we left it out of the final "
            "app because the criteria for judging and processing the data were not clear enough.",
            "At the beginning, we brainstormed together to choose the datasets, research questions and direction of "
            "the project. After splitting the work, I mainly worked on improving the three PCA sub-tabs in the Shiny "
            "app. I improved the shoe search, PCA visualizations, prediction results and performance analysis. In "
            "addition, I preprocessed satellite images, extracted image features such as brightness, contrast and RGB "
            "values, and performed PCA. I also conducted correlation and regression analyses to explore the "
            "relationships between satellite images, air pollution and bike rentals while controlling for season. "
            "Although we decided not to include the satellite analysis in the final app, it was part of our "
            "exploratory analysis. Finally, I worked on reducing the loading time by storing precomputed results.",
            "At the beginning, we brainstormed together to choose the dataset, research questions and direction of "
            "the project. After splitting the work, I mainly worked with Alex on Data 1, Data 2 and deployment. I "
            "contributed to the analysis, coding, selecting plots, checking results and discussing conclusions. In "
            "addition, I was responsible for the overall design of the Shiny app. I created the CSS file, replaced "
            "inline styles with CSS classes, styled all tabs (Explore, Weekday vs. Weekend, Pollution, PCA, Data 2 "
            "and AI), chose the colours, cards and layout, and tested the design to make sure the functionality "
            "remained unchanged.",
        ],
    }).set_index("Member"))
