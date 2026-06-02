#!/usr/bin/env python3
import os, csv, json, time, sys
from datetime import datetime, timezone
from typing import List, Dict, Any
import requests
from flask import Flask, jsonify, send_file, request, Response
from functools import wraps
import base64
from google.cloud import storage


# ----------------------------
# Config
# ----------------------------
CSV_PATH = os.getenv("CSV_PATH", "traffic_observations.csv")
CORRIDORS_JSON = os.getenv("CORRIDORS_JSON", "routes_network_bidrectional.json")
PLOT_WINDOW_LIMIT = int(os.getenv("PLOT_WINDOW_LIMIT", "150"))
HOST = os.getenv("HOST", "0.0.0.0")
PORT = int(os.getenv("PORT", "8080"))

# GCS Configuration
GCS_BUCKET_NAME = os.getenv("GCS_BUCKET_NAME", "yerevan-traffic-data")
GCS_CSV_PATH = os.getenv("GCS_CSV_PATH", "traffic_observations.csv")
GCS_CORRIDORS_PATH = os.getenv("GCS_CORRIDORS_PATH", "routes_network_bidrectional.json")
USE_GCS = os.getenv("USE_GCS", "false").lower() == "true"

ROUTES_URL = "https://routes.googleapis.com/directions/v2:computeRoutes"
FIELD_MASK = "routes.duration,routes.distanceMeters,routes.staticDuration,routes.travelAdvisory"


app = Flask(__name__)

# --------------------------------------------
# Basic Authentication Configuration
# --------------------------------------------
USERNAME = os.getenv("BASIC_AUTH_USERNAME")
PASSWORD = os.getenv("BASIC_AUTH_PASSWORD")
REALM = os.getenv("BASIC_AUTH_REALM", "Yerevan Traffic Monitor")

if not USERNAME or not PASSWORD:
    print("ERROR: BASIC_AUTH_USERNAME and BASIC_AUTH_PASSWORD must be set!", file=sys.stderr)
    sys.exit(1)

def check_auth(username, password):
    """Check if username/password is valid"""
    return username == USERNAME and password == PASSWORD

def authenticate():
    """Send 401 response to trigger browser login popup"""
    return Response(
        'Access denied. Please provide valid credentials.',
        401,
        {'WWW-Authenticate': f'Basic realm="{REALM}"'}
    )

def requires_auth(f):
    """Decorator to protect routes with basic auth"""
    @wraps(f)
    def decorated(*args, **kwargs):
        auth = request.authorization
        if not auth or not check_auth(auth.username, auth.password):
            return authenticate()
        return f(*args, **kwargs)
    return decorated

# Initialize GCS client
gcs_client = None
if USE_GCS:
    try:
        gcs_client = storage.Client()
        print(f"GCS client initialized, bucket: {GCS_BUCKET_NAME}")
    except Exception as e:
        print(f"Warning: Failed to initialize GCS client: {e}")
        gcs_client = None

# ----------------------------
# File operations with GCS support
# ----------------------------
def load_corridors() -> List[Dict[str, Any]]:
    if USE_GCS and gcs_client:
        try:
            bucket = gcs_client.bucket(GCS_BUCKET_NAME)
            blob = bucket.blob(GCS_CORRIDORS_PATH)
            content = blob.download_as_string().decode('utf-8')
            print(f"Loaded corridors from GCS: {GCS_BUCKET_NAME}/{GCS_CORRIDORS_PATH}")
            return json.loads(content)
        except Exception as e:
            print(f"Failed to load corridors from GCS, falling back to local: {e}")
    
    # Fallback to local file
    with open(CORRIDORS_JSON, "r", encoding="utf-8") as f:
        return json.load(f)

corridors = load_corridors()

# ----------------------------
# In-memory caches
# ----------------------------
latest_cache: Dict[str, Dict[str, Any]] = {}
history_cache: Dict[str, list] = {}

# After loading corridors, load existing history
def load_existing_history():
    """Load historical data from CSV into memory cache"""
    global history_cache, latest_cache
    
    try:
        csv_content = None
        
        # Try to get from GCS first if enabled
        if USE_GCS and gcs_client:
            try:
                bucket = gcs_client.bucket(GCS_BUCKET_NAME)
                blob = bucket.blob(GCS_CSV_PATH)
                csv_content = blob.download_as_string().decode('utf-8')
                print(f"Loaded CSV from GCS: {GCS_BUCKET_NAME}/{GCS_CSV_PATH}")
                
                # Also save locally for other uses
                with open(CSV_PATH, "w", encoding="utf-8") as f:
                    f.write(csv_content)
                    
            except Exception as e:
                print(f"Could not load from GCS: {e}")
        
        # If GCS failed or not enabled, try local file
        if csv_content is None and os.path.exists(CSV_PATH):
            print(f"Loading from local file: {CSV_PATH}")
            with open(CSV_PATH, 'r', encoding='utf-8') as f:
                csv_content = f.read()
        
        if csv_content:
            # Parse CSV content
            reader = csv.DictReader(csv_content.splitlines())
            rows = list(reader)
            print(f"Total rows in CSV: {len(rows)}")
            
            for row in rows:
                label = row['label']
                timestamp = row['timestamp_utc']
                
                # Convert values
                cong_index = None
                try:
                    if row['congestion_index'] and row['congestion_index'].strip():
                        cong_index = float(row['congestion_index'])
                except (ValueError, TypeError):
                    pass
                
                duration = None
                try:
                    if row['duration_sec'] and row['duration_sec'].strip():
                        duration = int(float(row['duration_sec']))
                except (ValueError, TypeError):
                    pass
                
                # Add to history cache
                history_cache.setdefault(label, []).append(
                    (timestamp, cong_index, duration)
                )
                
                # Update latest (keep the most recent)
                latest_cache[label] = row
            
    except Exception as e:
        print(f"Could not load existing history: {e}")
        import traceback
        traceback.print_exc()

# Call it
load_existing_history()

# ----------------------------
# CSV headers & ensure files
# ----------------------------
CSV_HEADER = [
    "timestamp_utc","label",
    "origin_lat","origin_lng","dest_lat","dest_lng",
    "duration_sec","static_sec","distance_m","congestion_index",
    "advisory_json"
]

def ensure_long_csv():
    if USE_GCS and gcs_client:
        # For GCS, we don't need to create the file in advance
        return
        
    if not os.path.exists(CSV_PATH):
        with open(CSV_PATH, "w", newline="", encoding="utf-8") as f:
            csv.writer(f).writerow(CSV_HEADER)

ensure_long_csv()

def append_to_csv(rows: List[Dict[str, Any]]):
    """Append rows to CSV, both locally and to GCS if enabled"""
    
    # Local file append
    with open(CSV_PATH, "a", newline="", encoding="utf-8") as f:
        w = csv.DictWriter(f, fieldnames=CSV_HEADER)
        for row in rows:
            w.writerow(row)
    
    # GCS append (download, append, upload)
    if USE_GCS and gcs_client:
        try:
            bucket = gcs_client.bucket(GCS_BUCKET_NAME)
            blob = bucket.blob(GCS_CSV_PATH)
            
            # Download existing content
            try:
                existing_content = blob.download_as_string().decode('utf-8')
            except Exception:
                # File doesn't exist yet, create with header
                existing_content = ",".join(CSV_HEADER) + "\n"
            
            # Append new rows
            output = existing_content
            for row in rows:
                output += ",".join(str(row.get(col, "")) for col in CSV_HEADER) + "\n"
            
            # Upload back to GCS
            blob.upload_from_string(output, content_type='text/csv')
            print(f"Appended {len(rows)} rows to GCS: {GCS_BUCKET_NAME}/{GCS_CSV_PATH}")
            
        except Exception as e:
            print(f"Error updating GCS CSV: {e}")

def download_csv_from_gcs() -> str:
    """Download CSV from GCS to local file for serving"""
    if USE_GCS and gcs_client:
        try:
            bucket = gcs_client.bucket(GCS_BUCKET_NAME)
            blob = bucket.blob(GCS_CSV_PATH)
            content = blob.download_as_string().decode('utf-8')
            
            # Write to local file for serving
            with open(CSV_PATH, "w", encoding="utf-8") as f:
                f.write(content)
                
            return CSV_PATH
        except Exception as e:
            print(f"Error downloading from GCS: {e}")
    
    return CSV_PATH


# Health tracking
last_poll_at = None
last_poll_error = None
rows_written_total = 0

# ----------------------------
# Helpers
# ----------------------------
def seconds_to_int(s: str):
    if not s:
        return None
    s = s.strip()
    if s.endswith("s"):
        try:
            return int(float(s[:-1]))
        except:
            return None
    return None

# ----------------------------
# Poller
# ----------------------------
poll_in_progress = False

def poll_once():
    global last_poll_at, last_poll_error, rows_written_total, poll_in_progress

    if poll_in_progress:
        print("Poll already running, skipping...")
        return {"status": "skipped", "message": "Poll already in progress"}

    poll_in_progress = True

    try:
        print(f"Starting traffic poll at {datetime.now(timezone.utc).isoformat()}")
        
        api_key = os.getenv("GOOGLE_MAPS_API_KEY")
        if not api_key:
            last_poll_error = "GOOGLE_MAPS_API_KEY is not set"
            print("ERROR: GOOGLE_MAPS_API_KEY is not set", file=sys.stderr)
            return {"status": "error", "message": "API key not set"}

        headers = {
            "X-Goog-Api-Key": api_key,
            "X-Goog-FieldMask": FIELD_MASK,
            "Content-Type": "application/json"
        }

        ts = datetime.now(timezone.utc).isoformat()
        rows = []
        successful_corridors = 0

        for c in corridors:
            label = c["label"]
            o = c["origin"]
            d = c["dest"]
            
            # Build the base request body
            body = {
                "origin": {"location": {"latLng": {"latitude": o["lat"], "longitude": o["lng"]}}},
                "destination": {"location": {"latLng": {"latitude": d["lat"], "longitude": d["lng"]}}},
                "travelMode": "DRIVE",
                "routingPreference": "TRAFFIC_AWARE"
            }
            
            # Add waypoints if they exist - THIS LOCKS THE ROUTE
            if "waypoints" in c and c["waypoints"]:
                body["intermediates"] = [
                    {
                        "location": {"latLng": {"latitude": wp["lat"], "longitude": wp["lng"]}},
                        "via": True  # Pass-through points, not stops
                    }
                    for wp in c["waypoints"]
                ]
                print(f"{label} - Using {len(c['waypoints'])} waypoints to lock the route")
            
            try:
                r = requests.post(ROUTES_URL, headers=headers, json=body, timeout=20)
                r.raise_for_status()
                data = r.json()
                route = (data.get("routes") or [{}])[0]
                dur = seconds_to_int(route.get("duration"))
                static_dur = seconds_to_int(route.get("staticDuration"))
                dist = route.get("distanceMeters", None)
                cong = None
                if dur and static_dur and static_dur > 0:
                    cong = round(dur / static_dur, 3)
                advisory = route.get("travelAdvisory", {})

                row = {
                    "timestamp_utc": ts,
                    "label": label,
                    "origin_lat": o["lat"],
                    "origin_lng": o["lng"],
                    "dest_lat": d["lat"],
                    "dest_lng": d["lng"],
                    "duration_sec": dur,
                    "static_sec": static_dur,
                    "distance_m": dist,
                    "congestion_index": cong,
                    "advisory_json": json.dumps(advisory, ensure_ascii=False)
                }
                rows.append(row)
                successful_corridors += 1
                print(f"{label} - Congestion: {cong}, Duration: {dur}s")
                
            except Exception as e:
                error_msg = f"{label}: {str(e)}"
                last_poll_error = error_msg
                print(f"ERROR {error_msg}", file=sys.stderr)

        last_poll_at = ts

        if rows:
            # Use new append function that handles both local and GCS
            append_to_csv(rows)
            
            for row in rows:
                rows_written_total += 1
                latest_cache[row["label"]] = row
                
                # Store with proper datetime for plotting
                dt = datetime.fromisoformat(row["timestamp_utc"].replace('Z', '+00:00'))
                history_cache.setdefault(row["label"], []).append(
                    (row["timestamp_utc"], row["congestion_index"], row["duration_sec"])
                )

            last_poll_error = None
        
        return {
            "status": "success",
            "corridors_polled": successful_corridors,
            "total_corridors": len(corridors),
            "timestamp": last_poll_at
        }
    finally:
        poll_in_progress = False
        
# ----------------------------
# Cloud Scheduler Endpoint
# ----------------------------
@app.route("/api/poll", methods=['POST', 'GET'])
def trigger_poll():
    """Endpoint for Cloud Scheduler to trigger polling"""
    print("Cloud Scheduler triggered traffic poll")
    result = poll_once()
    return jsonify(result)

# ----------------------------
# Web portal
# ----------------------------
@app.route("/")
@requires_auth
def index():
    html = '''
<!doctype html>
<html>
<head>
<meta charset="utf-8"/>
<title>Yerevan Traffic Monitor</title>
<meta name="viewport" content="width=device-width, initial-scale=1"/>
<style>
body { font-family: system-ui, -apple-system, Segoe UI, Roboto, Arial, sans-serif; margin: 20px; }
h1 { margin-bottom: 0.2rem; }
small { color:#555; }
table { border-collapse: collapse; width: 100%; margin-top: 1rem; }
th, td { border: 1px solid #ddd; padding: 8px; text-align:left; }
th { background: #f5f5f5; }
.status { margin: 0.2rem 0 1rem 0; }
.badge { display:inline-block; padding:2px 6px; border-radius:6px; background:#eee; margin-right:6px; }
.chartwrap { margin: 1.2rem 0; }
#combined { width: 100%; height: 400px; }
.cloud-scheduler-info { background: #e8f5e8; padding: 15px; border-radius: 5px; margin: 1rem 0; }
.gcs-info { background: #e8f0f5; padding: 15px; border-radius: 5px; margin: 1rem 0; }
.legend-controls { background: #f9f9f9; padding: 15px; border-radius: 5px; margin: 1rem 0; max-height: 300px; overflow-y: auto; border: 1px solid #ddd; }
.legend-buttons { margin-bottom: 15px; position: sticky; top: 0; background: #f9f9f9; padding: 10px 0; z-index: 10; }
.legend-btn { padding: 8px 12px; margin-right: 8px; background: #007cba; color: white; border: none; border-radius: 4px; cursor: pointer; font-size: 13px; }
.legend-btn:hover { background: #005a87; }
.legend-checkboxes { display: flex; flex-direction: column; gap: 4px; }
.legend-item { display: flex; align-items: center; padding: 4px 8px; border-radius: 3px; }
.legend-item:hover { background: #f0f0f0; }
.legend-item input { margin-right: 10px; flex-shrink: 0; }
.legend-color { display: inline-block; width: 16px; height: 16px; margin-right: 10px; border-radius: 3px; border: 1px solid #ddd; flex-shrink: 0; }
.legend-label { font-size: 12px; white-space: nowrap; overflow: hidden; text-overflow: ellipsis; cursor: pointer; }
.route-count { margin-left: 10px; color: #666; font-size: 11px; }
</style>
</head>
<body>
  <h1>Yerevan Traffic Monitor</h1>
  <div class="status">
    <span class="badge">Cloud Scheduler Powered</span>
    <span class="badge">GCS Storage: ''' + ("Enabled" if USE_GCS else "Disabled") + '''</span>
    <span class="badge"><a href="/export.csv">Download long CSV</a></span>
    <span class="badge"><a href="/api/latest">Latest JSON</a></span>
    <span class="badge"><a href="/api/poll" target="_blank">Manual Poll</a></span>
  </div>

  <div class="cloud-scheduler-info">
    <strong>Cloud Scheduler Integration</strong><br>
    This app uses Google Cloud Scheduler to trigger polling automatically.<br>
    Manual poll: <a href="/api/poll" target="_blank">Trigger Now</a>
  </div>
  
  <div class="gcs-info">
    <strong>Google Cloud Storage: ''' + ("Enabled" if USE_GCS else "Disabled") + '''</strong><br>
    ''' + (f"Bucket: {GCS_BUCKET_NAME}, CSV: {GCS_CSV_PATH}" if USE_GCS else "GCS is not enabled. Set USE_GCS=true to enable cloud storage.") + '''
  </div>

  <div class="chartwrap">
    <canvas id="combined"></canvas>
  </div>

  <div class="legend-controls">
    <div class="legend-buttons">
      <strong>Route Controls:</strong>
      <button class="legend-btn" onclick="showAllRoutes()">Show All</button>
      <button class="legend-btn" onclick="hideAllRoutes()">Hide All</button>
      <button class="legend-btn" onclick="showOnlyAB()">Show Only AB</button>
      <button class="legend-btn" onclick="showOnlyBA()">Show Only BA</button>
      <span class="route-count" id="routeCount">0 routes visible</span>
    </div>
    <div class="legend-checkboxes" id="routeCheckboxes">
      <!-- Checkboxes will be populated by JavaScript -->
    </div>
  </div>

  <table id="live">
    <thead>
      <tr>
        <th>Label</th>
        <th>Last update (UTC)</th>
        <th>Congestion</th>
        <th>Duration (s)</th>
        <th>Free-flow (s)</th>
        <th>Distance (m)</th>
      </tr>
    </thead>
    <tbody></tbody>
  </table>

<!-- Chart.js + Luxon time adapter -->
<script src="https://cdn.jsdelivr.net/npm/chart.js"></script>
<script src="https://cdn.jsdelivr.net/npm/luxon@^3"></script>
<script src="https://cdn.jsdelivr.net/npm/chartjs-adapter-luxon@^1"></script>

<script>
const WINDOW_LIMIT = ''' + str(PLOT_WINDOW_LIMIT) + ''';
const RIGHT_PAD_MINUTES = 10;

let combinedChart;
let allRoutesData = {};
let routeColors = {};

// ---------- Route Control Functions ----------
function updateRouteCount() {
  if (combinedChart) {
    const visibleCount = combinedChart.data.datasets.filter((ds, index) => {
      const meta = combinedChart.getDatasetMeta(index);
      return !meta.hidden;
    }).length;
    document.getElementById('routeCount').textContent = `${visibleCount} routes visible`;
  }
}

function populateRouteCheckboxes() {
  const container = document.getElementById('routeCheckboxes');
  container.innerHTML = '';
  
    // Sort routes numerically (route_1, route_2, route_3, etc.)
    Object.keys(allRoutesData).sort((a, b) => {
        const numA = parseInt(a.split('_')[1]);
        const numB = parseInt(b.split('_')[1]);
        return numA - numB;
    }).forEach(route => {
    const color = routeColors[route] || '#cccccc';
    const isChecked = combinedChart ? !combinedChart.getDatasetMeta(
      combinedChart.data.datasets.findIndex(ds => ds.label === route)
    )?.hidden : true;
    
    const div = document.createElement('div');
    div.className = 'legend-item';
    div.innerHTML = `
      <input type="checkbox" id="route_${route}" value="${route}" ${isChecked ? 'checked' : ''} onchange="toggleRoute('${route}')">
      <span class="legend-color" style="background-color: ${color};"></span>
      <label for="route_${route}" class="legend-label" title="${route}">${route}</label>
    `;
    container.appendChild(div);
  });
  
  updateRouteCount();
}

function toggleRoute(route) {
  if (combinedChart) {
    const index = combinedChart.data.datasets.findIndex(ds => ds.label === route);
    if (index !== -1) {
      const meta = combinedChart.getDatasetMeta(index);
      meta.hidden = !meta.hidden;
      combinedChart.update();
      updateRouteCount();
    }
  }
}

function showAllRoutes() {
  if (combinedChart) {
    combinedChart.data.datasets.forEach((dataset, index) => {
      const meta = combinedChart.getDatasetMeta(index);
      meta.hidden = false;
    });
    combinedChart.update();
    populateRouteCheckboxes();
  }
}

function hideAllRoutes() {
  if (combinedChart) {
    combinedChart.data.datasets.forEach((dataset, index) => {
      const meta = combinedChart.getDatasetMeta(index);
      meta.hidden = true;
    });
    combinedChart.update();
    populateRouteCheckboxes();
  }
}

function showOnlyAB() {
  if (combinedChart) {
    combinedChart.data.datasets.forEach((dataset, index) => {
      const meta = combinedChart.getDatasetMeta(index);
      meta.hidden = !dataset.label.endsWith('_AB');
    });
    combinedChart.update();
    populateRouteCheckboxes();
  }
}

function showOnlyBA() {
  if (combinedChart) {
    combinedChart.data.datasets.forEach((dataset, index) => {
      const meta = combinedChart.getDatasetMeta(index);
      meta.hidden = !dataset.label.endsWith('_BA');
    });
    combinedChart.update();
    populateRouteCheckboxes();
  }
}

// ---------- Chart Functions ----------
async function buildChart(){
  const res = await fetch('/api/all_history?limit=' + encodeURIComponent(WINDOW_LIMIT), { cache: 'no-store' });
  allRoutesData = await res.json();

  const labels = Object.keys(allRoutesData).sort();
  const datasets = labels.map((label, i) => {
    const raw = (allRoutesData[label] || []).filter(p => p && p[1] != null);
    
    // Use the FULL ISO timestamp, not just time
    const points = raw.map(p => {
      return {
        x: p[0],  // Use the full ISO timestamp string (e.g., "2026-03-09T08:30:00Z")
        y: p[1],
        fullTime: luxon.DateTime.fromISO(p[0]).toLocaleString(luxon.DateTime.DATETIME_MED)
      };
    });

    const hue = Math.floor(i * 360 / Math.max(1, labels.length));
    const color = `hsl(${hue}, 70%, 45%)`;
    routeColors[label] = color;

    return {
      label,
      data: points,
      showLine: true,
      spanGaps: true,
      borderColor: color,
      backgroundColor: color,
      borderWidth: 1.5,
      pointRadius: 2,
      pointHoverRadius: 4,
      tension: 0.1,
      hidden: false
    };
  });

  if (combinedChart) combinedChart.destroy();
  const ctx = document.getElementById('combined').getContext('2d');
  combinedChart = new Chart(ctx, {
    type: 'line',
    data: { datasets },
    options: {
      responsive: true,
      maintainAspectRatio: false,
      animation: false,
      interaction: { mode: 'nearest', intersect: false },
      plugins: {
        legend: { 
          display: false
        },
        tooltip: {
          callbacks: {
            title: function(items) {
              if (items.length > 0 && items[0].raw.fullTime) {
                return items[0].raw.fullTime;
              }
              return '';
            },
            label: item => `${item.dataset.label}: ${item.formattedValue}`
          }
        }
      },
      scales: {
        x: {
          type: 'time',  // Changed from 'category' to 'time'
          time: {
            displayFormats: {
              hour: 'HH:mm',        // Show hour:minute
              minute: 'HH:mm',       // Show hour:minute
              day: 'MMM d, HH:mm'    // Show date and time for day scale
            },
            tooltipFormat: 'MMM d, yyyy, HH:mm:ss'  // Full datetime in tooltip
          },
          title: { display: true, text: 'Time (UTC)' },
          ticks: {
            source: 'auto',
            maxRotation: 45,
            autoSkip: true,
            maxTicksLimit: 12
          }
        },
        y: {
          min: 0.5,
          max: 4,
          title: { display: true, text: 'Congestion Index (duration / static)' }
        }
      }
    }
  });

  populateRouteCheckboxes();
  refreshTable();
}

// ---------- Live table ----------
async function refreshTable(){
  try {
    const res = await fetch('/api/latest', { cache: 'no-store' });
    const data = await res.json();
    const tbody = document.querySelector('#live tbody');
    tbody.innerHTML = '';
    
    // Sort table rows numerically
    const rows = Object.values(data).sort((a, b) => {
        const numA = parseInt((a.label || 'route_0').split('_')[1]);
        const numB = parseInt((b.label || 'route_0').split('_')[1]);
        return numA - numB;
    });
    rows.forEach(row => {
      const tr = document.createElement('tr');
      tr.innerHTML = `<td>${row.label || ''}</td>
        <td>${row.timestamp_utc || ''}</td>
        <td>${row.congestion_index ?? ''}</td>
        <td>${row.duration_sec ?? ''}</td>
        <td>${row.static_sec ?? ''}</td>
        <td>${row.distance_m ?? ''}</td>`;
      tbody.appendChild(tr);
    });
  } catch(e) { console.error(e); }
}

// Initialize
buildChart();
setInterval(() => {
  buildChart();
}, 30000);
setInterval(refreshTable, 15000);
</script>
</body>
</html>
'''
    return Response(html, mimetype="text/html")

# ----------------------------
# Data endpoints
# ----------------------------
@app.route("/api/labels")
def api_labels():
    return jsonify([c["label"] for c in corridors])

@app.route("/api/latest")
def api_latest():
    return jsonify(latest_cache)

@app.route("/api/history")
def api_history():
    from flask import request
    label = request.args.get("label")
    limit = int(request.args.get("limit", "200"))
    series = history_cache.get(label, [])
    return jsonify(series[-limit:])

@app.route("/api/all_history")
def api_all_history():
    from flask import request
    limit = int(request.args.get("limit", "150"))
    out = {}
    for label, series in history_cache.items():
        out[label] = series[-limit:]

    # Add debug info
    print(f"API all_history called - returning {sum(len(v) for v in out.values())} total points")
    print(f"Labels in response: {list(out.keys())}")

    return jsonify(out)

@app.route("/export.csv")
def export_csv():
    if USE_GCS and gcs_client:
        # Ensure we have the latest from GCS
        download_csv_from_gcs()
    return send_file(CSV_PATH, as_attachment=True, download_name="traffic_observations.csv")

@app.route("/api/health")
def api_health():
    return jsonify({
        "last_poll_at": last_poll_at,
        "last_poll_error": last_poll_error,
        "rows_written_total": rows_written_total,
        "corridors_monitored": len(corridors),
        "gcs_enabled": USE_GCS,
        "gcs_bucket": GCS_BUCKET_NAME if USE_GCS else None,
        "service_url": "https://yerevantrafficmonitor-578058838716.europe-west1.run.app"
    })

# ----------------------------
# Main
# ----------------------------
if __name__ == "__main__":
    print(f"Starting Yerevan Traffic Monitor")
    print(f"Monitoring {len(corridors)} corridors")
    print(f"GCS Storage: {'Enabled' if USE_GCS else 'Disabled'}")
    if USE_GCS:
        print(f"GCS Bucket: {GCS_BUCKET_NAME}")
    
    # Initial poll at startup
    poll_once()
    
    print(f"Starting web server on {HOST}:{PORT}")
    app.run(host=HOST, port=PORT, debug=False)
