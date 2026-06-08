from flask import Flask, jsonify, render_template, request
from transpiler import transpile

app = Flask(__name__)

SOURCE_LANGUAGES = {
    "c": "C",
    "js": "JavaScript",
}

TARGET_LANGUAGES = {
    "python": "Python",
    "typescript": "TypeScript",
    "javascript": "JavaScript",
    "c": "C",
}


@app.route("/")
def index():
    return render_template(
        "index.html",
        source_languages=SOURCE_LANGUAGES,
        target_languages=TARGET_LANGUAGES,
    )

@app.post("/api/transpile")
def transpile_code():
    data = request.get_json(silent=True) or {}
    source_lang = (data.get("source_lang") or "").strip().lower()
    target_lang = (data.get("target_lang") or "").strip().lower()
    code = data.get("code") or ""
    if not source_lang or not target_lang or not code.strip():
        return jsonify({"ok": False, "error": "Source language, target language, and code are required."}), 400

    try:
        result = transpile(code, source_lang, target_lang)
        return jsonify({"ok": True, "result": result})
    except Exception as exc:
        return jsonify({"ok": False, "error": str(exc)}), 500


if __name__ == "__main__":
    app.run(debug=True)