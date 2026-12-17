#!/usr/bin/env bash
# rank-models.sh - Pareto-rank callable models using cached llmbench.site data.
#
# Usage:
#   rank-models.sh pareto [OPTIONS] [MODEL...]
#   rank-models.sh effort [OPTIONS] [MODEL...]
#   rank-models.sh search [OPTIONS] QUERY
#
# Commands:
#   pareto   Compare models on a Vals benchmark (score, cost, latency, dominance)
#   effort   Show official Terminal-Bench accuracy and cost by effort/scaffold
#   search   Search llmbench.site model IDs and names by substring
#
# Options:
#   -b, --bench BENCH      Vals benchmark family: skillsbench (default),
#                          terminal-bench, swebench, vibe-code
#   -m, --models LIST      Comma-separated callable model IDs (repeatable)
#   -s, --min-score N      Minimum score floor for pareto (default: 50 for
#                          skillsbench/swebench, 40 for terminal-bench/vibe-code)
#   --all                  Include all indexed models instead of filtering
#   --refresh              Force cache refresh even when files are < 24h old
#   --offline              Use cached files only without network requests
#   -h, --help             Show this help message
#
# Environment:
#   LLMBENCH_CACHE_DIR     Cache directory (default: ~/.cache/agents/llmbench)
#
# Exit codes:
#   0  Success.
#   1  Network, cache, or query failure.
#   2  Usage error.

set -euo pipefail

CACHE_DIR="${LLMBENCH_CACHE_DIR:-$HOME/.cache/agents/llmbench}"
BASE_URL="https://llmbench.site/data"
BENCH="skillsbench"
MIN_SCORE=""
INCLUDE_ALL=0
FORCE_REFRESH=0
OFFLINE=0
MODELS=()

usage() {
	sed -n '2,/^$/s/^# \{0,1\}//p' "$0"
}

die_usage() {
	echo "Error: $1" >&2
	exit 2
}

die_runtime() {
	echo "Error: $1" >&2
	exit 1
}

if command -v jaq &>/dev/null; then
	JQ_BIN="jaq"
elif command -v jq &>/dev/null; then
	JQ_BIN="jq"
else
	die_runtime "Neither jaq nor jq is installed"
fi

if [[ $# -eq 0 ]]; then
	usage
	exit 2
fi

case "$1" in
-h | --help)
	usage
	exit 0
	;;
pareto | effort | search)
	CMD="$1"
	shift
	;;
*)
	die_usage "Unknown command: $1 (expected pareto, effort, or search)"
	;;
esac

POSITIONAL=()
while [[ $# -gt 0 ]]; do
	case "$1" in
	-b | --bench)
		[[ $# -ge 2 ]] || die_usage "Missing value for $1"
		BENCH="$2"
		shift 2
		;;
	-m | --models)
		[[ $# -ge 2 ]] || die_usage "Missing value for $1"
		IFS=',' read -r -a split_models <<<"$2"
		for item in "${split_models[@]}"; do
			[[ -n $item ]] && MODELS+=("$item")
		done
		shift 2
		;;
	-s | --min-score)
		[[ $# -ge 2 ]] || die_usage "Missing value for $1"
		MIN_SCORE="$2"
		shift 2
		;;
	--all)
		INCLUDE_ALL=1
		shift
		;;
	--refresh)
		FORCE_REFRESH=1
		shift
		;;
	--offline)
		OFFLINE=1
		shift
		;;
	-h | --help)
		usage
		exit 0
		;;
	--)
		shift
		POSITIONAL+=("$@")
		break
		;;
	-*)
		die_usage "Unknown option: $1"
		;;
	*)
		POSITIONAL+=("$1")
		shift
		;;
	esac
done

ensure_file() {
	local name="$1"
	local target="$CACHE_DIR/$name"
	local url
	if [[ $name == "index.json" ]]; then
		url="$BASE_URL/$name"
	else
		url="$BASE_URL/cells/$name"
	fi

	local needs_fetch=0
	if ((FORCE_REFRESH)); then
		needs_fetch=1
	elif [[ ! -f $target ]]; then
		needs_fetch=1
	elif [[ -n $(find "$target" -mtime +1 2>/dev/null) ]]; then
		needs_fetch=1
	fi

	if ((needs_fetch == 0)); then
		return 0
	fi

	if ((OFFLINE)); then
		[[ -f $target ]] || die_runtime "Offline mode requested and cache file is missing: $target"
		return 0
	fi

	mkdir -p "$CACHE_DIR"

	local tmp
	tmp="$(mktemp "$CACHE_DIR/$name.tmp.XXXXXX")"
	if curl -fsSL --max-time 20 "$url" -o "$tmp"; then
		mv "$tmp" "$target"
	else
		rm -f "$tmp"
		if [[ -f $target ]]; then
			echo "Warning: refresh failed for $name; using stale cache" >&2
		else
			die_runtime "Failed to fetch $url and no cached copy exists"
		fi
	fi
}

join_models() {
	local IFS=','
	echo "${MODELS[*]}"
}

# Shared jq helper for stripping provider prefixes, snapshot dates, and alias suffixes.
JQ_NORM='
  def norm:
    sub("^.*/"; "")
    | ascii_downcase
    | gsub("[._]"; "-")
    | sub("-(20[0-9]{2}-[0-9]{2}-[0-9]{2}|[0-9]{2}-20[0-9]{2}|[0-9]{8}|[0-9]{4})$"; "")
    | sub("-(preview|latest)$"; "");
'

case "$CMD" in
search)
	((${#POSITIONAL[@]} == 1)) || die_usage "search requires exactly one QUERY argument"
	ensure_file "index.json"
	# shellcheck disable=SC2016
	"$JQ_BIN" --arg q "${POSITIONAL[0]}" '
		.models
		| map(
			select((.id + " " + .name) | ascii_downcase | contains($q | ascii_downcase))
			| {id, name, provider, released}
		)
	' "$CACHE_DIR/index.json"
	;;

pareto)
	for item in "${POSITIONAL[@]}"; do
		IFS=',' read -r -a split_models <<<"$item"
		for m in "${split_models[@]}"; do
			[[ -n $m ]] && MODELS+=("$m")
		done
	done

	case "$BENCH" in
	skillsbench | terminal-bench | swebench | vibe-code) ;;
	*)
		die_usage "Invalid benchmark: $BENCH (expected skillsbench, terminal-bench, swebench, or vibe-code)"
		;;
	esac

	if [[ -z $MIN_SCORE ]]; then
		case "$BENCH" in
		skillsbench | swebench) MIN_SCORE=50 ;;
		*) MIN_SCORE=40 ;;
		esac
	fi

	if [[ ! $MIN_SCORE =~ ^[0-9]+([.][0-9]+)?$ ]]; then
		die_usage "Invalid --min-score: $MIN_SCORE (must be a non-negative number)"
	fi

	if ((INCLUDE_ALL == 0 && ${#MODELS[@]} == 0)); then
		die_usage "Provide one or more callable model IDs (positional or -m), or pass --all"
	fi

	CANDIDATES=""
	if ((INCLUDE_ALL == 0)); then
		CANDIDATES="$(join_models)"
	fi

	ensure_file "index.json"
	ensure_file "vals.json"

	"$JQ_BIN" -n \
		--arg candidates "$CANDIDATES" \
		--arg bench "$BENCH" \
		--argjson include_all "$INCLUDE_ALL" \
		--argjson min_score "$MIN_SCORE" \
		--slurpfile idx "$CACHE_DIR/index.json" \
		--slurpfile vals "$CACHE_DIR/vals.json" "
		$JQ_NORM
		(if \$include_all == 1 then [] else (\$candidates | split(\",\") | map(norm)) end) as \$want |
		(\$idx[0].models) as \$models |
		(\$idx[0].columns) as \$cols |
		(
			[\$cols[]
				| select(.source == \"vals\" and (.metric | test(\"^\" + \$bench + \"(-[0-9v].*)?/overall$\")))
				| (.id | sub(\"/overall$\"; \"\"))
			]
			| sort_by([scan(\"[0-9]+\") | tonumber])
			| last
		) as \$prefix |
		(
			[ \$vals[0].cells[]
				| (\$models[.[0]].id) as \$mid
				| (\$mid | norm) as \$nmid
				| (\$cols[.[1]].id) as \$cid
				| select((\$cid | startswith(\$prefix + \"/\")) and (\$include_all == 1 or (\$want | any(. == \$mid or . == \$nmid))))
				| { model: \$mid, metric: (\$cid | sub(\"^\" + \$prefix + \"/\"; \"\")), val: .[2] }
			]
			| group_by(.model)
			| map({
				model: .[0].model,
				score: (map(select(.metric == \"overall\") | .val) | max),
				cost_usd: (map(select(.metric == \"cost_per_test\") | .val) | min),
				latency_s: (map(select(.metric == \"latency\") | .val) | min)
			})
			| map(select(.score != null and .score >= \$min_score))
		) as \$rows |
		{
			benchmark: \$prefix,
			min_score: \$min_score,
			models: (
				\$rows
				| map(. as \$a | . + {
					dominated_by: [
						\$rows[] | select(
							.model != \$a.model
							and .score >= \$a.score
							and (.cost_usd != null and \$a.cost_usd != null and .cost_usd <= \$a.cost_usd)
							and (.latency_s != null and \$a.latency_s != null and .latency_s <= \$a.latency_s)
							and (.score > \$a.score or .cost_usd < \$a.cost_usd or .latency_s < \$a.latency_s)
						) | .model
					]
				})
				| sort_by(-.score)
			)
		}
	"
	;;

effort)
	for item in "${POSITIONAL[@]}"; do
		IFS=',' read -r -a split_models <<<"$item"
		for m in "${split_models[@]}"; do
			[[ -n $m ]] && MODELS+=("$m")
		done
	done

	if ((INCLUDE_ALL == 0 && ${#MODELS[@]} == 0)); then
		die_usage "Provide one or more callable model IDs (positional or -m), or pass --all"
	fi

	CANDIDATES=""
	if ((INCLUDE_ALL == 0)); then
		CANDIDATES="$(join_models)"
	fi

	ensure_file "index.json"
	ensure_file "terminal-bench.json"

	"$JQ_BIN" -n \
		--arg candidates "$CANDIDATES" \
		--argjson include_all "$INCLUDE_ALL" \
		--slurpfile idx "$CACHE_DIR/index.json" \
		--slurpfile tb "$CACHE_DIR/terminal-bench.json" "
		$JQ_NORM
		(if \$include_all == 1 then [] else (\$candidates | split(\",\") | map(norm)) end) as \$want |
		(\$idx[0].models) as \$models |
		(\$idx[0].columns) as \$cols |
		(
			[\$cols[]
				| select(.source == \"terminal-bench\" and (.metric | endswith(\"/accuracy\")))
				| (.id | sub(\"/accuracy$\"; \"\"))
			]
			| sort_by([scan(\"[0-9]+\") | tonumber])
			| last
		) as \$prefix |
		{
			benchmark: \$prefix,
			rows: (
				[ \$tb[0].cells[]
					| (\$models[.[0]].id) as \$mid
					| (\$mid | norm) as \$nmid
					| (\$cols[.[1]].id) as \$cid
					| select((\$cid | startswith(\$prefix + \"/\")) and (\$include_all == 1 or (\$want | any(. == \$mid or . == \$nmid))))
					| { model: \$mid, ctx: .[5], metric: (\$cid | sub(\"^\" + \$prefix + \"/\"; \"\")), val: .[2] }
				]
				| group_by([.model, .ctx])
				| map({
					model: .[0].model,
					context: .[0].ctx,
					accuracy: (map(select(.metric == \"accuracy\") | .val) | max),
					cost_per_trial: (map(select(.metric == \"cost_per_trial\") | .val) | min)
				})
				| map(select(.accuracy != null))
				| sort_by(-.accuracy)
			)
		}
	"
	;;
esac
