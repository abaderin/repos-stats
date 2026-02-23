#!/usr/bin/env bb
(ns repo-stats
  (:require
   [babashka.cli :as cli]
   [clojure.java.io :as io]
   [clojure.java.shell :as sh]
   [clojure.string :as str]))

(defn ^{:llm/editable false}
  ansi [code s]
  (str "\u001b[" code "m" s "\u001b[0m"))

(def ^{:llm/editable false} red   (partial ansi "31"))
(def ^{:llm/editable false} green (partial ansi "32"))

(defn ^{:llm/editable false}
  repo? [^java.io.File dir]
  (and (.isDirectory dir)
       (.exists (io/file dir ".git"))))

(defn ^{:llm/editable false}
  list-dirs [^java.io.File dir]
  (or (->> (.listFiles dir)
           (filter #(.isDirectory ^java.io.File %))
           seq)
      []))

(defn ^{:llm/editable false}
  find-repos [^java.io.File root]
  (loop [queue [root]
         repos []]
    (if-let [dir (first queue)]
      (if (repo? dir)
        (recur (rest queue) (conj repos dir))
        (recur (concat (rest queue) (list-dirs dir)) repos))
      repos)))

(defn ^{:llm/editable false}
  dir-size [^java.io.File dir]
  (let [du-result (->> dir .getAbsolutePath (sh/sh "du" "-sb"))]
    (if (zero? (:exit du-result))
      (-> (:out du-result)
          str/trim
          (str/split #"\s+")
          first
          Long/parseLong)
      (throw (ex-info "failed to calculate directory size"
                      (merge {:dir (.getPath dir)} du-result))))))

(defn ^{:llm/editable false}
  parse-status-line-change-type [line]
  (let [xy (subs line 0 2)
        x (nth xy 0)
        y (nth xy 1)]
    (cond
      (= xy "??") :added
      (or (= x \D) (= y \D)) :deleted
      (or (= x \A) (= y \A)) :added
      :else :modified)))

(defn ^{:llm/editable false}
  status-counts [repo-path]
  (let [status (sh/sh "git" "-C" repo-path "status" "--porcelain")
        lines (if (zero? (:exit status))
                (remove str/blank? (str/split-lines (:out status)))
                [])]
    (reduce (fn [acc line]
              (update acc (parse-status-line-change-type line) inc))
            {:modified 0 :added 0 :deleted 0}
            lines)))

(defn ^{:llm/editable false}
  git-stats [^java.io.File repo]
  (let [path (.getAbsolutePath repo)
        {:keys [modified added deleted]} (status-counts path)
        changed? (pos? (+ modified added deleted))
        status (if changed? "changed" "unchanged")]
    {:path path
     :size (dir-size repo)
     :changed? changed?}))

(defn ^{:llm/editable false}
  display-path [root-path repo-path]
  (let [root (str (str/replace root-path #"/+$" "") "/")]
    (if (str/starts-with? repo-path root)
      (subs repo-path (count root))
      repo-path)))

(defn ^{:llm/editable false}
  format-bytes [bytes]
  (let [units ["B" "KB" "MB" "GB" "TB"]
        last-unit-idx (dec (count units))]
    (loop [value (double bytes)
           unit-idx 0]
      (if (or (< value 1024.0) (= unit-idx last-unit-idx))
        (format "%.1f %s" value (nth units unit-idx))
        (recur (/ value 1024.0) (inc unit-idx))))))

(defn ^{:llm/editable false}
  visible-len [^String s]
  (let [ansi-re #"\u001b\[[0-9;]*m"]
    (count (str/replace s ansi-re ""))))

(defn ->table-row [root-path {:keys [path size changed?] :as row}]
  {:path (display-path root-path path)
   :size (format-bytes size)
   :status (if changed? (red "changed") (green "unchanged"))})

(defn table-view [root-path columns rows]
  [:table {:columns columns
           :rows (mapv (partial ->table-row root-path) rows)}])

(defn bar-view [label n total width]
  (let [ratio (if (pos? total) (/ n total) 0.0)
        filled (-> (* width ratio)
                   double
                   Math/round
                   int
                   (max 0)
                   (min width))
        pct-value (* 100.0 ratio)
        bar-text (str "[" (apply str (repeat filled "#"))
                      (apply str (repeat (- width filled) "-")) "]")]
    [:text (format "%-7s %-4s %s %.1f%%" label n bar-text pct-value)]))

(defn summary-view [{:keys [total-count changed-count unchanged-count total-size]}]
  [:vstack {:gap 1}
   [:text (format "repos   %s" total-count)]
   (bar-view "dirty" changed-count total-count 30)
   (bar-view "clean" unchanged-count total-count 30)
   [:text (format "size    %s (%,d bytes)"
                  (format-bytes total-size)
                  total-size)]])

(defn root-view [root-path columns changed-stats metrics]
  [:frame {:title "repo stats"}
   [:vstack {:gap 2}
    (table-view root-path columns changed-stats)
    (summary-view metrics)]])

(defn pad-right [s width]
  (let [txt (str s)
        n (- width (visible-len txt))]
    (str txt (apply str (repeat (max 0 n) " ")))))

(defn pad-left [s width]
  (let [txt (str s)
        n (- width (visible-len txt))]
    (str (apply str (repeat (max 0 n) " ")) txt)))

(def align->pad
  {:left pad-right
   :right pad-left})

(defn apply-align [align value width]
  (let [pad-fn (get align->pad align pad-right)]
    (pad-fn value width)))


(defn table-widths [columns rows]
  (mapv (fn [{:keys [key title]}]
          (apply max
                 (visible-len title)
                 (map #(visible-len (str (get % key ""))) rows)))
        columns))

(defn table-separator [widths]
  (str "+" (str/join "+" (map #(apply str (repeat (+ % 2) "-")) widths)) "+"))

(defn table-header [columns widths]
  (str "| "
       (str/join " | "
                 (map (fn [{:keys [title]} width]
                        (pad-right title width))
                      columns
                      widths))
       " |"))

(defn table-body-row [columns widths row]
  (str "| "
       (str/join " | "
                 (map (fn [{:keys [key align]} width]
                        (apply-align align (str (get row key "")) width))
                      columns
                      widths))
       " |"))

(defn render-table-node [{:keys [columns rows]}]
  (let [widths (table-widths columns rows)
        sep (table-separator widths)
        header (table-header columns widths)
        body (map (partial table-body-row columns widths) rows)]
    (str/join "\n" (concat [sep header sep] body [sep]))))

(defn frame-line [content-width line]
  (str "║ " (pad-right line content-width) " ║"))

(defn frame-top [content-width title]
  (let [title-label (str "[ " title " ]")
        top-fill (max 0 (- (inc content-width) (visible-len title-label)))]
    (str "╔═" title-label (apply str (repeat top-fill "═")) "╗")))

(defn frame-bottom [content-width]
  (str "╚" (apply str (repeat (+ content-width 2) "═")) "╝"))

(defn frame-content-width [title lines]
  (let [title-label (str "[ " title " ]")]
    (max (apply max (map visible-len lines))
         (dec (visible-len title-label)))))

(defn render-frame-node [{:keys [title]} children]
  (let [body (str/join "\n" children)
        lines (or (seq (str/split-lines (str/trimr body))) [""])
        lines (cons "" lines)
        content-width (frame-content-width title lines)
        top (frame-top content-width title)
        bottom (frame-bottom content-width)
        framed-lines (map (partial frame-line content-width) lines)]
    (str/join "\n" (concat [top] framed-lines [bottom]))))

(defmulti render-node (fn [[tag & _]] tag))

(defmethod render-node :text [[_ props & _]]
  (str props))

(defn newline-gap [n]
  (apply str (repeat n "\n")))

(defmethod render-node :vstack [[_ {:keys [gap] :or {gap 1}} & children]]
  (str/join (newline-gap gap) (map render-node children)))

(defmethod render-node :table [[_ props & _]]
  (render-table-node props))

(defmethod render-node :frame [[_ props & children]]
  (render-frame-node props (map render-node children)))

(defmethod render-node :default [[tag]]
  (throw (ex-info "Unknown view tag" {:tag tag})))

(defn ^{:llm/editable false} pct [n total] (* 100.0 (/ n total)))

(defn ^{:llm/editable false}
  normalize-root [^String p]
  (if (= p "/")
    p
    (str/replace p #"/+$" "")))

(def usage-text
  (str
   "Usage: bb repos.bb --root <path> [--output <path>] [--help]\n\n"
   "Options:\n"
   "  -r, --root <path>   Root directory to scan for repositories (required)\n"
   "  -o, --output <path> Output file path (default: /dev/stdout)\n"
   "  -h, --help          Show this help message"))

(defn fail-with-help! [message]
  (binding [*out* *err*]
    (println message)
    (println)
    (println usage-text))
  (System/exit 1))

(defn missing-root? [root-raw]
  (or (nil? root-raw)
      (true? root-raw)
      (str/blank? (str root-raw))))

(defn invalid-output? [output-raw output]
  (or (true? output-raw)
      (str/blank? output)))

(defn validate-root-dir! [root]
  (let [root-dir (io/file root)]
    (when-not (.exists root-dir)
      (fail-with-help! (format "Invalid --root: path does not exist: %s" root)))
    (when-not (.isDirectory root-dir)
      (fail-with-help! (format "Invalid --root: not a directory: %s" root)))))

(defn parse-cli-opts! [args]
  (let [opts (cli/parse-opts args {:alias {:r :root :o :output :h :help}})
        root-raw (:root opts)
        output-raw (:output opts)
        output (if (nil? output-raw) "/dev/stdout" (str output-raw))]
    (cond
      (:help opts)
      (do
        (println usage-text)
        (System/exit 0))

      (missing-root? root-raw)
      (fail-with-help! "Missing required option: --root <path>")

      (invalid-output? output-raw output)
      (fail-with-help! "Invalid --output: expected a non-empty value")

      :else
      (let [root (normalize-root root-raw)]
        (validate-root-dir! root)
        {:root root
         :output output}))))

(defn write-output [s output-path]
  (with-open [out (io/writer output-path)]
    (.write out s)))

(defn -main [args]
  (let [{:keys [root output]} (parse-cli-opts! args)
        stats (->> (io/file root)
                   find-repos
                   (mapv git-stats))
        changed-stats (filter :changed? stats)
        changed-count (count changed-stats)
        total-count (count stats)
        unchanged-count (- total-count changed-count)
        total-size (reduce + 0 (map :size stats))
        table-columns [{:key :path :title "Path" :align :left}
                       {:key :size :title "SizeBytes" :align :right}
                       {:key :status :title "Status" :align :left}]
        summary-metrics {:total-count total-count
                         :changed-count changed-count
                         :unchanged-count unchanged-count
                         :total-size total-size}
        output-text (str (render-node (root-view root table-columns changed-stats summary-metrics)) "\n")]
    (write-output output-text output)))

(-main *command-line-args*)
