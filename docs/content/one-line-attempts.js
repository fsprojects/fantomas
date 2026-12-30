// <one-line-attempts example="...">: plays how Context.fs tries to keep code on one line, step by step.
// one-line-attempts-model.js decides what happens, this file only shows it.
import {LitElement, html, css, nothing} from "https://esm.sh/lit";
import {repeat} from "https://esm.sh/lit/directives/repeat.js";
import {record, layout, dump, examples} from "./one-line-attempts-model.js";

// The printers, shortened from CodePrinter.fs. `short`, `long` and `choice` mark the lines the
// player lights up, and ‹› the pieces of such a line, for the one that runs. When that piece is a name, such
// as `lhs`, the line that says what it stands for has that name as its mark, and lights up as well.
const printers = {
    binding: [
        ["let genBinding (b: BindingNode) (ctx: Context) ="],
        ["    // Before the attempt: not counted in the width."],
        ["    let keyword = ‹genLeadingKeyword b› +> ‹sepSpace›", "keyword"],
        ["    // In the attempt, so in both layouts: counted."],
        ["    let lhs =", "lhs"],
        ["        ‹genName b› +> ‹sepSpace› +> ‹genSingleTextNode b.Equals›", "lhs"],
        ["    let short = ‹lhs› +> ‹sepSpace› +> ‹genExpr b.Expr›", "short"],
        ["    let long = ‹lhs› +> ‹indentSepNlnUnindent› (‹genExpr b.Expr›)", "long"],
        ["    let width = ctx.Config.MaxValueBindingWidth"],
        ["    (‹keyword› +> isShortExpression width short long) ctx", "choice"]
    ],
    call: [
        ["let genApp (node: ExprAppNode) (ctx: Context) ="],
        ["    let name = ‹genExpr node.FunctionExpr›", "name"],
        ["    let args sep = col ‹sep› node.Arguments ‹genExpr›", "args"],
        ["    let short = ‹name› +> ‹sepSpace› +> ‹args sepSpace›", "short"],
        ["    let long = ‹name› +> ‹indentSepNlnUnindent› (‹args sepNln›)", "long"],
        ["    expressionFitsOnRestOfLine short long ctx", "choice"]
    ],
    infix: [
        ["let genInfixApp (node: ExprInfixAppNode) (ctx: Context) ="],
        ["    let lhs = ‹genExpr node.LeftHandSide›", "lhs"],
        ["    let op = ‹genSingleTextNode node.Operator›", "op"],
        ["    let rhs = ‹genExpr node.RightHandSide›", "rhs"],
        ["    let short = ‹lhs› +> ‹sepSpace› +> ‹op› +> ‹sepSpace› +> ‹rhs›", "short"],
        ["    let long = ‹lhs› +> ‹sepNln› +> ‹op› +> ‹sepSpace› +> ‹rhs›", "long"],
        ["    let width = ctx.Config.MaxInfixOperatorExpression"],
        ["    isShortExpression width short long ctx", "choice"]
    ],
    record: [
        ["let genRecord (node: ExprRecordNode) (ctx: Context) ="],
        ["    let fields sep = col sep node.Fields ‹genField›", "fields"],
        ['    let short = ‹!-"{ "› +> ‹fields sepSemi› +> ‹!-" }"›', "short"],
        ["    let long =", "long"],
        ['        ‹!-"{ "› +> atCurrentColumn (‹fields sepNln›) +> ‹!-" }"›', "long"],
        ["    let width = ctx.Config.MaxRecordWidth"],
        ["    isShortExpression width short long ctx", "choice"]
    ]
};

// The two helpers in Context.fs that start an attempt, up to the line that decides how far it may go.
const helpers = {
    width: [
        "let isShortExpression",
        "    maxWidth short long (ctx: Context) =",
        "    let lastColumn = ctx.Column + maxWidth"
    ],
    page: [
        "let expressionFitsOnRestOfLine",
        "    short long (ctx: Context) =",
        "    let lastColumn = ctx.Config.MaxLineLength"
    ]
};

// The colors of the other snippets on the site, for the little F# there is here.
const tokens = /(\/\/.*|"[^"]*"|\blet\b|(?<=: )[A-Z]\w*)/;
const highlight = text => text.split(tokens).map((part, i) => i % 2 === 0 ? part
    : html`<span class=${part === "let" ? "keyword" : part.startsWith('"') ? "string" : part.startsWith("//") ? "comment" : "type"}>${part}</span>`);

// A line of a printer, with the piece that runs marked. The pieces are the odd parts.
const pieces = (text, at) => text.split(/[‹›]/).map((part, i) =>
    at !== undefined && i === 2 * at + 1 ? html`<span class="now">${highlight(part)}</span>` : highlight(part));

const code = text => html`<code>${text}</code>`;

const names = {binding: "genBinding", call: "genApp", infix: "genInfixApp", record: "genRecord"};
const modeText = ({name, lastColumn}) => name === "ShortExpression" ? `${name} ${lastColumn}` : name;

// Why an attempt starts at the column it does.
const because = lineSoFar => lineSoFar ? html`, because ${code(lineSoFar.replace(/ $/, "␣"))} is written already` : ", where the line starts";

const narrate = {
    ready: () => html`Nothing is printed yet. Press play, or take one step at a time.`,
    Write: ({text}) => text.trim()
        ? html`The printer writes ${code(text)}. It goes in the event list, and the column moves along.`
        : html`The printer writes a space.`,
    outside: ({text}) => html`The printer writes ${code(text)}. No attempt is going on yet:
        ${code("fsharp_max_value_binding_width")} does not count the keyword, so it goes first.`,
    WriteLine: () => html`A new line. It starts at the current indent.`,
    IndentBy: () => html`The indent goes one level up. It counts from the next new line.`,
    UnIndentBy: () => html`The indent goes back one level.`,
    start: ({printer, lineSoFar, startColumn, width, setting, lastColumn, around, pageWidth}) => html`${code(names[printer])} tries
        ${setting ? html`its short version. The column is ${startColumn} at this moment${because(lineSoFar)}.
        ${code("isShortExpression")} adds the ${width} of ${code(setting)} to it, so this attempt may go up to column
        ${lastColumn}${pageWidth < lastColumn ? html`, as long as the line stays within ${code("max_line_length")}` : nothing}`
        : html`its short version. ${code("expressionFitsOnRestOfLine")} does not look at the column, it takes
        ${code("max_line_length")}: up to column ${lastColumn}`}.${around === null ? nothing
        : html` That is stricter than the ${around.lastColumn} of ${code(names[around.printer])}, which has to wait.`}`,
    shortcut: ({printer, startColumn, width, setting, lastColumn, around}) => html`${code(names[printer])} may go up to column
        ${setting ? html`${startColumn} + ${width} = ${lastColumn}` : lastColumn}, but ${code(names[around.printer])} already stops
        at ${around.lastColumn}. So the mode stays as it is, and only the short version is printed: when it does not fit,
        ${code(names[around.printer])} does not fit either.`,
    tooLong: ({column, limit}) => html`Column ${column} is past ${limit}, so this cannot be one line any more. The mode becomes
        ${code("ConfirmedMultiline")}, and every printer after this one is skipped.`,
    newline: () => html`A new line, inside an attempt to stay on one line: that attempt is over. The mode becomes
        ${code("ConfirmedMultiline")}, and every printer after this one is skipped.`,
    failed: ({printer, column, limit, over}) => html`The short version of ${code(names[printer])} did not fit${over ? nothing
        : html`: it ends at column ${column}, past ${limit}`}.`,
    alsoOver: ({printer, column, limit, around}) => html`${code(names[around.printer])} may not go past ${limit} either, and the line
        is at column ${column}. So that attempt is over too: ${code(names[printer])} puts the mode back, and does
        not write its long version.`,
    rollback: ({printer, removed, column, mode}) => html`${code("RollbackTo")} drops ${removed} ${removed === 1 ? "event" : "events"}, and
        ${code(names[printer])} goes on with the context it started with: column ${column}, mode ${code(modeText(mode))}. Now it prints
        its long version.`,
    fits: ({printer, column, limit, mode}) => html`${code(names[printer])} fits: it ends at column ${column}, and ${limit} is allowed.
        Its events stay, and it puts back the mode it found: ${code(modeText(mode))}.`,
    done: ({count}) => html`Done. ${code("dump")} walks the ${count} events once, and builds the text you see.`
};

const eventLabel = ({type, text}) => type === "Write" ? (text === " " ? "␣" : text)
    : {WriteLine: "↵", IndentBy: "indent", UnIndentBy: "unindent"}[type];

const states = {shortcut: "short version only", failed: "did not fit", long: "long version", fits: "fits"};
const colors = ["text", "rule", "wall", "bad", "good", "binding", "call", "infix", "record"];
// What an attempt is up to, in the list of attempts. Only one of them has set the mode there is now.
const statusOf = (entry, {stack, over}) => {
    if (entry.state !== "short") return states[entry.state];
    if (entry !== stack.findLast(s => s.state === "short" || s.state === "failed")) return `up to ${entry.lastColumn}, waiting`;
    return over ? "is over" : `up to ${entry.lastColumn}, the mode now`;
};

const reducedMotion = matchMedia("(prefers-reduced-motion: reduce)");
const darkScheme = matchMedia("(prefers-color-scheme: dark)");

class OneLineAttempts extends LitElement {
    static properties = {
        example: {type: String},
        pageWidth: {state: true},
        index: {state: true},
        playing: {state: true},
        speed: {state: true}
    };

    static styles = css`
        :host {
            --text: var(--text-color);
            --rule: light-dark(#cfdde7, #35607d);
            --wall: light-dark(#1d4f6f, #e5f0f9);
            --bad: light-dark(#c0392b, #ff9087);
            --good: light-dark(#2c7a3f, #92dc84);
            --binding: light-dark(#2575a4, #5aacd6);
            --call: light-dark(#9a6200, #f5bf4f);
            --infix: light-dark(#7a4bb5, #c9a6f5);
            --record: light-dark(#7a4bb5, #c9a6f5);
            --panel: light-dark(#fff, var(--fantomas-950));
            --mono: var(--monospace-font);

            display: block;
            container-type: inline-size;
            font-size: 1rem;
            line-height: 1.5;
            color: var(--text);
            font-variant-ligatures: none;
        }

        .player {
            /* Not on the host: the page resets the margin of every element, and that wins there. */
            margin-block: 1.5rem;
            border: 1px solid var(--rule);
            border-radius: 8px;
            background: var(--panel);
            /* Not hidden: that would keep .outcome from sticking to the window. */
            overflow: clip;
        }

        .note, .result, .controls { border-top: 1px solid var(--rule); }

        button, select {
            font: inherit;
            color: inherit;
            background: transparent;
            border: 1px solid var(--rule);
            border-radius: 6px;
            padding: 0.3rem 0.7rem;
            min-height: 2rem;
        }

        select option { color: var(--text); background: var(--panel); }

        button { cursor: pointer; }
        button:hover:not(:disabled) { border-color: var(--binding); }
        button:disabled { opacity: 0.6; cursor: default; }
        button.play { min-width: 5.5rem; background: var(--fantomas-600); border-color: var(--fantomas-600); color: #fff; }
        :is(button, select, input, .stage):focus-visible { outline: 2px solid var(--binding); outline-offset: 2px; }
        .stage:focus-visible { outline-offset: -2px; }

        label { display: inline-flex; align-items: center; gap: 0.5rem; }
        input[type="range"] { accent-color: var(--fantomas-500); margin: 0; }

        .stage { overflow-x: auto; }
        canvas { display: block; }

        .note { min-height: 5.6rem; box-sizing: border-box; }
        /* In a low window the printers scroll by, and what they lead to stays in sight. */
        .outcome { background: var(--panel); }
        @media (height >= 48rem) { .outcome { position: sticky; bottom: 0; z-index: 1; } }
        .note, .result { display: grid; grid-template-columns: 5.5rem minmax(0, 1fr); padding: 0.5rem 0.9rem; }
        .result { padding-bottom: 0; }
        .note p { margin: 0; }
        .note.over p { color: var(--bad); }
        code { font-family: var(--mono); font-size: 1em; }
        .note code { padding: 0.05rem 0.3rem; border-radius: 4px; background: color-mix(in srgb, var(--binding) 14%, transparent); color: var(--text); }

        .panels { display: grid; }
        .input { margin: 0; padding-bottom: 0.3rem; font: var(--font-200)/1.6 var(--mono); overflow-x: auto; }
        .input .node { padding-block: 0.15rem; border-bottom: 2px solid transparent; }
        .input .node.active { border-color: var(--hue); }
        .input .node.current { background: color-mix(in srgb, var(--hue) 30%, transparent); }
        .setting { display: flex; white-space: nowrap; align-items: center; gap: 0.8rem; font: var(--font-200)/1.6 var(--mono); padding-inline: 0.3rem; margin-inline: -0.3rem; border-radius: 3px; }
        .setting.lit { background: color-mix(in srgb, var(--hue) 30%, transparent); }
        .setting input { flex: 0 1 9rem; min-width: 4rem; }
        .panels > section { padding: 0.5rem 0.9rem 0.6rem; min-width: 0; }
        .panels > section + section { border-top: 1px solid var(--rule); }

        h4, h5 { margin: 0; font-weight: 600; font-size: 1rem; }
        h5 { margin-top: 0.5rem; font-weight: 500; }

        .snippet { margin: 0.4rem 0 0; padding: 0.5rem 0; font: var(--font-200)/1.4 var(--mono); overflow-x: auto; border: 1px solid var(--code-fence-border-color); border-radius: 6px; background: var(--code-background); color: var(--code-color); }
        .printer { display: block; margin-top: 0.6rem; }
        .line { display: block; width: max-content; min-width: 100%; box-sizing: border-box; padding-inline: 0.5rem; border-left: 3px solid transparent; }
        .printer.active .line { border-color: var(--hue); }
        .lit { background: color-mix(in srgb, var(--hue) 20%, transparent); }
        .printer.current .lit { background: color-mix(in srgb, var(--hue) 38%, transparent); }
        /* The line is where the printer is, the piece in it is what runs. */
        .printer:has(.now) .lit { background: color-mix(in srgb, var(--hue) 10%, transparent); }
        .now { border-radius: 3px; background: color-mix(in srgb, var(--hue) 22%, transparent); }
        .printer.current .now, .printer:not(.active) .now { background: color-mix(in srgb, var(--hue) 36%, transparent); }
        /* A name that is used: the code that runs is on the line that says what the name stands for. */
        .printer .use .now { background: color-mix(in srgb, var(--hue) 16%, transparent); }
        /* The colors of the code are too weak on top of a colored line. */
        :is(.lit, .current, .now) > span { color: inherit; }
        .keyword { color: var(--code-keywords-color); }
        .string { color: var(--code-strings-color); }
        .comment { color: var(--code-comment-color); }
        .type { color: var(--code-reference-color); }

        dl { display: grid; grid-template-columns: auto 11.5rem auto 2.5rem auto 1fr; gap: 0 0.6rem; margin: 0; }
        dd { margin: 0; }
        dd code { white-space: nowrap; }
        dd.over { color: var(--bad); }

        .hint { margin: 0; }

        ol { list-style: none; margin: 0.3rem 0 0; padding: 0; }
        .stack { height: calc(var(--depth) * 1.9rem); }
        .stack li { display: grid; grid-template-columns: 8.5rem 1fr; line-height: 1.7rem; height: 1.7rem; margin-bottom: 0.2rem; padding-left: 0.5rem; border-left: 4px solid var(--hue, transparent); }
        .events { display: flex; flex-wrap: wrap; align-content: start; gap: 0.25rem; height: 7rem; overflow-y: auto; }
        .events li { font: var(--font-200)/1.5 var(--mono); padding: 0 0.35rem; border: 1px solid var(--rule); border-radius: 4px; white-space: pre; }
        .events li.pin { border-color: transparent; background: var(--hue); color: var(--panel); font-family: inherit; }
        .events li.lost { border-color: var(--bad); color: var(--bad); }

        .controls { display: flex; flex-wrap: wrap; align-items: center; gap: 0.6rem; padding: 0.5rem 0.9rem; }
        .controls label.time { flex: 1 1 12rem; }
        .controls label.time input { flex: 1; min-width: 6rem; }

        /* Below this the code does not fit, so the text on the page takes over. */
        @container (width < 39.5rem) { .player { display: none; } }
        @container (width >= 39.5rem) { slot { display: none; } }

        /* Side by side only when neither side has to shrink for it. */
        @container (width >= 69.5rem) {
            .panels { grid-template: "printers settings" auto "printers context" 1fr / minmax(0, 1fr) 30.2rem; }
            .printers { grid-area: printers; }
            .settings { grid-area: settings; }
            .context { grid-area: context; }
            .panels > .printers { border-top: 0; border-right: 1px solid var(--rule); }
        }

        .hidden { position: absolute; width: 1px; height: 1px; overflow: hidden; clip-path: inset(50%); white-space: nowrap; }
    `;

    #timer;
    #sprites = new Map();
    #animation;
    #resize = new ResizeObserver(() => this.#draw(false));
    // The theme switch of the site changes an attribute of <html>.
    #theme = new MutationObserver(() => this.#draw(false));
    #redraw = () => this.#draw(false);

    constructor() {
        super();
        this.speed = 1;
        this.playing = false;
    }

    connectedCallback() {
        super.connectedCallback();
        this.#resize.observe(this);
        // Nothing tells the canvas that a web font has arrived.
        document.fonts.ready.then(this.#redraw);
        this.#theme.observe(document.documentElement, {attributes: true});
        darkScheme.addEventListener("change", this.#redraw);
    }

    disconnectedCallback() {
        super.disconnectedCallback();
        this.#resize.disconnect();
        this.#theme.disconnect();
        darkScheme.removeEventListener("change", this.#redraw);
        this.#pause();
        cancelAnimationFrame(this.#animation);
    }

    willUpdate(changed) {
        if (!changed.has("example")) return;
        this.pageWidth = examples[this.example].pageWidth;
        this.#record();
    }

    #record() {
        this.frames = record(examples[this.example], this.pageWidth);
        // Room for every line and every attempt at once, so nothing on the page moves while it plays.
        this.lineCount = Math.max(...this.frames.map(f => layout(f.events).at(-1)?.line ?? 0)) + 1;
        this.depth = Math.max(...this.frames.map(f => f.stack.length));
        // Every limit an attempt can set is in sight, and the page width when it is not far beyond those.
        this.columns = 6 + Math.max(this.pageWidth <= 60 ? this.pageWidth : 0,
            ...this.frames.flatMap(f => [f.model.column, ...this.#limits(f).map(l => l.column)]));
        this.flags = Math.max(...this.frames.map(f => this.#limits(f).length)) + (this.pageWidth <= this.columns ? 1 : 0);
        this.index = 0;
    }

    // The attempts that set a limit of their own. A long version has none, and a short one inside a stricter attempt neither.
    #limits({stack}) {
        return stack.filter(s => s.state === "short" || s.state === "failed" || s.state === "fits")
            .map(s => ({label: `${names[s.printer]}: ${s.lastColumn}`, column: s.lastColumn, color: s.printer, state: s.state}));
    }

    #pause() {
        clearTimeout(this.#timer);
        this.playing = false;
    }

    #play() {
        if (this.index === this.frames.length - 1) this.index = 0;
        this.playing = true;
        this.#schedule();
    }

    #schedule() {
        clearTimeout(this.#timer);
        if (!this.playing) return;
        // A step that explains something stays as long as it takes to read, and shorter once it was explained before.
        this.updateComplete.then(() => {
            const words = this.renderRoot.querySelector(".note p").textContent.trim().split(/\s+/).length;
            const {kind, note} = this.frames[this.index];
            const known = this.frames.slice(0, this.index).some(f => f.note.id === note.id);
            const time = kind === "write" ? 260 : 700 + words * (known ? 80 : 180);
            clearTimeout(this.#timer);
            this.#timer = setTimeout(() => {
                if (!this.playing) return;
                this.index++;
                if (this.index === this.frames.length - 1) this.#pause();
                else this.#schedule();
            }, time / this.speed);
        });
    }

    #go(index) {
        this.#pause();
        this.index = Math.max(0, Math.min(index, this.frames.length - 1));
    }

    // From one step that explains something to the next, past the plain writes.
    #jump(direction) {
        let index = this.index + direction;
        while (this.frames[index]?.kind === "write") index += direction;
        this.#go(index);
    }

    updated() {
        this.#draw(true);
        const events = this.renderRoot.querySelector(".events");
        events.scrollTop = events.scrollHeight;
    }

    #draw(animate) {
        const canvas = this.renderRoot?.querySelector("canvas");
        // On a narrow screen the player is not shown.
        if (!canvas?.parentElement.clientWidth) return;

        const frame = this.frames[this.index];
        const style = getComputedStyle(this);
        const palette = Object.fromEntries(colors.map(name =>
            [name, getComputedStyle(this.renderRoot.querySelector(`[data-color="${name}"]`)).color]));

        const pad = 14;
        const available = canvas.parentElement.clientWidth;
        const cell = Math.min(11.5, Math.max(9.6, (available - 2 * pad) / this.columns));
        const font = `${cell / 0.6}px ${style.getPropertyValue("--mono")}`;
        const flagHeight = 22;
        const lineHeight = Math.round(cell * 2.3);
        const codeTop = 6 + this.flags * flagHeight + 30;
        const width = Math.max(available, Math.ceil(this.columns * cell + 2 * pad));
        const height = codeTop + this.lineCount * lineHeight + 14;
        const ratio = devicePixelRatio;

        canvas.width = width * ratio;
        canvas.height = height * ratio;
        canvas.style.width = `${width}px`;
        canvas.style.height = `${height}px`;
        const g = canvas.getContext("2d");
        g.scale(ratio, ratio);

        const x = column => pad + column * cell;
        const y = line => codeTop + line * lineHeight + lineHeight / 2;
        const now = performance.now();
        const move = animate && !reducedMotion.matches;

        // Code: what is new fades in, what was rolled back falls away in red.
        const placed = layout(frame.events).filter(e => e.type === "Write");
        const alive = new Set(placed.map(e => e.id));
        for (const event of placed) {
            const known = this.#sprites.get(event.id);
            this.#sprites.set(event.id, known && !known.died ? {...known, ...event} : {...event, born: move ? now : 0});
        }
        for (const [id, sprite] of this.#sprites) {
            if (alive.has(id) || sprite.died) continue;
            if (move && frame.note.id === "rollback") sprite.died = now;
            else this.#sprites.delete(id);
        }

        const attempt = frame.stack.findLast(s => s.state === "short" || s.state === "failed");
        const limit = Math.min(attempt?.lastColumn ?? Infinity, this.pageWidth);
        const over = frame.over;
        const flags = [
            ...(this.pageWidth <= this.columns ? [{label: `max_line_length: ${this.pageWidth}`, column: this.pageWidth, color: "wall"}] : []),
            ...this.#limits(frame)
        ];
        const ease = t => 1 - (1 - Math.min(1, Math.max(0, t))) ** 3;

        const paint = time => {
            g.clearRect(0, 0, width, height);
            let busy = false;
            g.textBaseline = "middle";

            // Where it is too far, at this moment
            if (limit < this.columns) {
                g.globalAlpha = over ? 0.16 : 0.08;
                g.fillStyle = over ? palette.bad : palette.wall;
                g.fillRect(x(limit), codeTop - 8, width - x(limit), height - codeTop);
                g.globalAlpha = 1;
            }

            // Ruler
            g.font = `16px ${style.fontFamily}`;
            g.textAlign = "center";
            for (let column = 0; column <= this.columns; column += 10) {
                g.fillStyle = palette.rule;
                g.fillRect(x(column), codeTop - 8, 1, 6);
                if (flags.some(f => Math.abs(f.column - column) < 3)) continue;
                g.fillStyle = palette.text;
                g.fillText(column, x(column), codeTop - 19);
            }

            // Limits: each a line with its name on top, on a row of its own. The one that counts now is thicker.
            for (const [row, flag] of flags.entries()) {
                const flagTop = 6 + row * flagHeight;
                const counts = flag.column === limit;
                g.fillStyle = flag.state === "failed" ? palette.bad : flag.state === "fits" ? palette.good : palette[flag.color];
                g.fillRect(x(flag.column), flagTop, counts ? 3 : 1, height - 16 - flagTop);
                g.font = `${counts ? "600 " : ""}16px ${style.fontFamily}`;
                const fits = x(flag.column) + 8 + g.measureText(flag.label).width < width - pad;
                g.textAlign = fits ? "left" : "right";
                g.fillText(flag.label, x(flag.column) + (fits ? 8 : -6), flagTop + flagHeight / 2);
            }

            // Code
            g.font = font;
            g.textAlign = "left";
            // A space that is written is a soft dot, as in an editor. Indentation has none: it is not written, but comes with the new line.
            const draw = (sprite, alpha, dy) => {
                const isSpace = sprite.text === " ";
                g.globalAlpha = isSpace ? alpha * 0.6 : alpha;
                if (!isSpace) return g.fillText(sprite.text, x(sprite.column), y(sprite.line) + dy);
                g.beginPath();
                g.arc(x(sprite.column + 0.5), y(sprite.line) + dy, 1.6, 0, 2 * Math.PI);
                g.fill();
            };
            for (const [id, sprite] of this.#sprites) {
                if (sprite.died) {
                    const t = (time - sprite.died) / 650;
                    if (t >= 1) { this.#sprites.delete(id); continue; }
                    busy = true;
                    g.fillStyle = palette.bad;
                    draw(sprite, 1 - t, 26 * t * t);
                } else {
                    const t = ease((time - sprite.born) / 220);
                    if (t < 1) busy = true;
                    const past = over && sprite.column + sprite.text.length > limit;
                    g.fillStyle = past ? palette.bad : palette.text;
                    draw(sprite, t, -8 * (1 - t));
                }
                g.globalAlpha = 1;
            }

            // Where the next event goes
            if (frame.note.id !== "done") {
                g.fillStyle = over ? palette.bad : palette.binding;
                g.fillRect(x(frame.model.column), y(frame.model.line) - lineHeight * 0.34, 2, lineHeight * 0.68);
            }

            if (busy) this.#animation = requestAnimationFrame(paint);
        };

        cancelAnimationFrame(this.#animation);
        paint(now);
    }

    render() {
        const frame = this.frames[this.index];
        const {model, stack, note, over} = frame;
        const example = examples[this.example];
        const last = this.frames.length - 1;
        const current = stack.at(-1);

        // Outside every attempt, only the keyword of the binding is written.
        const writing = note.id === "outside" || frame.kind === "write";
        const printer = name => {
            const entry = stack.findLast(s => s.printer === name);
            const lit = !entry ? stack.length === 0 && name === "binding" && writing ? ["choice"] : [] : entry.state === "long" ? ["long"]
                : entry.state === "short" || entry.state === "shortcut" ? (note.id === "start" || note.id === "shortcut") && entry === current ? ["choice"] : ["short"]
                : ["choice"];
            const {at, within} = entry ?? frame.outside;
            const line = (text, part) => {
                if (part && lit.includes(part)) return html`<span class="line lit ${within ? "use" : ""}">${pieces(text, at)}</span>`;
                if (part && lit.length > 0 && part === within?.line) return html`<span class="line lit">${pieces(text, within.piece)}</span>`;
                return html`<span class="line">${pieces(text)}</span>`;
            };
            return html`<span class="printer ${entry ? "active" : ""} ${entry && entry === current ? "current" : ""}" style="--hue: var(--${name})"
                >${printers[name].map(([text, part]) => line(text, part))}</span>`;
        };

        const events = frame.events.flatMap((event, i) => [
            ...stack.filter(s => s.backup === i && s.state !== "long").map(s => ({key: `pin-${s.node}`, pin: s})),
            {key: event.id, event}
        ]);
        // An attempt that has only just started has its pin at the very end.
        events.push(...stack.filter(s => s.backup === frame.events.length && s.state !== "long").map(s => ({key: `pin-${s.node}`, pin: s})));
        const failedFrom = current?.state === "failed" ? current.backup : Infinity;

        // What the canvas shows, for who cannot see it.
        const attempts = stack.map(s => `${names[s.printer]}, ${statusOf(s, frame)}`);
        const description = `The code so far: ${dump(frame.events) || "nothing yet"}. ${attempts.length ? `Attempts, the outermost first: ${attempts.join("; ")}.` : ""}`;

        const node = part => typeof part === "string" ? highlight(part) : html`<span style="--hue: var(--${part.printer})"
            class="node ${stack.some(s => s.node === part.node) ? "active" : ""} ${current?.node === part.node ? "current" : ""}"
            >${part.parts.map(node)}</span>`;
        const starts = note.id === "start" || note.id === "shortcut";
        const settingClass = name => `setting ${starts && (current.setting ?? "max_line_length") === name ? "lit" : ""}`;
        const helper = !current || current.setting ? helpers.width : helpers.page;
        const values = !current ? "called when an attempt starts"
            : (current.setting ? `${current.startColumn} + ${current.width} = ${current.lastColumn}` : current.lastColumn)
                + (starts ? "" : ", when it started");
        const hue = `--hue: var(--${current?.printer ?? "rule"})`;

        return html`
            <slot></slot>
            <div class="player" role="group" aria-label=${example.title}>
                <div class="panels">
                    <section class="settings">
                        <h4>.editorconfig</h4>
                        <label class=${settingClass("max_line_length")} style=${hue}>max_line_length = ${this.pageWidth}
                            ${example.widths ? html`<input type="range" min=${example.widths.min} max=${example.widths.max} .value=${String(this.pageWidth)}
                                @input=${e => { this.#pause(); this.pageWidth = Number(e.target.value); this.#record(); }}>` : nothing}</label>
                        ${Object.entries(example.settings).map(([name, value]) =>
                            html`<div class=${settingClass(name)} style=${hue}>${name} = ${value}</div>`)}
                    </section>
                    <section class="printers">
                        <h4>CodePrinter.fs</h4>
                        <pre class="snippet"><span class="line">${highlight("// Shortened. The last two really are cases of `genExpr`.")}</span>${example.printers.map(printer)}</pre>
                    </section>
                    <section class="context">
                        <h4>Context.fs</h4>
                        <pre class="snippet">${helper.map((text, i) => html`<span style=${hue}
                            class="line ${starts && i === helper.length - 1 ? "lit" : ""}">${highlight(text)}</span>`)}<span
                            class="line">${highlight(`    // ${values}`)}</span></pre>
                        <h5><code>ctx.WriterModel</code></h5>
                        <dl>
                            <dt>Mode</dt><dd class=${model.mode.name === "ConfirmedMultiline" ? "over" : ""}><code>${modeText(model.mode)}</code></dd>
                            <dt>Column</dt><dd><code>${model.column}</code></dd>
                            <dt>Indent</dt><dd><code>${model.indent}</code></dd>
                        </dl>
                        <h5>Attempts going on, the outermost first</h5>
                        <p class="hint">Every call keeps the mode it found, and puts it back.</p>
                        <ol class="stack" style="--depth: ${this.depth}">
                            ${stack.length === 0 ? html`<li>None</li>` : stack.map(s => html`<li style="--hue: var(--${s.printer})">
                                <code>${names[s.printer]}</code> <span>${statusOf(s, frame)}</span></li>`)}
                        </ol>
                        <h5><code>ctx.WriterEvents</code>, ${frame.events.length} ${frame.events.length === 1 ? "event" : "events"}</h5>
                        <p class="hint">A colored mark is the place an attempt goes back to.</p>
                        <ol class="events" tabindex="0" aria-label="Event list">
                            ${repeat(events, e => e.key, ({pin, event}) => pin
                                ? html`<li class="pin" style="--hue: var(--${pin.printer})">${names[pin.printer]}</li>`
                                : html`<li class=${frame.events.indexOf(event) >= failedFrom ? "lost" : ""}>${eventLabel(event)}</li>`)}
                        </ol>
                    </section>
                </div>

                <div class="outcome">
                    <div class="note ${over ? "over" : ""}">
                        <h4>This step</h4>
                        <p aria-live=${this.playing ? "off" : "polite"}>${narrate[note.id](note)}</p>
                    </div>
                    <div class="result">
                        <h4>Input</h4>
                        <pre class="input">${example.source.map(node)}</pre>
                        <h4>${this.index === last ? "Result" : "So far"}</h4>
                        <p class="hint">A vertical line is how far an attempt may go. A dot is a space.</p>
                    </div>
                    <div class="stage" tabindex="0" role="group" aria-label="The code as it is written">
                        <canvas role="img" aria-label=${description}></canvas>
                    </div>
                <div class="controls">
                    <button class="play" @click=${() => this.playing ? this.#pause() : this.#play()}>${this.playing ? "Pause" : this.index === last ? "Replay" : "Play"}</button>
                    <button ?disabled=${this.index === 0} @click=${() => this.#go(this.index - 1)}>Back</button>
                    <button ?disabled=${this.index === last} @click=${() => this.#go(this.index + 1)}>Step</button>
                    <button ?disabled=${this.index === last} @click=${() => this.#jump(1)}>Next decision</button>
                    <label class="time"><span class="hidden">Step</span>
                        <input type="range" min="0" max=${last} .value=${String(this.index)} aria-valuetext=${`Step ${this.index} of ${last}`}
                               @input=${e => this.#go(Number(e.target.value))}>
                    </label>
                    <label>Speed
                        <select @change=${e => { this.speed = Number(e.target.value); this.#schedule(); }}>
                            ${[0.5, 1, 2].map(s => html`<option value=${s} ?selected=${s === this.speed}>${s}×</option>`)}
                        </select>
                    </label>
                </div>
                </div>
                <div class="hidden" aria-hidden="true">${colors.map(name => html`<i data-color=${name} style="color: var(--${name})"></i>`)}</div>
            </div>`;
    }
}

customElements.define("one-line-attempts", OneLineAttempts);
