// The compiled Futhark program is an ES module that exports FutharkContext.
import { FutharkContext } from "./build/mandelbrot.mjs";

async function run() {
    const fut = new FutharkContext();
    await fut.init();

    const canvas = document.getElementById("canvas");
    const ctx = canvas.getContext("2d");

    const width = canvas.width;
    const height = canvas.height;
    const max_depth = 50;

    // The currently visible region of the complex plane. Pixel (px, py) maps to
    // (xmin + px * (xmax - xmin) / width, ymin + py * (ymax - ymin) / height).
    const view = { xmin: -1.7, xmax: 1.1, ymin: -1.4, ymax: 1.4 };

    // Rendering is asynchronous, so we only keep one render in flight at a
    // time. Changes made while a render is running are picked up by one
    // follow-up render instead of queuing a render for every input event.
    let rendering = false;
    let dirty = false;

    async function render() {
        if (rendering) {
            dirty = true;
            return;
        }
        rendering = true;
        try {
            do {
                dirty = false;
                const { xmin, ymin, xmax, ymax } = view;
                const buf = await fut.entry.main(width, height, max_depth, xmin, ymin, xmax, ymax);
                const vals = await buf.values();
                buf.free();

                // 'vals' is an Int32Array of pixels whose bytes are already in the RGBA
                // order that the canvas expects, so we can reinterpret it as bytes and
                // copy it in.
                const colors = new Uint8Array(vals.buffer, vals.byteOffset, vals.length * 4);
                const imgData = ctx.createImageData(width, height);
                imgData.data.set(colors);
                ctx.putImageData(imgData, 0, 0);
            } while (dirty);
        } finally {
            rendering = false;
        }
    }

    function requestRender() {
        render().catch(reportError);
    }

    // Convert a mouse event to canvas pixel coordinates, taking into account
    // that the canvas may be displayed at a different size than its resolution.
    function canvasPos(e) {
        const rect = canvas.getBoundingClientRect();
        return [
            ((e.clientX - rect.left) * width) / rect.width,
            ((e.clientY - rect.top) * height) / rect.height,
        ];
    }

    // Zoom with the mouse wheel, keeping the point under the cursor fixed.
    canvas.addEventListener(
        "wheel",
        (e) => {
            e.preventDefault();
            const [px, py] = canvasPos(e);
            const cx = view.xmin + (px / width) * (view.xmax - view.xmin);
            const cy = view.ymin + (py / height) * (view.ymax - view.ymin);
            // Scrolling down (positive deltaY) zooms out.
            const factor = Math.exp(e.deltaY * 0.002);
            view.xmin = cx + (view.xmin - cx) * factor;
            view.xmax = cx + (view.xmax - cx) * factor;
            view.ymin = cy + (view.ymin - cy) * factor;
            view.ymax = cy + (view.ymax - cy) * factor;
            requestRender();
        },
        { passive: false },
    );

    // Drag the view while the left mouse button is held. Pointer capture keeps
    // the drag going even if the cursor leaves the canvas.
    let drag = null;

    canvas.addEventListener("pointerdown", (e) => {
        if (e.button !== 0) return;
        drag = canvasPos(e);
        canvas.setPointerCapture(e.pointerId);
        canvas.style.cursor = "grabbing";
    });

    canvas.addEventListener("pointermove", (e) => {
        if (drag === null) return;
        const [px, py] = canvasPos(e);
        const dx = ((px - drag[0]) / width) * (view.xmax - view.xmin);
        const dy = ((py - drag[1]) / height) * (view.ymax - view.ymin);
        view.xmin -= dx;
        view.xmax -= dx;
        view.ymin -= dy;
        view.ymax -= dy;
        drag = [px, py];
        requestRender();
    });

    function endDrag(e) {
        if (drag === null) return;
        drag = null;
        canvas.releasePointerCapture(e.pointerId);
        canvas.style.cursor = "grab";
    }
    canvas.addEventListener("pointerup", endDrag);
    canvas.addEventListener("pointercancel", endDrag);

    canvas.style.cursor = "grab";
    canvas.style.touchAction = "none";

    await render();
}

function reportError(e) {
    console.error(e);
    document.getElementById("log").append(`Failed: ${e.message}`);
}

// A module script runs after the document has been parsed, so the canvas exists.
run().catch(reportError);
