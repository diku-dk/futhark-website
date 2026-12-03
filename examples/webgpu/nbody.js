// The compiled Futhark program is an ES module that exports FutharkContext.
import { FutharkContext } from "./build/nbody.mjs";

// Generate a random cloud of bodies around the origin, each represented as a
// seven-element array.
function randomBodies(n, radius) {
    const data = new Float32Array(n * 7);
    for (let i = 0; i < n; i++) {
        const angle = Math.random() * 2 * Math.PI;
        const z_angle = Math.random() * 2 * Math.PI;
        const length = Math.random() * radius;
        data[i * 7 + 0] = Math.cos(angle) * length;
        data[i * 7 + 1] = Math.sin(angle) * length;
        data[i * 7 + 2] = Math.sin(z_angle) * length;
        // Masses must be in (0,1], as that is what the renderer assumes.
        data[i * 7 + 3] = Math.random();
    }
    return data;
}

async function run() {
    const fut = new FutharkContext();
    await fut.init();

    const canvas = document.getElementById("canvas");
    const ctx = canvas.getContext("2d");

    const width = canvas.width;
    const height = canvas.height;

    // The rotation of space around the x and y axes, and the half-size of the
    // visible region, centred on the origin. The animation loop reads the view
    // every frame, so modifying this value modifies the result.
    const view = {
        rot_x: 0,
        rot_y: 0,
        half_width: width / 2,
        half_height: height / 2,
    };

    // Convert a mouse event to canvas pixel coordinates, taking into account
    // that the canvas may be displayed at a different size than its resolution.
    function canvasPos(e) {
        const rect = canvas.getBoundingClientRect();
        return [
            ((e.clientX - rect.left) * width) / rect.width,
            ((e.clientY - rect.top) * height) / rect.height,
        ];
    }

    // Zoom into the centre of the view with the mouse wheel.
    canvas.addEventListener(
        "wheel",
        (e) => {
            e.preventDefault();
            // Scrolling down (positive deltaY) zooms out.
            const factor = Math.exp(e.deltaY * 0.002);
            view.half_width *= factor;
            view.half_height *= factor;
        },
        { passive: false },
    );

    // Rotate while the left mouse button is held.
    const radians_per_pixel = 0.01;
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
        view.rot_x += (px - drag[0]) * radians_per_pixel;
        view.rot_y += (py - drag[1]) * radians_per_pixel;
        drag = [px, py];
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

    async function newBodies(n) {
        const radius = Math.min(width, height);
        const data = await fut.f32_2d.from_data(randomBodies(n, radius), n, 7);
        try {
            return await fut.entry.mk_bodies(data);
        } finally {
            data.free();
        }
    }

    // Clicking the button restarts the simulation.
    const numBodiesInput = document.getElementById("num-bodies");
    let restart = null;

    document.getElementById("config").addEventListener("submit", (e) => {
        e.preventDefault();
        const n = Number(numBodiesInput.value);
        if (Number.isInteger(n) && n > 0) {
            restart = n;
        }
    });

    // The time step is read from the slider every frame.
    const timeStepInput = document.getElementById("time-step");
    const timeStepOutput = document.getElementById("time-step-value");
    function showTimeStep() {
        timeStepOutput.value = Number(timeStepInput.value).toFixed(1);
    }
    timeStepInput.addEventListener("input", showTimeStep);
    showTimeStep();

    let bodies = await newBodies(Number(numBodiesInput.value) || 1000);

    const imgData = ctx.createImageData(width, height);

    async function frame() {
        if (restart !== null) {
            const n = restart;
            restart = null;
            bodies.free();
            bodies = await newBodies(n);
        }

        const time_step = Number(timeStepInput.value);
        const new_bodies = await fut.entry.step(time_step, bodies);
        bodies.free();
        bodies = new_bodies;

        const { rot_x, rot_y, half_width, half_height } = view;
        const buf = await fut.entry.render(
            bodies,
            height,
            width,
            -half_width,
            -half_height,
            half_width,
            half_height,
            rot_x,
            rot_y,
        );
        const vals = await buf.values();
        buf.free();

        // 'vals' is a Uint32Array of pixels whose bytes are already in the RGBA
        // order that the canvas expects, so we can reinterpret it as bytes and copy
        // it in.
        imgData.data.set(new Uint8Array(vals.buffer, vals.byteOffset, vals.length * 4));
        ctx.putImageData(imgData, 0, 0);

        requestAnimationFrame(() => frame().catch(reportError));
    }

    await frame();
}

function reportError(e) {
    console.error(e);
    document.getElementById("log").append(`Failed: ${e.message}`);
}

// A module script runs after the document has been parsed, so the canvas exists.
run().catch(reportError);
