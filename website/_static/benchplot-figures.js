(() => {
    const gallery = document.querySelector(".benchplot-figures");
    if (!gallery) return;

    const viewport = gallery.querySelector(".benchplot-figures__viewport");
    const list = gallery.querySelector(".benchplot-figures__list");
    const reducedMotion = window.matchMedia("(prefers-reduced-motion: reduce)");
    const pixelsPerSecond = 36;
    let repeat;
    let loopWidth = 0;
    let inView = false;
    let hovering = false;
    let touching = false;
    let touchResume = 0;
    let frame = 0;
    let lastTime;
    let position;

    function advance(time) {
        if (lastTime !== undefined) {
            const elapsed = Math.min(time - lastTime, 50);
            position = (position + elapsed * pixelsPerSecond / 1000) % loopWidth;
            viewport.scrollLeft = position;
        }
        lastTime = time;
        frame = requestAnimationFrame(advance);
    }

    function updatePlayback() {
        const canPlay = repeat && inView && !touching && !hovering && !document.hidden
            && !viewport.contains(document.activeElement);
        if (canPlay && !frame) {
            position = viewport.scrollLeft % loopWidth;
            frame = requestAnimationFrame(advance);
        } else if (!canPlay && frame) {
            cancelAnimationFrame(frame);
            frame = 0;
            lastTime = undefined;
        }
    }

    function updateLayout() {
        loopWidth = list.getBoundingClientRect().width;
        const needsRepeat = !reducedMotion.matches && loopWidth > viewport.clientWidth;
        if (needsRepeat && !repeat) {
            // The repeated figures bridge the seam without adding tab stops.
            repeat = list.cloneNode(true);
            repeat.setAttribute("aria-hidden", "true");
            for (const link of repeat.querySelectorAll("a")) link.tabIndex = -1;
            list.after(repeat);
        } else if (!needsRepeat && repeat) {
            const offset = viewport.scrollLeft % loopWidth;
            repeat.remove();
            repeat = undefined;
            viewport.scrollLeft = offset;
        }
        updatePlayback();
    }

    function resumeAfterTouch() {
        clearTimeout(touchResume);
        touchResume = setTimeout(() => {
            touchResume = 0;
            touching = false;
            updatePlayback();
        }, 350);
    }

    viewport.addEventListener("pointerenter", (event) => {
        if (event.pointerType === "touch") return;
        hovering = true;
        updatePlayback();
    });
    viewport.addEventListener("pointerleave", () => {
        hovering = false;
        updatePlayback();
    });
    viewport.addEventListener("pointerdown", (event) => {
        if (event.pointerType !== "touch") return;
        clearTimeout(touchResume);
        touchResume = 0;
        touching = true;
        updatePlayback();
    });
    for (const type of ["pointerup", "pointercancel"]) {
        viewport.addEventListener(type, (event) => {
            if (event.pointerType === "touch" && touching) resumeAfterTouch();
        });
    }
    viewport.addEventListener("scroll", () => {
        if (touchResume) resumeAfterTouch();
    }, { passive: true });
    viewport.addEventListener("focusin", updatePlayback);
    viewport.addEventListener("focusout", () => queueMicrotask(updatePlayback));
    document.addEventListener("visibilitychange", updatePlayback);
    reducedMotion.addEventListener("change", updateLayout);
    new ResizeObserver(updateLayout).observe(viewport);
    new IntersectionObserver(([entry]) => {
        inView = entry.isIntersecting;
        updatePlayback();
    }).observe(viewport);
    updateLayout();
})();
