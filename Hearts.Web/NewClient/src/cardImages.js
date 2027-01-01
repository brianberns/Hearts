// Address of each card image, by file name without extension (e.g. "QS" or "Back").
const modules = import.meta.glob(
    "../../Client/src/assets/card_images/*.svg",
    { eager: true, query: "?url", import: "default" });

const images = Object.fromEntries(
    Object.entries(modules).map(([path, url]) =>
        [path.split("/").pop().replace(".svg", ""), url]));

export function cardImage(name) {
    const image = images[name];
    if (!image) throw new Error(`No image for card ${name}`);
    return image;
}
