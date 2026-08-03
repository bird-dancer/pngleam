export function binary_at(data, index) {
    return data.buffer[index];
}

export function unfilter_row(filter_type, row, prior, bpp) {
    let len = row.buffer.length;
    let out = new Uint8Array(len);
    let rb = row.buffer;
    let pb = prior.buffer;

    if (filter_type === 0) {
	for (let i = 0; i < len; i++) out[i] = rb[i];
    } else if (filter_type === 1) {
	for (let i = 0; i < bpp; i++) out[i] = rb[i];
	for (let i = bpp; i < len; i++) out[i] = rb[i] + out[i - bpp];
    } else if (filter_type === 2) {
	for (let i = 0; i < len; i++) out[i] = rb[i] + pb[i];
    } else if (filter_type === 3) {
	for (let i = 0; i < bpp; i++) {
	    out[i] = rb[i] + (pb[i] >> 1);
	}
	for (let i = bpp; i < len; i++) {
	    out[i] = rb[i] + ((out[i - bpp] + pb[i]) >> 1);
	}
    } else if (filter_type === 4) {
	for (let i = 0; i < bpp; i++) {
	    let a = 0, b = pb[i], c = 0;
	    let pa = Math.abs(b - c), pb_val = Math.abs(a - c), pc = Math.abs(a + b - (c << 1));
	    let pr = pa <= pb_val && pa <= pc ? a : (pb_val <= pc ? b : c);
	    out[i] = rb[i] + pr;
	}
	for (let i = bpp; i < len; i++) {
	    let a = out[i - bpp], b = pb[i], c = pb[i - bpp];
	    let pa = Math.abs(b - c), pb_val = Math.abs(a - c), pc = Math.abs(a + b - (c << 1));
	    let pr = pa <= pb_val && pa <= pc ? a : (pb_val <= pc ? b : c);
	    out[i] = rb[i] + pr;
	}
    }

    return new row.constructor(out);
}
