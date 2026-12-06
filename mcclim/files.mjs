import fs from 'node:fs/promises';
import path from 'node:path';
export const root = import.meta.dirname;
export async function mcclimFiles() {
  const files = new Map();
  async function visit(directory, guest) {
    for (const entry of await fs.readdir(directory, {withFileTypes: true})) {
      if (entry.name.startsWith('.') || ['build', 'node_modules'].includes(entry.name)) continue;
      const source = path.join(directory, entry.name), name = `${guest}/${entry.name}`;
      if (entry.isDirectory()) await visit(source, name);
      else if (entry.isFile()) files.set(name, await fs.readFile(source));
    }
  }
  await visit(path.join(root, 'upstream'), '/mcclim');
  const packages = '/mcclim/Silex/system/packages.lisp';
  const source = files.get(packages).toString();
  const anchor = "(packages '(:common-lisp))";
  if (source.split(anchor).length !== 2) throw new Error('McCLIM package port anchor changed.');
  files.set(packages, Buffer.from(source.replace(anchor, "(packages '(:mcclim-streams :common-lisp))")));
  // DELETE and ESCAPE are implementation-specific reader character names.
  // Use their character codes in the browser build without editing upstream.
  for (const [name, bytes] of files) if (name.endsWith('.lisp'))
    files.set(name, Buffer.from(bytes.toString().replace(/#\\delete\b/giu, '#.(code-char 127)')
      .replace(/#\\escape\b/giu, '#.(code-char 27)')
      .replaceAll('(asdf:system-source-directory (asdf:find-system :mcclim))', '#P"/mcclim/"')
      .replaceAll('(asdf:system-source-directory :clim-examples)', '#P"/mcclim/Examples/"')));
  for (const entry of await fs.readdir(path.join(root, 'deps'), {withFileTypes: true}))
    if (entry.isDirectory()) await visit(path.join(root, 'deps', entry.name), `/deps/${entry.name}`);
  await visit(path.join(root, 'compatibility'), '/port/compatibility');
  await visit(path.join(root, 'backend'), '/port/backend');
  const replace = (file, before, after) => {
    const source = files.get(file)?.toString();
    if (!source || source.split(before).length !== 2) throw new Error(`McCLIM port anchor changed: ${file}`);
    files.set(file, Buffer.from(source.replace(before, after)));
  };
  const repaintFile = '/mcclim/Silex/windowing/repaint.lisp';
  const repaintGeometry = '(defun dispatch-repaint-region ';
  replace(repaintFile, repaintGeometry,
    await fs.readFile(path.join(root, 'patches/mirror-translation.lisp'), 'utf8') + '\n' + repaintGeometry);
  replace(repaintFile, `(if (sheet-direct-mirror sheet)
        (dispatch-repaint sheet new-region)`,
    `(if-let ((mirror (sheet-direct-mirror sheet)))
        (unless (mirror-retains-contents-p mirror (sheet-parent sheet)
                                           old-transformation old-region new-transformation new-region)
          (dispatch-repaint sheet new-region))`);
  // The damage test runs inside the existing primary so custom methods
  // participate even when the default primary has nothing to paint.
  const repaintPrimary = '(defmethod repaint-sheet ((sheet basic-sheet) region)\n';
  replace(repaintFile, repaintPrimary,
    await fs.readFile(path.join(root, 'patches/repaint-children.lisp'), 'utf8') + '\n' +
    repaintPrimary + await fs.readFile(path.join(root, 'patches/repaint-damage.lisp'), 'utf8'));
  replace(repaintFile,
    `(loop for child in (reverse (sheet-children sheet))
            unless (sheet-direct-mirror child)
              do (let* ((tr (sheet-transformation child))
                        (cr (untransform-region tr region)))
                   (repaint-sheet child cr)))`, '(repaint-sheet-children sheet region)');
  // Rectangle clipping needs no temporary rectangle sets or band lists.
  // Keep the protocol method and generic edge readers; touching areas are empty.
  replace('/mcclim/Silex/geometry/region-composition.lisp',
    `(defmethod region-intersection ((xr rectangle) (yr rectangle))
  (region-intersection (rectangle->standard-rectangle-set xr)
                       (rectangle->standard-rectangle-set yr)))`,
    `(defmethod region-intersection ((xr rectangle) (yr rectangle))
  (multiple-value-bind (ax1 ay1 ax2 ay2) (rectangle-edges* xr)
    (multiple-value-bind (bx1 by1 bx2 by2) (rectangle-edges* yr)
      (let ((x1 (if (< ax1 bx1) bx1 ax1))
            (y1 (if (< ay1 by1) by1 ay1))
            (x2 (if (< ax2 bx2) ax2 bx2))
            (y2 (if (< ay2 by2) ay2 by2)))
        (cond ((or (>= x1 x2) (>= y1 y2)) +nowhere+)
              ((and (= x1 ax1) (= y1 ay1) (= x2 ax2) (= y2 ay2)) xr)
              ((and (= x1 bx1) (= y1 by1) (= x2 bx2) (= y2 by2)) yr)
              (t (make-rectangle* x1 y1 x2 y2)))))))`);
  const sheets = '/mcclim/Silex/windowing/sheets.lisp';
  const cacheMacro = await fs.readFile(path.join(root, 'patches/device-cache.lisp'), 'utf8');
  replace(sheets, '(defclass basic-sheet ', cacheMacro + '(defclass basic-sheet ');
  for (const [slot, type] of [['device-region', 'region'], ['device-transformation', 'transformation']]) {
    replace(sheets, `(${slot} :type (or null ${type})`, `(${slot} :type (or null cons)`);
    replace(sheets, `(or (slot-value sheet '${slot})
      (setf (slot-value sheet '${slot})
            (call-next-method)))`, `(cached-device-value sheet ${slot})`);
    replace(sheets, `(with-slots (${slot}) sheet
    (setf ${slot} nil))
  (mapc #'%invalidate-cached-${slot}s (sheet-children sheet))`,
      '(setf *device-cache-generation* nil)');
  }
  replace('/mcclim/Toolkits/CLIM/panes/theming.lisp',
    `(defun draw-bordered-rectangle* (medium x1 y1 x2 y2 &rest options)
    (apply #'draw-bordered-polygon
           medium
           (polygon-points (make-rectangle* x1 y1 x2 y2))
           options))`, await fs.readFile(path.join(root, 'patches/rectangle-border.lisp'), 'utf8'));
  // Use CL-WHO's existing once-only constant definitions on MIRICL too.
  for (const file of ['/deps/cl-who/packages.lisp', '/deps/cl-who/specials.lisp'])
    replace(file, '#+(or :clasp :sbcl)', '#+(or :clasp :sbcl :miricl)');
  // Presentation methods often omit unused generic keywords. When the
  // protocol already permits arbitrary keywords, make that explicit in the
  // method too, satisfying CL lambda-list congruence without widening calls.
  replace('/mcclim/Toolkits/CLIM/presentations/presentation-functions.lisp',
    '(setf (nth type-arg-pos method-ll) type-var)',
    `(setf (nth type-arg-pos method-ll) type-var)
          (when (and (member '&key method-ll)
                     (member '&allow-other-keys (lambda-list gf))
                     (not (member '&allow-other-keys method-ll)))
            (let ((aux (member '&aux method-ll)))
              (setq method-ll (append (ldiff method-ll aux) '(&allow-other-keys) aux))))`);
  // Keep the PDF entry point, but defer PDF generation and its dependencies.
  files.set('/mcclim/Backends/PDF/clim-pdf.asd', Buffer.from(`(in-package #:asdf-user)
(defsystem "clim-pdf"
  :depends-on ("mcclim-browser")
  :components ((:file "browser-pdf")))`));
  files.set('/mcclim/Backends/PDF/browser-pdf.lisp', files.get('/port/backend/pdf.lisp'));
  replace('/mcclim/Extensions/render/package.lisp', '#:clim-lisp #:mcclim-truetype)', '#:clim-lisp)');
  files.set('/mcclim/Extensions/render/mcclim-render.asd', Buffer.from(`(in-package #:asdf-user)
(defsystem "mcclim-render"
  :depends-on ("alexandria" "mcclim-browser")
  :serial t
  :components ((:file "package") (:file "types") (:file "utilities") (:file "image")
               (:file "browser-raster")))`));
  files.set('/mcclim/Extensions/render/browser-raster.lisp', files.get('/port/backend/raster.lisp'));
  const looks = files.get('/mcclim/mcclim.asd').toString();
  const looksStart = looks.indexOf('(defsystem "mcclim/looks"');
  const looksEnd = looks.indexOf('(defsystem "mcclim/extensions"', looksStart);
  if (looksStart < 0 || looksEnd < 0) throw new Error('McCLIM looks system anchor changed.');
  files.set('/mcclim/mcclim.asd', Buffer.from(looks.slice(0, looksStart) +
    '(defsystem "mcclim/looks" :depends-on ("mcclim-browser" "mcclim-null"))\n\n' + looks.slice(looksEnd)));
  replace('/mcclim/Extensions/bitmap-formats/mcclim-bitmaps.asd',
    ':depends-on ("clim-core" "opticl")', ':depends-on ("mcclim-browser")');
  replace('/mcclim/Extensions/bitmap-formats/mcclim-bitmaps.asd',
    '(:file "bitmaps" :depends-on ("xpm"))',
    '(:file "browser-bitmaps" :depends-on ("xpm"))');
  files.set('/mcclim/Extensions/bitmap-formats/browser-bitmaps.lisp', files.get('/port/backend/xpm-bitmaps.lisp'));
  replace('/mcclim/Backends/SVG/mcclim-svg.asd',
    '"mcclim-fonts/truetype"\n               "alexandria" "cl-who" "cl-base64" "flexi-streams"',
    '"mcclim-browser"\n               "alexandria" "cl-who"');
  replace('/mcclim/Backends/SVG/svg-backend.lisp', 'mcclim-truetype:ttf-port-mixin',
    'mcclim-browser:browser-font-port');
  replace('/mcclim/Backends/SVG/svg-backend.lisp', 'mcclim-truetype:ttf-medium-mixin',
    'mcclim-browser:browser-font-medium');
  replace('/mcclim/Backends/SVG/svg-backend.lisp',
    `(when preview
              (when (eq preview t)
                (setf preview "xdg-open"))
              (uiop:launch-program (format nil "~a ~a" preview destination)))`,
    '(when preview (mcclim-browser:preview-file destination))');
  // The image examples merge ordinary relative filenames into their resource
  // directory. CL MERGE-PATHNAMES supplies this without retaining UIOP.
  const imageExamples = '/mcclim/Examples/render-image-tests.lisp';
  files.set(imageExamples, Buffer.from(files.get(imageExamples).toString()
    .replaceAll('uiop/pathname:merge-pathnames*', 'merge-pathnames')));
  replace('/mcclim/Backends/SVG/svg-backend.lisp',
    `(defun encode-svg-pattern (pattern &optional (format :jpeg))
  (check-type format (member :png :jpeg))
  (with-output-to-string (stream)
    (format stream "data:image/~(~a~);base64," format)
    (cl-base64:usb8-array-to-base64-stream
     (flexi-streams:with-output-to-sequence (octet-stream)
       (climi::write-bitmap-file pattern octet-stream :format format))
     stream)))`,
    `(defun encode-svg-pattern (pattern &optional (format :jpeg))
  (mcclim-browser:pattern-data-url pattern format))`);
  for (const name of ['bordeaux-threads', 'closer-mop', 'trivial-features', 'trivial-gray-streams', 'trivial-garbage'])
    files.set(`/deps/${name}/${name}.asd`, Buffer.from(`(asdf:defsystem "${name}")`));
  return files;
}
