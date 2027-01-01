import { withMermaid } from 'vitepress-plugin-mermaid'
import apiSidebar from '../api/_sidebar.json'

// one sidebar, in reading order, for the guide and the manual: prev/next links walk the whole documentation
const docs = [
  {
    text: 'Start here',
    items: [
      { text: 'About',        link: '/guide/' },
      { text: 'Installation', link: '/guide/install' },
      { text: 'Gallery',      link: '/guide/gallery' },
      { text: 'License',      link: '/guide/license' },
    ],
  },
  {
    text: 'Fonts, LaTeX and math',
    items: [
      { text: 'Fonts',                   link: '/guide/fonts' },
      { text: 'TeX math in labels',      link: '/guide/math' },
      { text: 'LaTeX labels (cairolatex)', link: '/guide/latex' },
    ],
  },
  {
    text: 'Tutorials',
    items: [
      { text: 'Overview', link: '/tutorial/' },
    ],
  },
  {
    text: '1. First plots',
    collapsed: false,
    items: [
      { text: 'A first plot',                 link: '/tutorial/01-first-plots/01-a-first-plot' },
      { text: 'Styles and the key',           link: '/tutorial/01-first-plots/02-styles' },
      { text: 'Axes',                         link: '/tutorial/01-first-plots/03-axes' },
      { text: 'From the log, with a script',  link: '/tutorial/01-first-plots/04-scripts' },
      { text: 'CSV and expressions',          link: '/tutorial/01-first-plots/05-data' },
      { text: 'Two axes and a model',         link: '/tutorial/01-first-plots/06-two-axes' },
    ],
  },
  {
    text: '2. Live monitoring',
    collapsed: true,
    items: [
      { text: 'A dashboard',          link: '/tutorial/02-live-monitoring/01-a-dashboard' },
      { text: 'Watching the run',     link: '/tutorial/02-live-monitoring/02-watching-the-run' },
      { text: 'Readouts',             link: '/tutorial/02-live-monitoring/03-readouts' },
      { text: 'In the terminal',      link: '/tutorial/02-live-monitoring/04-in-the-terminal' },
      { text: 'Numbers on the plot',  link: '/tutorial/02-live-monitoring/05-numbers-on-the-plot' },
    ],
  },
  {
    text: '3. Papers and reports',
    collapsed: true,
    items: [
      { text: 'A first PDF',              link: '/tutorial/03-papers-and-reports/01-a-first-pdf' },
      { text: 'Fonts that travel',        link: '/tutorial/03-papers-and-reports/02-fonts-that-travel' },
      { text: 'Sizes and the paper theme', link: '/tutorial/03-papers-and-reports/03-sizes-and-the-paper-theme' },
      { text: 'Multi-panel figures',      link: '/tutorial/03-papers-and-reports/04-multi-panel-figures' },
      { text: 'The paper',                link: '/tutorial/03-papers-and-reports/05-the-paper' },
      { text: 'Labels set by LaTeX',      link: '/tutorial/03-papers-and-reports/06-labels-set-by-latex' },
      { text: 'Math in labels',           link: '/tutorial/03-papers-and-reports/07-math-in-labels' },
      { text: 'A figure in a report',     link: '/tutorial/03-papers-and-reports/08-a-figure-in-a-report' },
      { text: 'Tables',                   link: '/tutorial/03-papers-and-reports/09-tables' },
      { text: 'The report',               link: '/tutorial/03-papers-and-reports/10-the-report' },
      { text: 'Print and web',            link: '/tutorial/03-papers-and-reports/11-print-and-web' },
      { text: 'LaTeX reports',            link: '/tutorial/03-papers-and-reports/12-latex-reports' },
    ],
  },
  {
    text: '4. From gnuplot',
    collapsed: true,
    items: [
      { text: 'Running a script',            link: '/tutorial/04-from-gnuplot/01-running-a-script' },
      { text: 'Terminals and outputs',       link: '/tutorial/04-from-gnuplot/02-terminals' },
      { text: 'What foresight adds',         link: '/tutorial/04-from-gnuplot/03-extensions' },
      { text: 'What foresight does not do',  link: '/tutorial/04-from-gnuplot/04-not-supported' },
      { text: 'Checking against gnuplot',    link: '/tutorial/04-from-gnuplot/05-checking' },
    ],
  },
  {
    text: '5. Surfaces and splot',
    collapsed: true,
    items: [
      { text: 'A field as an image',         link: '/tutorial/05-surfaces-and-splot/01-a-field-as-an-image' },
      { text: 'Contours',                    link: '/tutorial/05-surfaces-and-splot/02-contours' },
      { text: 'A surface',                   link: '/tutorial/05-surfaces-and-splot/03-a-surface' },
      { text: 'Colored and lit surfaces',    link: '/tutorial/05-surfaces-and-splot/04-pm3d' },
      { text: 'Vector fields',               link: '/tutorial/05-surfaces-and-splot/05-vectors' },
      { text: 'Voxels and isosurfaces',      link: '/tutorial/05-surfaces-and-splot/06-voxels' },
      { text: 'Turning views',               link: '/tutorial/05-surfaces-and-splot/07-turning-views' },
      { text: 'The fields of a simulation',  link: '/tutorial/05-surfaces-and-splot/08-simulation-fields' },
    ],
  },
  {
    text: '6. 2D CFD & optical flow',
    collapsed: true,
    items: [
      { text: 'Loading AMR, VTK & curvilinear meshes', link: '/tutorial/06-cfd-2d-optical/01-loading-meshes' },
      { text: 'Derived fields & vortex criteria',      link: '/tutorial/06-cfd-2d-optical/02-derived-fields-and-vortices' },
      { text: 'Optical flow diagnostics',              link: '/tutorial/06-cfd-2d-optical/03-optical-flow' },
      { text: '2D Fast-LIC, streamlines & plates',     link: '/tutorial/06-cfd-2d-optical/04-streamlines-and-plates' },
      { text: 'Curved-ray optics & synthetic BOS',     link: '/tutorial/06-cfd-2d-optical/05-curved-ray-and-bos' },
    ],
  },
  {
    text: '7. Unstructured meshes',
    collapsed: true,
    items: [
      { text: 'Reading .vtu, .pvtu & .vtkhdf',         link: '/tutorial/07-unstructured-meshes/01-reading-vtu-vtkhdf' },
      { text: 'Slicing, probes & nodal gradients',     link: '/tutorial/07-unstructured-meshes/02-slicing-and-gradients' },
      { text: 'Marching Tetrahedra & 3D rendering',    link: '/tutorial/07-unstructured-meshes/03-isosurfaces-and-3d' },
    ],
  },
  {
    text: '8. 3D CFD & headless rendering',
    collapsed: true,
    items: [
      { text: 'Isosurfaces, edges, clip & glyphs',     link: '/tutorial/08-cfd-3d-rendering/01-isosurfaces-and-streamtubes' },
      { text: 'Slices, STL, shadows, oil-flow & HUD',  link: '/tutorial/08-cfd-3d-rendering/02-slices-and-composite-scenes' },
      { text: 'Direct 3D volume raycasting',           link: '/tutorial/08-cfd-3d-rendering/03-volume-raycasting' },
      { text: 'Declarative scene { ... } DSL',         link: '/tutorial/08-cfd-3d-rendering/04-declarative-scene-dsl' },
      { text: 'Interactive zero-CDN WebGL 3D HTML',    link: '/tutorial/08-cfd-3d-rendering/05-interactive-3d-html' },
    ],
  },
  {
    text: '9. Batch, OpenMP & MPI HPC',
    collapsed: true,
    items: [
      { text: '360° camera orbits, GIF & APNG',        link: '/tutorial/09-batch-hpc/01-camera-orbits' },
      { text: 'Transient checkpoints & SWMR',          link: '/tutorial/09-batch-hpc/02-transient-checkpoints' },
      { text: 'OpenMP & MPI cluster batch runs',       link: '/tutorial/09-batch-hpc/03-openmp-and-mpi' },
      { text: 'In-situ solver bridge (GPU & MPI)',     link: '/tutorial/09-batch-hpc/04-in-situ-solver-bridge' },
      { text: 'Temporal stats, Welch PSD & POD',       link: '/tutorial/09-batch-hpc/05-temporal-stats-psd-and-pod' },
    ],
  },
  {
    text: 'Recipes',
    items: [
      { text: 'Cookbook', link: '/tutorial/cookbook' },
    ],
  },
  {
    text: 'Reference',
    items: [
      { text: 'Feature map',        link: '/guide/features' },
      { text: 'Fortran Library',    link: '/guide/library' },
      { text: 'Command Line',       link: '/guide/cli' },
      {
        text: 'gnuplot Subset',
        link: '/guide/gnuplot-subset',
        collapsed: true,
        items: [
          { text: 'Commands and settings',   link: '/guide/gnuplot/commands' },
          { text: 'Plot items',              link: '/guide/gnuplot/plot-items' },
          { text: 'Data',                    link: '/guide/gnuplot/data' },
          { text: 'Styles',                  link: '/guide/gnuplot/styles' },
          { text: 'Axes, ticks and layout',  link: '/guide/gnuplot/axes' },
          { text: 'Text and fonts',          link: '/guide/gnuplot/text' },
          { text: 'Images, palettes and 3D', link: '/guide/gnuplot/3d' },
          { text: 'Scripting',               link: '/guide/gnuplot/scripting' },
        ],
      },
      { text: 'Data Files',         link: '/guide/data-files' },
      { text: 'CFD Fields',         link: '/guide/mesh' },
      { text: 'Optical Flow Visualization', link: '/guide/optical' },
      { text: '3D CFD & Rendering', link: '/guide/cfd-3d' },
      { text: 'Scene DSL Reference', link: '/guide/scene-dsl' },
      { text: 'Animations & Batch', link: '/guide/animations' },
      { text: 'Interactive Viewer', link: '/guide/viewer' },
      { text: 'Live Monitoring',    link: '/guide/monitoring' },
      { text: 'Output Formats',     link: '/guide/output-formats' },
      { text: 'Architecture',       link: '/guide/architecture' },
    ],
  },
  {
    text: 'Project',
    items: [
      { text: 'Comparison',    link: '/guide/comparison' },
      { text: 'API Reference', link: '/guide/api-reference' },
      { text: 'Contributing',  link: '/guide/contributing' },
      { text: 'Changelog',     link: '/guide/changelog' },
    ],
  },
]

export default withMermaid({
  title: 'foresight',
  description: 'Scientific plotting and headless CFD-HPC post-processing in pure Fortran',
  base: '/foresight/',
  // VitePress does not add the base to head hrefs, so they carry /foresight/ explicitly
  head: [
    ['link', { rel: 'icon', type: 'image/svg+xml', href: '/foresight/favicon.svg', media: '(prefers-color-scheme: light)' }],
    ['link', { rel: 'icon', type: 'image/svg+xml', href: '/foresight/favicon-dark.svg', media: '(prefers-color-scheme: dark)' }],
    ['link', { rel: 'icon', type: 'image/png', sizes: '32x32', href: '/foresight/favicon-32.png' }],
    ['link', { rel: 'icon', type: 'image/png', sizes: '16x16', href: '/foresight/favicon-16.png' }],
    ['link', { rel: 'apple-touch-icon', sizes: '180x180', href: '/foresight/apple-touch-icon.png' }],
    ['meta', { name: 'theme-color', content: '#f3ede1', media: '(prefers-color-scheme: light)' }],
    ['meta', { name: 'theme-color', content: '#130d0f', media: '(prefers-color-scheme: dark)' }],
  ],
  // the Open Graph card: the preview social sites and chats show for a link to these pages; the image,
  // docs/public/og.png, is made by scripts/og_card.py (and is also the GitHub social preview)
  transformHead({ pageData, siteData }) {
    const site = `https://szaghi.github.io${siteData.base}`
    const page = pageData.relativePath.replace(/(^|\/)index\.md$/, '$1').replace(/\.md$/, '.html')
    const title = pageData.title && pageData.title !== siteData.title ? `${pageData.title} | ${siteData.title}` : siteData.title
    return [
      ['meta', { property: 'og:type', content: 'website' }],
      ['meta', { property: 'og:site_name', content: siteData.title }],
      ['meta', { property: 'og:title', content: title }],
      ['meta', { property: 'og:description', content: pageData.description || siteData.description }],
      ['meta', { property: 'og:url', content: site + page }],
      ['meta', { property: 'og:image', content: `${site}og.png` }],
      ['meta', { property: 'og:image:width', content: '1280' }],
      ['meta', { property: 'og:image:height', content: '640' }],
      ['meta', { property: 'og:image:alt', content: `${siteData.title}: ${siteData.description}` }],
      ['meta', { name: 'twitter:card', content: 'summary_large_image' }],
    ]
  },
  // ford.md is the formal project file, not a page
  srcExclude: ['ford.md'],

  markdown: {
    math: true,
    languages: ['fortran-free-form', 'fortran-fixed-form'],
    languageAlias: {
      fortran: 'fortran-free-form',
      f90: 'fortran-free-form',
      f03: 'fortran-free-form',
      f08: 'fortran-free-form',
      gp: 'gnuplot',
    },
  },

  themeConfig: {
    logo: { light: '/logo-nav.svg', dark: '/logo-nav-dark.svg', alt: 'FORESIGHT' },
    siteTitle: 'FORESIGHT',
    nav: [
      { text: 'Home', link: '/' },
      { text: 'Start here', link: '/guide/', activeMatch: '^/guide/(index|install|license|fonts|math|latex)?$' },
      { text: 'Gallery', link: '/guide/gallery', activeMatch: '^/guide/gallery' },
      { text: 'Tutorials', link: '/tutorial/', activeMatch: '^/tutorial/(index|0[1-9]-)?$|^/tutorial/0[1-9]-' },
      { text: 'Cookbook', link: '/tutorial/cookbook', activeMatch: '^/tutorial/cookbook' },
      {
        text: 'Reference',
        link: '/guide/features',
        activeMatch: '^/guide/(features|library|cli|gnuplot-subset|gnuplot/|data-files|mesh|optical|cfd-3d|animations|viewer|monitoring|output-formats|architecture)',
      },
      { text: 'API', link: '/api/' },
      {
        text: 'Project',
        items: [
          { text: 'Comparison',   link: '/guide/comparison' },
          { text: 'Contributing', link: '/guide/contributing' },
          { text: 'Changelog',    link: '/guide/changelog' },
        ],
      },
    ],

    sidebar: {
      '/guide/': docs,
      '/tutorial/': docs,
      '/api/': [
        {
          text: 'API Reference',
          items: [
            { text: 'Overview', link: '/api/' },
          ],
        },
        ...apiSidebar,
      ],
    },

    socialLinks: [
      { icon: 'github', link: 'https://github.com/szaghi/foresight' },
    ],

    search: {
      provider: 'local',
    },

    outline: [2, 3],

    footer: {
      message: 'foresight is available under your choice of license: GPL-3.0-or-later, BSD-2-Clause, BSD-3-Clause or MIT (<a href="/foresight/guide/license">License</a>).',
      copyright: '© <a href="https://github.com/szaghi">Stefano Zaghi</a>',
    },
  },

  mermaid: {},

  vite: {
    // Build with an explicit modern JS target so the docs compile regardless of
    // which mermaid/vitepress/esbuild versions npm resolves. Vite's default
    // es2020 target forces esbuild to down-level modern syntax (e.g. the
    // destructuring mermaid 11.16+ emits), which it refuses to do and the build
    // dies. es2022 needs no lowering and is within VitePress's browser floor.
    build: {
      target: 'es2022',
    },
  },
})
