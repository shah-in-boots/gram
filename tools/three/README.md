`inst/htmlwidgets/lib/three/three-gram.min.js` holds the parts of three.js
(MIT licence) that the 3D map uses. To build it again, in a scratch folder:

    npm install three@0.188.0 esbuild@0.28.2
    npx esbuild entry.js --bundle --minify --format=iife --global-name=GRAM3 \
      --legal-comments=none --outfile=three-gram.min.js
