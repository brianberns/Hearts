var path = require("path");
var webpack = require("webpack");

module.exports = {
    mode: "development",
    entry: "./src/App.fs.js",
    output: {
        path: path.join(__dirname, "./public"),
        filename: "bundle.js",
    },
    devServer: {
        static: "./public",
        port: 8081,
        proxy: [
            {
                context: ['/Hearts/IHeartsApi/**'],
                target: "http://127.0.0.1:5000/",
                changeOrigin: true
            }
        ]
    },
    plugins: [
        new webpack.ProvidePlugin({ $: ["jquery", "default"] })   // jQuery 4 no longer creates a global $
    ],
    module: {
        rules: [
            {
                test: /\.css$/i,
                use: ['style-loader', 'css-loader'],
            },
            {
                test: /\.(png|svg|jpg|jpeg|gif)$/i,
                type: 'asset/resource',
            }
        ]
    }
}
