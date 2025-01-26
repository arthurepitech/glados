# The web demo as an image that holds only its files, no runtime: the server's deployer copies
# /site into its static file server after checking the image's signature. Context: web/.
FROM scratch
COPY dist/ /site/
