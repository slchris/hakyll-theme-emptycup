# blog-hakyll — 静态站点镜像
# public/ 由 CI 里的 `stack build && stack exec site -- build` 生成后拷入
FROM harbor.infra.plz.ac/library/nginx
LABEL maintainer="Chris Su <chris@lesscrowds.org>"

COPY public /usr/share/nginx/html
COPY nginx.conf /etc/nginx/nginx.conf
COPY default.conf /etc/nginx/conf.d/default.conf
