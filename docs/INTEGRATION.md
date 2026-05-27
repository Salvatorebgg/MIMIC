# 网站接入说明

## 独立运行

```powershell
Rscript scripts/run_shiny.R 3842 127.0.0.1
```

## iframe 嵌入

```html
<iframe src="http://127.0.0.1:3842" width="100%" height="900" frameborder="0"></iframe>
```

## 反向代理（Nginx）

```nginx
location /mimic/ {
    proxy_pass http://127.0.0.1:3842/;
    proxy_http_version 1.1;
    proxy_set_header Upgrade $http_upgrade;
    proxy_set_header Connection "upgrade";
}
```

## 注意事项

- 数据仅处理用户本地文件，不上传至服务器。
- MIMIC 数据使用需遵守 PhysioNet 数据使用协议和机构伦理要求。
- 大文件上传请调整 `shiny.maxRequestSize`。
