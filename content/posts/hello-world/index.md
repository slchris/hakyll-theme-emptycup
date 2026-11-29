---
title: "Hello, Hakyll 主题示例"
date: 2024-06-01T10:00:00+08:00
lastmod: 2024-06-15T12:00:00+08:00
description: "EmptyCup Hakyll 主题的示例文章，展示 Markdown、代码高亮、提示块、mermaid、表格与目录等能力。"
tags: ["示例", "Hakyll"]
categories: ["示例"]
series: ["快速开始"]
---

这是 **EmptyCup** 主题的示例文章。下面演示各种常见书写元素。

## 代码高亮

支持带语言标注的代码块：

```haskell
main :: IO ()
main = putStrLn "Hello, Hakyll!"
```

## 提示块

用 Org 风格的 `#+BEGIN_NOTE` 或在 Markdown 里使用引用，会渲染成提示框：

> 这是一段引用/提示文字。

## 列表

- 第一项
- 第二项
- 第三项

## 表格

| 功能 | 说明 |
| --- | --- |
| 双语 | 中英文站点 |
| TOC | 自动目录 |
| mermaid | 流程图 |

## 流程图

```mermaid
graph LR
  A[写作] --> B[构建]
  B --> C[部署]
```

## 更多

这是最后一个章节，用来验证右侧目录的滚动高亮。
