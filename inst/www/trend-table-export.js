(function () {
  function reportExportError(message) {
    if (window.Shiny) {
      Shiny.setInputValue("trend_table_export_error", message, { priority: "event" });
    } else {
      console.error(message);
    }
  }

  function drawTable(context, table, captureRect) {
    var rows = table.rows;
    for (var rowIndex = 0; rowIndex < rows.length; rowIndex++) {
      var cells = rows[rowIndex].cells;
      for (var cellIndex = 0; cellIndex < cells.length; cellIndex++) {
        var cell = cells[cellIndex];
        var rect = cell.getBoundingClientRect();
        var style = window.getComputedStyle(cell);
        var x = rect.left - captureRect.left;
        var y = rect.top - captureRect.top;
        var width = rect.width;
        var height = rect.height;
        var background = style.backgroundColor;
        var text = (cell.innerText || cell.textContent || "").replace(/\s+/g, " ").trim();

        if (background && background !== "rgba(0, 0, 0, 0)") {
          context.fillStyle = background;
          context.fillRect(x, y, width, height);
        }

        context.strokeStyle = "#000066";
        context.lineWidth = 1;
        context.strokeRect(x + 0.5, y + 0.5, Math.max(0, width - 1), Math.max(0, height - 1));

        if (text) {
          context.save();
          context.beginPath();
          context.rect(x + 2, y + 1, Math.max(0, width - 4), Math.max(0, height - 2));
          context.clip();
          context.fillStyle = style.color || "#222";
          context.font = style.font || "14px Arial";
          context.textBaseline = "middle";
          context.textAlign = style.textAlign === "center" ? "center" :
            (style.textAlign === "right" ? "right" : "left");
          var padding = parseFloat(style.paddingLeft) || 4;
          var textX = context.textAlign === "center" ? x + width / 2 :
            (context.textAlign === "right" ? x + width - padding : x + padding);
          context.fillText(text, textX, y + height / 2);
          context.restore();
        }
      }
    }
  }

  function drawHeadings(context, root, captureRect) {
    var headings = root.querySelectorAll("h4");
    for (var i = 0; i < headings.length; i++) {
      var heading = headings[i];
      var rect = heading.getBoundingClientRect();
      var style = window.getComputedStyle(heading);
      var text = (heading.innerText || heading.textContent || "").trim();
      if (!text) continue;

      context.fillStyle = style.color || "#222";
      context.font = style.font || "bold 16px Arial";
      context.textBaseline = "middle";
      context.textAlign = style.textAlign || "left";
      var x = rect.left - captureRect.left;
      if (context.textAlign === "center") x += rect.width / 2;
      else if (context.textAlign === "right") x += rect.width;
      context.fillText(text, x, rect.top - captureRect.top + rect.height / 2);
    }
  }

  function prepareCopy(source, width) {
    var copy = source.cloneNode(true);
    copy.removeAttribute("id");
    copy.querySelectorAll("style").forEach(function (style) {
      style.remove();
    });
    copy.style.position = "static";
    copy.style.top = "auto";
    copy.style.right = "auto";
    copy.style.bottom = "auto";
    copy.style.left = "auto";
    copy.style.width = width + "px";
    copy.style.maxWidth = "none";
    copy.style.height = "auto";
    copy.style.maxHeight = "none";
    copy.style.margin = "0";
    copy.style.opacity = "1";
    copy.style.overflow = "visible";
    copy.style.transform = "none";
    copy.querySelectorAll("td, th").forEach(function (cell) {
      cell.style.position = "static";
      cell.style.top = "auto";
      cell.style.left = "auto";
    });
    return copy;
  }

  function renderImage(copy) {
    var capture = document.createElement("div");
    capture.style.cssText = [
      "position:fixed",
      "left:-100000px",
      "top:0",
      "display:inline-flex",
      "flex-direction:column",
      "align-items:flex-start",
      "gap:16px",
      "padding:24px",
      "background:#fff",
      "color:#222",
      "z-index:-1",
      "width:max-content"
    ].join(";");

    capture.appendChild(copy);
    document.body.appendChild(capture);

    try {
      var captureRect = capture.getBoundingClientRect();
      var width = Math.ceil(capture.scrollWidth);
      var height = Math.ceil(capture.scrollHeight);
      var scale = 2;
      if (width <= 0 || height <= 0 || !isFinite(width * height)) {
        throw new Error("The trend table image has invalid dimensions.");
      }
      if (width * scale > 16000 || height * scale > 16000 ||
          width * height * scale * scale > 100000000) {
        throw new Error("The image is too large. Reduce Wells per image or select fewer substances.");
      }
      var canvas = document.createElement("canvas");
      canvas.width = Math.ceil(width * scale);
      canvas.height = Math.ceil(height * scale);
      var context = canvas.getContext("2d");
      if (!context || width === 0 || height === 0) {
        throw new Error("The trend table image has invalid dimensions.");
      }
      context.scale(scale, scale);
      context.fillStyle = "#ffffff";
      context.fillRect(0, 0, width, height);

      drawHeadings(context, copy, captureRect);
      var tables = copy.querySelectorAll("table");
      for (var i = 0; i < tables.length; i++) {
        drawTable(context, tables[i], captureRect);
      }

      return new Promise(function (resolve, reject) {
        canvas.toBlob(function (blob) {
          if (blob) resolve(blob);
          else reject(new Error("The browser could not encode the PNG."));
        }, "image/png");
      });
    } finally {
      if (capture.parentNode) capture.parentNode.removeChild(capture);
    }
  }

  function downloadBlob(blob, fileName) {
    var url = URL.createObjectURL(blob);
    var link = document.createElement("a");
    link.download = fileName;
    link.href = url;
    document.body.appendChild(link);
    link.click();
    document.body.removeChild(link);
    setTimeout(function () { URL.revokeObjectURL(url); }, 60000);
  }

  // PNGs are already compressed, so ZIP entries can be stored without recompression.
  function createZip(files) {
    var parts = [];
    var directory = [];
    var offset = 0;
    files.forEach(function (file) {
      var name = new TextEncoder().encode(file.name);
      var bytes = file.bytes;
      var crc = 0xffffffff;
      for (var i = 0; i < bytes.length; i++) {
        crc ^= bytes[i];
        for (var bit = 0; bit < 8; bit++) {
          crc = (crc >>> 1) ^ ((crc & 1) ? 0xedb88320 : 0);
        }
      }
      crc = (crc ^ 0xffffffff) >>> 0;
      var header = new Uint8Array(30 + name.length);
      var view = new DataView(header.buffer);
      view.setUint32(0, 0x04034b50, true);
      view.setUint16(4, 20, true);
      view.setUint16(12, 33, true);
      view.setUint32(14, crc, true);
      view.setUint32(18, bytes.length, true);
      view.setUint32(22, bytes.length, true);
      view.setUint16(26, name.length, true);
      header.set(name, 30);

      var entry = new Uint8Array(46 + name.length);
      var entryView = new DataView(entry.buffer);
      entryView.setUint32(0, 0x02014b50, true);
      entryView.setUint16(4, 20, true);
      entry.set(header.subarray(4, 30), 6);
      entryView.setUint32(42, offset, true);
      entry.set(name, 46);
      parts.push(header, bytes);
      directory.push(entry);
      offset += header.length + bytes.length;
    });
    var directorySize = directory.reduce(function (size, entry) {
      return size + entry.length;
    }, 0);
    if (files.length > 65535 || offset + directorySize + 22 > 0xffffffff) {
      throw new Error("The ZIP is too large. Export fewer substances or wells at a time.");
    }
    var end = new Uint8Array(22);
    var endView = new DataView(end.buffer);
    endView.setUint32(0, 0x06054b50, true);
    endView.setUint16(8, files.length, true);
    endView.setUint16(10, files.length, true);
    endView.setUint32(12, directorySize, true);
    endView.setUint32(16, offset, true);
    return new Blob(parts.concat(directory, [end]), { type: "application/zip" });
  }

  async function exportTrendElement(button, elementId, fileName, wellsPerImage) {
    button.disabled = true;
    try {
      var source = document.getElementById(elementId);
      if (!source || !source.querySelector("table")) {
        throw new Error("The requested trend table or legend is not available yet.");
      }
      if (wellsPerImage !== undefined &&
          (!Number.isSafeInteger(wellsPerImage) || wellsPerImage < 1)) {
        throw new Error("Wells per image must be a positive whole number.");
      }
      var template = prepareCopy(
        source,
        Math.max(source.scrollWidth, Math.ceil(source.getBoundingClientRect().width))
      );
      if (wellsPerImage === undefined) {
        downloadBlob(await renderImage(template), fileName);
        return;
      }

      var bodies = Array.from(template.querySelector("table").tBodies);
      var rows = [];
      bodies.forEach(function (body) {
        Array.from(body.rows).forEach(function (row) {
          rows.push({ row: row, bodyIndex: bodies.indexOf(body) });
          body.removeChild(row);
        });
      });
      if (rows.length === 0) throw new Error("There are no wells to export.");
      var pageCount = Math.ceil(rows.length / wellsPerImage);
      var digits = Math.max(3, String(pageCount).length);
      var files = [];
      for (var pageIndex = 0; pageIndex < pageCount; pageIndex++) {
        var copy = template.cloneNode(true);
        var pageBodies = copy.querySelector("table").tBodies;
        var start = pageIndex * wellsPerImage;
        rows.slice(start, start + wellsPerImage).forEach(function (item) {
          pageBodies[item.bodyIndex].appendChild(item.row.cloneNode(true));
        });
        var pageTitle = document.createElement("h4");
        pageTitle.textContent = "Page " + (pageIndex + 1) + " of " + pageCount +
          " - Wells " + (start + 1) + "-" + Math.min(start + wellsPerImage, rows.length);
        copy.insertBefore(pageTitle, copy.firstChild);
        var blob = await renderImage(copy);
        if (pageCount === 1) {
          downloadBlob(blob, "GWSDAT_Trend_Table.png");
          return;
        }
        files.push({
          name: "GWSDAT_Trend_Table_" + String(pageIndex + 1).padStart(digits, "0") + ".png",
          bytes: new Uint8Array(await blob.arrayBuffer())
        });
      }
      downloadBlob(createZip(files), fileName);
    } catch (error) {
      console.error("Trend table image export failed:", error);
      reportExportError("Trend table image export failed: " +
        (error && error.message ? error.message : "The browser could not create the image."));
    } finally {
      button.disabled = false;
    }
  }

  function exportTrendTableImage(button) {
    var setting = document.getElementById("trend_wells_per_image");
    exportTrendElement(button, "trend_table", "GWSDAT_Trend_Table.zip",
      setting ? Number(setting.value) : NaN);
  }

  function exportTrendLegendImage(button) {
    exportTrendElement(button, "trend_legend", "GWSDAT_Trend_Legend.png");
  }

  document.addEventListener("click", function (event) {
    var tableButton = event.target.closest("#export_trend_table_image");
    var legendButton = event.target.closest("#export_trend_legend_image");
    if (tableButton) exportTrendTableImage(tableButton);
    else if (legendButton) exportTrendLegendImage(legendButton);
  });
})();
