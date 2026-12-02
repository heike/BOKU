# Interaktives SVG fuer lineare Regression (ohne Shiny / Plotly)
# Pakete: install.packages(c("htmltools", "jsonlite"))
#
# In Quarto:
# source("regression_svg.R")
# regression_svg(daten, x = "eisverkauf", y = "badeunfaelle",
#               label = "woche", xlab = "Eisverkauf", ylab = "Badeunfaelle")

regression_svg <- function(data, x, y, label = NULL,
                           xlab = x, ylab = y,
                           xlim = NULL, ylim = NULL,
                           width = "100%", height = 490) {
  stopifnot(is.data.frame(data), length(x) == 1, length(y) == 1)
  if (!requireNamespace("htmltools", quietly = TRUE) ||
      !requireNamespace("jsonlite", quietly = TRUE)) {
    stop("Installiere zuerst htmltools und jsonlite.")
  }
  if (!all(c(x, y) %in% names(data))) stop("x/y nicht in data gefunden.")
  if (!is.numeric(data[[x]]) || !is.numeric(data[[y]]))
    stop("x und y muessen numerisch sein.")

  keep <- is.finite(data[[x]]) & is.finite(data[[y]])
  d <- data[keep, , drop = FALSE]
  if (nrow(d) < 3) stop("Mindestens drei vollstaendige Beobachtungen erforderlich.")

  if (is.null(label)) {
    labels <- paste("Beobachtung", seq_len(nrow(d)))
  } else if (length(label) == 1 && label %in% names(d)) {
    labels <- as.character(d[[label]])
  } else if (length(label) == nrow(data)) {
    labels <- as.character(label[keep])
  } else stop("label muss ein Spaltenname oder ein Vektor passend zu data sein.")

  points <- data.frame(label = labels, x = d[[x]], y = d[[y]])
  expand_range <- function(z) {
    r <- range(z)
    delta <- diff(r)
    if (delta == 0) delta <- max(1, abs(r[1]) * 0.1)
    r + c(-0.08, 0.08) * delta
  }
  if (is.null(xlim)) xlim <- expand_range(points$x)
  if (is.null(ylim)) ylim <- expand_range(points$y)
  if (length(xlim) != 2 || length(ylim) != 2 ||
      any(!is.finite(c(xlim, ylim))) || diff(xlim) <= 0 || diff(ylim) <= 0)
    stop("xlim und ylim muessen je zwei aufsteigende Zahlen enthalten.")

  id <- paste0("regsvg-", paste(sample(c(letters, 0:9), 12, TRUE), collapse = ""))
  cfg <- list(points = points, xlim = unname(xlim), ylim = unname(ylim),
              xlab = xlab, ylab = ylab)
  cfg_json <- jsonlite::toJSON(cfg, auto_unbox = TRUE, dataframe = "rows",
                               na = "null", digits = 15)

  js <- sprintf("
(function() {
 const root=document.getElementById(%s);
 if(!root || root.dataset.ready) return;
 root.dataset.ready='1';
 const cfg=%s, svg=root.querySelector('svg'), layer=svg.querySelector('.plot');
 const eq=root.querySelector('.equation'), reset=root.querySelector('.reset');
 const W=900,H=490,m={l:95,r:35,t:35,b:85};
 const pw=W-m.l-m.r,ph=H-m.t-m.b;
 const xmin=cfg.xlim[0],xmax=cfg.xlim[1],ymin=cfg.ylim[0],ymax=cfg.ylim[1];
 const sx=x=>m.l+(x-xmin)/(xmax-xmin)*pw;
 const sy=y=>m.t+ph-(y-ymin)/(ymax-ymin)*ph;
 const NS='http://www.w3.org/2000/svg';
 let pts=cfg.points.map(p=>({...p})), original=cfg.points.map(p=>({...p}));
 let active=null, dragOffset={x:0,y:0};
 function add(tag,attrs,parent=layer) {
   const n=document.createElementNS(NS,tag);
   Object.entries(attrs).forEach(([k,v])=>n.setAttribute(k,v));
   parent.appendChild(n); return n;
 }
 function txt(x,y,s,attrs={}) {
   const n=add('text',{x,y,...attrs}); n.textContent=s; return n;
 }
 function regression() {
   const n=pts.length, mx=pts.reduce((s,p)=>s+p.x,0)/n;
   const my=pts.reduce((s,p)=>s+p.y,0)/n;
   const sxx=pts.reduce((s,p)=>s+(p.x-mx)**2,0);
   const sxy=pts.reduce((s,p)=>s+(p.x-mx)*(p.y-my),0);
   const b1=sxy/sxx; return {b0:my-b1*mx,b1};
 }
 function render() {
   layer.replaceChildren();
   for(let i=0;i<=6;i++) {
     const x=xmin+i*(xmax-xmin)/6, px=sx(x);
     add('line',{x1:px,y1:m.t,x2:px,y2:m.t+ph,stroke:'#e5e5e5'});
     txt(px,m.t+ph+24,Number(x.toPrecision(4)).toString(),
       {'text-anchor':'middle','font-size':15,fill:'#333'});
     const y=ymin+i*(ymax-ymin)/6, py=sy(y);
     add('line',{x1:m.l,y1:py,x2:m.l+pw,y2:py,stroke:'#e5e5e5'});
     txt(m.l-12,py+5,Number(y.toPrecision(4)).toString(),
       {'text-anchor':'end','font-size':15,fill:'#333'});
   }
   add('line',{x1:m.l,y1:m.t,x2:m.l,y2:m.t+ph,stroke:'#444','stroke-width':2});
   add('line',{x1:m.l,y1:m.t+ph,x2:m.l+pw,y2:m.t+ph,stroke:'#444','stroke-width':2});
   txt(m.l+pw/2,H-15,cfg.xlab,{'text-anchor':'middle','font-size':18,fill:'#222'});
   txt(22,m.t+ph/2,cfg.ylab,{'text-anchor':'middle','font-size':18,fill:'#222',
       transform:'rotate(-90 22 '+(m.t+ph/2)+')'});
   const f=regression();
   add('line',{x1:sx(xmin),y1:sy(f.b0+f.b1*xmin),
       x2:sx(xmax),y2:sy(f.b0+f.b1*xmax),
       stroke:'#D55E00','stroke-width':4});
   pts.forEach((p,i)=>{
     const fitted=f.b0+f.b1*p.x;
     add('line',{x1:sx(p.x),y1:sy(p.y),x2:sx(p.x),y2:sy(fitted),
       stroke:'#888','stroke-width':2,'stroke-dasharray':'5 4'});
     const c=add('circle',{cx:sx(p.x),cy:sy(p.y),r:9,
       fill:i===active?'#E69F00':'#0072B2',stroke:'white','stroke-width':2,
       tabindex:0,role:'button',style:'cursor:grab'});
     const title=add('title',{}); title.textContent=p.label+' ('+
       p.x.toFixed(2)+', '+p.y.toFixed(2)+')'; c.appendChild(title);
     c.addEventListener('pointerdown',e=>{
       // Keep the cursor's offset from the point center. Without this,
       // the point center jumps to the cursor on the first pointermove.
       const cursor = coords(e);
       dragOffset = {x: p.x - cursor.x, y: p.y - cursor.y};
       active = i;
       try { svg.setPointerCapture(e.pointerId); } catch (_) {}
       render();
       e.preventDefault();
     });
     c.addEventListener('keydown',e=>{
       const dx=(xmax-xmin)/100,dy=(ymax-ymin)/100;
       if(e.key==='ArrowLeft') p.x=Math.max(xmin,p.x-dx);
       else if(e.key==='ArrowRight') p.x=Math.min(xmax,p.x+dx);
       else if(e.key==='ArrowDown') p.y=Math.max(ymin,p.y-dy);
       else if(e.key==='ArrowUp') p.y=Math.min(ymax,p.y+dy);
       else return;
       active=i; e.preventDefault(); render();
     });
   });
   eq.textContent='Regressionsgerade: ŷ = '+f.b0.toFixed(2)+
     (f.b1<0?' − ':' + ')+Math.abs(f.b1).toFixed(2)+' x';
 }
 function coords(e) {
   // Convert screen coordinates through the SVG's actual viewBox transform.
   // This also handles responsive resizing and preserveAspectRatio letterboxing.
   const point = svg.createSVGPoint();
   point.x = e.clientX;
   point.y = e.clientY;
   const q = point.matrixTransform(svg.getScreenCTM().inverse());
   return {
     x: xmin + (q.x-m.l)/pw*(xmax-xmin),
     y: ymin + (m.t+ph-q.y)/ph*(ymax-ymin)
   };
 }
 svg.addEventListener('pointermove',e=>{
   if(active===null) return;
   const p=coords(e);
   pts[active].x=Math.max(xmin,Math.min(xmax,p.x+dragOffset.x));
   pts[active].y=Math.max(ymin,Math.min(ymax,p.y+dragOffset.y));
   render();
 });
 function stopDragging() {
   active=null;
   dragOffset={x:0,y:0};
 }
 svg.addEventListener('pointerup',stopDragging);
 svg.addEventListener('pointercancel',stopDragging);
 reset.addEventListener('click',()=>{
   pts=original.map(p=>({...p}));
   stopDragging();
   render();
 });
 render();
})();
", jsonlite::toJSON(id, auto_unbox = TRUE), cfg_json)

  htmltools::tagList(
    htmltools::tags$div(
      id = id, class = "regression-svg", style = paste0("width:", width, ";max-width:100%;"),
      htmltools::tags$svg(
        viewBox = "0 0 900 490",
        role = "img",
        `aria-label` = "Interaktives Streudiagramm mit verschiebbaren Datenpunkten",
        style = paste0("width:100%;height:", height, "px;touch-action:none;"),
        htmltools::tags$g(class = "plot")
      ),
      htmltools::tags$div(class = "equation", style = "font-weight:600;margin:.4em 0;"),
      htmltools::tags$button(type = "button", class = "reset",
                             "Ausgangsdaten wiederherstellen"),
      htmltools::tags$p(
        style = "font-size:.85em;color:#666;",
        "Punkte lassen sich mit der Maus verschieben. Blau: Beobachtungen; Orange: Regressionsgerade; grau gestrichelt: Residuen."
      )
    ),
    htmltools::tags$script(htmltools::HTML(js))
  )
}

# Beispieldatensatz:
startdaten <- data.frame(
  woche = paste("Woche", 1:7),
  eisverkauf = c(2, 4, 5, 7, 8, 10, 11),
  badeunfaelle = c(1, 2, 3, 4, 4, 6, 7)
)

# Aufruf:
regression_svg(startdaten, x = "eisverkauf", y = "badeunfaelle",
               label = "woche",
               xlab = "Eisverkauf (100 € pro Woche)",
               ylab = "Badeunfälle pro Woche")
