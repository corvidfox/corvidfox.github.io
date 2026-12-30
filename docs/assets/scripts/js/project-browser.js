/* Quarto project browser -- renders the cards. Place alongside projects/index.qmd. */
(() => {
  const root = document.getElementById('project-browser');
  if (!root) return;
  const fields = {
      domain: 'Research Area',
      use_case: 'Methods & Applications',
      prog_lang: 'Programming Languages',
      product: 'Deliverables',
      tools: 'Tools & Platforms',
    };
  
    // Search checks all of these hidden metadata fields too,
    // without adding clutter to the sidebar filters.
    const searchFields = [
      ...Object.keys(fields),
      'r_pkgs',
      'py_pkgs',
      'categories',
      'data_source',
      'ml_type',
      'post_type',
    ];
  const selections = Object.fromEntries(Object.keys(fields).map(k=>[k,new Set()]));
  let projects = [], query = '';
  const el = (tag,cls,text) => {const n=document.createElement(tag);if(cls)n.className=cls;if(text!==undefined)n.textContent=text;return n;};
  const filterPanel = el('aside','pb-filters');
  const controls = el('div','pb-controls');
  const results = el('div','pb-results');
  const count = el('span','pb-count'); count.setAttribute('aria-live','polite');
  const chips = el('div','pb-chips');
  const search = el('input','form-control');search.type='search';search.placeholder='Search projects';search.setAttribute('aria-label','Search projects');
  const sort = el('select','form-select');sort.setAttribute('aria-label','Sort projects');
  [['new','Newest first'],['old','Oldest first'],['az','Title A–Z']].forEach(([v,t])=>{const o=el('option','',t);o.value=v;sort.append(o);});
  const clear = el('button','btn btn-outline-secondary','Clear filters');clear.type='button';
  const toggle = el('button','btn btn-outline-secondary pb-toggle','Filters');toggle.type='button';toggle.setAttribute('aria-expanded','false');
  toggle.addEventListener('click',()=>{const opened=filterPanel.classList.toggle('pb-open');toggle.setAttribute('aria-expanded',String(opened));});
  clear.addEventListener('click',()=>{Object.values(selections).forEach(s=>s.clear());query='';search.value='';filterPanel.querySelectorAll('input[type=checkbox]').forEach(x=>x.checked=false);render();});
  search.addEventListener('input',()=>{query=search.value.trim().toLocaleLowerCase();render();});sort.addEventListener('change',render);
  controls.append(search,sort,toggle,clear,count);
  const main=el('div','pb-main');main.append(controls,chips,results);root.append(filterPanel,main);
  function makeFilters(){filterPanel.replaceChildren(el('h2','pb-filter-title','Filter projects'));
    for(const [field,label] of Object.entries(fields)){
      const values=[...new Set(projects.flatMap(p=>Array.isArray(p[field])?p[field]:[]))].sort((a,b)=>a.localeCompare(b));
      if(!values.length)continue;
      const details=el('details','pb-group');details.open=['domain','use_case'].includes(field);
      details.append(el('summary','',label));const options=el('div','pb-options');
      for(const value of values){const lab=el('label','pb-option');const box=el('input');box.type='checkbox';box.value=value;
        box.addEventListener('change',()=>{box.checked?selections[field].add(value):selections[field].delete(value);render();});
        lab.append(box,document.createTextNode(' '+value));options.append(lab);
      }details.append(options);filterPanel.append(details);
    }
  }
  function matches(p) {
    const searchableText = [
      p.title,
      p.description,
      ...searchFields.flatMap((f) => p[f] || []),
    ]
      .join(' ')
      .toLocaleLowerCase();

    return (
      (!query || searchableText.includes(query)) &&
      Object.keys(fields).every(
        (f) => !selections[f].size || (p[f] || []).some((v) => selections[f].has(v))
      )
    );
  }
  function addTags(card,label,values){if(!values?.length)return;const line=el('div','pb-meta');line.append(el('strong','',label+': '));values.forEach(v=>line.append(el('span','pb-tag',v)));card.append(line);}
  function makeCard(p){const card=el('article',p.image ? 'pb-card' : 'pb-card pb-card-no-image');
    if(p.image){const a=el('a','pb-image-link');a.href=p.url;const img=el('img','pb-image');img.alt='';img.loading='lazy';
      try{img.src=new URL(p.image,new URL(p.url,document.baseURI)).href;}catch{img.remove();}a.append(img);card.append(a);}
    const body=el('div','pb-card-body');const h=el('h3');const link=el('a','',p.title);link.href=p.url;h.append(link);body.append(h);
    if(p.description)body.append(el('p','pb-description',p.description));
    addTags(body,'Area',p.domain);addTags(body,'Methods',p.use_case);addTags(body,'Languages',p.prog_lang);addTags(body,'Deliverables',p.product);
    card.append(body);return card;
  }
  function render(){chips.replaceChildren();for(const [field,set] of Object.entries(selections))for(const value of set){const b=el('button','pb-chip',value+' ×');b.type='button';b.setAttribute('aria-label','Remove '+value+' filter');b.addEventListener('click',()=>{set.delete(value);filterPanel.querySelectorAll('input[type=checkbox]').forEach(x=>{if(x.value===value)x.checked=false;});render();});chips.append(b);}
    const list=projects.filter(matches);list.sort((a,b)=>sort.value==='az'?a.title.localeCompare(b.title):sort.value==='old'?a.date.localeCompare(b.date):b.date.localeCompare(a.date));
    count.textContent=`${list.length} of ${projects.length} projects`;results.replaceChildren(...list.map(makeCard));if(!list.length)results.append(el('p','','No matching projects. Try clearing a filter.'));
  }
  fetch('projects.json').then(r=>{if(!r.ok)throw Error('HTTP '+r.status);return r.json();}).then(data=>{if(!Array.isArray(data))throw Error('Expected an array');projects=data;makeFilters();render();}).catch(e=>{results.replaceChildren(el('p','','Unable to load project index. Check projects/projects.json and the browser console.'));console.error('Project browser:',e);});
})();
