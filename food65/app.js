'use strict';
const $ = s => document.querySelector(s);
const icon = (name, cls='') => `<svg class="${cls}" aria-hidden="true"><use href="#i-${name}"/></svg>`;
const brands = [
 {id:'seven',name:'7-ELEVEN',mark:'7'}, {id:'family',name:'全家',mark:'Family'},
 {id:'hilife',name:'萊爾富',mark:'Hi-Life'}, {id:'ok',name:'OK',mark:'OK'}
];
const stores = [
 {id:'s1',brand:'seven',name:'周邊示範店 A',distance:180,x:34,y:29},
 {id:'s2',brand:'family',name:'周邊示範店 B',distance:320,x:74,y:42},
 {id:'s3',brand:'hilife',name:'周邊示範店 C',distance:450,x:23,y:73},
 {id:'s4',brand:'ok',name:'周邊示範店 D',distance:680,x:78,y:79},
 {id:'s5',brand:'seven',name:'周邊示範店 E',distance:920,x:52,y:15},
 {id:'s6',brand:'family',name:'周邊示範店 F',distance:1420,x:14,y:17},
 {id:'s7',brand:'ok',name:'周邊示範店 G',distance:1750,x:92,y:21}
];
const products = [
 {id:'p1',name:'照燒雞腿雙拼便當',category:'便當',original:89,image:'chicken.jpg',tags:'雞肉 米飯 午餐 晚餐 飯',inventory:{s1:3,s2:2,s5:4,s6:2}},
 {id:'p2',name:'鮭魚海苔飯糰',category:'飯糰',original:39,image:'riceball.jpg',tags:'御飯糰 飯 鮭魚 早餐',inventory:{s1:2,s2:4,s3:2,s7:3}},
 {id:'p3',name:'日式豚骨拉麵',category:'麵食',original:99,image:'noodles.jpg',tags:'麵 拉麵 湯麵 午餐 晚餐',inventory:{s1:1,s3:3,s4:2,s6:2}},
 {id:'p4',name:'草莓優格甜點杯',category:'甜點',original:59,image:'dessert.jpg',tags:'草莓 優格 點心 下午茶 蛋糕',inventory:{s2:3,s4:2,s5:1}},
 {id:'p5',name:'田園鮮蔬沙拉',category:'輕食',original:69,image:'bento.jpg',tags:'生菜 沙拉 健康 蔬食 素食',inventory:{s2:2,s3:4,s5:2}},
 {id:'p6',name:'起司嫩雞三明治',category:'麵包',original:49,image:'sandwich.jpg',tags:'三明治 吐司 早餐 起司 雞肉',inventory:{s3:3,s4:2,s7:1}},
 {id:'p7',name:'和風雞肉飯盒',category:'便當',original:109,image:'chicken.jpg',tags:'便當 雞肉 米飯 午餐 晚餐',inventory:{s4:2,s5:1,s6:3}},
 {id:'p8',name:'海苔昆布飯糰',category:'飯糰',original:35,image:'riceball.jpg',tags:'御飯糰 米飯 昆布 早餐',inventory:{s2:1,s4:3,s5:3}},
 {id:'p9',name:'莓果奶香甜點',category:'甜點',original:55,image:'dessert.jpg',tags:'甜點 莓果 點心 下午茶',inventory:{s3:2,s5:3,s6:1}},
 {id:'p10',name:'日式濃湯烏龍麵',category:'麵食',original:85,image:'noodles.jpg',tags:'烏龍 麵 湯 午餐 晚餐',inventory:{s5:2,s6:3,s7:1}},
 {id:'p11',name:'經典起司吐司',category:'麵包',original:45,image:'sandwich.jpg',tags:'早餐 麵包 三明治',inventory:{s6:4,s7:2}},
 {id:'p12',name:'鮮蔬健康沙拉碗',category:'輕食',original:79,image:'bento.jpg',tags:'生菜 素食 蔬食',inventory:{s6:2,s7:2}}
].map(p=>({...p,nearExpiry:true,offers:Object.fromEntries(Object.keys(p.inventory).map(id=>{const brand=stores.find(s=>s.id===id).brand;return [id,{discount:brand==='seven'?0.65:brand==='ok'?0.6:0.7,nearExpiry:true}];}))}));
const categoryItems=[['全部美食','grid'],['便當','rice'],['飯糰','ball'],['麵食','noodle'],['甜點','cake'],['麵包','bread'],['輕食','leaf']];
const state={query:'',category:'全部美食',brands:new Set(brands.map(b=>b.id)),radius:1000,sort:'distance',view:'grid',favoritesOnly:false,selectedStore:null,visible:9,location:'我的位置',locationMode:'pending',coords:null,locating:false};
let locationRequest=0;
let favorites=new Set();
try{const saved=JSON.parse(localStorage.getItem('food65-favorites')||'[]');if(Array.isArray(saved)) favorites=new Set(saved.filter(id=>products.some(p=>p.id===id)));}catch{}
function logo(id){const b=brands.find(b=>b.id===id);return `<span class="store-logo ${b.id}" aria-label="${b.name}">${b.mark}</span>`;}
function brandName(id){return brands.find(b=>b.id===id).name;}
function distance(m){return m>=1000?`${(m/1000).toFixed(1)} 公里`:`${m} 公尺`;}
function offerDiscount(p,s){return p.offers?.[s.id]?.discount;}
function eligible(p,s){
 if(!s)return stores.some(store=>eligible(p,store));
 const offer=p.offers?.[s.id];
 return p.nearExpiry===true && offer?.nearExpiry===true && Number.isFinite(offer.discount) && offer.discount>0 && offer.discount<=0.7;
}
function stocks(p){return stores.filter(s=>eligible(p,s)&&state.brands.has(s.brand)&&s.distance<=state.radius&&(p.inventory[s.id]||0)>0&&(!state.selectedStore||s.id===state.selectedStore)).sort((a,b)=>a.distance-b.distance);}
function offerPrice(p,s){const supplied=p.offers?.[s.id]?.salePrice;return Number.isFinite(supplied)&&supplied>0?supplied:Math.round(p.original*offerDiscount(p,s));}
function price(p,s){return s?offerPrice(p,s):Math.min(...stocks(p).map(store=>offerPrice(p,store)));}
function discountText(rate){return rate===0.65?'65':String(Number((rate*10).toFixed(2)));}
function dealLabel(p){const rates=[...new Set(stocks(p).map(s=>offerDiscount(p,s)))];return rates.length===1?discountText(rates[0])+' 折即期':'最低 '+discountText(Math.min(...rates))+' 折';}
function priceSuffix(p){return new Set(stocks(p).map(s=>offerPrice(p,s))).size>1?'<small class="from-price">起</small>':'';}
function filteredProducts(){
 const q=state.query.toLowerCase().trim().split(/\s+/).filter(Boolean);
 return products.filter(p=>eligible(p)&&stocks(p).length&&(state.category==='全部美食'||state.category===p.category)&&(!state.favoritesOnly||favorites.has(p.id))&&q.every(term=>(p.name+' '+p.category+' '+p.tags).toLowerCase().includes(term)))
 .sort((a,b)=>state.sort==='price'?price(a)-price(b):state.sort==='saving'?(b.original-price(b))-(a.original-price(a)):stocks(a)[0].distance-stocks(b)[0].distance);
}
function toast(message){const el=$('#toast');el.textContent=message;el.hidden=false;clearTimeout(toast.timeout);toast.timeout=setTimeout(()=>el.hidden=true,3500);}
function renderFilters(){
 $('#brandFilters').innerHTML=`<button class="brand-filter ${state.brands.size===4?'selected':''}" data-brand="all" aria-pressed="${state.brands.size===4}">全部超商</button>`+brands.map(b=>`<button class="brand-filter ${state.brands.has(b.id)?'selected':''}" data-brand="${b.id}" aria-pressed="${state.brands.has(b.id)}">${logo(b.id)}${b.name}${state.brands.has(b.id)?icon('check','check'):''}</button>`).join('');
 $('#categories').innerHTML=categoryItems.map(([name,i])=>`<button class="category ${state.category===name?'active':''}" data-category="${name}" aria-pressed="${state.category===name}">${icon(i)}${name}</button>`).join('');
 $('#favoriteCounter').textContent=favorites.size;$('#favoriteCounter').hidden=!favorites.size;
 $('#favoritesButton').classList.toggle('saved',state.favoritesOnly);$('#favoritesButton').setAttribute('aria-pressed',state.favoritesOnly);
 $('#locationLabel').textContent=state.locating?'定位中…':state.location;
 $('#gridView').classList.toggle('selected',state.view==='grid');$('#mapView').classList.toggle('selected',state.view==='map');
 $('#gridView').setAttribute('aria-pressed',state.view==='grid');$('#mapView').setAttribute('aria-pressed',state.view==='map');
 $('#resultsLayout').classList.toggle('map-mode',state.view==='map');
 $('#navExplore').classList.toggle('active',state.view==='grid');$('#navStores').classList.toggle('active',state.view==='map');
}
function render(){
 renderFilters();
 const list=filteredProducts();
 const available=stores.filter(s=>state.brands.has(s.brand)&&s.distance<=state.radius&&list.some(p=>stocks(p).some(stock=>stock.id===s.id))&&(!state.selectedStore||s.id===state.selectedStore));
 $('#resultsTitle').textContent=state.favoritesOnly?'收藏的即期好食':state.query?`找到想吃的即期好食`:'今晚的生存物資';
 const locationText=state.locationMode==='located'?'裝置定位周邊':state.locationMode==='manual'?state.location:'示範區域';
 $('#resultSummary').innerHTML=`<span class="locator-message"></span> · 找到 <b>${list.length}</b> 款商品，<b>${available.length}</b> 家示範門市有貨`;
 $('#resultSummary .locator-message').textContent=`${locationText} ${distance(state.radius)}內`;
 const tag=state.selectedStore?`<div class="selected-store-tag">${icon('pin')}已選擇：${brandName(stores.find(s=>s.id===state.selectedStore).brand)} ${stores.find(s=>s.id===state.selectedStore).name}<button data-action="clear-store">取消</button></div>`:'';
 $('#productGrid').innerHTML=tag+(list.length?list.slice(0,state.visible).map(p=>{
  const ss=stocks(p),brandIds=[...new Set(ss.map(s=>s.brand))];
  return `<article class="product-card"><div class="card-image" data-product="${p.id}" role="button" tabindex="0" aria-label="查看${p.name}的即期庫存"><img src="assets/${p.image}" alt="${p.category}情境照片，非實際商品" loading="lazy"><span class="discount-label">${dealLabel(p)}</span><button class="save-button ${favorites.has(p.id)?'saved':''}" data-save="${p.id}" aria-label="${favorites.has(p.id)?'取消收藏':'收藏'}${p.name}" aria-pressed="${favorites.has(p.id)}">${icon('heart')}</button></div><div class="card-content"><span class="card-category">${p.category} · 示意商品</span><button class="product-title" data-product="${p.id}">${p.name}</button><div class="price-line"><strong class="discount-price"><small>$</small>${price(p)}${priceSuffix(p)}</strong><span class="original-price">$${p.original}</span><span class="saving">省 $${p.original-price(p)}</span></div><div class="stock-summary">${icon('bag')} ${ss.length} 家門市有 7 折以下示意庫存</div></div><button class="card-bottom" data-product="${p.id}" aria-label="比較${p.name}附近門市"><span class="available-logos">${brandIds.map(logo).join('')}</span><span class="distance">${icon('pin')}最近 ${distance(ss[0].distance)}</span></button></article>`;
 }).join('')+(list.length>state.visible?`<button class="show-more" data-action="show-more">查看其餘 ${list.length-state.visible} 款 即期商品</button>`:''):`<div class="empty-state">${icon(state.favoritesOnly?'heart':'search')}<h3>${state.favoritesOnly?'附近還沒有收藏的商品':'這個範圍暫時找不到 7 折以下即期品'}</h3><p>${state.favoritesOnly?'點選商品上的愛心，就能在這裡快速找到。':'試著換個品項、增加搜尋距離，或重設篩選。'}</p><button data-action="reset">${state.favoritesOnly?'探索全部美食':'重設篩選'}</button></div>`);
 $('#storeCount').textContent=`${available.length} 家示範門市有貨`;
 $('#storeList').innerHTML=available.length?available.map(s=>`<button class="store-row ${state.selectedStore===s.id?'selected':''}" data-store="${s.id}" aria-label="查看${brandName(s.brand)}${s.name}">${logo(s.brand)}<span class="store-description"><span class="store-name">${brandName(s.brand)} ${s.name}</span><span class="store-stock">${list.filter(p=>stocks(p).some(stock=>stock.id===s.id)).length} 款 7 折以下即期品 · 模擬庫存</span></span><span class="store-distance">${distance(s.distance)}</span>${icon('chevron')}</button>`).join(''):'<div class="store-empty">目前條件沒有門市有貨</div>';
 $('#mapPins').innerHTML=available.map(s=>`<button class="map-pin ${state.selectedStore===s.id?'chosen':''}" style="left:${s.x}%;top:${s.y}%" data-store="${s.id}" aria-label="${brandName(s.brand)} ${s.name}，示意距離${distance(s.distance)}">${logo(s.brand)}</button>`).join('');
}
function reset(){Object.assign(state,{query:'',category:'全部美食',brands:new Set(brands.map(b=>b.id)),radius:1000,sort:'distance',favoritesOnly:false,selectedStore:null,visible:9});$('#searchInput').value='';$('#radiusSelect').value='1000';$('#sortSelect').value='distance';render();}
function openModal(eyebrow,html){$('#modalEyebrow').textContent=eyebrow;$('#modalBody').innerHTML=html;if(!$('#modal').open)$('#modal').showModal();$('#modal').scrollTop=0;}
function openProduct(id){
 const p=products.find(p=>p.id===id);if(!p||!eligible(p))return;
 const ss=stocks(p);
 openModal('只找 7 折以下即期品',`<img class="modal-image" src="assets/${p.image}" alt="${p.category}情境照片"><h2 class="modal-title">${p.name}</h2><div class="modal-price"><strong class="discount-price"><small>$</small>${price(p)}${priceSuffix(p)}</strong><span class="original-price">原價 $${p.original}</span><span class="saving">${dealLabel(p)} · 最多省 $${p.original-price(p)}</span></div><p class="modal-text">${p.category}情境照片與價格均為示意，非實際上架商品。</p><h3 class="modal-section-title">附近 ${ss.length} 家門市有 7 折以下即期庫存</h3>${ss.map(s=>`<div class="modal-store">${logo(s.brand)}<div><b>${brandName(s.brand)} ${s.name}</b><small>示意距離 ${distance(s.distance)} · 效期見實際包裝</small></div><span class="modal-store-stock"><b>${discountText(offerDiscount(p,s))} 折 · $${price(p,s)}</b><small>示意剩餘 ${p.inventory[s.id]} 份</small></span></div>`).join('')}<div class="modal-notice">所有門市、距離與數量皆為模擬，不代表附近真實有貨。各門市分別標示自己的折數與示意售價；商品卡顯示符合篩選門市的最低價。示意價格四捨五入，正式售價應依超商資料及收銀系統為準。</div><button class="primary-button" data-action="product-map" data-id="${p.id}">在示意地圖比較這些門市</button>`);
}
function openStore(id){const s=stores.find(s=>s.id===id);if(!s)return;const ps=filteredProducts().filter(p=>stocks(p).some(stock=>stock.id===id));openModal('門市與位置均為模擬',`<div class="modal-store">${logo(s.brand)}<div><h2 class="modal-title" style="font-size:21px">${brandName(s.brand)} ${s.name}</h2><small>距搜尋中心 ${distance(s.distance)}（示意）</small></div></div><h3 class="modal-section-title">這裡的 7 折以下即期品</h3>${ps.map(p=>`<button class="modal-store" style="width:100%;text-align:left" data-product="${p.id}"><div><b>${p.name}</b><small>示意剩餘 ${p.inventory[id]} 份 · ${discountText(offerDiscount(p,s))} 折</small></div><strong class="modal-store-stock" style="color:var(--orange)">$${price(p,s)}</strong>${icon('chevron')}</button>`).join('')}<div class="modal-notice">此為示範門市，未連接任何超商即時庫存，也不提供實際門市導航。</div><button class="primary-button" data-action="filter-store" data-id="${id}">查看這家門市的商品</button>`);}
function locationModal(){openModal('以自己周遭為優先',`<h2 class="modal-title">從哪裡找好食？</h2><p class="modal-text">預設使用裝置定位。位置只在此頁面使用，不會上傳或儲存。</p><button class="location-choice" data-action="locate">${icon('target')}<span><b>使用我的目前位置</b><small>允許瀏覽器存取位置，模擬周邊搜尋</small></span>${icon('chevron')}</button><p class="location-status" id="geoStatus"></p><h3 class="modal-section-title">或選擇示範區域</h3>${['台北中山站','台中市中心','高雄市中心'].map((x,i)=>`<button class="location-choice" data-area="${i}">${icon('pin')}<span><b>${x}</b><small>手動模擬區域 · 非真實門市庫存</small></span>${icon('chevron')}</button>`).join('')}<div class="modal-notice">定位成功只會變更搜尋中心；第一版的附近門市、距離及 7 折以下庫存仍全部為模擬資料。</div>`);updateGeoStatus();}
function updateGeoStatus(){const el=$('#geoStatus');if(!el)return;el.textContent=state.locating?'正在取得定位，請允許瀏覽器的位置權限。':state.locationMode==='located'?'已使用裝置定位。周邊門市與距離為示意。':state.locationMode==='denied'?'目前無法取得定位。請在瀏覽器開啟位置權限，或選擇示範區域。':state.locationMode==='unavailable'?'此裝置未提供定位，請選擇示範區域。':state.locationMode==='manual'?`目前使用 ${state.location}，可隨時切回裝置定位。`:'等待裝置定位；你也可以先體驗示範區域。';}
function locate(){
 if(state.locating)return;
 if(!navigator.geolocation){state.locationMode='unavailable';state.location='選擇區域';updateGeoStatus();render();return;}
 const request=++locationRequest;
 state.locating=true;renderFilters();updateGeoStatus();
 navigator.geolocation.getCurrentPosition(pos=>{
  if(request!==locationRequest)return;
  state.locating=false;state.coords={latitude:pos.coords.latitude,longitude:pos.coords.longitude};state.locationMode='located';state.location='我的位置';state.selectedStore=null;render();updateGeoStatus();toast('已使用裝置定位；門市、距離及庫存仍為示意。');
 },err=>{if(request!==locationRequest)return;state.locating=false;state.locationMode=err.code===1?'denied':'unavailable';state.location='選擇區域';render();updateGeoStatus();toast('未能取得位置，可手動選擇示範區域。');},{enableHighAccuracy:false,timeout:10000,maximumAge:60000});
}
function setView(view){state.view=view;render();}
$('#searchForm').addEventListener('submit',e=>{e.preventDefault();state.query=$('#searchInput').value.trim();state.selectedStore=null;state.visible=9;render();$('#resultsTitle').scrollIntoView({block:'start',behavior:'smooth'});});
$('#searchInput').addEventListener('input',()=>{state.query=$('#searchInput').value.trim();state.selectedStore=null;state.visible=9;render();});
$('#brandFilters').addEventListener('click',e=>{const b=e.target.closest('[data-brand]');if(!b)return;const id=b.dataset.brand;if(id==='all')state.brands=new Set(brands.map(b=>b.id));else if(state.brands.size===4)state.brands=new Set([id]);else if(state.brands.has(id))state.brands.delete(id);else state.brands.add(id);state.selectedStore=null;state.visible=9;render();});
$('#categories').addEventListener('click',e=>{const b=e.target.closest('[data-category]');if(!b)return;state.category=b.dataset.category;state.selectedStore=null;state.visible=9;render();});
$('#radiusSelect').addEventListener('change',e=>{state.radius=Number(e.target.value);state.selectedStore=null;state.visible=9;render();});
$('#sortSelect').addEventListener('change',e=>{state.sort=e.target.value;render();});
$('#resetFilters').addEventListener('click',reset);
$('#favoritesButton').addEventListener('click',()=>{state.favoritesOnly=!state.favoritesOnly;state.selectedStore=null;state.visible=9;render();$('#resultsTitle').scrollIntoView({block:'start',behavior:'smooth'});});
$('#locationButton').addEventListener('click',locationModal);
$('#gridView').addEventListener('click',()=>setView('grid'));$('#mapView').addEventListener('click',()=>setView('map'));
$('#navExplore').addEventListener('click',()=>{setView('grid');$('#searchInput').focus();});
$('#navStores').addEventListener('click',()=>{setView('map');$('#resultsTitle').scrollIntoView({block:'start',behavior:'smooth'});});
$('#mapRecenter').addEventListener('click',()=>{locationModal();});
$('#closeModal').addEventListener('click',()=>$('#modal').close());
$('#modal').addEventListener('click',e=>{if(e.target===$('#modal')){const r=$('#modal').getBoundingClientRect();if(e.clientX<r.left||e.clientX>r.right||e.clientY<r.top||e.clientY>r.bottom)$('#modal').close();}});
document.addEventListener('click',e=>{
 const save=e.target.closest('[data-save]');if(save){const id=save.dataset.save;const was=favorites.has(id);was?favorites.delete(id):favorites.add(id);try{localStorage.setItem('food65-favorites',JSON.stringify([...favorites]));}catch{}render();toast(was?'已取消收藏':'已收藏這款 即期好食');return;}
 const p=e.target.closest('[data-product]');if(p){openProduct(p.dataset.product);return;}
 const s=e.target.closest('[data-store]');if(s){openStore(s.dataset.store);return;}
 const area=e.target.closest('[data-area]');if(area){locationRequest++;state.locating=false;state.location=['台北中山站','台中市中心','高雄市中心'][Number(area.dataset.area)];state.locationMode='manual';state.coords=null;state.selectedStore=null;render();$('#modal').close();toast(`已切換${state.location}示範區域`);return;}
 const action=e.target.closest('[data-action]');if(!action)return;
 switch(action.dataset.action){
  case'reset':reset();break;
  case'clear-store':state.selectedStore=null;render();break;
  case'show-more':state.visible+=9;render();break;
  case'locate':locate();break;
  case'filter-store':state.selectedStore=action.dataset.id;setView('map');$('#modal').close();$('#resultsTitle').scrollIntoView({block:'start',behavior:'smooth'});break;
  case'product-map':{const p=products.find(p=>p.id===action.dataset.id);state.query=p.name;state.category='全部美食';state.favoritesOnly=false;state.selectedStore=null;$('#searchInput').value=p.name;setView('map');$('#modal').close();$('#resultsTitle').scrollIntoView({block:'start',behavior:'smooth'});break;}
 }
});
document.addEventListener('keydown',e=>{if((e.key==='Enter'||e.key===' ')&&e.target.matches('.card-image')){e.preventDefault();openProduct(e.target.dataset.product);}});
$('#aboutButton').addEventListener('click',()=>openModal('第一版互動原型',`<h2 class="modal-title">關於這裡的即期好食</h2><p class="modal-text">65 乞丐盟以商品為出發點：找到想吃的 7 折以下即期品，再比較附近哪些超商有庫存。</p><div class="modal-notice">本原型沒有串接 7-ELEVEN、全家、萊爾富或 OK 的庫存系統。所有品名、原價、數量、門市與距離均為示意；地圖為概念圖。只有同時符合「即期」及「7 折以下」的資料才會出現在搜尋結果。</div><h3 class="modal-section-title">定位與價格</h3><p class="modal-text">頁面優先請求裝置定位，拒絕或失敗時可手動選擇示範區域。位置只在頁面記憶體使用，沒有上傳。同一商品可在不同門市出現不同折數；以各門市示意折數計算價格，包含 65 折、7 折及更低折扣，8 折與一般原價品不顯示。正式價格與效期應依授權庫存資料及門市收銀系統為準。</p><h3 class="modal-section-title">情境圖片來源</h3><p class="modal-text">圖片僅表示食品類型，非超商品牌實際商品。攝影來源：Unsplash、<a href="https://www.jeepe.jp/es/articles/japan-bento-homemade-guide-1770" target="_blank" rel="noopener">JeePe</a>、<a href="https://www.de.emb-japan.go.jp/NaJ/NaJ1907/post_kultur.html" target="_blank" rel="noopener">日本駐德國大使館</a>。</p>`));
render();
locate();
