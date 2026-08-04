var globalCommand;
var hist;
var data;
var data1;

function hideall() {
    document.getElementById("gestionediv").style.display = "none";
    document.getElementById("restorediv").style.display = "none";
    document.getElementById("restore3div").style.display = "none";
    document.getElementById("migrazionediv").style.display = "none";
    document.getElementById("supportodiv").style.display = "none";
    document.getElementById("inserimentodiv").style.display = "none";
    document.getElementById("gestionedatidiv").style.display = "none";
}

function showadm(which) {
    hideall();
    document.getElementById(which).style.display = "inline";
}

function submitform(which) {
    document.getElementById("updateform").operation.value = which;
    document.getElementById("updateform").submit();
}

function submitformdw(which) {
    document.getElementById("myform").submit();
}

function submitformad2(which) {
    document.getElementById("insertcsvform").operation.value = which;
    document.getElementById("insertcsvform").submit();
}

function submitformrec(which) {
    document.getElementById("recoverform").operation.value = which;
    document.getElementById("recoverform").submit();
}

function resetform() {
    hideobj('amm');
    hideobj('cat');
    hideobj('local');
    hideobj('bd');
    hideobj('sog');
    hideobj('ipa');
    hideobj('nor');
    hideobj('lic');
    hideobj('fru');
    hideobj('for');
    hideobj('dott');
    hideobj('app');
    hideobj('pro1');
    hideobj('lap');
    hideobj('pd');
}

function hideobj(idn) {
   var objst = document.getElementById(idn).style;
   var idn1 = idn+'1';
   var y = document.getElementsByName(idn1)[0];
    if (idn == 'local'){
	document.getElementById('com1d').value = '';
	document.getElementsByName('prov1')[0].value = '';
	document.getElementsByName('reg1')[0].value = '';
	document.getElementsByName('are1')[0].value = '';
    } else {
        y.value = '';
    }
    objst.display = 'none';
}

function onEachFeature(feature, layer) {
    var reg;
    var regione = feature.properties.REGIONE;
    for (d in dati){
        if (dati[d].regione == regione )
            reg = d;
    }
    var popupContent = '<b>' + regione + '</b><br />Amministrazioni: ' + dati[reg].dati.amministrazioni + '<br />Basi di dati: ' + dati[reg].dati.basi_dati;
    if (feature.properties && feature.properties.popupContent) {
	popupContent += feature.properties.popupContent;
    }
    layer.bindPopup(popupContent);
}

function create_region_map() {
    map = L.map('map', {zoomControl: false}).setView([42.00, 12.00], 6);
    L.tileLayer('http://{s}.tile.osm.org/{z}/{x}/{y}.png', {
        maxZoom: 6,
        minZoom: 6,
        attribution: '&copy; <a href="http://osm.org/copyright">OpenStreetMap</a> contributors',	
    }).addTo(map);
    
    map.dragging.disable();
    map.touchZoom.disable();
    map.doubleClickZoom.disable();
    map.scrollWheelZoom.disable();

    agidStyle = {
        "color": "#a8336c",
        "weight": 3,
        "opacity": 0.6,
        "fillOpacity": 0.3,
        "fillColor": "#a8336c"
    };
    L.geoJson(regionijs, {style: agidStyle, onEachFeature: onEachFeature}).addTo(map);
}

function prepare_to_map() {
    map = L.map('map').setView([42.00, 12.00], 6);
    L.tileLayer('http://{s}.tile.osm.org/{z}/{x}/{y}.png', {
	maxZoom: 12,
        minZoom: 6,
	attribution: '&copy; <a href="http://osm.org/copyright">OpenStreetMap</a> contributors',
    }).addTo(map);
    
    agidMarker = L.icon({
        iconUrl: 'marker-agid.png',
        shadowUrl: 'marker-agid-shadow.png',
        iconAnchor: [12, 41], // punto dell'icona che corrisponde alle coordinate del marker
        popupAnchor: [0, -40] // punto dal quale il popup si apre rispetto all' iconAnchor 
    });
}

function toggle_div(id) {
      var e = document.getElementById(id);
       if(e.style.display == 'inline')
          e.style.display = 'none';
       else
          e.style.display = 'inline';
    }

function toggle_visibility(id) {
       var e = document.getElementById(id);
       if(e.style.display == 'inline-table')
          e.style.display = 'none';
       else
          e.style.display = 'inline-table';
    }

function s_tog(idn) {
   var objst = document.getElementById(idn).style;
   var idn1 = idn+'1';
   var y = document.getElementsByName(idn1)[0];
   if (objst.display=='inline') {
       if (idn == 'local'){
	   document.getElementById('com1d').value = '';
	   document.getElementsByName('prov1')[0].value = '';
	   document.getElementsByName('reg1')[0].value = '';
	   document.getElementsByName('are1')[0].value = '';
       } else {
           y.value = '';
       }
       objst.display = 'none';
   } else {
       objst.display = 'inline';
  }
}

function redo() {
  var els = document.getElementsByClassName('inptxt');
  var y;
  var z;
  for (var i = 0, x; x = els[i++];) {
    y = document.getElementById(x.name+'d');
    z = document.getElementById(x.name.replace('1',''));
    if (x.name == 'com1') {
      if (x.value != '' || document.getElementsByName('prov1')[0].value != '' ||
	  document.getElementsByName('reg1')[0].value != '' ||
	  document.getElementsByName('are1')[0].value != '') {
	document.getElementById('local').style.display = 'inline';
	document.getElementById('com1d').checked = true;
      } else {
        document.getElementById('local').style.display = 'none';
	document.getElementById('com1d').checked = false;
      }
    } else {
      if (x.value != '') {
        z.style.display='inline';
        y.checked = true;
      } else {
        z.style.display='none';
        y.checked = false;
      }
    }
  }
  if (document.getElementsByName('cat1')[0].value != '') {
      document.getElementById('cat').style.display = 'inline';
      document.getElementById('cat1d').checked = true;
  } else {
      
      document.getElementById('cat').style.display = 'none';
      document.getElementById('cat1d').checked = false;
  }
}

function show(cl) {
  var all = document.getElementsByClassName(cl);
  for (var i = 0, x; x = all[i++];)
     {x.style.display='block';}
}

function hide(cl) {
  var all = document.getElementsByClassName(cl);
  for (var i = 0, x; x = all[i++];)
     {x.style.display='none';}
}

function showRest() {
  document.getElementById("res").style.display='block';
}

function showAll() {
  showRest();
  show('2col');
  show('1row');
  show('2row');
  show('3row');
  show('datiulteriori');
}

function setGlobal(c) {
  globalCommand = c;
}


function fundep_att() {
  showAll();
  hide('1row');
  hide('2col');
}

function only_dep() {
  fundep_att();
  hide('3row');
  hide('datiulteriori');
}

function one_rel() {
  showAll();
  hide('2col');
  hide('3row');
  hide('datiulteriori');
}

function two_deps() {
  showAll();
  hide('1row');
  hide('3row');
}

function callback(response) {
  var res = response;
        document.getElementById('res').innerHTML = res;
}

function synback(response) {
  var res = response.substring(69, response.indexOf("</response>"));
  if (res.substring(0,1) == "l") {
        alert ("Too many attributes! (Limit is 15)");
    } else if (res.substring(0,1) == "y") {
        alert("Correct!");
    } else {
        alert("Incorrect: the functional dependencies contains one or more unknown attributes");
   }
}

function icallback(response) {
  var res = response.substring(69, response.indexOf("</response>"));
  if (res.substring(0,1) == "*") {
        document.getElementById('res').innerHTML = res.substring(1);
   } else {
       var user = prompt(res,"1");
       if (user == null) {
          user = "1";
       }
       addHist(user);
       bcsbs();
   }
}

function fetchURI(uri, callback) {
  var request;
  if (window.XMLHttpRequest) { request = new XMLHttpRequest(); }
  else {
    try { request = new ActiveXObject("Msxml2.XMLHTTP"); } catch (e) {
      try { request = new ActiveXObject("Microsoft.XMLHTTP"); } catch (ee) {
        request = null;
      }}}
  if (!request) alert("Browser couldn't make a request object.");

  request.open('GET', uri, true);
  request.onreadystatechange = function() {
    if (request.readyState != 4) return;
    if (((request.status>=200) && (request.status<300)) ||
  (request.status == 304)) {
       data = request.responseText; //request.responseXML.firstChild.nodeValue;
      if (callback!=null) { callback(data); }
    }
    else { 
      alert('Error while fetching URI ' + uri);
    }
  }
  request.send(null);
  delete request;
}

function ajax_call(func, callback, args) {
  var uri = '/ajax/' + encodeURIComponent(func) + '/';
  var i;
  if (args.length > 0) {
    uri += '?'
    for (i = 0; i < args.length; ++i) {
      if (i > 0) { uri += '&' };
      uri += 'arg' + i + '=' + encodeURIComponent(args[i]);
    }
  }
  fetchURI(uri, callback);
}

function check_syn() {
 var atts = document.getElementById('attrs').value;
 var deps = document.getElementById('deps').value;
 ajax_call('MYSYNTAX', synback, [atts, deps]);
}

function ajax_bcnf_i (deps, attrs2, hist, callback) {
    ajax_call('BCNFI', icallback, [deps, attrs2, hist, document.getElementById('expl').checked]);
}

function normal1() {
     ajax_normalize(document.getElementById('attrs2').value,
     document.getElementById('deps').value, callback);
}

