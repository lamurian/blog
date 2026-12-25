// Notes filter. Progressive enhancement: the box stays hidden without JavaScript.
(function () {
  var box = document.getElementById('notes-filter');
  if (!box) return;
  var input = document.getElementById('notes-query');
  var count = document.getElementById('notes-count');
  var results = document.getElementById('notes-results');
  var limit = 50;
  var index; // Promise, set on first use.

  function load() {
    if (!index) {
      index = fetch(box.dataset.index)
        .then(function (response) {
          if (!response.ok) throw new Error(response.status);
          return response.json();
        })
        .then(function (notes) {
          return notes.map(function (note) {
            var text = [note.title, note.description].concat(note.tags || []);
            return { title: note.title, slug: note.slug, text: text.join(' ').toLowerCase() };
          });
        })
        .catch(function (error) {
          index = undefined; // Try again on the next keystroke.
          throw error;
        });
    }
    return index;
  }

  function item(note) {
    var li = document.createElement('li');
    var a = document.createElement('a');
    a.href = box.dataset.base + encodeURIComponent(note.slug) + '/';
    a.textContent = note.title;
    li.appendChild(a);
    return li;
  }

  // Every word of the query must appear in the title, description or tags.
  function show() {
    var query = input.value;
    var words = query.toLowerCase().split(/\s+/).filter(Boolean);
    if (!words.length) {
      results.replaceChildren();
      count.textContent = '';
      return;
    }
    load().then(function (notes) {
      if (input.value !== query) return; // A newer query will render.
      var found = notes.filter(function (note) {
        return words.every(function (word) { return note.text.indexOf(word) !== -1; });
      });
      results.replaceChildren.apply(results, found.slice(0, limit).map(item));
      count.textContent = found.length === 0 ? 'No matches'
        : found.length === 1 ? '1 match'
          : found.length + ' matches' + (found.length > limit ? ', showing ' + limit : '');
    }, function () {
      results.replaceChildren();
      count.textContent = 'The notes index could not be loaded.';
    });
  }

  input.addEventListener('input', show);

  document.addEventListener('keydown', function (event) {
    if (event.ctrlKey || event.metaKey || event.altKey || event.isComposing) return;
    var target = event.target;
    var typing = target.isContentEditable || /^(INPUT|TEXTAREA|SELECT)$/.test(target.tagName);
    if (event.key === '/' && !typing) {
      event.preventDefault();
      input.focus();
    } else if (event.key === 'Escape' && input.value) {
      event.preventDefault();
      if (results.contains(target)) input.focus();
      input.value = '';
      show();
    }
  });

  box.hidden = false;
  show(); // The browser may restore a value on back navigation.
})();
