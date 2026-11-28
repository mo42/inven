// Photo editor for the add/edit item form: after a photo is picked (or taken
// with the camera), show it in a crop editor (Cropper.js) and upload only the
// cropped part, scaled down and re-encoded as JPEG.

const MAX_PHOTO_SIZE = 1600; // longest side of the uploaded image, in pixels
const JPEG_QUALITY = 0.88;

document.addEventListener('DOMContentLoaded', () => {
  const form = document.querySelector('form.edit-form');
  const input = document.getElementById('item-photo');
  const editor = document.getElementById('photo-editor');
  if (!form || !input || !editor) return;

  const image = editor.querySelector('.photo-editor-image');
  const message = document.querySelector('.photo-editor-message');
  const submitBtn = form.querySelector('button[type="submit"]');
  let cropper = null;
  let objectUrl = null;

  function closeEditor() {
    if (cropper) cropper.destroy();
    cropper = null;
    if (objectUrl) URL.revokeObjectURL(objectUrl);
    objectUrl = null;
    image.removeAttribute('src');
    editor.hidden = true;
  }

  function showMessage(text) {
    message.textContent = text;
    message.hidden = !text;
  }

  input.addEventListener('change', () => {
    closeEditor();
    showMessage('');
    const file = input.files && input.files[0];
    if (!file) return;
    if (typeof Cropper === 'undefined') return; // no editor: upload as is

    objectUrl = URL.createObjectURL(file);
    image.onload = () => {
      cropper = new Cropper(image, {
        viewMode: 1,          // keep the crop box inside the image
        autoCropArea: 1,      // start with the whole image selected
        dragMode: 'move',     // dragging outside the box moves the image
        background: false,
        responsive: true,
      });
      setAspect(editor.querySelector('[data-aspect].active')?.dataset.aspect || 'NaN');
    };
    image.onerror = () => {
      // E.g. HEIC photos in browsers that cannot display them.
      closeEditor();
      showMessage('This browser cannot display the photo for cropping; it will be uploaded as it is.');
    };
    image.src = objectUrl;
    editor.hidden = false;
  });

  function setAspect(value) {
    editor.querySelectorAll('[data-aspect]').forEach(btn => {
      btn.classList.toggle('active', btn.dataset.aspect === value);
    });
    if (cropper) cropper.setAspectRatio(Number(value));
  }

  editor.addEventListener('click', e => {
    const btn = e.target.closest('button');
    if (!btn) return;
    e.preventDefault();
    if (btn.dataset.aspect) setAspect(btn.dataset.aspect);
    if (!cropper) return;
    if (btn.dataset.rotate) cropper.rotate(Number(btn.dataset.rotate));
    if (btn.dataset.action === 'reset') cropper.reset();
    if (btn.dataset.action === 'cancel') {
      input.value = '';
      closeEditor();
    }
  });

  // With a cropped photo, send the form ourselves so the upload contains the
  // cropped JPEG instead of the original file.
  form.addEventListener('submit', e => {
    if (!cropper) return;
    e.preventDefault();
    const canvas = cropper.getCroppedCanvas({
      maxWidth: MAX_PHOTO_SIZE,
      maxHeight: MAX_PHOTO_SIZE,
      fillColor: '#fff', // JPEG has no transparency
      imageSmoothingQuality: 'high',
    });
    if (!canvas) {
      showMessage('Could not crop the photo.');
      return;
    }
    submitBtn.disabled = true;
    canvas.toBlob(async blob => {
      try {
        const data = new FormData(form);
        data.set('photo', blob, 'photo.jpg');
        const response = await fetch(form.action, { method: 'POST', body: data });
        if (!response.ok) throw new Error(await response.text());
        window.location.href = response.redirected ? response.url : '/';
      } catch (err) {
        showMessage(`Saving failed: ${err.message}`);
        submitBtn.disabled = false;
      }
    }, 'image/jpeg', JPEG_QUALITY);
  });

  // Coming from the photo of an item card: highlight the photo field.
  if (window.location.hash === '#photo') {
    const group = input.closest('.form-group');
    group.classList.add('highlight');
    group.scrollIntoView({ block: 'center' });
  }
});
