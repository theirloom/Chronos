/**
 * @license
 * SPDX-License-Identifier: Apache-2.0
 */
import { GoogleGenAI, GenerateContentResponse } from '@google/genai';

// Let TypeScript know that global libraries are available
declare const hljs: any;
declare const marked: any;
declare const mammoth: any;
declare const html2pdf: any;

function App() {
  // Session storage for error history
  let errorHistory: string[] = [];
  // Storage for selected files
  let selectedFiles: File[] = [];

  const root = document.getElementById('root')!;
  root.innerHTML = `
    <main>
      <h1>R Markdown File Generator</h1>
      <p>Use Gemini to generate a professional R Markdown file based on your data or research goals.</p>
      
      <div class="prompt-section">
        <label for="prompt-input">Prompt & Research Context:</label>
        <div class="editor-container">
          <pre><code id="prompt-input" class="language-markdown" contenteditable="true" spellcheck="false" aria-label="Prompt for R Markdown file generation"></code></pre>
        </div>
        
        <div class="filename-override-container">
          <label for="report-name-input">Report Name / Entity Name (Override):</label>
          <input type="text" id="report-name-input" placeholder="e.g. Tesla_Q4_Analysis" />
          <small>Leave empty for auto-inference from prompt and files.</small>
        </div>

        <div class="file-upload-container">
            <label for="file-input" class="file-upload-label">
              <span class="upload-icon">📎</span> Attach Data/Images/Code
            </label>
            <input type="file" id="file-input" multiple accept=".py,.r,.R,.pdf,.docx,.jpg,.jpeg,.png,.webp,.md" class="hidden-input" />
            <div id="file-list" class="file-list"></div>
        </div>
      </div>

      <div class="options-section">
        <div class="option-group">
            <input type="checkbox" id="thinking-mode-checkbox" />
            <label for="thinking-mode-checkbox">Deep Reasoning Mode (Gemini 3 Pro)</label>
        </div>
        <div class="option-group">
            <input type="checkbox" id="unique-geoms-checkbox" />
            <label for="unique-geoms-checkbox">Creative Plotting (Unique Geoms)</label>
        </div>
        <div class="option-group">
            <input type="checkbox" id="sankey-checkbox" />
            <label for="sankey-checkbox">Force Sankey Diagram</label>
        </div>
        <div class="option-group">
            <input type="checkbox" id="search-grounding-checkbox" />
            <label for="search-grounding-checkbox" style="color: #1a73e8; font-weight: bold;">🌍 Use Real-world Data (Google Search)</label>
        </div>
        <div class="option-group">
            <label for="layout-select">Graph Layout:</label>
            <select id="layout-select">
                <optgroup label="R (igraph/ggraph)">
                    <option value="nicely">Auto (Nicely)</option>
                    <option value="circle">Circle</option>
                    <option value="tree">Tree / Hierarchy</option>
                    <option value="grid">Grid</option>
                    <option value="linear">Linear</option>
                    <option value="kk">Kamada-Kawai (KK)</option>
                    <option value="fr">Fruchterman-Reingold (FR)</option>
                    <option value="drl">DrL (Large Graphs)</option>
                </optgroup>
                <optgroup label="Python (NetworkX)">
                    <option value="spring">Spring (Force-Directed)</option>
                    <option value="shell">Shell</option>
                    <option value="spectral">Spectral</option>
                    <option value="spiral">Spiral</option>
                    <option value="circular">Circular (NetworkX)</option>
                </optgroup>
            </select>
        </div>
      </div>

      <fieldset class="emphasis-section">
        <legend>Library Specializations</legend>
        <div class="emphasis-grid">
          <div class="checkbox-wrapper">
            <input type="checkbox" id="pkg-ggstatsplot" name="pkg-emphasis" value="ggstatsplot">
            <label for="pkg-ggstatsplot">ggstatsplot</label>
          </div>
          <div class="checkbox-wrapper">
            <input type="checkbox" id="pkg-patchwork" name="pkg-emphasis" value="patchwork">
            <label for="pkg-patchwork">patchwork</label>
          </div>
          <div class="checkbox-wrapper">
            <input type="checkbox" id="pkg-ggridges" name="pkg-emphasis" value="ggridges">
            <label for="pkg-ggridges">ggridges</label>
          </div>
          <div class="checkbox-wrapper">
            <input type="checkbox" id="pkg-ggpubr" name="pkg-emphasis" value="ggpubr">
            <label for="pkg-ggpubr">ggpubr</label>
          </div>
          <div class="checkbox-wrapper">
            <input type="checkbox" id="pkg-ggally" name="pkg-emphasis" value="GGally">
            <label for="pkg-ggally">GGally</label>
          </div>
          <div class="checkbox-wrapper">
            <input type="checkbox" id="pkg-hrbrthemes" name="pkg-emphasis" value="hrbrthemes">
            <label for="pkg-hrbrthemes">hrbrthemes</label>
          </div>
          <div class="checkbox-wrapper">
            <input type="checkbox" id="pkg-shiny" name="pkg-emphasis" value="shiny">
            <label for="pkg-shiny">shiny</label>
          </div>
          <div class="checkbox-wrapper">
            <input type="checkbox" id="pkg-rmarkdown" name="pkg-emphasis" value="rmarkdown">
            <label for="pkg-rmarkdown">rmarkdown</label>
          </div>
          <div class="checkbox-wrapper">
            <input type="checkbox" id="pkg-datatable" name="pkg-emphasis" value="data.table">
            <label for="pkg-datatable">data.table</label>
          </div>
          <div class="checkbox-wrapper">
            <input type="checkbox" id="pkg-caret" name="pkg-emphasis" value="caret">
            <label for="pkg-caret">caret</label>
          </div>
          <div class="checkbox-wrapper">
            <input type="checkbox" id="pkg-reticulate" name="pkg-emphasis" value="reticulate">
            <label for="pkg-reticulate">reticulate (Python)</label>
          </div>
          <div class="checkbox-wrapper">
            <input type="checkbox" id="pkg-sf" name="pkg-emphasis" value="sf">
            <label for="pkg-sf">sf (Spatial Mapping)</label>
          </div>
          <div class="checkbox-wrapper">
            <input type="checkbox" id="pkg-geom-raster" name="pkg-emphasis" value="geom_raster">
            <label for="pkg-geom-raster">geom_raster (Images)</label>
          </div>
        </div>
      </fieldset>

      <div class="action-buttons">
        <button id="generate-btn">Generate .Rmd File</button>
        <button id="visualize-btn" class="visualize-btn">Visual Infographics</button>
        <button id="cartoon-btn" class="cartoon-btn">Hand-Drawn Style (xkcd)</button>
      </div>

      <fieldset id="debugging-section" class="hidden">
        <legend>Debugging Assistant</legend>
        <p>Paste the full error message from R/RStudio. The AI will provide a fix.</p>
        <label for="error-input">R Error Message:</label>
        <textarea id="error-input" rows="8" placeholder="e.g., Error: could not find function &quot;ggplot&quot;"></textarea>
      </fieldset>

      <div id="loading" class="hidden" role="status" aria-live="polite">Generating...</div>

      <div class="result-section">
        <div class="result-pane" id="code-pane">
          <div class="result-header">
            <h2>Generated .Rmd Code</h2>
            <div class="result-actions">
              <button id="report-error-btn" class="secondary-btn" disabled>Report Error</button>
              <button id="copy-btn" disabled>Copy</button>
              <button id="copy-pdf-script-btn" class="colab-btn" disabled>Copy PDF Script</button>
              <button id="download-html-btn" disabled>Download HTML</button>
              <button id="download-btn" disabled>Download .Rmd</button>
            </div>
          </div>
          <div id="grounding-sources" class="grounding-sources hidden"></div>
          <pre><code id="result-output"></code></pre>

          <div id="docker-kit-section" class="docker-kit hidden">
            <div class="docker-header">
              <h3>Docker Render Kit</h3>
              <span class="badge success">Full R Environment (CRAN-Ready)</span>
            </div>
            <p>This kit builds a custom container with <strong>LaTeX</strong> and <strong>system libraries</strong> to execute your R code and generate actual PDFs.</p>
            <div class="docker-actions">
              <button id="copy-docker-btn" class="small-btn">Copy Render Command</button>
              <button id="download-dockerfile-btn" class="small-btn">Download Dockerfile</button>
            </div>
          </div>
        </div>
        <div class="result-pane" id="preview-pane">
          <div class="result-header">
            <div class="tab-switcher">
              <button id="tab-preview" class="active">Live Preview (Markdown)</button>
              <button id="tab-render">Render & View (Visual Output)</button>
            </div>
            <div class="result-actions">
               <button id="view-pdf-btn" disabled class="pdf-btn">Visual Snapshot (PDF)</button>
            </div>
          </div>
          <div id="preview-output" class="preview-container"></div>
          <div id="render-output-container" class="preview-container hidden">
            <iframe id="render-frame" title="Rendered R Output"></iframe>
          </div>
        </div>
      </div>
    </main>
  `;

  const promptInput = document.getElementById('prompt-input') as HTMLElement;
  const reportNameInput = document.getElementById('report-name-input') as HTMLInputElement;
  const generateBtn = document.getElementById('generate-btn') as HTMLButtonElement;
  const visualizeBtn = document.getElementById('visualize-btn') as HTMLButtonElement;
  const cartoonBtn = document.getElementById('cartoon-btn') as HTMLButtonElement;
  const loadingIndicator = document.getElementById('loading')!;
  const resultOutput = document.getElementById('result-output')!;
  const resultContainer = resultOutput.parentElement as HTMLPreElement;
  const copyBtn = document.getElementById('copy-btn') as HTMLButtonElement;
  const downloadBtn = document.getElementById('download-btn') as HTMLButtonElement;
  const downloadHtmlBtn = document.getElementById('download-html-btn') as HTMLButtonElement;
  const viewPdfBtn = document.getElementById('view-pdf-btn') as HTMLButtonElement;
  const copyPdfScriptBtn = document.getElementById('copy-pdf-script-btn') as HTMLButtonElement;
  const copyDockerBtn = document.getElementById('copy-docker-btn') as HTMLButtonElement;
  const downloadDockerfileBtn = document.getElementById('download-dockerfile-btn') as HTMLButtonElement;
  const dockerKitSection = document.getElementById('docker-kit-section') as HTMLElement;

  const thinkingModeCheckbox = document.getElementById('thinking-mode-checkbox') as HTMLInputElement;
  const searchGroundingCheckbox = document.getElementById('search-grounding-checkbox') as HTMLInputElement;
  const previewOutput = document.getElementById('preview-output')!;
  const renderOutputContainer = document.getElementById('render-output-container')!;
  const renderFrame = document.getElementById('render-frame') as HTMLIFrameElement;
  const tabPreviewBtn = document.getElementById('tab-preview') as HTMLButtonElement;
  const tabRenderBtn = document.getElementById('tab-render') as HTMLButtonElement;
  const reportErrorBtn = document.getElementById('report-error-btn') as HTMLButtonElement;
  const debuggingSection = document.getElementById('debugging-section') as HTMLElement;
  const errorInput = document.getElementById('error-input') as HTMLTextAreaElement;
  const layoutSelect = document.getElementById('layout-select') as HTMLSelectElement;
  const fileInput = document.getElementById('file-input') as HTMLInputElement;
  const fileListContainer = document.getElementById('file-list') as HTMLDivElement;
  const groundingSourcesContainer = document.getElementById('grounding-sources') as HTMLDivElement;

  // Configure marked
  marked.setOptions({
    gfm: true,
    breaks: true,
    highlight: function(code: string, lang: string) {
        const language = hljs.getLanguage(lang) ? lang : 'plaintext';
        return hljs.highlight(code, { language, ignoreIllegals: true }).value;
    },
  });

  const switchTab = (tab: 'preview' | 'render') => {
    if (tab === 'preview') {
      tabPreviewBtn.classList.add('active');
      tabRenderBtn.classList.remove('active');
      previewOutput.classList.remove('hidden');
      renderOutputContainer.classList.add('hidden');
    } else {
      tabPreviewBtn.classList.remove('active');
      tabRenderBtn.classList.add('active');
      previewOutput.classList.add('hidden');
      renderOutputContainer.classList.remove('hidden');
    }
  };

  tabPreviewBtn.addEventListener('click', () => switchTab('preview'));
  tabRenderBtn.addEventListener('click', async () => {
    switchTab('render');
    if (!renderFrame.srcdoc || renderFrame.srcdoc === '<html><body>Loading rendering...</body></html>') {
      await handleRenderSimulation();
    }
  });

  const renderPreview = async (rmdContent: string) => {
    if (!rmdContent.trim()) {
      previewOutput.innerHTML = '';
      return;
    }
    renderFrame.srcdoc = ''; // Reset simulation when code changes
    let yamlContent = '';
    let markdownContent = rmdContent;
    const yamlMatch = rmdContent.match(/^---\s*\n([\s\S]*?)\n---\s*\n/);
    if (yamlMatch) {
      yamlContent = yamlMatch[1];
      markdownContent = rmdContent.substring(yamlMatch[0].length);
    }
    
    // Process markdown to replace local image references with base64 for Live Preview
    let displayMarkdown = markdownContent;
    for (const file of selectedFiles) {
        if (file.name.match(/\.(jpeg|jpg|png|webp)$/i)) {
             try {
                 const base64 = await readFileAsBase64(file);
                 let mimeType = 'image/png';
                 if (file.name.toLowerCase().endsWith('.jpg') || file.name.toLowerCase().endsWith('.jpeg')) mimeType = 'image/jpeg';
                 if (file.name.toLowerCase().endsWith('.webp')) mimeType = 'image/webp';
                 
                 const dataUri = `data:${mimeType};base64,${base64}`;
                 // Replace markdown image syntax ![alt](filename) -> ![alt](dataUri)
                 // Matches ![...](filename)
                 const regexMd = new RegExp(`!\\[(.*?)\\]\\(${escapeRegExp(file.name)}\\)`, 'g');
                 displayMarkdown = displayMarkdown.replace(regexMd, `![$1](${dataUri})`);
                 
                 // Replace HTML img tag syntax <img src="filename" ...>
                 const regexHtml = new RegExp(`src=["']${escapeRegExp(file.name)}["']`, 'g');
                 displayMarkdown = displayMarkdown.replace(regexHtml, `src="${dataUri}"`);
             } catch (e) { console.error(e); }
        }
    }

    const processedMarkdown = displayMarkdown.replace(/^```\{r[^\}]*\}/gm, '```r')
                                             .replace(/^```\{python[^\}]*\}/gm, '```python');
    const yamlHtml = yamlContent 
      ? `<div class="preview-yaml"><h3>YAML Header</h3><pre><code class="language-yaml">${hljs.highlight(yamlContent, {language: 'yaml'}).value}</code></pre></div>`
      : '';
    const contentHtml = marked.parse(processedMarkdown);
    previewOutput.innerHTML = yamlHtml + contentHtml;
  };

  const escapeRegExp = (string: string) => {
    return string.replace(/[.*+?^${}()|[\]\\]/g, '\\$&'); 
  }

  const handleRenderSimulation = async () => {
    const code = resultOutput.textContent || '';
    if (!code) return;

    renderFrame.srcdoc = '<html><body style="font-family: sans-serif; padding: 20px; color: #666;">Rendering simulation starting...</body></html>';
    
    try {
      const ai = new GoogleGenAI({apiKey: process.env.API_KEY});
      const response = await ai.models.generateContent({
        model: 'gemini-3-flash-preview',
        contents: `You are an R Markdown rendering engine.
Based on the following R Markdown code, generate a COMPLETE, self-contained HTML document that mimics the output of 'rmarkdown::render()'.
- Include high-fidelity plots as base64 data URIs or high-quality SVGs.
- Include tables formatted with CSS.
- Ensure all text and code blocks are presented in a professional RStudio HTML report style.
- The output MUST be a single string of HTML code.

R Markdown Code:
${code}`,
      });

      let html = response.text || '<html><body>Render failed.</body></html>';
      
      // Inject uploaded images into the generated HTML
      for (const file of selectedFiles) {
          if (file.name.match(/\.(jpeg|jpg|png|webp)$/i)) {
              try {
                  const base64 = await readFileAsBase64(file);
                  let mimeType = 'image/png';
                  if (file.name.toLowerCase().endsWith('.jpg') || file.name.toLowerCase().endsWith('.jpeg')) mimeType = 'image/jpeg';
                  if (file.name.toLowerCase().endsWith('.webp')) mimeType = 'image/webp';
                  
                  const dataUri = `data:${mimeType};base64,${base64}`;
                  // Replace src="filename" with base64 data URI
                  const regex = new RegExp(`src=["']${escapeRegExp(file.name)}["']`, 'g');
                  html = html.replace(regex, `src="${dataUri}"`);
              } catch (e) { console.error(e); }
          }
      }

      renderFrame.srcdoc = html;
    } catch (err) {
      console.error(err);
      renderFrame.srcdoc = '<html><body>Error generating visual render. Please use the Docker Kit for actual execution.</body></html>';
    }
  };

  const inferEntityName = (files: File[]): string => {
    if (files.length === 0) return '';
    const noiseWords = [/data[-_]?/gi, /report[-_]?/gi, /analysis[-_]?/gi, /final[-_]?/gi, /v\d+/gi];
    let name = files[0].name;
    name = name.replace(/\.[^/.]+$/, "");
    noiseWords.forEach(pattern => { name = name.replace(pattern, ""); });
    name = name.replace(/[-_]/g, " ").trim();
    return name.split(/\s+/).map(w => w.charAt(0).toUpperCase() + w.slice(1).toLowerCase()).join("_");
  };

  const updateFileList = () => {
      fileListContainer.innerHTML = '';
      selectedFiles.forEach((file, index) => {
          const fileItem = document.createElement('div');
          fileItem.className = 'file-item';
          const nameSpan = document.createElement('span');
          nameSpan.textContent = file.name;
          const removeBtn = document.createElement('span');
          removeBtn.className = 'file-remove';
          removeBtn.textContent = '×';
          removeBtn.onclick = () => {
              selectedFiles.splice(index, 1);
              updateFileList();
              if (!reportNameInput.value) {
                const inferred = inferEntityName(selectedFiles);
                if (inferred) reportNameInput.placeholder = `Auto-inferred: ${inferred}`;
              }
          };
          fileItem.appendChild(nameSpan);
          fileItem.appendChild(removeBtn);
          fileListContainer.appendChild(fileItem);
      });
      if (!reportNameInput.value) {
        const inferred = inferEntityName(selectedFiles);
        if (inferred) {
          reportNameInput.placeholder = `Auto-inferred: ${inferred}`;
        } else {
          reportNameInput.placeholder = "e.g. Tesla_Q4_Analysis";
        }
      }
  };

  fileInput.addEventListener('change', (e) => {
      const input = e.target as HTMLInputElement;
      if (input.files) {
          selectedFiles = [...selectedFiles, ...Array.from(input.files)];
          updateFileList();
          input.value = '';
      }
  });

  const readFileAsBase64 = (file: File): Promise<string> => {
    return new Promise((resolve, reject) => {
        const reader = new FileReader();
        reader.onload = () => resolve((reader.result as string).split(',')[1]);
        reader.onerror = reject;
        reader.readAsDataURL(file);
    });
  };

  const readFileAsText = (file: File): Promise<string> => {
    return new Promise((resolve, reject) => {
        const reader = new FileReader();
        reader.onload = () => resolve(reader.result as string);
        reader.onerror = reject;
        reader.readAsText(file);
    });
  };

  const readFileAsArrayBuffer = (file: File): Promise<ArrayBuffer> => {
    return new Promise((resolve, reject) => {
        const reader = new FileReader();
        reader.onload = () => resolve(reader.result as ArrayBuffer);
        reader.onerror = reject;
        reader.readAsArrayBuffer(file);
    });
  };
  
  const processFiles = async (files: File[]): Promise<any[]> => {
    const fileParts: any[] = [];
    for (const file of files) {
        const lowerName = file.name.toLowerCase();
        if (lowerName.endsWith('.pdf')) {
             try {
                 const base64 = await readFileAsBase64(file);
                 fileParts.push({ inlineData: { mimeType: 'application/pdf', data: base64 } });
             } catch (e) { console.error(e); }
        } else if (lowerName.match(/\.(jpeg|jpg|png|webp)$/)) {
             try {
                 const base64 = await readFileAsBase64(file);
                 let mimeType = 'image/png';
                 if (lowerName.endsWith('.jpg') || lowerName.endsWith('.jpeg')) mimeType = 'image/jpeg';
                 if (lowerName.endsWith('.webp')) mimeType = 'image/webp';
                 fileParts.push({ text: `Image Filename: "${file.name}"` });
                 fileParts.push({ inlineData: { mimeType, data: base64 } });
             } catch (e) { console.error(e); }
        } else if (lowerName.endsWith('.docx')) {
             try {
                 const arrayBuffer = await readFileAsArrayBuffer(file);
                 const result = await mammoth.convertToRawText({ arrayBuffer });
                 fileParts.push({ text: `\n\n### Attached File Content ("${file.name}"):\n${result.value}\n` });
             } catch (e) { console.error(e); }
        } else {
             try {
                 const text = await readFileAsText(file);
                 fileParts.push({ text: `\n\n### Attached Code/Data ("${file.name}"):\n\`\`\`\n${text}\n\`\`\`\n` });
             } catch (e) { console.error(e); }
        }
    }
    return fileParts;
  };

  const PLACEHOLDER_TEXT = `Examples of effective prompts:

Task: Create a PDF report to analyze the 'iris' dataset.
1. Set output to 'pdf_document'.
2. Use 'knitr::kable()' for tables.
3. Create a ggplot scatter plot of dimensions.

---

Task: Interactive Oil Market Analysis.
1. Load 'dplyr', 'ggplot2', and 'plotly'.
2. Use Google Search grounding for REAL 2024/2025 price data.
3. Flag whether data is real or synthetic.`;

  promptInput.setAttribute('data-placeholder', PLACEHOLDER_TEXT);
  hljs.highlightElement(promptInput);

  promptInput.addEventListener('focus', () => {
    const text = promptInput.textContent;
    promptInput.innerHTML = '';
    promptInput.textContent = text;
  });

  promptInput.addEventListener('blur', () => { hljs.highlightElement(promptInput); });

  promptInput.addEventListener('paste', (event) => {
    event.preventDefault();
    const text = event.clipboardData?.getData('text/plain') || '';
    document.execCommand('insertText', false, text);
  });
  
  reportErrorBtn.addEventListener('click', () => {
    debuggingSection.classList.toggle('hidden');
    if (debuggingSection.classList.contains('hidden')) {
        reportErrorBtn.textContent = 'Report Error';
        generateBtn.textContent = 'Generate .Rmd File';
        errorInput.value = '';
    } else {
        reportErrorBtn.textContent = 'Cancel Report';
        generateBtn.textContent = 'Regenerate & Fix';
        debuggingSection.scrollIntoView({ behavior: 'smooth' });
        errorInput.focus();
    }
  });

  const handleGeneration = async (mode: 'standard' | 'infographic' | 'cartoon') => {
    const userPrompt = promptInput.textContent || '';
    if (!userPrompt.trim() && selectedFiles.length === 0) {
      alert('Please enter a prompt or attach a file.');
      return;
    }
    const errorLog = errorInput.value.trim();
    if (errorLog && !errorHistory.includes(errorLog)) {
        errorHistory.push(errorLog);
    }
    const selectedLayout = layoutSelect.value || 'nicely';
    loadingIndicator.classList.remove('hidden');
    groundingSourcesContainer.classList.add('hidden');
    groundingSourcesContainer.innerHTML = '';
    
    if (mode === 'infographic') { loadingIndicator.textContent = 'Designing Infographics...'; } 
    else if (mode === 'cartoon') { loadingIndicator.textContent = 'Sketching Hand-Drawn Cartoons (xkcd Style)...'; } 
    else { loadingIndicator.textContent = 'Generating...'; }

    generateBtn.disabled = true;
    visualizeBtn.disabled = true;
    cartoonBtn.disabled = true;
    copyBtn.disabled = true;
    downloadBtn.disabled = true;
    downloadHtmlBtn.disabled = true;
    viewPdfBtn.disabled = true;
    copyPdfScriptBtn.disabled = true;
    reportErrorBtn.disabled = true;
    resultOutput.textContent = '';
    previewOutput.innerHTML = '';
    renderFrame.srcdoc = '';
    resultContainer.classList.remove('error');
    dockerKitSection.classList.add('hidden');
    switchTab('preview');

    let success = false;
    const maxRetries = 2;

    for (let attempt = 1; attempt <= maxRetries; attempt++) {
      try {
        const ai = new GoogleGenAI({apiKey: process.env.API_KEY});
        const selectedPackages = Array.from(document.querySelectorAll<HTMLInputElement>('input[name="pkg-emphasis"]:checked')).map(cb => cb.value);

        let targetModel = thinkingModeCheckbox.checked ? 'gemini-3-pro-preview' : 'gemini-3-flash-preview';
        if (searchGroundingCheckbox.checked) targetModel = 'gemini-3-flash-preview';

        let baseSystemInstruction = `You are an expert in R Markdown and Data Visualization.
**CRITICAL RULES:**
- Return ONLY the raw .Rmd file content.
- Start with YAML (---).
- No conversational text or markdown code block wrapping.
- ALWAYS wrap plotting commands in \`tryCatch\` with simple fallbacks.
- Use layout '${selectedLayout}' for any networks.
- Reference attached images by their EXACT filename (e.g., "image.png"). Do not use absolute paths.

**DATA SOURCE & FLAGGING:**
- If Google Search Grounding is ENABLED: Use real-world figures found in search.
- If Google Search Grounding is DISABLED: Use synthetic data.
- Clearly label the data origin at the start of the report.`;

        if (mode === 'infographic') {
          baseSystemInstruction += `\n\n**MODE: INFOGRAPHIC.** Visualize each concept with elegant ggraph/ggplot blocks. Interleave text and code chunks to tell a visual story.`;
        } else if (mode === 'cartoon') {
          baseSystemInstruction += `\n\n**MODE: HAND-DRAWN (xkcd STYLE):**
- **MANDATORY:** You MUST use Python code chunks (\\\` \\\` \\\` {python} \\\` \\\` \\\`) via the \`reticulate\` library.
- **SETUP:** Import \`matplotlib.pyplot as plt\`.
- **THEME:** Wrap all drawing code in \`with plt.xkcd():\`.
- **CHARACTERS:**
  - Heads MUST be drawn using \`plt.scatter(x, y, s=500, color='black')\`.
  - Bodies and limbs MUST be drawn using \`plt.plot\`.
- **SPEECH BUBBLES:** Use \`plt.annotate\`.`;
        }

        const modelConfig: any = {
          systemInstruction: baseSystemInstruction + (selectedPackages.length ? `\n\nEmphasize: ${selectedPackages.join(', ')}.` : ''),
        };
        
        if (searchGroundingCheckbox.checked) {
          modelConfig.tools = [{ googleSearch: {} }];
        }
        
        const fileParts = await processFiles(selectedFiles);
        let finalUserPrompt = userPrompt;
        
        if (thinkingModeCheckbox.checked) {
          modelConfig.thinkingConfig = { thinkingBudget: 32768 };
        }
        
        if (errorHistory.length > 0) {
          finalUserPrompt += `\n\n**DEBUGGING:** Avoid these previously reported errors: ${errorHistory.join('; ')}`;
        }
        
        if (searchGroundingCheckbox.checked) {
          const response = await ai.models.generateContent({
            model: targetModel,
            contents: { parts: [ { text: finalUserPrompt }, ...fileParts ] },
            config: modelConfig,
          });
          resultOutput.textContent = response.text || '';
          const groundingChunks = response.candidates?.[0]?.groundingMetadata?.groundingChunks;
          if (groundingChunks?.length) {
            groundingSourcesContainer.innerHTML = '<strong>Verified Sources:</strong>';
            const sourceList = document.createElement('ul');
            groundingChunks.forEach((chunk: any) => {
              if (chunk.web?.uri) {
                const li = document.createElement('li');
                const a = document.createElement('a');
                a.href = chunk.web.uri; a.target = '_blank';
                a.textContent = chunk.web.title || chunk.web.uri;
                li.appendChild(a); sourceList.appendChild(li);
              }
            });
            if (sourceList.children.length) {
              groundingSourcesContainer.appendChild(sourceList);
              groundingSourcesContainer.classList.remove('hidden');
            }
          }
        } else {
          const response = await ai.models.generateContentStream({
            model: targetModel,
            contents: { parts: [ { text: finalUserPrompt }, ...fileParts ] },
            config: modelConfig,
          });
          let firstChunk = true;
          for await (const chunk of response) {
            const c = chunk as GenerateContentResponse;
            if (firstChunk) { resultOutput.textContent = ''; firstChunk = false; }
            resultOutput.textContent += c.text || '';
          }
        }

        hljs.highlightElement(resultOutput);
        renderPreview(resultOutput.textContent || '');
        success = true;
        break;

      } catch (error) {
        console.error(error);
        if (attempt < maxRetries) {
          const delay = 10000;
          await new Promise(resolve => setTimeout(resolve, delay));
        } else {
          resultOutput.textContent = `Error: Generation failed. Please try again.`;
          resultContainer.classList.add('error');
        }
      }
    }

    loadingIndicator.classList.add('hidden');
    generateBtn.disabled = visualizeBtn.disabled = cartoonBtn.disabled = false;
    if (success && resultOutput.textContent) {
      copyBtn.disabled = downloadBtn.disabled = copyPdfScriptBtn.disabled = reportErrorBtn.disabled = downloadHtmlBtn.disabled = viewPdfBtn.disabled = false;
      dockerKitSection.classList.remove('hidden');
    }
  };

  const getFinalFilename = (extension: string): string => {
    let name = reportNameInput.value.trim();
    if (!name) name = inferEntityName(selectedFiles);
    if (!name) name = "report";
    return `${name}_${Date.now()}.${extension}`;
  };

  const downloadFile = (content: string, filename: string, type: string) => {
    const blob = new Blob([content], { type });
    const a = document.createElement('a');
    a.href = URL.createObjectURL(blob);
    a.download = filename;
    a.click();
  };

  generateBtn.addEventListener('click', () => handleGeneration('standard'));
  visualizeBtn.addEventListener('click', () => handleGeneration('infographic'));
  cartoonBtn.addEventListener('click', () => handleGeneration('cartoon'));
  
  copyBtn.addEventListener('click', () => {
    navigator.clipboard.writeText(resultOutput.textContent || '').then(() => {
      copyBtn.textContent = 'Copied!';
      setTimeout(() => copyBtn.textContent = 'Copy', 2000);
    });
  });

  viewPdfBtn.addEventListener('click', async () => {
    // If we are in render tab, snapshot that, otherwise snapshot preview
    const target = tabRenderBtn.classList.contains('active') ? renderFrame.contentDocument?.body : document.getElementById('preview-output');
    if (!target) return;

    const element = target.cloneNode(true) as HTMLElement;
    element.style.maxHeight = 'none';
    element.style.overflow = 'visible';
    element.style.height = 'auto';
    element.style.width = '800px'; 
    element.style.padding = '40px';
    element.style.position = 'absolute';
    element.style.left = '-9999px';
    element.style.top = '0';
    element.style.backgroundColor = '#ffffff';
    document.body.appendChild(element);

    const opt = {
      margin:       0.5,
      filename:     getFinalFilename('pdf'),
      image:        { type: 'jpeg', quality: 0.98 },
      html2canvas:  { scale: 2, useCORS: true, backgroundColor: '#ffffff' },
      jsPDF:        { unit: 'in', format: 'letter', orientation: 'portrait' }
    };

    try {
      await html2pdf().set(opt).from(element).save();
    } catch (err) {
      console.error(err);
      alert('Snapshot failed.');
    } finally {
      document.body.removeChild(element);
    }
  });

  copyPdfScriptBtn.addEventListener('click', () => {
    const escaped = (resultOutput.textContent || '')
      .replace(/`/g, '\\`')
      .replace(/\)__"/g, ')__\\"');
    navigator.clipboard.writeText(`install.packages(c("rmarkdown","knitr","tinytex")); tinytex::install_tinytex(); writeLines(r"__(${escaped})__", "report.Rmd"); rmarkdown::render("report.Rmd")`).then(() => {
      copyPdfScriptBtn.textContent = 'Copied!';
      setTimeout(() => copyPdfScriptBtn.textContent = 'Copy PDF Script', 2000);
    });
  });

  copyDockerBtn.addEventListener('click', () => {
    const cmd = `docker build -t r-render . && docker run --rm -v "$(pwd):/data" r-render`;
    navigator.clipboard.writeText(cmd).then(() => {
      copyDockerBtn.textContent = 'Command Copied!';
      setTimeout(() => copyDockerBtn.textContent = 'Copy Render Command', 2000);
    });
  });

  downloadDockerfileBtn.addEventListener('click', () => {
    const selectedPackages = Array.from(document.querySelectorAll<HTMLInputElement>('input[name="pkg-emphasis"]:checked')).map(cb => cb.value);
    const sysDepsMap: Record<string, string[]> = {
      'sf': ['libgdal-dev', 'libproj-dev', 'libgeos-dev', 'libudunits2-dev'],
      'ggstatsplot': ['libomp-dev', 'libharfbuzz-dev', 'libfribidi-dev'],
      'hrbrthemes': ['libcurl4-openssl-dev', 'libssl-dev', 'libxml2-dev'],
      'shiny': ['libcurl4-openssl-dev', 'libssl-dev'],
      'reticulate': ['python3', 'python3-pip', 'python3-venv']
    };
    const sysDeps = new Set<string>(['git', 'pandoc', 'libicu-dev']);
    selectedPackages.forEach(pkg => {
      if (sysDepsMap[pkg]) sysDepsMap[pkg].forEach(d => sysDeps.add(d));
    });
    const aptInstall = `RUN apt-get update && apt-get install -y --no-install-recommends \\
    ${Array.from(sysDeps).join(' \\\n    ')} && \\
    rm -rf /var/lib/apt/lists/*`;
    const installCmd = selectedPackages.length > 0 
        ? `RUN R -e "install.packages(c(${selectedPackages.map(p => `'${p}'`).join(', ')}), repos='https://cloud.r-project.org/')" ` 
        : "";
    const dockerfile = `FROM rocker/verse:latest\n${aptInstall}\nRUN R -e "tinytex::install_tinytex()"\n${installCmd}\nWORKDIR /data\nENTRYPOINT ["Rscript", "-e", "rmarkdown::render('report.Rmd', output_format='pdf_document')"]`;
    downloadFile(dockerfile, 'Dockerfile', 'text/plain');
  });

  downloadBtn.addEventListener('click', () => {
    downloadFile(resultOutput.textContent || '', getFinalFilename('Rmd'), 'text/plain');
  });

  downloadHtmlBtn.addEventListener('click', () => {
    const content = tabRenderBtn.classList.contains('active') ? renderFrame.srcdoc : `<!DOCTYPE html><html><head><meta charset="UTF-8"><title>Report</title></head><body>${previewOutput.innerHTML}</body></html>`;
    downloadFile(content, getFinalFilename('html'), 'text/html');
  });
}

App();
