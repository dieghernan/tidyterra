export const sourceRoot = "https://dieghernan.github.io/tidyterra/";

// Index keys are "page.<hash>.md", or "page.html" in earlier versions. The
// deployment of the index checks that the published site has this function.
export function pageFromKey(key) {
  const page = /^(index|(?:reference|articles)\/[\w.-]+?)(?:\.[0-9a-f]{12}\.md|\.html)$/.exec(key)?.[1];
  return page ? page + ".html" : null;
}

// The model may cite an index key or a Markdown copy instead of its page.
export function pageLink(href) {
  if (!href.startsWith(sourceRoot)) return href;
  return href.replace(/(?:\.[0-9a-f]{12}\.(?:md|html)|\.md)(?=$|[?#])/, ".html");
}

function pageLabel(page) {
  return page === "index.html" ? "tidyterra overview" : page.replace(/\.html$/, "");
}

// Models may also write an index key as the text of a citation. Readers should
// see the page's name, never the key.
function linkLabel(label) {
  const page = pageFromKey(label);
  return page ? pageLabel(page) : label.replace(/\.[0-9a-f]{12}\.(?:md|html)/g, "");
}

// Gemma reasons by default, which takes longer and uses more quota.
export function withoutReasoning(body) {
  return { ...body, chat_template_kwargs: { enable_thinking: false } };
}

function makeLink(label, href) {
  const link = document.createElement("a");
  link.textContent = label;
  link.href = href;
  link.target = "_blank";
  link.rel = "noopener noreferrer";
  return link;
}

export function protectMarkdown(content) {
  const tokens = [];
  let prefix = "TIDYTERRACHATTOKEN";
  while (content.includes(prefix)) prefix += "X";
  const protect = token => {
    tokens.push(token);
    return prefix + (tokens.length - 1) + "END";
  };
  // Extract code before the widget's Markdown substitutions touch its contents.
  const blocks = content.replace(
    /^ {0,3}(`{3,}|~{3,})([^\n]*)\r?\n([\s\S]*?)\r?\n {0,3}\1[ \t]*(?=\r?\n|$)/gm,
    (_, fence, language, code) => protect({ type: "block", text: code })
  );
  const text = blocks.replace(
    /\[([^[\]\n]+)\]\((https?:\/\/[^\s)]+)\)|(`+)([^\n]*?[^\`])\3(?!`)|https?:\/\/[^\s)\]]+|\[((?:[\w-]+\/)?[\w.-]+\.[0-9a-f]{12}\.md)\]|(?:[\w-]+\/)?[\w.-]+\.[0-9a-f]{12}\.md/g,
    (match, label, href, delimiter, code, citation) => {
      if (href) return protect({ type: "link", label: linkLabel(label.replaceAll("`", "")), href });
      const key = code ?? citation ?? match;
      const page = pageFromKey(key);
      if (page) return protect({ type: "link", label: pageLabel(page), href: sourceRoot + page });
      if (code) return protect({ type: "inline", text: code });
      return match.startsWith("http") ? match : linkLabel(key);
    }
  );
  return { text, tokens, prefix };
}

function renderToken(token) {
  if (token.type === "link") return makeLink(token.label, pageLink(token.href)).outerHTML;
  const code = document.createElement("code");
  code.textContent = token.text;
  if (token.type === "inline") return code.outerHTML;
  const block = document.createElement("div");
  block.className = "tidyterra-chat-code";
  const button = document.createElement("button");
  button.type = "button";
  button.className = "tidyterra-copy-code";
  button.textContent = "Copy code";
  button.setAttribute("aria-live", "polite");
  const pre = document.createElement("pre");
  pre.append(code);
  block.append(button, pre);
  return block.outerHTML;
}

export function observeChatSources(stream, onSources) {
  const decoder = new TextDecoder();
  let pending = "";
  return stream.pipeThrough(new TransformStream({
    transform(bytes, controller) {
      pending += decoder.decode(bytes, { stream: true });
      let separator;
      while ((separator = /\r?\n\r?\n/.exec(pending))) {
        const lines = pending.slice(0, separator.index).split(/\r?\n/);
        pending = pending.slice(separator.index + separator[0].length);
        if (!lines.some(line => /^event: ?chunks$/.test(line))) continue;
        const data = lines.filter(line => line.startsWith("data:"))
          .map(line => line.slice(5).trimStart()).join("\n");
        let chunks;
        try {
          chunks = JSON.parse(data);
        } catch {
          continue;
        }
        if (Array.isArray(chunks)) onSources(chunks);
      }
      controller.enqueue(bytes);
    }
  }));
}

function sourceDisclosure(chunks) {
  const pages = new Set(chunks.map(chunk => pageFromKey(chunk?.item?.key)).filter(Boolean));
  if (!pages.size) return null;

  const details = document.createElement("details");
  details.className = "tidyterra-chat-sources";
  const summary = document.createElement("summary");
  summary.textContent = `Sources consulted (${pages.size})`;
  const list = document.createElement("ul");
  for (const page of pages) {
    const item = document.createElement("li");
    item.append(makeLink(pageLabel(page), new URL(page, sourceRoot).href));
    list.append(item);
  }
  details.append(summary, list);
  return details;
}

// Retrying at once does not help when the usage limit is reached, so the site
// search comes first in that case.
export function failureNotice(error) {
  if (/\b429\b/.test(error)) {
    return {
      text: "The assistant has reached its usage limit. Try again later or search the site.",
      actions: ["search", "retry"]
    };
  }
  return {
    text: "The assistant is not available now. Try again later or search the site.",
    actions: ["retry", "search"]
  };
}

// A failed answer and its question. Both leave the conversation before the next
// question, which would otherwise send the error to the model as context.
export function withoutFailures(messages, failed) {
  return messages.filter((message, index) =>
    !failed(message) && !(messages[index + 1] && failed(messages[index + 1]))
  );
}

// The notice belongs to the page and shows through a slot in the chat's shadow
// DOM, so the site's Bootstrap styles it.
function failureElement(error, handlers) {
  const { text, actions } = failureNotice(error);
  const notice = document.createElement("div");
  notice.slot = "failure";
  notice.setAttribute("role", "alert");
  const reason = document.createElement("p");
  reason.className = "mb-2";
  reason.textContent = text;
  const buttons = document.createElement("div");
  buttons.className = "d-flex flex-wrap gap-2";
  actions.forEach((action, index) => {
    const button = document.createElement("button");
    button.type = "button";
    button.className = index ? "btn btn-sm btn-outline-secondary text-body" : "btn btn-sm btn-primary";
    button.textContent = action === "retry" ? "Try again" : "Search the site";
    button.addEventListener("click", handlers[action]);
    buttons.append(button);
  });
  notice.append(reason, buttons);
  return notice;
}

function openSiteSearch(chat) {
  const search = document.querySelector("#search-input");
  if (!search) return;
  chat.shadowRoot.querySelector(".close-button").click();
  // On narrow screens the search field is inside the collapsed menu.
  const menu = search.closest(".navbar-collapse");
  if (menu && !menu.classList.contains("show")) {
    const toggler = document.querySelector(".navbar-toggler");
    if (toggler?.offsetParent) {
      menu.addEventListener("shown.bs.collapse", () => search.focus(), { once: true });
      toggler.click();
    }
  }
  search.focus();
}

export function enhanceTidyterraChat(chat) {
  // The pinned Cloudflare widget exposes these instance methods. Keep the
  // enhancements scoped to this chat and retain its existing stream parser.
  const view = chat.chatView;
  const client = chat.client;
  if (
    !view?.renderMessage || !view.showErrorInMessage || !view.setMessages ||
    !client?.parseChatStream || !client.request
  ) return;
  const sources = new WeakMap();
  const openSources = new WeakSet();
  const failures = new WeakSet();
  const render = view.renderMessage.bind(view);
  const parse = client.parseChatStream.bind(client);
  const addExamples = () => {
    const empty = view.messagesContainer?.querySelector(".chat-empty");
    if (!empty || empty.querySelector(".tidyterra-chat-example")) return;
    for (const question of [
      "How do I plot a SpatRaster?",
      "How do I convert SpatVector to sf?",
      "What is geom_spatraster?"
    ]) {
      const button = document.createElement("button");
      button.type = "button";
      button.className = "tidyterra-chat-example";
      button.textContent = question;
      button.addEventListener("click", () => chat.sendMessage(question));
      empty.append(button);
    }
  };
  new MutationObserver(addExamples).observe(view.messagesContainer, { childList: true });
  addExamples();

  const showError = view.showErrorInMessage.bind(view);
  view.showErrorInMessage = (id, error) => {
    const messages = chat.getMessages();
    const index = messages.findIndex(item => item.id === id);
    if (index > 0) {
      failures.add(messages[index]);
      chat.replaceChildren(failureElement(String(error), {
        retry: () => { if (!view.isStreaming) chat.sendMessage(messages[index - 1].content); },
        search: () => openSiteSearch(chat)
      }));
    }
    showError(id, error);
  };

  const send = view.sendMessage.bind(view);
  view.sendMessage = question => {
    const messages = chat.getMessages();
    const kept = withoutFailures(messages, message => failures.has(message));
    if (kept.length < messages.length) view.setMessages(kept);
    chat.replaceChildren();
    return send(question);
  };

  const request = client.request.bind(client);
  client.request = (body, operation, ...rest) =>
    request(operation === "chat/completions" ? withoutReasoning(body) : body, operation, ...rest);

  client.parseChatStream = stream => {
    const message = chat.getMessages().find(item =>
      item.id === view.currentStreamingMessageId
    );
    if (!message) return parse(stream);
    return parse(observeChatSources(stream, chunks => sources.set(message, chunks)));
  };

  view.renderMessage = (message, streaming) => {
    if (failures.has(message)) {
      const template = document.createElement("template");
      template.innerHTML = render({ ...message, content: "Error" }, false);
      template.content.querySelector(".chat-message-bubble")
        .innerHTML = '<slot name="failure"></slot>';
      return template.innerHTML;
    }
    if (streaming || message.role !== "assistant" || !message.content) {
      return render(message, streaming);
    }
    const { text, tokens, prefix } = protectMarkdown(message.content);
    const html = render({ ...message, content: text }, streaming)
      .replace(new RegExp("<p>(" + prefix + "\\d+END)</p>", "g"), (match, marker) => {
        const index = Number(marker.slice(prefix.length, -3));
        return tokens[index].type === "block" ? marker : match;
      })
      .replace(new RegExp(prefix + "(\\d+)END", "g"), (_, index) => {
        return renderToken(tokens[index]);
      });
    const details = sourceDisclosure(sources.get(message) ?? []);
    if (!details) return html;
    details.open = openSources.has(message);
    const template = document.createElement("template");
    template.innerHTML = html;
    template.content.querySelector(".chat-message-bubble").append(details);
    return template.innerHTML;
  };

  chat.shadowRoot.addEventListener("click", async event => {
    const button = event.target.closest(".tidyterra-copy-code");
    if (!button) return;
    const code = button.closest(".tidyterra-chat-code").querySelector("code").textContent;
    try {
      await navigator.clipboard.writeText(code);
      button.textContent = "Copied";
    } catch {
      button.textContent = "Copy failed";
    }
    setTimeout(() => { button.textContent = "Copy code"; }, 2000);
  });

  chat.shadowRoot.addEventListener("toggle", event => {
    const details = event.target;
    if (!details.matches(".tidyterra-chat-sources")) return;
    const id = details.closest("[data-message-id]")?.dataset.messageId;
    const message = chat.getMessages().find(item => item.id === id);
    if (!message) return;
    if (details.open) openSources.add(message);
    else openSources.delete(message);
  }, true);
}
