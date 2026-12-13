// Opcional: executar na consola do navegador, numa carteira aberta normalmente.
// Guarda apenas os dados incorporados na pagina. Nao consulta outros enderecos.
(() => {
  const node = document.getElementById("__NEXT_DATA__");
  if (!node) throw new Error("Esta pagina nao tem __NEXT_DATA__. Verifique se e uma carteira ou uma tela de bloqueio.");
  const match = location.pathname.match(/\/w\/([^/?]+)/i);
  if (!match) throw new Error("O endereco nao identifica uma carteira /w/SYMBOL.");
  const symbol = decodeURIComponent(match[1]).toUpperCase();
  const record = {
    symbol,
    url: location.href,
    capturado_em: new Date().toISOString(),
    next_data: JSON.parse(node.textContent)
  };
  const blob = new Blob([JSON.stringify(record)], {type: "application/json;charset=utf-8"});
  const url = URL.createObjectURL(blob);
  const link = document.createElement("a");
  link.href = url;
  link.download = symbol + ".json";
  document.body.appendChild(link);
  link.click();
  link.remove();
  setTimeout(() => URL.revokeObjectURL(url), 1000);
  console.log("JSON guardado: " + symbol + ".json");
})();
