"""Python projelerinden kategorik paketini çağırma (inst/cli.R JSON köprüsü).

Kullanım:  py ornekler/python_kopru.py
Rscript yolu ortam değişkeni RSCRIPT ile değiştirilebilir.
"""
import json
import os
import subprocess
import sys
from pathlib import Path

RSCRIPT = os.environ.get("RSCRIPT", r"C:\Program Files\R\R-4.5.2\bin\Rscript.exe")
CLI = Path(__file__).resolve().parent.parent / "inst" / "cli.R"


def kategorik(islem: str, adlar: dict | None = None, **argumanlar) -> dict:
    """cli.R'a JSON gönderir, sonuç sözlüğünü döndürür; R tarafı hata verirse RuntimeError.

    tablo satır satır liste: [[a, b], [c, d]]; adlar = {"satir": [...], "sutun": [...]} isteğe bağlı.
    """
    girdi = {"islem": islem, "argumanlar": argumanlar}
    if adlar:
        girdi["adlar"] = adlar
    sonuc = subprocess.run([RSCRIPT, str(CLI), "-"], input=json.dumps(girdi, ensure_ascii=False).encode("utf-8"),
                           capture_output=True, timeout=120)
    cikti = json.loads(sonuc.stdout.decode("utf-8"))
    if sonuc.returncode != 0 or "hata" in cikti:
        raise RuntimeError(cikti.get("hata", sonuc.stderr.decode("utf-8", "replace")))
    return cikti


if __name__ == "__main__":
    sys.stdout.reconfigure(encoding="utf-8")
    # Uydurma A/B testi: iki kayıt sayfası sürümü.
    ab = kategorik("iki_oran_testi", x=[184, 231], n=[2400, 2380])
    print("Z:", round(ab["deger"], 3), "p:", round(ab["p"], 4))
    print(ab["yorum"])
    # Uydurma veri kalitesi denetimi: kaynak x e-posta alanı durumu.
    dk = kategorik("duzeltilmis_artiklar", tablo=[[410, 38, 12], [380, 41, 9], [295, 97, 28]],
                   adlar={"satir": ["Kaynak A", "Kaynak B", "Kaynak C"], "sutun": ["geçerli", "boş", "bozuk"]})
    print(dk["yorum"])
