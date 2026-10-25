# Fake news detection на WELFake: classical ML → BiLSTM → DistilBERT

**Задача:** за заголовком і текстом новинної статті передбачити, фейкова вона (`y = 1`) чи справжня (`y = 0`).
**Dataset:** WELFake (Verma et al., 2021), ~72k статей, бінарна мітка.

## Встановлення

```powershell
python -m venv .venv
.venv\Scripts\activate
pip install torch --index-url https://download.pytorch.org/whl/cu128
pip install -r requirements.txt
python -c "import torch; print(torch.cuda.is_available())"   # має бути True
```

Завантаж `WELFake_Dataset.csv` (Kaggle: *saurabhshahane/fake-news-classification* або Zenodo record 4561253) і поклади в `data/`.

## Запуск

```powershell
python -m src.prepare_data                          # чистка, дедуп, спліт
python -m src.train_classical   --variant clean     # рівень 1
python -m src.train_bilstm      --variant clean     # рівень 2
python -m src.train_transformer --variant clean     # рівень 3
python -m src.compare                               # таблиці, графіки, помилки
```

**Спочатку перевір вивід `prepare_data`:** рядок `[check]` показує частку «(Reuters)» у кожній мітці. Клас із ~99% — це REAL. Якщо скрипт пише, що мітки переплутані, зміни `FAKE_LABEL` у `src/config.py` і перезапусти.

Швидкий пробний прогін:

```powershell
python -m src.train_bilstm      --variant clean --seeds 42 --n-train 5000
python -m src.train_transformer --variant clean --seeds 42 --n-train 3000 --epochs 1
```

Якщо DistilBERT падає з `CUDA out of memory`: `--batch-size 8 --grad-accum 2`.

## Структура

| Файл | Що робить |
|---|---|
| `src/config.py` | **Єдиний протокол**: seed, спліт, гіперпараметри всіх моделей |
| `src/prepare_data.py` | Чистка артефактів, дедуплікація, стратифікований спліт 70/15/15 |
| `src/common.py` | Метрики, заміри часу/RAM/VRAM, збереження результатів |
| `src/train_classical.py` | TF-IDF (1–2-грами) + LogReg / LinearSVC, підбір C на val, 5-fold CV |
| `src/train_bilstm.py` | BiLSTM з ембедингами з нуля, max+mean pooling, early stopping |
| `src/train_transformer.py` | Fine-tuning DistilBERT, fp16, max_len 256 |
| `src/compare.py` | Зведена таблиця, trade-off, графіки, аналіз помилок |

## Протокол

- **Два варіанти тексту на тих самих рядках і спліті:** `raw` (як у датасеті) і `clean` (без маркерів джерела: «(Reuters)», dateline, «Featured image via…», посилання, @-хендли, теги `(VIDEO)`/`WATCH:`). Різниця F1 між ними – це внесок артефактів, а не реального сигналу.
- **Дедуплікація до спліту** за нормалізованим очищеним текстом; дублікати з різними мітками видаляються повністю. Тому однакових статей у train і test немає.
- **Спліт:** стратифікований 70/15/15, `SEED = 42`, однаковий для всіх моделей.
- **Train** – навчання й fit усієї обробки (TF-IDF, словник BiLSTM). **Val** – вибір C, early stopping, найкраща епоха. **Test** – одна фінальна оцінка.
- **Метрики:** позитивний клас = fake. Accuracy, Precision, Recall, F1, macro-F1, ROC-AUC, PR-AUC, confusion matrix.
- **Стабільність:** classical – 5-fold CV на train; BiLSTM і DistilBERT – 3 seeds на фіксованому спліті (спрощення CV через вартість навчання; вказати у звіті).
- **Ресурси:** час підготовки, навчання й inference (мс/приклад), піковий RAM процесу, піковий VRAM (`torch.cuda.max_memory_allocated`), кількість параметрів, розмір на диску.

## Результати (`results/`)

- `summary.md` – головна таблиця для звіту (якість + час + пам'ять + складність)
- `tradeoff.md` – ΔF1 відносно LogReg і в скільки разів дорожче
- `raw_vs_clean.md` – наскільки впала якість після прибирання артефактів
- `data_stats.json` – розміри, дублікати, баланс, довжини для розділу «Dataset»
- `runs/*.json` – повні дані кожного запуску (історія епох, top-фічі LogReg, залізо)
- `errors_*.csv`, `error_overlap_*.json` – приклади помилок і їх перетин між моделями
- `plots/` – F1 по моделях, F1 vs час навчання, ресурси, confusion matrices