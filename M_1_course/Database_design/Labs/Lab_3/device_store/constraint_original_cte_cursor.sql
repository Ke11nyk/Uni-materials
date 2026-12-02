-- =====================================================================
-- Продаж допустимий, лише якщо одночасно виконуються три умови:
--
--  1) Хронологія (sale + device):
--     рік продажу не може бути раніше за рік випуску пристрою.
--
--  2) Відсутність конфлікту інтересів (sale + seller + client):
--     продавець не може оформити продаж самому собі, тобто паспорт
--     продавця не збігається з паспортом клієнта.
--
--  3) Продаж аксесуара (sale + accessory_for + sale):
--     якщо проданий пристрій є аксесуаром до якогось іншого пристрою
--     (є в accessory_for як accessory_device), то цей клієнт вже має
--     купити (не пізніше дати цього продажу) принаймні один із основних
--     пристроїв, до яких цей аксесуар призначений.
--     Пристрій, що не є аксесуаром, умові 3 не підлягає.
-- =====================================================================

CREATE OR REPLACE FUNCTION check_sale_validity()
RETURNS TRIGGER AS $$
DECLARE
    v_release_year  SMALLINT;
    v_is_accessory  BOOLEAN;
    v_has_main      BOOLEAN;
BEGIN
    -- Умова 1: рік продажу >= рік випуску пристрою
    SELECT release_year INTO v_release_year
    FROM device
    WHERE name = NEW.device_name;

    IF EXTRACT(YEAR FROM NEW.sale_date) < v_release_year THEN
        RAISE EXCEPTION
            'Продаж неможливий: пристрій "%" випущено у % році, а дата продажу % раніша',
            NEW.device_name, v_release_year, NEW.sale_date;
    END IF;

    -- Умова 2: продавець і клієнт - не одна й та сама особа
    IF NEW.seller_passport = NEW.client_passport THEN
        RAISE EXCEPTION
            'Продаж неможливий: продавець і клієнт мають однаковий паспорт (%)',
            NEW.seller_passport;
    END IF;

    -- Умова 3: аксесуар можна продати лише клієнту, який уже купив
    --          (не пізніше цієї дати) один із основних пристроїв
    SELECT EXISTS (
        SELECT 1 FROM accessory_for
        WHERE accessory_device = NEW.device_name
    ) INTO v_is_accessory;

    IF v_is_accessory THEN
        SELECT EXISTS (
            SELECT 1
            FROM accessory_for af
            JOIN sale s ON s.device_name = af.main_device
            WHERE af.accessory_device = NEW.device_name
              AND s.client_passport   = NEW.client_passport
              AND s.sale_date        <= NEW.sale_date
        ) INTO v_has_main;

        IF NOT v_has_main THEN
            RAISE EXCEPTION
                'Продаж неможливий: "%" - аксесуар, а клієнт % ще не купував жодного з основних пристроїв, до яких він призначений',
                NEW.device_name, NEW.client_passport;
        END IF;
    END IF;

    RETURN NEW;
END;
$$ LANGUAGE plpgsql;

CREATE TRIGGER trg_sale_validity
BEFORE INSERT OR UPDATE ON sale
FOR EACH ROW EXECUTE FUNCTION check_sale_validity();


-- =====================================================================
-- Рекурсія по зв'язку «керівник» (seller.supervisor_passport):
-- уся команда продавця (прямі й непрямі підлеглі) та її продажі.
-- =====================================================================

-- ---------------------------------------------------------------------
-- 1) Рекурсивний CTE. Функція повертає таблицю, тому її викликають у FROM.
-- ---------------------------------------------------------------------
CREATE OR REPLACE FUNCTION seller_team(p_passport VARCHAR)
RETURNS TABLE (passport     VARCHAR,
               full_name    VARCHAR,
               depth        INT,
               chain        TEXT,
               sales_count  BIGINT,
               sales_amount NUMERIC)
LANGUAGE sql AS $$
    WITH RECURSIVE team (passport, full_name, depth, chain, visited) AS (
        SELECT s.passport, s.full_name, 0,                         -- anchor: сам продавець
               s.full_name::TEXT,
               ARRAY[s.passport::VARCHAR]
        FROM seller s
        WHERE s.passport = p_passport
        UNION ALL
        SELECT s.passport, s.full_name, t.depth + 1,               -- recursive: підлеглі знайдених
               t.chain || ' -> ' || s.full_name,
               t.visited || s.passport
        FROM seller s
        JOIN team t ON s.supervisor_passport = t.passport          -- рух униз по ієрархії
        WHERE s.passport <> ALL (t.visited)                        -- захист від циклу в даних
    )
    SELECT t.passport, t.full_name, t.depth, t.chain,
           COUNT(sl.seller_passport),
           COALESCE(SUM(sl.amount), 0)
    FROM team t
    LEFT JOIN sale sl ON sl.seller_passport = t.passport
    GROUP BY t.passport, t.full_name, t.depth, t.chain
    ORDER BY t.chain;
$$;

-- Те саме як ПРОЦЕДУРА (CREATE PROCEDURE): процедура в PostgreSQL не
-- повертає набір рядків у SELECT, тому віддаємо підсумки через INOUT.
CREATE OR REPLACE PROCEDURE seller_team_totals_cte(
    p_passport      VARCHAR,
    INOUT p_members INT     DEFAULT NULL,
    INOUT p_amount  NUMERIC DEFAULT NULL)
LANGUAGE plpgsql AS $$
BEGIN
    WITH RECURSIVE team (passport, visited) AS (
        SELECT passport, ARRAY[passport::VARCHAR] FROM seller WHERE passport = p_passport
        UNION ALL
        SELECT s.passport, t.visited || s.passport
        FROM seller s JOIN team t ON s.supervisor_passport = t.passport
        WHERE s.passport <> ALL (t.visited)
    )
    SELECT COUNT(*), (SELECT COALESCE(SUM(amount), 0) FROM sale
                      WHERE seller_passport IN (SELECT passport FROM team))
    INTO p_members, p_amount
    FROM team;
END;
$$;

-- ---------------------------------------------------------------------
-- 2) Рекурсивна процедура з курсором. Для поточного продавця рахує
--    власні продажі, курсором перебирає прямих підлеглих і для кожного
--    викликає сама себе (CALL), накопичуючи результат в INOUT-параметрах.
--    Дерево друкується через RAISE NOTICE з відступами.
-- ---------------------------------------------------------------------
CREATE OR REPLACE PROCEDURE seller_team_cursor(
    p_passport      VARCHAR,
    p_level         INT     DEFAULT 0,
    INOUT p_members INT     DEFAULT NULL,
    INOUT p_amount  NUMERIC DEFAULT NULL)
LANGUAGE plpgsql AS $$
DECLARE
    sub CURSOR FOR
        SELECT passport FROM seller
        WHERE supervisor_passport = p_passport
        ORDER BY full_name;
    v_sub     VARCHAR(20);
    v_name    VARCHAR(150);
    v_members INT;
    v_amount  NUMERIC;
BEGIN
    IF p_level > 50 THEN
        RAISE EXCEPTION 'Занадто глибока ієрархія (можливий цикл)';
    END IF;

    SELECT full_name INTO v_name FROM seller WHERE passport = p_passport;
    SELECT COALESCE(SUM(amount), 0) INTO p_amount
    FROM sale WHERE seller_passport = p_passport;
    p_members := 1;
    RAISE NOTICE '% (власні продажі: %)', repeat('    ', p_level) || v_name, p_amount;

    -- Курсор, оголошений у DECLARE, за замовчуванням отримує ім'я
    -- змінної ("sub"); у рекурсивному виклику курсор "sub" уже відкритий,
    -- тому присвоюємо NULL, і PostgreSQL генерує унікальне ім'я.
    sub := NULL;
    OPEN sub;
    LOOP
        FETCH sub INTO v_sub;
        EXIT WHEN NOT FOUND;
        v_members := NULL; v_amount := NULL;
        CALL seller_team_cursor(v_sub, p_level + 1, v_members, v_amount);   -- рекурсія
        p_members := p_members + v_members;
        p_amount  := p_amount  + v_amount;
    END LOOP;
    CLOSE sub;
END;
$$;

