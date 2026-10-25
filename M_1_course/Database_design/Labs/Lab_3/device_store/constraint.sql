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
