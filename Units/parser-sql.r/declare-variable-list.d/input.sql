CREATE PROCEDURE totals()
BEGIN
  DECLARE subtotal,
          tax, total DECIMAL(10, 2) DEFAULT 0;
  DECLARE label_text VARCHAR(20) DEFAULT CONCAT('a', 'b');
  DECLARE amounts CURSOR FOR SELECT 1;
END;
