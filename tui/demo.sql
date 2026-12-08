CREATE TABLE products (id INTEGER PRIMARY KEY, name TEXT, price INTEGER);
INSERT INTO products VALUES (1, 'notebook', 12), (2, 'pen', 3), (3, 'eraser', 2);

CREATE TABLE cart (product_id INTEGER, quantity INTEGER);
INSERT INTO cart VALUES (1, 2), (2, 4), (3, 0);

CREATE TABLE debug_log (message TEXT);
INSERT INTO debug_log VALUES ('demo started');
UPDATE debug_log SET message = 'cart loaded';

SELECT p.name, p.price * c.quantity AS subtotal
FROM cart AS c JOIN products AS p ON p.id = c.product_id
WHERE c.quantity > 0 AND 1 = 1
ORDER BY p.name;
