-- =============================================================================
-- GUÍA DE APRENDIZAJE N.° 2 — SECCIÓN 2.2: CONSULTAS SQL (CLASSICMODELS)
-- Programa: Procesamiento de Datos para Modelos de Inteligencia Artificial
-- Ficha: 3533558 | SENA - Centro de Materiales y Ensayos
-- Integrantes: Juan Carlos Guerrero Aranzazu, Mario Alejandro González Acosta,
--              Andres David Torres
-- Base de datos: classicmodels
-- =============================================================================

-- Punto 1. ¿Cuántos empleados en total trabajan en la compañía?
SELECT COUNT(*) AS total_empleados
FROM employees;

-- Punto 2. ¿Cuántos clientes están registrados por cada país?
SELECT
    country,
    COUNT(*) AS total_clientes
FROM customers
GROUP BY country
ORDER BY total_clientes DESC, country ASC;

-- Punto 3. ¿Cuál es el precio de venta sugerido (MSRP) más alto y más bajo del catálogo?
SELECT
    MAX(MSRP) AS msrp_mas_alto,
    MIN(MSRP) AS msrp_mas_bajo
FROM products;

-- Punto 4. ¿De cuánto fue el cheque de mayor valor recibido en la historia de la empresa?
SELECT MAX(amount) AS cheque_mayor_valor
FROM payments;

SELECT customerNumber, checkNumber, paymentDate, amount
FROM payments
WHERE amount = (SELECT MAX(amount) FROM payments);

-- Punto 5. ¿En qué fecha exacta se recibió el primer pedido (la orden más antigua)?
SELECT MIN(orderDate) AS primera_orden_fecha
FROM orders;

SELECT orderNumber, orderDate, status, customerNumber
FROM orders
WHERE orderDate = (SELECT MIN(orderDate) FROM orders);

-- Punto 6. ¿Cuántas unidades de un mismo producto suele pedir un cliente por línea de orden?
SELECT
    AVG(quantityOrdered) AS promedio_unidades_por_linea,
    MIN(quantityOrdered) AS minimo_unidades,
    MAX(quantityOrdered) AS maximo_unidades
FROM orderdetails;

-- Punto 7. Lista de todos los clientes ordenados alfabéticamente de la A a la Z
SELECT customerNumber, customerName, city, country
FROM customers
ORDER BY customerName ASC;

-- Punto 8. Precio mínimo, máximo y promedio por línea de producto (promedio > 45 USD)
SELECT
    productLine,
    MIN(buyPrice) AS precio_minimo,
    MAX(buyPrice) AS precio_maximo,
    AVG(buyPrice) AS precio_promedio
FROM products
GROUP BY productLine
HAVING AVG(buyPrice) > 45
ORDER BY precio_promedio DESC;

-- Punto 9. Reporte financiero de hábitos de pago para clientes recurrentes (> 2 pagos)
SELECT
    customerNumber,
    COUNT(*) AS cantidad_pagos,
    SUM(amount) AS total_pagado,
    AVG(amount) AS pago_promedio,
    MAX(amount) AS pago_mas_alto,
    MIN(amount) AS pago_mas_bajo
FROM payments
GROUP BY customerNumber
HAVING COUNT(*) > 2
ORDER BY total_pagado DESC;

-- Punto 10. Rentabilidad y volumen de órdenes mayoristas (> 500 piezas físicas)
SELECT
    orderNumber,
    COUNT(DISTINCT productCode) AS tipos_productos_diferentes,
    SUM(quantityOrdered) AS total_piezas,
    AVG(priceEach) AS precio_promedio,
    MAX(priceEach) AS precio_maximo,
    MIN(priceEach) AS precio_minimo
FROM orderdetails
GROUP BY orderNumber
HAVING SUM(quantityOrdered) > 500
ORDER BY total_piezas DESC;

-- Punto 11. Inventario que no se está vendiendo
SELECT
    p.productCode,
    p.productName,
    p.productLine,
    p.quantityInStock
FROM products p
LEFT JOIN orderdetails od ON p.productCode = od.productCode
WHERE od.productCode IS NULL;

-- Punto 12. Clientes registrados que jamás han hecho un pago
SELECT
    c.customerNumber,
    c.customerName,
    c.country
FROM customers c
LEFT JOIN payments p ON c.customerNumber = p.customerNumber
WHERE p.customerNumber IS NULL;

-- Punto 13. Reconstrucción de factura completa (orders, orderdetails y products)
SELECT
    o.orderNumber,
    o.orderDate,
    p.productName AS auto_comprado,
    od.quantityOrdered AS cantidad,
    od.priceEach AS precio_cobrado,
    (od.quantityOrdered * od.priceEach) AS subtotal_linea
FROM orders o
INNER JOIN orderdetails od ON o.orderNumber = od.orderNumber
INNER JOIN products p ON od.productCode = p.productCode
ORDER BY o.orderNumber ASC, od.orderLineNumber ASC;

-- Punto 14. Combinaciones posibles de categoría de producto por ciudad de oficina
SELECT
    pl.productLine,
    o.city AS ciudad_oficina
FROM productlines pl
CROSS JOIN offices o
ORDER BY pl.productLine ASC, o.city ASC;

-- Punto 15. Órdenes enviadas (Shipped) con cliente y ciudad de la oficina del vendedor
SELECT
    o.orderNumber,
    o.status,
    c.customerName,
    off.city AS ciudad_oficina_vendedor
FROM orders o
INNER JOIN customers c ON o.customerNumber = c.customerNumber
LEFT JOIN employees e ON c.salesRepEmployeeNumber = e.employeeNumber
LEFT JOIN offices off ON e.officeCode = off.officeCode
WHERE o.status = 'Shipped'
ORDER BY o.orderNumber ASC;