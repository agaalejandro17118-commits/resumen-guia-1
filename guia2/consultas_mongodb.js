// =============================================================================
// GUÍA DE APRENDIZAJE N.° 2 — SECCIÓN 2.3: CONSULTAS Y AGREGACIONES EN MONGODB
// Programa: Procesamiento de Datos para Modelos de Inteligencia Artificial
// Ficha: 3533558 | SENA - Centro de Materiales y Ensayos
// Base de datos: cine | Colección: movies
// =============================================================================

// Seleccionar la base de datos (equivalente en script JS a: use cine)
db = db.getSiblingDB("cine");

// Respaldo de seguridad antes de las operaciones de modificación (Puntos 26-30)
db.movies.aggregate([{ $out: "movies_backup" }]);

// -----------------------------------------------------------------------------
// BLOQUE 1: CONSULTAS BÁSICAS Y FILTROS (PUNTOS 1 AL 9)
// -----------------------------------------------------------------------------

// Punto 1. Título y año de películas estrenadas en 1994 sin _id + cantidad total
db.movies.find({ year: 1994 }, { title: 1, year: 1, _id: 0 });
db.movies.countDocuments({ year: 1994 });

// Punto 2. Películas en las que actúa Tom Hanks
db.movies.find({ cast: "Tom Hanks" }, { title: 1, year: 1, _id: 0 });
db.movies.countDocuments({ cast: "Tom Hanks" });

// Punto 3. Películas en las que actúan a la vez Tom Hanks y Meg Ryan
db.movies.find(
  { cast: { $all: ["Tom Hanks", "Meg Ryan"] } },
  { title: 1, year: 1, _id: 0 }
);

// Punto 4. Películas de Science Fiction estrenadas desde el año 2000
db.movies.find(
  { genres: "Science Fiction", year: { $gte: 2000 } },
  { title: 1, year: 1, genres: 1, _id: 0 }
);
db.movies.countDocuments({ genres: "Science Fiction", year: { $gte: 2000 } });

// Punto 5. Películas que sean a la vez de los géneros Science Fiction y Action
db.movies.find(
  { genres: { $all: ["Science Fiction", "Action"] } },
  { title: 1, year: 1, genres: 1, _id: 0 }
);
db.movies.countDocuments({ genres: { $all: ["Science Fiction", "Action"] } });

// Punto 6. Cantidad de películas con exactamente 2 géneros y sin ningún género
db.movies.countDocuments({ genres: { $size: 2 } });
db.movies.countDocuments({
  $or: [{ genres: { $size: 0 } }, { genres: { $exists: false } }]
});

// Punto 7. Películas cuyo título empieza por "The "
db.movies.find({ title: { $regex: "^The " } }, { title: 1, year: 1, _id: 0 });
db.movies.countDocuments({ title: { $regex: "^The " } });

// Punto 8. Películas con 20 o más actores en el reparto
db.movies.find(
  { $expr: { $gte: [{ $size: { $ifNull: ["$cast", []] } }, 20] } },
  { title: 1, year: 1, _id: 0 }
);
db.movies.countDocuments({
  $expr: { $gte: [{ $size: { $ifNull: ["$cast", []] } }, 20] }
});

// Punto 9. Películas desde 2020 en adelante, de la más reciente a la más antigua (top 5)
db.movies.find({ year: { $gte: 2020 } }, { title: 1, year: 1, _id: 0 })
  .sort({ year: -1 })
  .limit(5);

// -----------------------------------------------------------------------------
// BLOQUE 2: PIPELINES DE AGREGACIÓN (PUNTOS 10 AL 21)
// -----------------------------------------------------------------------------

// Punto 10. Número de películas por década ordenadas cronológicamente
db.movies.aggregate([
  {
    $group: {
      _id: { $subtract: ["$year", { $mod: ["$year", 10] }] },
      totalPeliculas: { $sum: 1 }
    }
  },
  { $sort: { _id: 1 } }
]);

// Punto 11. Diez géneros más frecuentes
db.movies.aggregate([
  { $unwind: "$genres" },
  { $group: { _id: "$genres", total: { $sum: 1 } } },
  { $sort: { total: -1 } },
  { $limit: 10 }
]);

// Punto 12. Diez actores que aparecen en más películas
db.movies.aggregate([
  { $unwind: "$cast" },
  { $group: { _id: "$cast", totalPeliculas: { $sum: 1 } } },
  { $sort: { totalPeliculas: -1 } },
  { $limit: 10 }
]);

// Punto 13. Tres películas con más actores en el reparto
db.movies.aggregate([
  {
    $project: {
      _id: 0,
      title: 1,
      year: 1,
      nActores: { $size: { $ifNull: ["$cast", []] } }
    }
  },
  { $sort: { nActores: -1 } },
  { $limit: 3 }
]);

// Punto 14. Año con más películas del conjunto de datos
db.movies.aggregate([
  { $group: { _id: "$year", total: { $sum: 1 } } },
  { $sort: { total: -1 } },
  { $limit: 1 }
]);

// Punto 15. Títulos repetidos (remakes u homónimas), top 5 con sus años
db.movies.aggregate([
  {
    $group: {
      _id: "$title",
      repeticiones: { $sum: 1 },
      anios: { $push: "$year" }
    }
  },
  { $match: { repeticiones: { $gt: 1 } } },
  { $sort: { repeticiones: -1 } },
  { $limit: 5 }
]);

// Punto 16. Promedio de actores por película en cada década
db.movies.aggregate([
  {
    $project: {
      decada: { $subtract: ["$year", { $mod: ["$year", 10] }] },
      nActores: { $size: { $ifNull: ["$cast", []] } }
    }
  },
  {
    $group: {
      _id: "$decada",
      promedioActores: { $avg: "$nActores" },
      totalPeliculas: { $sum: 1 }
    }
  },
  {
    $project: {
      _id: 1,
      promedioActores: { $round: ["$promedioActores", 2] },
      totalPeliculas: 1
    }
  },
  { $sort: { _id: 1 } }
]);

// Punto 17. Género más frecuente de cada década usando $first
db.movies.aggregate([
  { $unwind: "$genres" },
  {
    $group: {
      _id: {
        decada: { $subtract: ["$year", { $mod: ["$year", 10] }] },
        genero: "$genres"
      },
      total: { $sum: 1 }
    }
  },
  { $sort: { "_id.decada": 1, total: -1 } },
  {
    $group: {
      _id: "$_id.decada",
      generoMasFrecuente: { $first: "$_id.genero" },
      total: { $first: "$total" }
    }
  },
  { $sort: { _id: 1 } }
]);

// Punto 18. Compañeros de reparto más frecuentes de Tom Hanks (excluyéndolo)
db.movies.aggregate([
  { $match: { cast: "Tom Hanks" } },
  { $unwind: "$cast" },
  { $match: { cast: { $ne: "Tom Hanks" } } },
  { $group: { _id: "$cast", peliculasJuntos: { $sum: 1 } } },
  { $sort: { peliculasJuntos: -1 } },
  { $limit: 10 }
]);

// Punto 19. Clasificación de películas por número de actores con $bucket
db.movies.aggregate([
  { $project: { nActores: { $size: { $ifNull: ["$cast", []] } } } },
  {
    $bucket: {
      groupBy: "$nActores",
      boundaries: [0, 1, 3, 6, 20, 100],
      default: "100+",
      output: { totalPeliculas: { $sum: 1 } }
    }
  }
]);

// Punto 20. Primer año, último año y total por género (> 500 películas)
db.movies.aggregate([
  { $unwind: "$genres" },
  {
    $group: {
      _id: "$genres",
      primerAnio: { $min: "$year" },
      ultimoAnio: { $max: "$year" },
      totalPeliculas: { $sum: 1 }
    }
  },
  { $match: { totalPeliculas: { $gt: 500 } } },
  { $sort: { totalPeliculas: -1 } }
]);

// Punto 21. Consulta múltiple con $facet (décadas, top 5 géneros y miniaturas)
db.movies.aggregate([
  {
    $facet: {
      porDecada: [
        {
          $group: {
            _id: { $subtract: ["$year", { $mod: ["$year", 10] }] },
            total: { $sum: 1 }
          }
        },
        { $sort: { _id: 1 } }
      ],
      top5Generos: [
        { $unwind: "$genres" },
        { $group: { _id: "$genres", total: { $sum: 1 } } },
        { $sort: { total: -1 } },
        { $limit: 5 }
      ],
      conMiniatura: [
        { $match: { thumbnail: { $exists: true, $nin: [null, ""] } } },
        { $count: "totalConThumbnail" }
      ]
    }
  }
]);

// -----------------------------------------------------------------------------
// BLOQUE 3: TEXTO, COLECCIÓN ACTORS, $lookup Y VENTANAS (PUNTOS 22 AL 25)
// -----------------------------------------------------------------------------

// Punto 22. Índice de texto sobre title y extract + búsqueda de "alien" por relevancia
db.movies.createIndex({ title: "text", extract: "text" });
db.movies.find(
  { $text: { $search: "alien" } },
  { title: 1, year: 1, score: { $meta: "textScore" }, _id: 0 }
).sort({ score: { $meta: "textScore" } });

// Punto 23. Construir colección actors (nombre, numPeliculas, primerAnio, ultimoAnio)
db.movies.aggregate([
  { $unwind: "$cast" },
  {
    $group: {
      _id: "$cast",
      nombre: { $first: "$cast" },
      numPeliculas: { $sum: 1 },
      primerAnio: { $min: "$year" },
      ultimoAnio: { $max: "$year" }
    }
  },
  { $project: { _id: 0, nombre: 1, numPeliculas: 1, primerAnio: 1, ultimoAnio: 1 } },
  { $out: "actors" }
]);
db.actors.countDocuments();
db.actors.find().limit(5);

// Punto 24. Ficha de Keanu Reeves y títulos de sus películas mediante $lookup
db.actors.aggregate([
  { $match: { nombre: "Keanu Reeves" } },
  {
    $lookup: {
      from: "movies",
      localField: "nombre",
      foreignField: "cast",
      as: "peliculas"
    }
  },
  {
    $project: {
      _id: 0,
      nombre: 1,
      numPeliculas: 1,
      primerAnio: 1,
      ultimoAnio: 1,
      titulos: "$peliculas.title"
    }
  }
]);

// Punto 25. Acumulado de películas por año desde 1990 con $setWindowFields
db.movies.aggregate([
  { $match: { year: { $gte: 1990 } } },
  { $group: { _id: "$year", peliculasAnio: { $sum: 1 } } },
  {
    $setWindowFields: {
      sortBy: { _id: 1 },
      output: {
        acumulado: {
          $sum: "$peliculasAnio",
          window: { documents: ["unbounded", "current"] }
        }
      }
    }
  }
]);

// -----------------------------------------------------------------------------
// BLOQUE 4: MODIFICACIONES Y ELIMINACIÓN (PUNTOS 26 AL 30)
// -----------------------------------------------------------------------------

// Punto 26. Añadir campo decada calculado a partir de year (pipeline de actualización)
db.movies.updateMany(
  { year: { $exists: true } },
  [{ $set: { decada: { $subtract: ["$year", { $mod: ["$year", 10] }] } } }]
);
db.movies.find({}, { title: 1, year: 1, decada: 1, _id: 0 }).limit(5);

// Punto 27. Añadir sinReparto: true (sin reparto) o nActores (con reparto)
db.movies.updateMany(
  {},
  [
    {
      $set: {
        sinReparto: {
          $cond: [
            { $eq: [{ $size: { $ifNull: ["$cast", []] } }, 0] },
            true,
            "$$REMOVE"
          ]
        },
        nActores: {
          $cond: [
            { $gt: [{ $size: { $ifNull: ["$cast", []] } }, 0] },
            { $size: "$cast" },
            "$$REMOVE"
          ]
        }
      }
    }
  ]
);
db.movies.find({ sinReparto: true }, { title: 1, sinReparto: 1, _id: 0 }).limit(2);
db.movies.find({ nActores: { $exists: true } }, { title: 1, nActores: 1, _id: 0 }).limit(2);

// Punto 28. Añadir "Clásico" (< 1930) con $addToSet y quitar "Silent" (>= 2000) con $pull
db.movies.updateMany(
  { year: { $lt: 1930 } },
  { $addToSet: { genres: "Clásico" } }
);
db.movies.updateMany(
  { year: { $gte: 2000 } },
  { $pull: { genres: "Silent" } }
);
db.movies.find({ year: { $lt: 1930 } }, { title: 1, year: 1, genres: 1, _id: 0 }).limit(3);

// Punto 29. Eliminar los campos thumbnail, thumbnail_width y thumbnail_height
db.movies.updateMany(
  {},
  { $unset: { thumbnail: "", thumbnail_width: "", thumbnail_height: "" } }
);
db.movies.findOne(
  { year: 1900, title: "The Enchanted Drawing" },
  { title: 1, thumbnail: 1, thumbnail_width: 1, thumbnail_height: 1, _id: 0 }
);

// Punto 30. Eliminar películas sin reparto ni géneros y confirmar cuántas se borraron
db.movies.deleteMany({
  $and: [
    { $or: [{ cast: { $exists: false } }, { cast: { $size: 0 } }] },
    { $or: [{ genres: { $exists: false } }, { genres: { $size: 0 } }] }
  ]
});
db.movies.countDocuments();