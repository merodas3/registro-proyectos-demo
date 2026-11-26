# ============================================================
# R/datos_estructuras.R
# Estructuras estáticas: PND y PEI
# ============================================================

# ============================================================
# ESTRUCTURA PND ECUADOR — Eje > Objetivo > Política > Meta
# ============================================================
pnd_estructura <- list(
  
  "Eje Social" = list(
    "Objetivo 1: Mejorar el bienestar social y la calidad de vida de la población, para garantizar el goce efectivo de los derechos y la reducción de las desigualdades." = list(
      "Política 1.1 Promover el ejercicio de derechos y contribuir a la reducción de la pobreza debido a diferentes factores y pobreza extrema." = c(
        "Meta: Reducir la tasa de pobreza extrema por ingresos de 8,81% en el 2024 a 7,79% en 2029.",
        "Meta: Reducir la tasa de pobreza multidimensional de 36,85% en el 2024 a 32,59% al 2029."
      ),
      "Política 1.2 Garantizar el acceso a los servicios de protección social de las personas y grupos de atención prioritaria durante su ciclo de vida." = c(
        "Meta: Incrementar el porcentaje de usuarios de los servicios de protección social que se encuentran en condición de pobreza y pobreza extrema de 74,61% en el 2024 a 90,23% al 2029.",
        "Meta: Incrementar la tasa de Cobertura de Servicios Gerontológicos Públicos No Médicos de 7,72% en el 2024 a 8,71% al 2029."
      ),
      "Política 1.3 Mejorar la prestación de los servicios de salud de manera integral y con calidad, enfatizando la atención a grupos prioritarios y todos aquellos en situación de vulnerabilidad." = c(
        "Meta: Incrementar la cobertura de vacunación de Rotavirus de 80,94% en el 2024 a 84,86% al 2029.",
        "Meta: Incrementar la cobertura de vacunación de Neumococo de 82,33% en el 2024 a 86,00% al 2029.",
        "Meta: Incrementar la cobertura de vacunación de SRP (Sarampión, Rubeola, Parotiditis) de 70,10% en el 2024 a 73,74% al 2029.",
        "Meta: Reducir el gasto de bolsillo en salud como porcentaje del gasto total en salud de 32,79% en el 2023 a 31,81% al 2029."
      ),
      "Política 1.4 Fortalecer la prevención y control de enfermedades transmisibles y no transmisibles, incluyendo vigilancia sanitaria e implementación de sistemas de calidad en los servicios de salud." = c(
        "Meta: Reducir la tasa de mortalidad por suicidio de 6,61 en el 2023 a 6,22 al 2029.",
        "Meta: Incrementar el porcentaje de personas que viven con VIH que conocen su estado serológico y se encuentran en tratamiento antirretroviral de 88,79% en el 2024 a 94,24% al 2029."
      ),
      "Política 1.5 Garantizar el acceso y prestación de servicios de salud sexual y reproductiva de calidad, que incluya educación integral de la sexualidad." = c(
        "Meta: Reducir la razón de mortalidad materna de 35,62 en el 2023 a 33,06 al 2029.",
        "Meta: Reducir la tasa específica de nacimientos en mujeres adolescentes de 10 a 14 años de 2,04 en el 2024 a 1,95 al 2029.",
        "Meta: Reducir la tasa específica de nacimientos en mujeres adolescentes de 15 a 19 años de 39,55 en el 2024 a 33,90 al 2029."
      ),
      "Política 1.6 Fortalecer la atención y prestación de servicios alrededor de las determinantes para el desarrollo integral de la población, con énfasis en la primera infancia." = c(
        "Meta: Reducir la prevalencia de desnutrición crónica en niñas y niños menores de dos años de 19,27% en 2024 a 15,27% en 2029.",
        "Meta: Incrementar el porcentaje de gestantes, niñas y niños menores de 6 años que reciben servicios para la primera infancia de 38,91% en agosto del 2024 a 42,51% en agosto del 2029."
      ),
      "Política 1.7 Garantizar el acceso a una vivienda adecuada, digna y promover entornos habitables y seguros, que contribuyan al fomento y desarrollo de ciudades y comunidades inclusivas, resilientes y sostenibles." = c(
        "Meta: Reducir el déficit habitacional de vivienda de 57,43% en el 2024 a 55,11% al 2029."
      )
    ),
    "Objetivo 2: Potenciar las capacidades de la ciudadanía con acceso universal a una educación inclusiva de calidad, acceso a espacios de intercambio cultural y una vida activa." = list(
      "Política 2.1 Garantizar el acceso universal a una educación inclusiva, equitativa e intercultural para todos los niños, niñas, adolescentes, jóvenes y adultos, asegurando su permanencia y la culminación de los estudios en todos los niveles del Sistema Nacional de Educación." = c(
        "Meta: Incrementar el porcentaje de personas de 18 a 29 años de edad con bachillerato completo de 76,67% en el 2024 a 79,05% al 2029.",
        "Meta: Incrementar la Tasa Bruta de Matrícula en el Sistema Nacional de Educación de 88,09% en el año lectivo 2024-2025 a 90,46% al 2029-2030."
      ),
      "Política 2.2 Promover una educación de calidad con un enfoque innovador, competencial, resiliente, intercultural y participativo; sin discriminación, con procesos de evaluación integral para la mejora continua." = c(
        "Meta: Incrementar el porcentaje de estudiantes de cuarto grado de EGB que alcanzaron el nivel mínimo de competencia en Lengua y Literatura de 41,66% a 42,86%.",
        "Meta: Incrementar el porcentaje de estudiantes de cuarto grado de EGB que alcanzaron el nivel mínimo de competencia en Matemáticas de 33,82% a 35,02%.",
        "Meta: Incrementar el porcentaje de estudiantes de tercero de Bachillerato que alcanzaron el nivel mínimo de competencia en Lengua y Literatura de 23,66% a 30,17%.",
        "Meta: Incrementar el porcentaje de estudiantes de tercero de Bachillerato que alcanzaron el nivel mínimo de competencia en Matemáticas de 28,97% a 30,17%.",
        "Meta: Incrementar el porcentaje de Instituciones Educativas del Sistema de Educación Intercultural Bilingüe en los que se implementa el MOSEIB de 12,58% a 30,24%."
      ),
      "Política 2.3 Impulsar un sistema nacional de educación superior transparente e innovador, con oferta académica inclusiva, pertinente e integral, acorde a las necesidades del país y su población a nivel nacional." = c(
        "Meta: Incrementar el número de becas y ayudas económicas otorgadas para estudios de educación superior y educación continua de 107.563 en el 2024 a 152.770 al 2029.",
        "Meta: Incrementar la tasa bruta de matrícula en educación de tercer nivel de 42,80% en el 2023 a 48,60% al 2029."
      ),
      "Política 2.4 Impulsar la investigación científica, la innovación, la transferencia de tecnología, la protección de saberes ancestrales y de propiedad intelectual, con programas que permitan la inclusión, permanencia y educación continua." = c(
        "Meta: Incrementar el número de investigadores por cada mil integrantes de la Población Económicamente Activa de 0,96 en el 2024 a 1,83 al 2029."
      ),
      "Política 2.5 Fomentar la práctica de la actividad física y el deporte, que promueva el bienestar social, la infraestructura deportiva y programas de alto rendimiento." = c(
        "Meta: Reducir la prevalencia de actividad física insuficiente en la población adulta (18-69 años) de 11,30% en el 2024 a 5,05% al 2029.",
        "Meta: Mantener la tasa anual de eficiencia deportiva por tipo de evento multideportivo internacional entre el 12,50 al 56,37%.",
        "Meta: Reducir la mediana de comportamiento sedentario en niños y jóvenes (5-17 años) de 150,00 a 143,75 minutos.",
        "Meta: Reducir la mediana de comportamiento sedentario en adultos (18-69 años) de 180,00 a 173,75 minutos.",
        "Meta: Reducir la prevalencia de actividad física insuficiente en niños y jóvenes (5-17 años) de 84,03% a 77,78%."
      ),
      "Política 2.6 Fomentar la conservación, salvaguardia y promoción del patrimonio material e inmaterial del país, la creación artística, la producción cultural y el impulso de las industrias culturales." = c(
        "Meta: Incrementar la tasa de variación del número de visitas a espacios culturales de 1,42% en el 2024 a 14,75% al 2029.",
        "Meta: Incrementar el número de obras, proyectos y producciones artísticas y culturales, financiados con fondos de fomento no reembolsables de 289 en el 2023 a 570 al 2029."
      )
    ),
    "Objetivo 3: Garantizar un estado soberano, seguro, y justo promoviendo la convivencia pacífica y el respeto a los derechos humanos." = list(
      "Política 3.1 Proteger la soberanía e integridad territorial del Estado y sus espacios marítimos jurisdiccionales contra cualquier amenaza externa o interna, con el ejercicio legítimo del poder estatal y el control efectivo del territorio." = c(
        "Meta: Incrementar la contribución de las Fuerzas Armadas del Ecuador (FFAA) a la Seguridad en los ámbitos de competencia legal de 34,40% en 2024 a 39,90% al 2029.",
        "Meta: Incrementar el índice de impulso al desarrollo marítimo nacional de 57,30% en el 2024 a 63,82% al 2029."
      ),
      "Política 3.2 Promover la convivencia pacífica priorizando la lucha contra el crimen organizado, la delincuencia común, la violencia y los delitos, generando confianza y bienestar para los ciudadanos." = c(
        "Meta: Reducir la tasa de homicidios intencionales por cada 100.000 habitantes de 39,16 en el 2024 a 32,06 al 2029."
      ),
      "Política 3.3 Potenciar las capacidades de inteligencia y contrainteligencia del Estado que permita identificar, prevenir y neutralizar amenazas que puedan comprometer la seguridad y la estabilidad nacional." = c(
        "Meta: Mantener porcentaje de amenazas, riesgos y vulnerabilidades internas y externas identificadas, procesadas y difundidas que puedan afectar a la Seguridad Integral del Estado de 100% al 2029."
      ),
      "Política 3.4 Consolidar el sistema de rehabilitación social y su reinserción en la sociedad en el marco del respeto a los derechos humanos." = c(
        "Meta: Incrementar el porcentaje de Personas Privadas de Libertad (PPL) participantes en al menos un eje de tratamiento o actividad ocupacional de 17,83% en el 2024 a 32,83% al 2029."
      ),
      "Política 3.5 Promover el acceso a la justicia inclusiva, la lucha contra la impunidad y la reparación a víctimas, que permita el pleno ejercicio de derechos de las y los ciudadanos." = c(
        "Meta: Incrementar la tasa de resolución de 0,84 en el 2024 a 1,00 al 2029.",
        "Meta: Reducir la tasa de congestión de 2,13 en el 2024 al 1,90 al 2029.",
        "Meta: Reducir la tasa de pendencia de 1,13 en el 2024 a 0,98 al 2029.",
        "Meta: Incrementar la cobertura territorial efectiva del servicio defensorial público de 64,71% en el 2024 a 85,97% al 2029.",
        "Meta: Incrementar la tasa de solución al conflicto penal de la Fiscalía General del Estado de 210 en el 2024 a 213 al 2029."
      ),
      "Política 3.6 Prevenir y erradicar la violencia en todas sus formas, con énfasis en aquellas por razones de género, con acciones integrales de prevención, atención y reparación, y enfoque diferencial, inclusivo y libre de discriminación." = c(
        "Meta: Incrementar el porcentaje de mujeres violentadas con acceso a servicios de protección a través de Medidas Administrativas de Protección Inmediata (MAPIS) de 21,55% en el 2024 a 27,40 % al 2029.",
        "Meta: Incrementar el porcentaje de víctimas de violencia sexual, detectadas, cometidas y registradas en el ámbito educativo, que recibieron un plan de acompañamiento de restitución de derechos de 93,59% en 2024 a 97,30% al 2029.",
        "Meta: Reducir la tasa de femicidios por cada 100.000 mujeres de 0,93 en el 2024 a 0,82 al 2029."
      )
    )
  ),
  
  "Eje Económico, Productivo y Empleo" = list(
    "Objetivo 4: Impulsar el desarrollo económico que genere empleo de calidad y finanzas públicas, sostenibles, inclusivas y equitativas." = list(
      "Política 4.1 Fortalecer las finanzas públicas procurando un sistema tributario eficiente y sostenible." = c(
        "Meta: Incrementar la proporción del Presupuesto General del Estado financiado por impuestos internos de 35,89% en el 2024 a 39,68% al 2029."
      ),
      "Política 4.2 Gestionar las reservas internacionales bajo los principios de seguridad, liquidez y rentabilidad, para fortalecer la dolarización." = c(
        "Meta: Mantener el porcentaje promedio anual de cobertura de los pasivos del primer sistema de balance Banco Central del Ecuador (BCE) con las Reservas Internacionales (RI) en 100% al 2029."
      ),
      "Política 4.3 Promover la inclusión financiera y el acceso a productos y servicios financieros que permitan consolidar un sector financiero público sólido y sostenible." = c(
        "Meta: Incrementar el porcentaje de participación de la colocación de crédito de las entidades financieras públicas en el Producto Interno Bruto (PIB) de 5,46% en el 2024 a 6,25% al 2029."
      ),
      "Política 4.4 Promover el acceso de la población a un empleo adecuado, con énfasis en la inserción laboral de los jóvenes, disminuyendo el trabajo infantil, asegurando la igualdad de oportunidades y condiciones entre hombres y mujeres." = c(
        "Meta: Reducir la brecha salarial entre hombres y mujeres de 16,65% en el 2024 a 14,83% al 2029.",
        "Meta: Reducir la tasa de desempleo juvenil (18 a 29 años) de 9,24% en el 2024 a 8,35% al 2029.",
        "Meta: Incrementar la tasa de empleo adecuado (15 y más años) de 35,88% en el 2024 a 37,53% al 2029.",
        "Meta: Reducir el trabajo infantil (5 a 14 años) de 7,01% en el 2024 a 6,29% al 2029.",
        "Meta: Incrementar la población con empleo en las principales actividades turísticas de 555.862 en el 2024 a 570.575 al 2029."
      )
    ),
    "Objetivo 5: Fortalecer la producción nacional y la inversión extranjera en los sectores clave de la economía con innovación tecnológica y prácticas sostenibles." = list(
      "Política 5.1 Mejorar la competitividad del país con el fortalecimiento de las MIPYMES, agroindustrias, el fomento de encadenamientos productivos sostenibles e innovadores, y la ampliación de la inserción comercial en mercados estratégicos que dinamicen las exportaciones no petroleras." = c(
        "Meta: Incrementar la participación de exportaciones no tradicionales en las exportaciones no petroleras de 39,93% en 2024 a 41,87% al 2029.",
        "Meta: Incrementar la tasa de crecimiento del VAB manufacturero de -0,44% en el 2024 a 0,28% en el 2029.",
        "Meta: Incrementar el porcentaje de exportaciones no petroleras a países con acuerdos comerciales en relación a las exportaciones no petroleras de 52,80% en el 2024 a 67,07% al 2029."
      ),
      "Política 5.2 Impulsar la competitividad del sector acuícola y pesquero, con acceso a financiamiento, tecnologías sostenibles e investigación orientada a la innovación, el cuidado ambiental y la adaptación al cambio climático." = c(
        "Meta: Incrementar las exportaciones del sector pesca y acuacultura de USD 9.233,76 millones en el 2024 a USD 9.728,13 millones al 2029.",
        "Meta: Incrementar el VAB pesca y acuicultura sobre VAB ramas primarias de 11,99% en el 2024 a 13,97% al 2029."
      ),
      "Política 5.3 Implementar un modelo productivo eficiente, innovador y sostenible, basado en tecnologías limpias y el desarrollo circular, con articulación entre sector público, privado, academia y ciudadanía." = c(
        "Meta: Incrementar el grado de implementación de planes de acción y políticas de compras públicas sostenibles (CPS) de 19 puntos en el 2024 a 43 puntos al 2029."
      ),
      "Política 5.4 Establecer un marco regulatorio estable y confiable que permita inversión privada nacional y extranjera de largo plazo, transferencia tecnológica y producción limpia." = c(
        "Meta: Incrementar la Inversión Extranjera Directa de USD 232,11 millones en el 2024 a USD 1.098,34 millones al 2029.",
        "Meta: Incrementar la Inversión Privada de USD 1.259,84 millones en el 2024 a USD 1.923,95 millones al 2029."
      ),
      "Política 5.5 Consolidar el turismo como un pilar de desarrollo territorial sostenible con el fortalecimiento competitivo de los productos turísticos, la atracción de inversiones y el posicionamiento del destino Ecuador." = c(
        "Meta: Incrementar el número de entradas de visitantes no residentes al Ecuador de 1,26 millones en 2024 a 2,25 millones en 2029.",
        "Meta: Incrementar el ingreso de divisas por concepto de turismo receptor de USD 1.788,3 millones en el 2024 a USD 3.105,1 millones al 2029."
      ),
      "Política 5.6 Potenciar la producción agropecuaria con valor agregado, promoviendo la inclusión de pequeños productores, mujeres y jóvenes, y facilitando su acceso directo a mercados formales y sostenibles." = c(
        "Meta: Incrementar el número de mujeres rurales de la Agricultura Familiar Campesina que se desempeñan como promotoras de sistemas de producción sustentable y sostenible de 2.218,00 en el 2024 a 5.218,00 al 2029."
      ),
      "Política 5.7 Impulsar la productividad agropecuaria con prácticas innovadoras, y manejo eficiente de recursos hídricos y tierras, para garantizar la seguridad alimentaria y ambiental." = c(
        "Meta: Incrementar el Índice de Productividad Agrícola de 145,82 en el 2024 a 157,15 al 2029.",
        "Meta: Incrementar el porcentaje de cobertura con riego parcelario tecnificado de pequeños y medianos productores de 18,53% en el 2024 a 23,13% al 2029."
      ),
      "Política 5.8 Impulsar la inclusión económica y social, con énfasis en la economía popular y solidaria con un marco regulatorio participativo y corresponsable entre sus actores." = c(
        "Meta: Incrementar la participación porcentual de los ingresos de la Economía Popular y Solidaria (EPS) en el Producto Interno Bruto (PIB) de 8,71% en 2024 a 12,50% al 2029."
      )
    )
  ),
  
  "Eje Ambiente, Agua, Energía y Conectividad" = list(
    "Objetivo 6: Precautelar el uso sostenible de los recursos naturales, la protección del ambiente, así como la optimización y la eficiencia energética." = list(
      "Política 6.1 Garantizar el servicio de energía eléctrica en el Ecuador, con el aprovechamiento óptimo de los recursos naturales disponibles, la incorporación de tecnologías de transición energética y la promoción del uso racional y eficiente de la energía por parte de los consumidores." = c(
        "Meta: Incrementar la potencia instalada en subestaciones de distribución para atender el crecimiento de la demanda de energía eléctrica del país de 7.089,17 MVA en el 2024 a 7.599,44 MVA al 2029.",
        "Meta: Mantener el porcentaje de capacidad instalada de generación de energía eléctrica renovable de 72,38% al 2029."
      ),
      "Política 6.2 Fortalecer el desarrollo responsable del sector minero con sostenibilidad ambiental y social que impulse el crecimiento económico del país." = c(
        "Meta: Incrementar la recaudación tributaria del sector minero de USD 229 millones en el 2024 a USD 419 millones al 2029.",
        "Meta: Incrementar las exportaciones de productos mineros de USD 3.074 millones en el 2024 a USD 4.644 millones al 2029."
      ),
      "Política 6.3 Garantizar una gestión eficiente, responsable y sostenible de los recursos naturales no renovables con la optimización de la producción de hidrocarburos." = c(
        "Meta: Incrementar el ahorro de combustibles en Barriles Equivalentes de Petróleo (BEP) por la Optimización de Generación Eléctrica y Eficiencia Energética en el Sector de Hidrocarburos de 36.447.195,10 en el 2024 a 53.797.446,50 al 2029.",
        "Meta: Incrementar el promedio diario del volumen de producción de hidrocarburos de 478.737,19 BEPD en el 2024 a 500.881,96 BEPD al 2029."
      ),
      "Política 6.4 Conservar, restaurar y gestionar el patrimonio natural y su biodiversidad, que contemple la reducción de contaminación y la resiliencia a los desafíos ambientales y climáticos." = c(
        "Meta: Incrementar las fuentes de contaminación de la industria hidrocarburífera remediadas por el operador estatal responsable y avaladas por la Autoridad Ambiental de 1.947 en el 2024 a 2.425 al 2029.",
        "Meta: Reducir la vulnerabilidad al cambio climático en función de la capacidad de adaptación de 82,81 % en el 2024 a 81,10 % al 2029.",
        "Meta: Mantener la brecha entre Huella Ecológica y Biocapacidad per cápita sobre 0,55 hectáreas globales hasta al 2029.",
        "Meta: Incrementar las toneladas de Dióxido de Carbono Equivalente (Ton CO2eq) retenido en bosques naturales mediante los mecanismos de conservación de 3.030.577.895,86 en el 2024 a 3.165.577.895,86 al 2029."
      ),
      "Política 6.5 Promover la gestión integral del recurso hídrico, el acceso al agua en calidad y cantidad, sus usos y aprovechamientos con énfasis en el derecho humano al agua potable, saneamiento, riego y drenaje." = c(
        "Meta: Incrementar el territorio nacional bajo garantías preventivas y mecanismos de protección del recurso hídrico de 295.974,79 ha. en el 2024 a 318.811,06 ha. al 2029."
      )
    ),
    "Objetivo 7: Impulsar el desarrollo de infraestructuras sostenibles y resilientes; y de la conectividad física y digital, que brinde condiciones de crecimiento y desarrollo económico." = list(
      "Política 7.1 Impulsar el desarrollo digital a través de la mejora en tecnología y la expansión de la conectividad en áreas geográficas no atendidas o con conectividad limitada en el país." = c(
        "Meta: Incrementar el porcentaje de parroquias rurales y cabeceras cantonales con presencia del servicio de internet fijo a través de enlaces de fibra óptica de 83,29% en el 2024 a 90,75% al 2029.",
        "Meta: Incrementar el porcentaje de parroquias rurales con presencia de infraestructura del Servicio Móvil Avanzado de 64,29% en el 2024 a 72,79% al 2029."
      ),
      "Política 7.2 Fortalecer e incrementar las capacidades del sistema de transporte multimodal regulado, que garantice una movilidad eficiente, segura y equitativa a nivel nacional, con criterios de intersectorialidad, eficiencia logística y conectividad territorial, así como reducir la vulnerabilidad de la infraestructura frente al desgaste y amenazas naturales, aplicando principios de resiliencia y sostenibilidad." = c(
        "Meta: Reducir la tasa de mortalidad por siniestros de tránsito (por cada 100.000 habitantes) in situ de 12,81 en el 2024 a 12,25 al 2029.",
        "Meta: Reducir el número de accidentes en la operación de aeronaves civiles de 20 en el 2024 a 15 al 2029.",
        "Meta: Incrementar el número de kilómetros en Buen Estado de la Red Vial Estatal de 4.159,94 en el 2024 a 6.848,96 al 2029."
      )
    )
  ),
  
  "Eje Institucional" = list(
    "Objetivo 8: Fortalecer la institucionalidad pública de forma eficiente, transparente y participativa." = list(
      "Política 8.1 Propiciar la participación ciudadana, la participación política inclusiva, el control social y la rendición de cuentas de la gestión pública." = c(
        "Meta: Incrementar el porcentaje de autoridades de elección popular que llevan a cabo el proceso de rendición de cuenta de 90,78% en el 2023 a 92,00% al 2029."
      ),
      "Política 8.2 Consolidar la gobernabilidad democrática y la cohesión territorial, con la provisión de servicios públicos de calidad y la gestión pública articulada en el territorio." = c(
        "Meta: Incrementar el índice de percepción de la calidad de los servicios públicos en general de 6,35 en el 2024 a 6,67 al 2029."
      ),
      "Política 8.3 Impulsar la transformación digital del Estado, la adopción del modelo de Estado Abierto, la protección de la información, con un entorno digital seguro y confiable en todos los niveles de gobierno, así como la integridad pública y la lucha contra la corrupción, que promueva la gestión pública eficiente, inclusiva, transparente y participativa." = c(
        "Meta: Incrementar el Índice de Estado Abierto de 0,52 en 2024 a 0,65 al 2029."
      ),
      "Política 8.4 Promover la inserción estratégica del país en el sistema internacional con una política exterior y de cooperación orientada al desarrollo sostenible y a las prioridades nacionales; y, precautelar los derechos de los ecuatorianos en situación de movilidad humana." = c(
        "Meta: Incrementar el monto de Cooperación Internacional No Reembolsable (CINR), Oficial y No Gubernamental de USD 355,41 millones en el 2023 a USD 459,39 millones al 2029."
      )
    )
  ),
  
  "Eje Riesgos" = list(
    "Objetivo 9: Fortalecer la capacidad de respuesta y resiliencia de las ciudades y comunidades ante riesgos de origen natural y antrópico." = list(
      "Política 9.1 Mejorar las capacidades de las instituciones públicas para que respondan de manera coordinada, efectiva y oportuna a situaciones de emergencia o desastres." = c(
        "Meta: Incrementar el índice de fortalecimiento de la gobernanza local y multinivel de los Gobiernos Autónomos Descentralizados cantonales (IFGLM) de 42,57 en el 2024 a 46,99 al 2029."
      ),
      "Política 9.2 Promover la resiliencia de la infraestructura estratégica pública frente a amenazas de origen natural y antrópico." = c(
        "Meta: Incrementar el índice de identificación del riesgo cantonal (IIRC) de 43,50 en el 2024 a 49,61 al 2029.",
        "Meta: Incrementar el índice de inversión en la Reducción de Riesgos cantonal (IIRRC) de 33,39 en el 2024 a 37,78 al 2029."
      ),
      "Política 9.3 Mejorar la gestión de riesgos y promover la sostenibilidad ambiental en los procesos de reducción, reconstrucción y recuperación post-desastre, que minimice los daños ambientales, asegure comunidades resilientes e impulse el desarrollo sostenible." = c(
        "Meta: Incrementar la capacidad de protección financiera para la reducción de riesgos de los Gobiernos Autónomos Descentralizados cantonales de 23,17 en el año 2024 a 29,48 al 2029.",
        "Meta: Incrementar el índice de preparación para casos de desastres cantonal de 43,61 en el 2024 a 51,74 al 2029."
      )
    )
  )
)

# ============================================================
# ESTRUCTURA PEI — OEI.02 > OOI > EI
# ============================================================
pei_estructura <- list(
  
  "OEI.02: Fortalecer el I+D+i+e a través de la articulación de la academia con los Objetivos de Desarrollo Sostenible, proponiendo estrategias, monitoreo permanente de indicadores, programas y proyectos que tributen al desarrollo regional." = list(
    
    "OOI.02.01: Implementar un modelo de gestión de la investigación e innovación, que considere la excelencia académica y permita articularse e integrarse con todas las funciones sustantivas." = c(
      "EI.02.01.01: Coordinación con las funciones sustantivas, la Jefatura de Acreditación y Aseguramiento de la Calidad y otras jefaturas para la estructuración del modelo.",
      "EI.02.01.02: Coordinación con la Jefatura de TI, para la implementación de herramientas informáticas.",
      "EI.02.01.03: Coordinación con Asesoría Jurídica, para la actualización de la normativa interna de investigación e innovación."
    ),
    
    "OOI.02.02: Impulsar la investigación, innovación y transferencia tecnológica que contribuyeron a la producción de conocimiento y solución de problemas de la sociedad." = c(
      "EI.02.02.01: Análisis de las necesidades del entorno.",
      "EI.02.02.02: Generación de programas y proyectos de investigación que den respuesta al contexto.",
      "EI.02.02.03: Generación de convenios de cooperación interinstitucional con universidades nacionales e internacionales, con fines de investigación.",
      "EI.02.02.04: Gestión para la obtención de fondos concursables en coordinación con las jefaturas que correspondan.",
      "EI.02.02.05: Desarrollo del emprendimiento, innovación y obtención de patentes desde los procesos de investigación y desarrollo tecnológico.",
      "EI.02.02.06: Reconocimiento y estímulos a los logros de los investigadores y estudiantes que participen en programas y proyectos de investigación.",
      "EI.02.02.07: Definición del plan de formación doctoral, acorde a las líneas de investigación institucionales y necesidades detectadas en el entorno, en coordinación con las dependencias pertinentes.",
      "EI.02.02.08: Asignación de becas para formación doctoral."
    ),
    
    "OOI.02.03: Impulsar la investigación formativa que contribuya a la formación de los estudiantes." = c(
      "EI.02.03.01: Levantamiento de línea base.",
      "EI.02.03.02: Creación de procesos de investigación formativa.",
      "EI.02.03.03: Generación de programas y proyectos de investigación formativa que den respuesta al contexto."
    ),
    
    "OOI.02.04: Consolidar la Red de Investigación y Observatorios de la Universidad Católica de Cuenca - RIOUC, a través de la observación y el análisis permanente de indicadores en distintos campos de acción y gestión." = c(
      "EI.02.04.01: Participación en redes externas.",
      "EI.02.04.02: Publicación de Boletines del Observatorio.",
      "EI.02.04.03: Generación de bases de datos de variables observadas."
    )
  )
)

# ============================================================
# CINE, carreras y facultades ya no se definen aquí: se leen de la
# carpeta catalogos/ (ver R/catalogos.R).
# ============================================================
