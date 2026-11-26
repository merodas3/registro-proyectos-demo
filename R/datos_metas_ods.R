# ============================================================
# R/datos_metas_ods.R
# Metas por cada Objetivo de Desarrollo Sostenible (ODS)
# ============================================================

ods_metas_por_objetivo <- list(
  "1" = c(
    "1.1 Erradicar la pobreza extrema en todo el mundo.",
    "1.2 Reducir al menos a la mitad la proporción de personas en pobreza multidimensional.",
    "1.3 Implementar sistemas de protección social para todos, incluyendo los más vulnerables.",
    "1.4 Garantizar el acceso equitativo a los recursos económicos, servicios y derechos básicos. ",
    "1.5 Fortalecer la resiliencia ante desastres y choques económicos.",
    "1.a Movilizar recursos financieros significativos para erradicar la pobreza. ",
    "1.b Crear políticas sólidas a nivel nacional y regional para combatir la pobreza."
  ),
  "2" = c(
    "2.1 Asegurar el acceso a alimentos nutritivos para todas las personas, especialmente los más vulnerables.",
    "2.2 Erradicar todas las formas de malnutrición, enfocándose en niños y personas en riesgo.",
    "2.3 Duplicar la productividad y los ingresos de los pequeños productores agrícolas.",
    "2.4 Implementar sistemas de producción de alimentos sostenibles.",
    "2.5 Mantener la diversidad genética de semillas, cultivos y animales domésticos.",
    "2.a Aumentar las inversiones en infraestructura rural y tecnología agrícola.",
    "2.b Corregir y prevenir las restricciones comerciales en mercados agrícolas.",
    "2.c Garantizar el funcionamiento adecuado de los mercados de alimentos y sus derivados."
  ),
  "3" = c(
    "3.1 Reducir la mortalidad materna mundial.",
    "3.2 Acabar con la mortalidad prevenible de niños menores de cinco años.",
    "3.3 Combatir enfermedades transmisibles como el SIDA, la malaria y la tuberculosis.",
    "3.4 Reducir la mortalidad prematura causada por enfermedades no transmisibles.",
    "3.5 Fortalecer la prevención y el tratamiento de la adicción a sustancias.",
    "3.6 Reducir las muertes y lesiones relacionadas con accidentes de tráfico.",
    "3.7 Asegurar el acceso a servicios de salud sexual y reproductiva.",
    "3.8 Lograr la cobertura sanitaria universal.",
    "3.9 Reducir las enfermedades relacionadas con la contaminación ambiental.",
    "3.a Fortalecer la aplicación del Convenio Marco de la OMS para el Control del Tabaco.",
    "3.b Asegurar el acceso a medicamentos y vacunas asequibles.",
    "3.c Aumentar la financiación y la contratación de personal de salud en países en desarrollo.",
    "3.d Mejorar la capacidad de respuesta ante riesgos sanitarios globales."
  ),
  "4" = c(
    "4.1 Asegurar que todos los niños completen una educación primaria y secundaria de calidad.",
    "4.2 Garantizar el acceso a una educación preescolar de calidad.",
    "4.3 Asegurar el acceso equitativo a una formación técnica, profesional y superior.",
    "4.4 Aumentar las habilidades técnicas y profesionales necesarias para el empleo.",
    "4.5 Eliminar las desigualdades de género y de otro tipo en el acceso a la educación.",
    "4.6 Garantizar que todos los jóvenes y adultos tengan competencias básicas de lectura y aritmética.",
    "4.7 Promover la educación para el desarrollo sostenible y la ciudadanía global.",
    "4.a Crear entornos de aprendizaje seguros, inclusivos y eficaces.",
    "4.b Aumentar el número de becas disponibles para los países en desarrollo.",
    "4.c Aumentar la oferta de profesores calificados mediante la cooperación internacional."
  ),
  "5" = c(
    "5.1 Poner fin a todas las formas de discriminación contra mujeres y niñas.",
    "5.2 Eliminar todas las formas de violencia contra mujeres y niñas en los ámbitos público y privado.",
    "5.3 Eliminar prácticas nocivas como el matrimonio infantil y la mutilación genital femenina.",
    "5.4 Reconocer y valorar el trabajo doméstico y de cuidados no remunerados.",
    "5.5 Garantizar la plena participación de mujeres en todos los niveles de toma de decisiones.",
    "5.6 Asegurar el acceso universal a los derechos reproductivos.",
    "5.a Llevar a cabo reformas para garantizar la igualdad de acceso a los recursos económicos.",
    "5.b Promover el uso de tecnología que empodere a las mujeres.",
    "5.c Adoptar políticas sólidas y leyes para promover la igualdad de género."
  ),
  "6" = c(
    "6.1 Lograr el acceso universal y equitativo al agua potable.",
    "6.2 Lograr acceso adecuado y equitativo a servicios de saneamiento e higiene.",
    "6.3 Mejorar la calidad del agua mediante la reducción de la contaminación.",
    "6.4 Aumentar el uso eficiente de los recursos hídricos.",
    "6.5 Implementar la gestión integrada de los recursos hídricos en todos los niveles.",
    "6.6 Proteger y restaurar los ecosistemas relacionados con el agua.",
    "6.a Ampliar la cooperación internacional para la gestión del agua.",
    "6.b Apoyar y fortalecer la participación comunitaria en la gestión del agua."
  ),
  "7" = c(
    "7.1 Garantizar el acceso universal a servicios energéticos asequibles y modernos.",
    "7.2 Aumentar significativamente la proporción de energía renovable en la matriz energética.",
    "7.3 Mejorar la eficiencia energética mundial.",
    "7.a Facilitar el acceso a tecnología y financiamiento en energía limpia.",
    "7.b Expandir la infraestructura energética para proporcionar acceso a energía en países en desarrollo."
  ),
  "8" = c(
    "8.1 Mantener el crecimiento económico per cápita, especialmente en países en desarrollo.",
    "8.2 Lograr niveles elevados de productividad económica mediante la diversificación. ",
    "8.3 Promover políticas de empleo decente y apoyar las pequeñas empresas.",
    "8.4 Mejorar progresivamente la eficiencia en el consumo de recursos globales.",
    "8.5 Alcanzar el empleo pleno y productivo, y asegurar la igualdad de remuneración.",
    "8.6 Reducir la proporción de jóvenes sin empleo ni formación.",
    "8.7 Erradicar el trabajo forzoso y las formas modernas de esclavitud.",
    "8.8 Proteger los derechos laborales y promover condiciones de trabajo seguras.",
    "8.9 Promover un turismo sostenible que cree empleo y fomente la cultura local.",
    "8.10 Reducir las desigualdades económicas entre países y dentro de los países.",
    "8.a Aumentar la ayuda para el comercio a los países en desarrollo.",
    "8.b Desarrollar políticas de empleo juvenil a nivel nacional."
  ),
  "9" = c(
    "9.1 Desarrollar infraestructuras de calidad, fiables y resilientes para apoyar el desarrollo económico.",
    "9.2 Promover la industrialización inclusiva y sostenible, incrementando el empleo y el PIB industrial.",
    "9.3 Mejorar el acceso de las pequeñas empresas industriales a los servicios financieros y los mercados.",
    "9.4 Modernizar la infraestructura industrial para que sea más sostenible, eficiente y limpia.",
    "9.5 Fomentar la investigación científica y mejorar las capacidades tecnológicas en los países en desarrollo.",
    "9.a Facilitar el desarrollo de infraestructuras sostenibles en países en desarrollo.",
    "9.b Apoyar la innovación nacional, diversificación industrial y agregar valor a los productos.",
    "9.c Aumentar el acceso a las tecnologías de la información y comunicación, especialmente Internet."
  ),
  "10" = c(
    "10.1 Lograr y sostener un crecimiento de los ingresos del 40% más pobre de la población.",
    "10.2 Potenciar la inclusión social, económica y política para todos, sin discriminación.",
    "10.3 Garantizar la igualdad de oportunidades y reducir las desigualdades de resultados.",
    "10.4 Adoptar políticas fiscales, salariales y de protección social para la igualdad.",
    "10.5 Mejorar la regulación y supervisión de las instituciones financieras y los mercados globales.",
    "10.6 Asegurar que los países en desarrollo estén más representados en las instituciones económicas globales.",
    "10.7 Facilitar la migración y movilidad segura, regular y responsable.",
    "10.a Aplicar el principio de trato especial y diferenciado para los países en desarrollo.",
    "10.b Alentar la asistencia oficial para el desarrollo (AOD) y los flujos financieros hacia países necesitados.",
    "10.c Reducir los costos de transacción de las remesas por debajo del 3%."
  ),
  "11" = c(
    "11.1 Garantizar el acceso a viviendas adecuadas, seguras y asequibles para todos.",
    "11.2 Proporcionar acceso a sistemas de transporte seguros, asequibles y sostenibles.",
    "11.3 Aumentar la urbanización inclusiva y sostenible, mejorando la planificación participativa.",
    "11.4 Proteger y salvaguardar el patrimonio cultural y natural.",
    "11.5 Reducir significativamente el número de personas afectadas por desastres, incluidos desastres relacionados con el cambio climático.",
    "11.6 Reducir el impacto ambiental negativo de las ciudades, en particular la calidad del aire y la gestión de desechos.",
    "11.7 Proporcionar acceso universal a espacios públicos seguros, inclusivos y accesibles.",
    "11.a Apoyar los vínculos positivos entre áreas urbanas, periurbanas y rurales.",
    "11.b Aumentar el número de ciudades que adoptan y aplican políticas y planes integrados para la resiliencia y la sostenibilidad.",
    "11.c Apoyar a los países en desarrollo en la construcción de edificios sostenibles y resilientes."
  ),
  "12" = c(
    "12.1 Implementar el Marco Decenal de Programas sobre Producción y Consumo Sostenibles, con la participación de todos los países.",
    "12.2 Lograr la gestión sostenible y el uso eficiente de los recursos naturales.",
    "12.3 Reducir a la mitad el desperdicio de alimentos per cápita a nivel mundial.",
    "12.4 Lograr la gestión ambientalmente racional de los productos químicos y los desechos.",
    "12.5 Reducir sustancialmente la generación de residuos mediante la prevención, reducción, reciclaje y reutilización.",
    "12.6 Alentar a las empresas a adoptar prácticas sostenibles y publicar informes de sostenibilidad.",
    "12.7 Promover prácticas de contratación pública que sean sostenibles.",
    "12.8 Garantizar que las personas de todo el mundo tengan la información y los conocimientos necesarios para el desarrollo sostenible.",
    "12.a Apoyar a los países en desarrollo en mejorar sus capacidades científicas y tecnológicas hacia un consumo sostenible.",
    "12.b Desarrollar e implementar herramientas para monitorizar los impactos del turismo sostenible.",
    "12.c Racionalizar los subsidios a los combustibles fósiles que fomentan el consumo irresponsable."
  ),
  "13" = c(
    "13.1 Fortalecer la resiliencia y la capacidad de adaptación a los riesgos relacionados con el clima y los desastres naturales.",
    "13.2 Integrar las medidas contra el cambio climático en las políticas y estrategias nacionales.",
    "13.3 Mejorar la educación, sensibilización y capacidad humana e institucional sobre la mitigación, adaptación y alerta temprana al cambio climático.",
    "13.a Implementar los compromisos asumidos por los países desarrollados en el Acuerdo de París.",
    "13.b Promover mecanismos para elevar la capacidad de planificación y gestión climática en los países en desarrollo, especialmente los más vulnerables."
  ),
  "14" = c(
    "14.1 Reducir significativamente la contaminación marina, en especial la causada por actividades terrestres.",
    "14.2 Gestionar y proteger de manera sostenible los ecosistemas marinos y costeros.",
    "14.3 Minimizar los impactos de la acidificación de los océanos, abordando sus efectos.",
    "14.4 Regular eficazmente la recolección pesquera, poniendo fin a la sobrepesca y la pesca ilegal.",
    "14.5 Conservar al menos el 10% de las áreas marinas y costeras.",
    "14.6 Eliminar los subsidios que contribuyen a la pesca excesiva e ilegal.",
    "14.7 Aumentar los beneficios económicos de los países en desarrollo derivados de la gestión sostenible de sus recursos marinos.",
    "14.a Incrementar el conocimiento científico, la investigación y la transferencia de tecnología marina.",
    "14.b Facilitar el acceso de los pequeños pescadores a los recursos marinos y mercados.",
    "14.c Mejorar la implementación del derecho internacional aplicable a la conservación y uso sostenible de los océanos."
  ),
  "15" = c(
    "15.1 Garantizar la conservación, restauración y uso sostenible de los ecosistemas terrestres.",
    "15.2 Promover la gestión sostenible de los bosques y detener la deforestación.",
    "15.3 Combatir la desertificación y restaurar las tierras degradadas.",
    "15.4 Garantizar la conservación de los ecosistemas montañosos, promoviendo sus beneficios.",
    "15.5 Tomar medidas urgentes para detener la pérdida de biodiversidad y la extinción de especies.",
    "15.6 Promover la utilización justa y equitativa de los recursos genéticos.",
    "15.7 Combatir la caza furtiva y el tráfico de especies protegidas.",
    "15.8 Evitar la introducción de especies exóticas invasoras y reducir su impacto.",
    "15.9 Integrar los valores de los ecosistemas y la biodiversidad en las políticas nacionales.",
    "15.a Aumentar la financiación para la conservación de la biodiversidad.",
    "15.b Movilizar recursos financieros para la gestión sostenible de los bosques.",
    "15.c Mejorar la capacidad mundial para combatir la caza furtiva y el tráfico de especies."
  ),
  "16" = c(
    "16.1 Reducir significativamente todas las formas de violencia. ",
    "16.2 Poner fin a la violencia, explotación y abuso contra niños. ",
    "16.3 Promover el estado de derecho y garantizar el acceso equitativo a la justicia.",
    "16.4 Reducir los flujos financieros y de armas ilegales.",
    "16.5 Reducir la corrupción y el soborno en todas sus formas.",
    "16.6 Desarrollar instituciones eficaces, responsables y transparentes en todos los niveles. ",
    "16.7 Garantizar la toma de decisiones inclusivas, participativas y representativas.",
    "16.8 Fortalecer la participación de los países en desarrollo en las instituciones de gobernanza mundial.",
    "16.9 Proporcionar identidad legal para todos, incluyendo el registro de nacimientos.",
    "16.10 Garantizar el acceso público a la información y proteger las libertades fundamentales.",
    "16.a Fortalecer las instituciones nacionales para prevenir la violencia y combatir el crimen.",
    "16.b Promover y aplicar leyes y políticas no discriminatorias."
  ),
  "17" = c(
    "17.1 Fortalecer la movilización de recursos internos para mejorar la capacidad nacional.",
    "17.2 Asegurar que los países desarrollados cumplan sus compromisos de ayuda oficial para el desarrollo.",
    "17.3 Movilizar recursos financieros adicionales para los países en desarrollo.",
    "17.4 Ayudar a los países en desarrollo a manejar su deuda. ",
    "17.5 Invertir en los países menos desarrollados para fomentar la innovación.",
    "17.6 Aumentar la cooperación internacional para la ciencia, la tecnología y la innovación.",
    "17.7 Promover el acceso a la tecnología y el conocimiento en países en desarrollo.",
    "17.8 Fortalecer la capacidad tecnológica de los países menos desarrollados.",
    "17.9 Aumentar el apoyo a la creación de capacidades en los países en desarrollo.",
    "17.10 Promover un sistema de comercio multilateral universal, abierto y no discriminatorio.",
    "17.11 Aumentar las exportaciones de los países en desarrollo.",
    "17.12 Eliminar las barreras comerciales para los países menos desarrollados.",
    "17.13 Aumentar la estabilidad macroeconómica mundial.",
    "17.14 Mejorar la coherencia de las políticas para el desarrollo sostenible.",
    "17.15 Respetar el espacio de políticas de cada país para la implementación de los ODS.",
    "17.16 Mejorar las alianzas globales para el desarrollo sostenible.",
    "17.17 Fomentar alianzas eficaces entre los sectores público, privado y civil.",
    "17.18 Mejorar la disponibilidad de datos desglosados para el desarrollo sostenible.",
    "17.19 Desarrollar nuevas herramientas para medir el progreso en los ODS y las metas globales."
  )
)