# Text revisions applied on top of the design-tool export (plainer wording,
# no slogan fragments, no em dashes). key -> {lang: text}; "en" replaces the
# element text in the markup, the others replace the entry in the page's T dict.
EDITS = {
    "hero_l1": {
        "en": "Local Climate Zone analysis",
        "pt": "Zonas Climáticas Locais",
        "es": "Zonas Climáticas Locales",
        "zh": "局地气候分区分析，",
    },
    "hero_l2": {
        "en": "in the tool you use.",
        "pt": "na ferramenta que você usa.",
        "es": "en la herramienta que usas.",
        "zh": "在你熟悉的工具中完成。",
    },
    "hero_sub": {
        "en": "LCZ4Everyone is an R package, a Python library, a desktop app, a QGIS plugin and a web platform. All five use the same methods for Local Climate Zone and urban heat island analysis, so you can pick the one that fits how you work.",
        "pt": "O LCZ4Everyone reúne um pacote em R, uma biblioteca em Python, um aplicativo de desktop, um plugin do QGIS e uma plataforma web. Os cinco usam os mesmos métodos de análise de Zonas Climáticas Locais e ilhas de calor urbanas, então você pode escolher o que combina com o seu jeito de trabalhar.",
        "es": "LCZ4Everyone reúne un paquete de R, una biblioteca de Python, una aplicación de escritorio, un complemento de QGIS y una plataforma web. Los cinco usan los mismos métodos de análisis de Zonas Climáticas Locales e islas de calor urbano, así que puedes elegir el que mejor se adapte a tu forma de trabajar.",
        "zh": "LCZ4Everyone 包括一个 R 包、一个 Python 库、一款桌面应用、一个 QGIS 插件和一个网页平台。五者采用相同的局地气候分区与城市热岛分析方法，你可以按自己的工作方式选择。",
    },
    "eco_title": {
        "en": "The five tools", "pt": "As cinco ferramentas", "es": "Las cinco herramientas", "zh": "五个工具",
    },
    "eco_sub": {
        "en": "All of them read the same LCZ maps (global, European, USA and LCZ Generator) and compute the products described in the Scientific Reports paper.",
        "pt": "Todas leem os mesmos mapas LCZ (global, europeu, dos EUA e do LCZ Generator) e calculam os produtos descritos no artigo da Scientific Reports.",
        "es": "Todas leen los mismos mapas LCZ (global, europeo, de EE. UU. y del LCZ Generator) y calculan los productos descritos en el artículo de Scientific Reports.",
        "zh": "它们读取相同的 LCZ 地图（全球、欧洲、美国及 LCZ Generator），并计算 Scientific Reports 论文中描述的产品。",
    },
    "r_desc": {
        "en": "This is the reference implementation. From the R console you can download and clip LCZ maps, derive 34 urban morphological parameters, build LCZ-stratified time series, measure urban heat island intensity and make maps ready for publication.",
        "pt": "É a implementação de referência. Pelo console do R você baixa e recorta mapas LCZ, deriva 34 parâmetros morfológicos urbanos, monta séries temporais por LCZ, mede a intensidade da ilha de calor urbana e produz mapas prontos para publicação.",
        "es": "Es la implementación de referencia. Desde la consola de R puedes descargar y recortar mapas LCZ, derivar 34 parámetros morfológicos urbanos, construir series temporales por LCZ, medir la intensidad de la isla de calor urbano y producir mapas listos para publicar.",
        "zh": "这是参考实现。在 R 控制台中即可下载并裁剪 LCZ 地图，计算 34 项城市形态参数，构建按 LCZ 分层的时间序列，测算城市热岛强度，并生成可用于发表的地图。",
    },
    "st_desc": {
        "en": "A free, open-source desktop GIS app with the full LCZ4py catalogue behind a map interface. Each public function appears as a form built from its real signature, so the app follows the package when it changes.",
        "pt": "Um aplicativo GIS de desktop livre e de código aberto que traz todo o catálogo do LCZ4py numa interface baseada no mapa. Cada função pública vira um formulário gerado a partir da assinatura real, então o aplicativo acompanha as mudanças do pacote.",
        "es": "Una aplicación GIS de escritorio libre y de código abierto con todo el catálogo de LCZ4py detrás de una interfaz de mapa. Cada función pública aparece como un formulario generado desde su firma real, así la aplicación sigue los cambios del paquete.",
        "zh": "一款免费开源的桌面 GIS 应用，以地图界面提供 LCZ4py 的完整函数目录。每个公开函数都根据其真实签名生成表单，因此应用会随软件包更新。",
    },
    "q_tag": {
        "en": "LCZ4r inside QGIS", "pt": "O LCZ4r dentro do QGIS", "es": "LCZ4r dentro de QGIS", "zh": "在 QGIS 中使用 LCZ4r",
    },
    "q_desc": {
        "en": "The plugin adds the LCZ4r functions to the QGIS Processing Toolbox in 10 languages. You fill in a form, R runs the Local Climate Zone or urban heat island analysis, and the output opens as a layer in your project.",
        "pt": "O plugin coloca as funções do LCZ4r na Caixa de Ferramentas de Processamento do QGIS, em 10 idiomas. Você preenche um formulário, o R executa a análise de Zonas Climáticas Locais ou de ilha de calor urbana e o resultado abre como camada no seu projeto.",
        "es": "El complemento añade las funciones de LCZ4r a la Caja de herramientas de Procesos de QGIS, en 10 idiomas. Rellenas un formulario, R ejecuta el análisis de Zonas Climáticas Locales o de isla de calor urbano y el resultado se abre como capa en tu proyecto.",
        "zh": "该插件将 LCZ4r 的函数加入 QGIS 处理工具箱，支持 10 种语言。填写表单后，由 R 运行局地气候分区或城市热岛分析，结果作为图层载入你的项目。",
    },
    "q_compat": {
        "en": "Works with QGIS 3.x and later. Needs R with the LCZ4r package installed.",
        "pt": "Funciona com o QGIS 3.x ou posterior. Requer o R com o pacote LCZ4r instalado.",
        "es": "Funciona con QGIS 3.x o posterior. Requiere R con el paquete LCZ4r instalado.",
        "zh": "适用于 QGIS 3.x 及以上版本，需要安装 R 和 LCZ4r 软件包。",
    },
    "p_desc": {
        "en": "For Geography students and researchers who want to explore urban climate without installing anything. Open the link, choose a city and read the maps and charts.",
        "pt": "Para estudantes de Geografia e pesquisadores que querem explorar o clima urbano sem instalar nada. Abra o link, escolha uma cidade e leia os mapas e gráficos.",
        "es": "Para estudiantes de Geografía e investigadores que quieren explorar el clima urbano sin instalar nada. Abre el enlace, elige una ciudad y lee los mapas y gráficos.",
        "zh": "面向希望探索城市气候、又不想安装任何软件的地理学学生和研究者。打开链接，选择城市，即可查看地图与图表。",
    },
    "p_box_text": {
        "en": "Students need no installation, account or code. In one class they can compare LCZ classes, air temperature and heat island intensity for a city.",
        "pt": "Os estudantes não precisam instalar nada, criar conta nem programar. Numa aula, comparam classes LCZ, temperatura do ar e intensidade da ilha de calor de uma cidade.",
        "es": "Los estudiantes no necesitan instalar nada, crear una cuenta ni programar. En una clase comparan clases LCZ, temperatura del aire e intensidad de la isla de calor de una ciudad.",
        "zh": "学生无需安装、注册或编程，一节课内即可比较一座城市的 LCZ 类别、气温和热岛强度。",
    },
    "cap_title": {
        "en": "What the tools do", "pt": "O que as ferramentas fazem", "es": "Qué hacen las herramientas", "zh": "工具功能",
    },
    "cap_sub": {
        "en": "Grouped as in the packages: operations on whole rasters, and analysis of station data.",
        "pt": "Agrupado como nos pacotes: operações sobre rasters inteiros e análise de dados de estações.",
        "es": "Agrupado como en los paquetes: operaciones sobre rásteres completos y análisis de datos de estaciones.",
        "zh": "按软件包的划分：整幅栅格运算，以及站点数据分析。",
    },
    "cap_gen_h": {
        "en": "General: maps and rasters", "pt": "General: mapas e rasters", "es": "General: mapas y rásteres", "zh": "General：地图与栅格",
    },
    "cap_loc_h": {
        "en": "Local: stations and points", "pt": "Local: estações e pontos", "es": "Local: estaciones y puntos", "zh": "Local：站点与点位",
    },
    "nl_sub": {
        "en": "We send a short email when a package, the plugin or the app gets a new version, and use your address for nothing else.",
        "pt": "Mandamos um e-mail curto quando um pacote, o plugin ou o aplicativo ganha versão nova, e não usamos seu endereço para mais nada.",
        "es": "Enviamos un correo breve cuando un paquete, el complemento o la aplicación tiene una nueva versión, y no usamos tu dirección para nada más.",
    },
}
