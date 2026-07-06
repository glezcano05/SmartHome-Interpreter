import ply.lex as lex
import ply.yacc as yacc
import os
import sys
import webbrowser
import tkinter as tk
from tkinter import ttk, filedialog, scrolledtext

# Proteccion para PyInstaller --windowed (stdout/stderr son None sin consola)
if sys.stdout is None:
    sys.stdout = open(os.devnull, 'w')
if sys.stderr is None:
    sys.stderr = open(os.devnull, 'w')

# ============================================================
# AMBIENTE
# ============================================================
errores = 0
tokens_identificados = []
errores_msj = []


reservadas = {
    'when': 'WHEN',
    'every': 'EVERY',
    'if': 'IF',
    'then': 'THEN',
    'else': 'ELSE',
    'do': 'DO',
    'end': 'END',
    'and': 'AND',
    'or': 'OR',
    'not': 'NOT',
    'true': 'TRUE',
    'false': 'FALSE',
    'on': 'ON',
    'off': 'OFF',
    'frio': 'FRIO',
    'calor': 'CALOR',
    'vent': 'VENT',
    }

tokens = (
    'WHEN', 'IF', 'THEN', 'ELSE', 'DO', 'END', 'EVERY', 'AND', 'OR', 'NOT', 'TRUE', 'FALSE', 'ON', 'OFF', 'FRIO', 'CALOR', 'VENT',
    'SENSOR_TEMP','SENSOR_HUMEDAD','SENSOR_LUZ', 'SENSOR_MOVIMIENTO','SENSOR_HUMO',
    'ACTUADOR','PUNTO','ATRIBUTO','TEMPERATURA','PORCENTAJE','TIEMPO','ILUMINANCIA','HORA','FECHA','EMAIL',
    'OP_IGUAL','OP_DISTINTO','OP_MAYOR_IGUAL','OP_MENOR_IGUAL','OP_MAYOR','OP_MENOR',
    'ASIGNACION','STRING','FLOAT','INTEGER','COLOR'
)

VALIDACIONES_DISPOSITIVOS = {
    'foco': ['estado', 'brillo', 'color'],
    'aire': ['estado', 'modo', 'temp_obj', 'temp_act', 'temp_objetivo', 'temp_actual'],
    'persiana': ['posicion', 'posición'],
    'cerradura': ['estado'],
    'reloj': ['hora', 'fecha'],
    'altavoz': ['volumen', 'mute', 'mensaje', 'email_notif', 'email'],
    'alarma': ['estado', 'activada']
}

TIPOS_ATRIBUTO = {
    'estado':        ['ON', 'OFF', 'TRUE', 'FALSE'],
    'brillo':        ['PORCENTAJE', 'INTEGER'],
    'color':         ['COLOR'],
    'modo':          ['FRIO', 'CALOR', 'VENT'],
    'temp_objetivo': ['TEMPERATURA'],
    'temp_actual':   ['TEMPERATURA'],
    'temp_obj':      ['TEMPERATURA'],
    'temp_act':      ['TEMPERATURA'],
    'posicion':      ['PORCENTAJE', 'INTEGER'],
    'hora':          ['HORA'],
    'fecha':         ['FECHA'],
    'volumen':       ['PORCENTAJE', 'INTEGER'],
    'mute':          ['ON', 'OFF', 'TRUE', 'FALSE'],
    'mensaje':       ['STRING'],
    'email_notif':   ['EMAIL'],
    'email':         ['EMAIL'],
    'activada':      ['ON', 'OFF', 'TRUE', 'FALSE'],
}

t_ignore = ' \t'

# ============================================================
# LEXER
# ============================================================

def t_COMENTARIO(t):
    r'//[^\n]*'
    pass

def t_TEMPERATURA(t):
    r'(?i:(-10|-[1-9](\.[0-9]+)?|[0-9](\.[0-9]+)?|[1-4][0-9](\.[0-9]+)?|50)°C)' # MODIFICADA (-10°C - 50°C)
    return t

def t_PORCENTAJE(t):
    r'(?<![0-9])(?:100|[0-9]{1,2})(?![0-9])%' # MODIFICADA (0% - 100%)
    return t

def t_TIEMPO(t):
    r'(?i:[0-9]+(s|m|h)\b)'
    return t

def t_ILUMINANCIA(t):
    r'(?i:(?<![0-9])(?:1000|[0-9]{1,3})(?![0-9])lux\b)' # MODIFICADA (0lux - 1000lux)
    return t

def t_HORA(t):
    r'([01]?[0-9]|2[0-3])\:[0-5][0-9]'
    return t

def t_FECHA(t):
    r'(0?[1-9]|[12][0-9]|3[01])\/(0?[1-9]|1[0-2])\/(19[0-9]{2}|20[0-9]{2})'
    return t

def t_EMAIL(t):
    r'[a-zA-Z0-9_.+\-]+@[a-zA-Z0-9.\-]+\.[a-zA-Z]{2,4}'
    return t

def t_OP_IGUAL(t):
    r'=='
    return t

def t_OP_DISTINTO(t):
    r'!='
    return t

def t_OP_MAYOR_IGUAL(t):
    r'>='
    return t

def t_OP_MENOR_IGUAL(t):
    r'<='
    return t

def t_OP_MAYOR(t):
    r'>'
    return t

def t_OP_MENOR(t):
    r'<'
    return t

def t_ASIGNACION(t):
    r'='
    return t

def t_PUNTO(t):
    r'\.'
    return t

def t_STRING(t):
    r'\"(?:[^\"\\]|\\.)*\"'
    t.value = t.value[1:-1]
    return t

def t_FLOAT(t):
    r'[+-]?([0-9]+\.[0-9]+)'
    t.value = float(t.value)
    return t

def t_INTEGER(t):
    r'[+-]?[0-9]+'
    t.value = int(t.value)
    return t

def t_SENSOR_TEMP(t):
    r'(?i:SENSOR_TEMP(_[A-Za-z0-9_]+)?)'
    return t

def t_SENSOR_HUMEDAD(t):
    r'(?i:SENSOR_HUMEDAD(_[A-Za-z0-9_]+)?)'
    return t

def t_SENSOR_LUZ(t):
    r'(?i:SENSOR_LUZ(_[A-Za-z0-9_]+)?)'
    return t

def t_SENSOR_MOVIMIENTO(t):
    r'(?i:SENSOR_MOVIMIENTO(_[A-Za-z0-9_]+)?)'
    return t

def t_SENSOR_HUMO(t):
    r'(?i:SENSOR_HUMO(_[A-Za-z0-9_]+)?)'
    return t

def t_ACTUADOR(t):
    r'(?i:(foco|aire|persiana|cerradura|reloj|altavoz|alarma)(_[A-Za-z0-9_]+)?)'
    return t

def t_ATRIBUTO(t):
    r'(?i:(estado|brillo|color|modo|temp_objetivo|temp_actual|temp_act|temp_obj|posicion|hora|fecha|volumen|mute|mensaje|email_notif|email|activada))'
    return t

def t_COLOR(t):
    r'(?i:(blanco|rojo|azul|verde|amarillo|naranja|violeta|negro|gris|marron|celeste|rosa|white|red|blue|green|yellow|orange|purple|black|gray|brown|pink))'
    return t

def t_IDENTIFICADOR(t):
    r'[a-zA-Z_][a-zA-Z0-9_]*'
    palabra = t.value.lower()

    if palabra in reservadas:
        t.type = reservadas[palabra]
        return t

    global errores
    errores += 1
    mensaje = f"Error lexico: Identificador no reconocido '{t.value}' en linea {t.lineno}"
    print(mensaje)
    errores_msj.append(mensaje)
    pass

def t_error(t):
    global errores
    errores += 1
    mensaje = f"Caracter ilegal: '{t.value[0]}' (Codigo: {ord(t.value[0])}) en linea {t.lineno}"
    print(mensaje)
    errores_msj.append(mensaje)
    t.lexer.skip(1)

def t_newline(t):
    r'\n+'
    t.lexer.lineno += len(t.value)

lexer = lex.lex()

# ============================================================
# PARSER
# ============================================================

programa_data = None

precedence = (
    ('left', 'OR'),
    ('left', 'AND'),
    ('right', 'NOT'),
)

# Regla 1/2: Sigma -> <PROGRAMA> -> <INSTRUCCIONES>
def p_programa(p):
    '''programa : instrucciones'''
    global programa_data
    programa_data = {'instrucciones': p[1]}
    p[0] = programa_data

# Regla 3: <INSTRUCCIONES> -> <INSTRUCCION> | <INSTRUCCIONES> <INSTRUCCION>
def p_instrucciones(p):
    '''instrucciones : instruccion
                     | instrucciones instruccion'''
    if len(p) == 2:
        p[0] = [p[1]]
    else:
        p[0] = p[1] + [p[2]]

# Regla 4: <INSTRUCCION> -> <BLOQUE_WHEN> | <BLOQUE_EVERY> | <CONDICIONAL> | <ASIGNACION>
def p_instruccion(p):
    '''instruccion : bloque_when
                   | bloque_every
                   | condicional
                   | asignacion'''
    p[0] = p[1]

# Regla 5: <BLOQUE_WHEN> -> WHEN <CONDICION> DO <ACCIONES> END
def p_bloque_when(p):
    '''bloque_when : WHEN condicion DO acciones END'''
    p[0] = {
        'tipo': 'when',
        'condicion': p[2],
        'acciones': p[4]
    }

# Regla 6: <BLOQUE_EVERY> -> EVERY tiempo DO <ACCIONES> END
def p_bloque_every(p):
    '''bloque_every : EVERY TIEMPO DO acciones END'''
    p[0] = {
        'tipo': 'every',
        'intervalo': p[2],
        'acciones': p[4]
    }

# Regla 7: <ACCIONES> -> <ACCION> | <ACCIONES> <ACCION>
def p_acciones(p):
    '''acciones : accion
                | acciones accion'''
    if len(p) == 2:
        p[0] = [p[1]]
    else:
        p[0] = p[1] + [p[2]]

# Regla 8: <ACCION> -> <ASIGNACION> | <CONDICIONAL>
def p_accion(p):
    '''accion : asignacion
              | condicional'''
    p[0] = p[1]

# Regla 9: <CONDICIONAL> -> IF <CONDICION> THEN <ACCIONES> END
#                          | IF <CONDICION> THEN <ACCIONES> ELSE <ACCIONES> END
def p_condicional(p):
    '''condicional : IF condicion THEN acciones END
                   | IF condicion THEN acciones ELSE acciones END'''
    if len(p) == 6:
        p[0] = {
            'tipo': 'if',
            'condicion': p[2],
            'acciones_then': p[4],
            'acciones_else': []
        }
    else:
        p[0] = {
            'tipo': 'if',
            'condicion': p[2],
            'acciones_then': p[4],
            'acciones_else': p[6]
        }

# Regla 10: <ASIGNACION> -> <DISPOSITIVO_ATTR> asignacion <VALOR_LITERAL>
def p_asignacion(p):
    '''asignacion : dispositivo_attr ASIGNACION valor_literal'''
    destino = p[1]
    actuador_str = destino['dispositivo'].lower()
    atributo_str = destino['atributo'].lower()
    
    # Extraer dispositivo base
    base_actuador = None
    for base in VALIDACIONES_DISPOSITIVOS:
        if actuador_str.startswith(base):
            base_actuador = base
            break
            
    # Validar TIPOS de valor para el atributo
    token_tipo = p[3].get('token_tipo', '')
    if atributo_str in TIPOS_ATRIBUTO:
        tipos_validos = TIPOS_ATRIBUTO[atributo_str]
        if token_tipo and token_tipo not in tipos_validos:
            global errores
            errores += 1
            tipos_str = ', '.join(tipos_validos)
            mensaje = f"Error semantico: El atributo '{destino['atributo']}' no acepta valores de tipo {token_tipo}. Tipos validos: {tipos_str} (linea {p.lineno(1)})"
            errores_msj.append(mensaje)
            print(mensaje)

    # Validar RANGOS numéricos especiales (Ej: aire.temp_obj de 16 a 30)
    if base_actuador == 'aire' and atributo_str in ['temp_obj', 'temp_objetivo']:
        val_str = str(p[3]['valor']).lower().replace('°c', '')
        try:
            val_num = float(val_str)
            if not (16 <= val_num <= 30):
                errores += 1
                mensaje = f"Error semantico: El valor {p[3]['valor']} excede el rango permitido (16 a 30) para {destino['dispositivo']}.{destino['atributo']} (linea {p.lineno(1)})"
                errores_msj.append(mensaje)
                print(mensaje)
        except ValueError:
            pass

    p[0] = {
        'tipo': 'asignacion',
        'destino': p[1],
        'valor': p[3]
    }

# Regla 11: <DISPOSITIVO_ATTR> -> actuador punto atributo
def p_dispositivo_attr(p):
    '''dispositivo_attr : ACTUADOR PUNTO ATRIBUTO'''
    actuador_str = p[1].lower()
    atributo_str = p[3].lower()

    base_actuador = None
    for base in VALIDACIONES_DISPOSITIVOS:
        if actuador_str.startswith(base):
            base_actuador = base
            break

    if base_actuador and atributo_str not in VALIDACIONES_DISPOSITIVOS[base_actuador]:
        global errores
        errores += 1
        mensaje = f"Error semantico: El dispositivo '{p[1]}' no soporta el atributo '{p[3]}' (linea {p.lineno(1)})"
        errores_msj.append(mensaje)
        print(mensaje)

    p[0] = {
        'dispositivo': p[1],
        'atributo': p[3]
    }


# Regla 12: <CONDICION>
def p_condicion_and(p):
    '''condicion : condicion AND condicion'''
    p[0] = {
        'tipo': 'logica',
        'operador': 'AND',
        'izquierda': p[1],
        'derecha': p[3]
    }

def p_condicion_or(p):
    '''condicion : condicion OR condicion'''
    p[0] = {
        'tipo': 'logica',
        'operador': 'OR',
        'izquierda': p[1],
        'derecha': p[3]
    }

def p_condicion_not(p):
    '''condicion : NOT condicion'''
    p[0] = {
        'tipo': 'logica',
        'operador': 'NOT',
        'operando': p[2]
    }

def p_condicion_comp(p):
    '''condicion : expresion_comp'''
    p[0] = p[1]

# Regla 13: <EXPRESION_COMP> -> <VALOR_SENSOR> <OP_COMP> <VALOR_LITERAL>
def p_expresion_comp(p):
    '''expresion_comp : valor_sensor op_comp valor_literal'''
    p[0] = {
        'tipo': 'comparacion',
        'izquierda': p[1],
        'operador': p[2],
        'derecha': p[3]
    }

# Regla 14: <VALOR_SENSOR> -> <SENSOR> | <DISPOSITIVO_ATTR>
def p_valor_sensor_sensor(p):
    '''valor_sensor : sensor'''
    p[0] = p[1]

def p_valor_sensor_dispositivo(p):
    '''valor_sensor : dispositivo_attr'''
    p[0] = {'tipo': 'dispositivo_attr', 'valor': p[1]}

# Regla 14b: <SENSOR>
def p_sensor(p):
    '''sensor : SENSOR_TEMP
              | SENSOR_HUMEDAD
              | SENSOR_LUZ
              | SENSOR_MOVIMIENTO
              | SENSOR_HUMO'''
    p[0] = {'tipo': 'sensor', 'nombre': p[1]}

# Regla 15: <OP_COMP>
def p_op_comp(p):
    '''op_comp : OP_IGUAL
               | OP_DISTINTO
               | OP_MAYOR
               | OP_MENOR
               | OP_MAYOR_IGUAL
               | OP_MENOR_IGUAL'''
    p[0] = p[1]

# Regla 16: <VALOR_LITERAL>
def p_valor_literal(p):
    '''valor_literal : TEMPERATURA
                     | PORCENTAJE
                     | ILUMINANCIA
                     | HORA
                     | FECHA
                     | TRUE
                     | FALSE
                     | ON
                     | OFF
                     | STRING
                     | INTEGER
                     | FLOAT
                     | FRIO
                     | CALOR
                     | VENT
                     | COLOR
                     | EMAIL
                     | TIEMPO'''
    p[0] = {'tipo': 'literal', 'valor': p[1], 'token_tipo': p.slice[1].type}

def p_error(p):
    global errores
    errores += 1
    if p:
        mensaje = f"Error de sintaxis en token '{p.value}' (linea {p.lineno})"
    else:
        mensaje = "Error de sintaxis: fin inesperado del archivo"
    errores_msj.append(mensaje)
    print(mensaje)

parser = yacc.yacc(debug=False, write_tables=False)

# ============================================================
# FUNCIONES AUXILIARES
# ============================================================

def analizar_archivo(ruta_archivo):
    global errores, programa_data, errores_msj, lexer
    errores = 0
    errores_msj.clear()
    programa_data = None

    if not os.path.isfile(ruta_archivo):
        mensaje = f"Error de ejecucion: El archivo '{ruta_archivo}' no existe."
        print(mensaje)
        errores_msj.append(mensaje)
        return None

    _, ext = os.path.splitext(ruta_archivo)
    if ext.lower() != '.smart':
        mensaje = f"Error de ejecucion: Extension incorrecta '{ext}'. Se espera '.smart'"
        print(mensaje)
        errores_msj.append(mensaje)
        return None

    try:
        with open(ruta_archivo, 'r', encoding='utf-8') as archivo:
            contenido = archivo.read()

        lexer = lex.lex()
        lexer.lineno = 1

        lexer.input(contenido)
        tokens_identificados.clear()

        while True:
            tok = lexer.token()
            if not tok:
                break
            tokens_identificados.append(tok)

        print(f"Analisis lexico completado. Tokens identificados: {len(tokens_identificados)}")

        lexer = lex.lex()
        lexer.lineno = 1
        
        errores = 0
        errores_msj.clear()

        parser.parse(contenido, lexer=lexer)

        if errores == 0:
            print("Analisis sintactico completado sin errores.")
            if programa_data:
                print("Datos parseados correctamente.")
                return programa_data
            else:
                print("No se pudieron extraer datos del archivo.")
                return None
        else:
            print(f"Analisis completado con {errores} errores.")
            return None

    except FileNotFoundError:
        mensaje = f"Error de ejecucion: El archivo '{ruta_archivo}' no se encontro."
        print(mensaje)
        errores_msj.append(mensaje)
        return None
    except Exception as e:
        mensaje = f"Error al leer el archivo: {e}"
        print(mensaje)
        errores_msj.append(mensaje)
        return None


def analizar_contenido(contenido):
    """Analiza contenido de texto directamente (para entrada por teclado)."""
    global errores, programa_data, errores_msj, lexer
    errores = 0
    errores_msj.clear()
    programa_data = None

    if not contenido.strip():
        errores_msj.append("No se ingreso contenido.")
        return None

    try:
        lexer = lex.lex()
        lexer.lineno = 1

        lexer.input(contenido)
        tokens_identificados.clear()

        while True:
            tok = lexer.token()
            if not tok:
                break
            tokens_identificados.append(tok)

        lexer = lex.lex()
        lexer.lineno = 1
        
        errores = 0
        errores_msj.clear()

        parser.parse(contenido, lexer=lexer)

        if errores == 0 and programa_data:
            return programa_data
        return None

    except Exception as e:
        mensaje = f"Error durante el analisis: {e}"
        errores_msj.append(mensaje)
        return None


# ============================================================
# EXTRACCION DE DATOS PARA HTML
# ============================================================

def extraer_sensores_actuadores(data):
    """Recorre el AST y extrae todos los sensores y actuadores con sus atributos."""
    sensores = {}
    actuadores = {}

    if not data or 'instrucciones' not in data:
        return sensores, actuadores

    def recorrer_instrucciones(instrucciones):
        for instr in instrucciones:
            if instr['tipo'] == 'when':
                extraer_de_condicion(instr['condicion'])
                recorrer_instrucciones(instr['acciones'])
            elif instr['tipo'] == 'every':
                recorrer_instrucciones(instr['acciones'])
            elif instr['tipo'] == 'if':
                extraer_de_condicion(instr['condicion'])
                recorrer_instrucciones(instr['acciones_then'])
                if instr.get('acciones_else'):
                    recorrer_instrucciones(instr['acciones_else'])
            elif instr['tipo'] == 'asignacion':
                destino = instr['destino']
                disp = destino['dispositivo']
                attr = destino['atributo']
                valor = instr['valor']['valor']
                if disp not in actuadores:
                    actuadores[disp] = {}
                actuadores[disp][attr] = valor

    def extraer_de_condicion(condicion):
        if condicion['tipo'] == 'comparacion':
            izq = condicion['izquierda']
            if izq['tipo'] == 'sensor':
                nombre_sensor = izq['nombre']
                if nombre_sensor not in sensores:
                    valor_der = condicion['derecha']['valor']
                    sensores[nombre_sensor] = valor_der
            elif izq['tipo'] == 'dispositivo_attr':
                disp_info = izq['valor']
                disp = disp_info['dispositivo']
                attr = disp_info['atributo']
                if disp not in actuadores:
                    actuadores[disp] = {}
                if attr not in actuadores[disp]:
                    actuadores[disp][attr] = condicion['derecha']['valor']
        elif condicion['tipo'] == 'logica':
            if condicion['operador'] == 'NOT':
                extraer_de_condicion(condicion['operando'])
            else:
                extraer_de_condicion(condicion['izquierda'])
                extraer_de_condicion(condicion['derecha'])

    recorrer_instrucciones(data['instrucciones'])
    return sensores, actuadores


# ============================================================
# GENERACION DE HTML
# ============================================================

def create_html_smarthome(data, output_filename):
    try:
        sensores, actuadores = extraer_sensores_actuadores(data)

        html_content = "<html>\n<head>\n<title>Smart Home Dashboard</title>\n"
        html_content += """
<style>
html {
  box-sizing: border-box;
}
*,
*:before,
*:after {
  box-sizing: inherit;
}
body {
  font-family: 'Segoe UI', Tahoma, Geneva, Verdana, sans-serif;
  text-align: center;
  padding: 40px 20px;
  background-color: #f5f7fa;
  color: #333;
}

.buttons {
  margin: 20px 0;
}

button {
  padding: 10px 24px;
  font-size: 16px;
  margin: 5px;
  cursor: pointer;
  background-color: #1e88e5;
  color: white;
  border: none;
  border-radius: 6px;
  transition: background-color 0.3s ease;
}

button:hover {
  background-color: #1565c0;
}

.content {
  display: none;
  text-align: left;
  margin: 20px auto;
  width: 90%;
  max-width: 1000px;
  background-color: white;
  padding: 30px;
  box-shadow: 0 4px 20px rgba(0, 0, 0, 0.1);
  border-radius: 8px;
}

.sensores-container {
  border: 1px solid green;
  padding: 20px;
  margin-bottom: 30px;
  background: #f1f8f1;
  border-radius: 8px;
}

.actuador-container {
  border: 1px solid grey;
  padding: 20px;
  margin-bottom: 20px;
  background: #ffffff;
  border-radius: 8px;
}

h1 {
  color: #0d47a1;
  margin-bottom: 10px;
}

h2 {
  color: #1565c0;
  margin-top: 10px;
}

h3 {
  color: #1976d2;
  margin-top: 20px;
}

p {
  margin: 8px 0;
  line-height: 1.6;
}

a {
  color: #1e88e5;
  text-decoration: none;
}

a:hover {
  text-decoration: underline;
}

ul {
  margin: 10px 0;
  padding-left: 20px;
}

li {
  margin: 6px 0;
}

pre {
  white-space: pre-wrap;
  word-break: break-word;
  overflow-x: auto;
}
</style>

<script>
function toggleVisibility(id) {
    var element = document.getElementById(id);
    if (element.style.display === "none") {
        element.style.display = "block";
    } else {
        element.style.display = "none";
    }
}
</script>
"""
        html_content += "</head>\n<body>\n"
        html_content += '<h1>Smart Home Dashboard</h1>\n'
        html_content += '<div class="buttons">\n'
        html_content += '<button onclick="toggleVisibility(\'script-original\')">Ver Script Original</button>\n'
        html_content += '<button onclick="toggleVisibility(\'generated-html\')">Ver Dashboard</button>\n'
        html_content += '</div>\n'

        # Script Original
        html_content += '<pre id="script-original" class="content">\n'
        fuente = os.path.splitext(output_filename)[0] + ".smart"
        if os.path.isfile(fuente):
            with open(fuente, 'r', encoding='utf-8') as f:
                html_content += f.read()
        else:
            html_content += str(data)
        html_content += '\n</pre>\n'

        # Dashboard HTML Generado
        html_content += '<div id="generated-html" class="content">\n'

        if sensores:
            html_content += '<div class="sensores-container">\n'
            html_content += '<h1>Sensores</h1>\n'
            for sensor_nombre, sensor_valor in sensores.items():
                nombre_legible = sensor_nombre.replace('_', ' ').title()
                html_content += f'<h2>{nombre_legible}: {sensor_valor}</h2>\n'
            html_content += '</div>\n'

        for actuador_nombre, atributos in actuadores.items():
            html_content += '<div class="actuador-container">\n'
            nombre_legible = actuador_nombre.replace('_', ' ').title()
            html_content += f'<h1>{nombre_legible}</h1>\n'
            html_content += '<ul>\n'
            for attr_nombre, attr_valor in atributos.items():
                if attr_nombre in ('email_notif', 'email'):
                    email_str = str(attr_valor)
                    usuario = email_str.split('@')[0] if '@' in email_str else email_str
                    html_content += f'<li><a href="mailto:{email_str}">Contactar a {usuario}</a></li>\n'
                else:
                    html_content += f'<li><strong>{attr_nombre}:</strong> {attr_valor}</li>\n'
            html_content += '</ul>\n'
            html_content += '</div>\n'

        html_content += '</div>\n'
        html_content += '</body>\n</html>'

        with open(output_filename, 'w', encoding='utf-8') as f:
            f.write(html_content)

        print(f"Archivo HTML creado: {output_filename}")

    except Exception as e:
        print(f"Error al generar HTML: {e}")


# ============================================================
# INTERFAZ GRAFICA
# ============================================================

# Paleta de colores
COL_BG       = "#1a1a2e"   # Fondo principal oscuro
COL_PANEL    = "#16213e"   # Paneles
COL_ACCENT   = "#0f3460"   # Acentos
COL_BTN      = "#e94560"   # Botones principales
COL_BTN_SEC  = "#533483"   # Botones secundarios
COL_TEXT     = "#eaeaea"   # Texto claro
COL_TEXT_DIM = "#8d99ae"   # Texto atenuado
COL_OK       = "#06d6a0"   # Exito
COL_ERR      = "#ef476f"   # Error
COL_EDITOR   = "#0d1117"   # Fondo del editor
COL_BORDER   = "#30475e"   # Bordes


class SmartHomeGUI:
    def __init__(self, root):
        self.root = root
        self.root.title("Smart Home Interpreter")
        self.root.geometry("1100x720")
        self.root.configure(bg=COL_BG)
        self.root.minsize(900, 600)

        self.generated_html_path = ""
        self.selected_file_path = ""

        self._build_header()
        self._build_main()
        self._build_statusbar()

    # ---------- HEADER ----------
    def _build_header(self):
        header = tk.Frame(self.root, bg=COL_ACCENT, height=56)
        header.pack(fill=tk.X)
        header.pack_propagate(False)

        tk.Label(
            header, text="\u2302  Smart Home Interpreter",
            bg=COL_ACCENT, fg=COL_TEXT,
            font=('Segoe UI', 15, 'bold'),
        ).pack(side=tk.LEFT, padx=16)

        tk.Label(
            header, text="TPI 2026 — SSL",
            bg=COL_ACCENT, fg=COL_TEXT_DIM,
            font=('Segoe UI', 10),
        ).pack(side=tk.RIGHT, padx=16)

    # ---------- MAIN AREA ----------
    def _build_main(self):
        container = tk.Frame(self.root, bg=COL_BG)
        container.pack(fill=tk.BOTH, expand=True, padx=12, pady=(10, 0))

        # --- Izquierda: editor + botones ---
        left = tk.Frame(container, bg=COL_PANEL, bd=0, highlightthickness=1, highlightbackground=COL_BORDER)
        left.pack(side=tk.LEFT, fill=tk.BOTH, expand=True, padx=(0, 6))

        # Toolbar de acciones
        toolbar = tk.Frame(left, bg=COL_PANEL)
        toolbar.pack(fill=tk.X, padx=8, pady=(8, 4))

        self.btn_abrir = tk.Button(
            toolbar, text="\U0001F4C2  Abrir archivo",
            bg=COL_BTN, fg="white", font=('Segoe UI', 10, 'bold'),
            bd=0, padx=12, pady=5, cursor="hand2",
            activebackground="#c73e54", activeforeground="white",
            command=self.abrir_archivo,
        )
        self.btn_abrir.pack(side=tk.LEFT, padx=(0, 6))

        self.btn_analizar = tk.Button(
            toolbar, text="\u25B6  Analizar",
            bg=COL_OK, fg=COL_BG, font=('Segoe UI', 10, 'bold'),
            bd=0, padx=16, pady=5, cursor="hand2",
            activebackground="#04b589", activeforeground=COL_BG,
            command=self.ejecutar_analisis,
        )
        self.btn_analizar.pack(side=tk.LEFT, padx=(0, 6))

        self.btn_html = tk.Button(
            toolbar, text="\U0001F310  Ver HTML",
            bg=COL_BTN_SEC, fg="white", font=('Segoe UI', 10, 'bold'),
            bd=0, padx=12, pady=5, cursor="hand2",
            activebackground="#3f2870", activeforeground="white",
            command=self.abrir_html, state=tk.DISABLED,
        )
        self.btn_html.pack(side=tk.LEFT)

        self.lbl_archivo = tk.Label(
            toolbar, text="  Sin archivo seleccionado",
            bg=COL_PANEL, fg=COL_TEXT_DIM, font=('Segoe UI', 9),
            anchor="w",
        )
        self.lbl_archivo.pack(side=tk.LEFT, padx=10, fill=tk.X, expand=True)

        # Editor de codigo
        editor_label = tk.Label(
            left, text="Editor de codigo Smart Home",
            bg=COL_PANEL, fg=COL_TEXT_DIM, font=('Segoe UI', 9),
            anchor="w",
        )
        editor_label.pack(fill=tk.X, padx=10, pady=(4, 2))

        self.editor = scrolledtext.ScrolledText(
            left, bg=COL_EDITOR, fg="#c9d1d9",
            insertbackground=COL_OK, font=('Consolas', 11),
            bd=0, relief="flat", wrap=tk.NONE,
            highlightthickness=1, highlightbackground=COL_BORDER,
            selectbackground="#264f78", selectforeground="white",
        )
        self.editor.pack(fill=tk.BOTH, expand=True, padx=8, pady=(0, 8))

        # --- Derecha: resultados con pestañas ---
        right = tk.Frame(container, bg=COL_PANEL, width=400,
                         bd=0, highlightthickness=1, highlightbackground=COL_BORDER)
        right.pack(side=tk.RIGHT, fill=tk.BOTH, expand=False)
        right.pack_propagate(False)

        # Configurar estilo ttk para las pestañas
        style = ttk.Style()
        style.theme_use('default')
        style.configure('Dark.TNotebook', background=COL_PANEL, borderwidth=0)
        style.configure('Dark.TNotebook.Tab',
                        background=COL_ACCENT, foreground=COL_TEXT_DIM,
                        padding=[12, 6], font=('Segoe UI', 9, 'bold'))
        style.map('Dark.TNotebook.Tab',
                  background=[('selected', COL_BTN)],
                  foreground=[('selected', 'white')])

        self.notebook = ttk.Notebook(right, style='Dark.TNotebook')
        self.notebook.pack(fill=tk.BOTH, expand=True, padx=6, pady=6)

        # Pestaña: Tokens
        tab_tokens = tk.Frame(self.notebook, bg=COL_PANEL)
        self.notebook.add(tab_tokens, text="  Tokens  ")

        self.txt_tokens = scrolledtext.ScrolledText(
            tab_tokens, bg=COL_EDITOR, fg="#c9d1d9",
            font=('Consolas', 9), bd=0, relief="flat",
            state=tk.DISABLED, wrap=tk.NONE,
            highlightthickness=0,
        )
        self.txt_tokens.pack(fill=tk.BOTH, expand=True, padx=4, pady=4)

        # Pestaña: Errores
        tab_errores = tk.Frame(self.notebook, bg=COL_PANEL)
        self.notebook.add(tab_errores, text="  Errores  ")

        self.txt_errores = scrolledtext.ScrolledText(
            tab_errores, bg=COL_EDITOR, fg=COL_ERR,
            font=('Consolas', 9), bd=0, relief="flat",
            state=tk.DISABLED, wrap=tk.WORD,
            highlightthickness=0,
        )
        self.txt_errores.pack(fill=tk.BOTH, expand=True, padx=4, pady=4)

        # Pestaña: AST (resumen)
        tab_ast = tk.Frame(self.notebook, bg=COL_PANEL)
        self.notebook.add(tab_ast, text="  Resumen  ")

        self.txt_ast = scrolledtext.ScrolledText(
            tab_ast, bg=COL_EDITOR, fg="#c9d1d9",
            font=('Consolas', 9), bd=0, relief="flat",
            state=tk.DISABLED, wrap=tk.WORD,
            highlightthickness=0,
        )
        self.txt_ast.pack(fill=tk.BOTH, expand=True, padx=4, pady=4)

    # ---------- STATUS BAR ----------
    def _build_statusbar(self):
        self.statusbar = tk.Label(
            self.root, text="  Listo",
            bg=COL_ACCENT, fg=COL_TEXT_DIM,
            font=('Segoe UI', 9), anchor="w",
        )
        self.statusbar.pack(fill=tk.X, side=tk.BOTTOM)

    # ---------- ACCIONES ----------
    def abrir_archivo(self):
        path = filedialog.askopenfilename(
            filetypes=[("Smart Home files", "*.smart"), ("JSON files", "*.json"), ("Todos los archivos", "*.*")]
        )
        if path:
            self.selected_file_path = path
            self.lbl_archivo.config(text=f"  {os.path.basename(path)}", fg=COL_TEXT)

            # Cargar contenido en el editor
            try:
                with open(path, 'r', encoding='utf-8') as f:
                    contenido = f.read()
                self.editor.delete("1.0", tk.END)
                self.editor.insert("1.0", contenido)
                self.statusbar.config(text=f"  Archivo cargado: {os.path.basename(path)}", fg=COL_OK)
            except Exception as e:
                self.statusbar.config(text=f"  Error al cargar: {e}", fg=COL_ERR)

    def ejecutar_analisis(self):
        contenido = self.editor.get("1.0", tk.END).strip()
        if not contenido:
            self.statusbar.config(text="  No hay contenido para analizar", fg=COL_ERR)
            return

        # Guardar como temporal si no hay archivo seleccionado
        if self.selected_file_path and os.path.isfile(self.selected_file_path):
            ruta = self.selected_file_path
            # Actualizar el archivo con el contenido del editor
            with open(ruta, 'w', encoding='utf-8') as f:
                f.write(contenido)
            resultado = analizar_archivo(ruta)
        else:
            # Crear temporal
            ruta = os.path.join(os.path.dirname(os.path.abspath(__file__)), "_temp_gui.smart")
            with open(ruta, 'w', encoding='utf-8') as f:
                f.write(contenido)
            resultado = analizar_archivo(ruta)

        # Mostrar tokens
        self._mostrar_tokens()

        # Mostrar errores
        self._mostrar_errores()

        if resultado:
            nombre_html = os.path.splitext(ruta)[0] + ".html"
            create_html_smarthome(resultado, nombre_html)
            self.generated_html_path = os.path.abspath(nombre_html)

            # Habilitar boton HTML
            self.btn_html.config(state=tk.NORMAL)

            # Mostrar resumen
            self._mostrar_resumen(resultado)

            self.statusbar.config(
                text=f"  Analisis exitoso  |  {len(tokens_identificados)} tokens  |  HTML: {os.path.basename(nombre_html)}",
                fg=COL_OK,
            )
            # Ir a pestaña Resumen
            self.notebook.select(2)
        else:
            self.btn_html.config(state=tk.DISABLED)
            self.statusbar.config(
                text=f"  Analisis con {errores} error(es)",
                fg=COL_ERR,
            )
            # Ir a pestaña Errores
            self.notebook.select(1)

        # Limpiar temporal si se uso
        if not self.selected_file_path:
            try:
                os.remove(ruta)
            except OSError:
                pass

    def _mostrar_tokens(self):
        self.txt_tokens.config(state=tk.NORMAL)
        self.txt_tokens.delete("1.0", tk.END)

        header = f" {'#':<5s} {'TIPO':<24s} {'VALOR':<22s} {'LINEA'}\n"
        self.txt_tokens.insert(tk.END, header)
        self.txt_tokens.insert(tk.END, " " + "-" * 58 + "\n")

        for i, tok in enumerate(tokens_identificados, 1):
            linea = f" {i:<5d} {tok.type:<24s} {str(tok.value):<22s} {tok.lineno}\n"
            self.txt_tokens.insert(tk.END, linea)

        self.txt_tokens.insert(tk.END, f"\n Total: {len(tokens_identificados)} tokens\n")
        self.txt_tokens.config(state=tk.DISABLED)

    def _mostrar_errores(self):
        self.txt_errores.config(state=tk.NORMAL)
        self.txt_errores.delete("1.0", tk.END)

        if errores_msj:
            for i, msg in enumerate(errores_msj, 1):
                self.txt_errores.insert(tk.END, f" [{i}] {msg}\n\n")
        else:
            self.txt_errores.insert(tk.END, " Sin errores.\n")
            self.txt_errores.config(fg=COL_OK)

        self.txt_errores.config(state=tk.DISABLED)

    def _mostrar_resumen(self, data):
        self.txt_ast.config(state=tk.NORMAL)
        self.txt_ast.delete("1.0", tk.END)

        sensores, actuadores = extraer_sensores_actuadores(data)

        self.txt_ast.insert(tk.END, " RESUMEN DEL ANALISIS\n")
        self.txt_ast.insert(tk.END, " " + "=" * 40 + "\n\n")
        self.txt_ast.insert(tk.END, f" Tokens identificados: {len(tokens_identificados)}\n")
        self.txt_ast.insert(tk.END, f" Errores: {errores}\n\n")

        if sensores:
            self.txt_ast.insert(tk.END, " SENSORES DETECTADOS\n")
            self.txt_ast.insert(tk.END, " " + "-" * 30 + "\n")
            for nombre, valor in sensores.items():
                legible = nombre.replace('_', ' ').title()
                self.txt_ast.insert(tk.END, f"   {legible}: {valor}\n")
            self.txt_ast.insert(tk.END, "\n")

        if actuadores:
            self.txt_ast.insert(tk.END, " ACTUADORES DETECTADOS\n")
            self.txt_ast.insert(tk.END, " " + "-" * 30 + "\n")
            for nombre, attrs in actuadores.items():
                legible = nombre.replace('_', ' ').title()
                self.txt_ast.insert(tk.END, f"   {legible}\n")
                for attr, val in attrs.items():
                    self.txt_ast.insert(tk.END, f"     .{attr} = {val}\n")
            self.txt_ast.insert(tk.END, "\n")

        self.txt_ast.insert(tk.END, f" HTML generado: {os.path.basename(self.generated_html_path)}\n")
        self.txt_ast.config(state=tk.DISABLED)

    def abrir_html(self):
        if self.generated_html_path and os.path.isfile(self.generated_html_path):
            webbrowser.open('file://' + self.generated_html_path)


# ============================================================
# PUNTO DE ENTRADA
# ============================================================

if __name__ == "__main__":
    if len(sys.argv) > 1:
        ruta = sys.argv[1]
        resultado = analizar_archivo(ruta)
        if resultado:
            nombre_html = os.path.splitext(ruta)[0] + ".html"
            create_html_smarthome(resultado, nombre_html)
            print(f"\nArchivo HTML generado correctamente: {nombre_html}")
        else:
            print("\nNo se pudo generar el HTML debido a errores.")
    else:
        root = tk.Tk()
        app = SmartHomeGUI(root)
        root.mainloop()
