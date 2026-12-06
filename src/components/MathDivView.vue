<!-- Copyright (c) 2026 Kirk Rader -->

<template>
    <span ref="mathspan">
    </span>
</template>

<script setup>
import { MathDivElement } from 'mathlive'
import { onMounted, useTemplateRef, watch } from 'vue'

const mathspan = useTemplateRef('mathspan')

const defaultLatex = `\\begin{align*}
    \\text{let} \\ \\Omega & = \\omega \\ \\omega \\\\
    \\text{where} \\ \\omega & = \\lambda x . x \\  x
\\end{align*}`

const latex = defineModel()

function updateLatex() {

    const child = new MathDivElement()

    console.log(child.mode)
    child.innerText = latex.value ?? defaultLatex
    mathspan.value.appendChild(child)
}

onMounted(updateLatex)
watch(latex, updateLatex)
</script>