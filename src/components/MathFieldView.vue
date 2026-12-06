<!-- Copyright (c) 2026 Kirk Rader -->

<template>
    <div ref="mathdiv">
    </div>
</template>

<script setup>
import { MathfieldElement } from 'mathlive'
import { onMounted, useTemplateRef, watch } from 'vue'

const mathdiv = useTemplateRef('mathdiv')

const defaultLatex = `\\begin{align}
\\omega &= \\lambda x . x \\ x \\\\
\\Omega & = \\omega \\ \\omega
\\end{align}`

const latex = defineModel()

function updateLatex() {

    const child = new MathfieldElement()

    child.innerText = latex.value ?? defaultLatex
    mathdiv.value.appendChild(child)
}

onMounted(updateLatex)
watch(latex, updateLatex)
</script>