<!-- Copyright (c) 2026 Kirk Rader -->

<template>
    <span ref="mathspan">
    </span>
</template>

<script setup>
import { MathSpanElement } from 'mathlive'
import { onMounted, useTemplateRef, watch } from 'vue'

const mathspan = useTemplateRef('mathspan')

const defaultLatex = `\\text{let} \\ \\Omega = \\omega \\  \\omega \\ \\text{where} \\ \\omega = \\lambda x . x \\ x`

const latex = defineModel()

function updateLatex() {

    const child = new MathSpanElement()

    child.innerText = latex.value ?? defaultLatex
    mathspan.value.appendChild(child)
}

onMounted(updateLatex)
watch(latex, updateLatex)
</script>