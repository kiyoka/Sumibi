"""Shared input rendering for Gemma 4 profiling and greedy generation."""
from katakana_to_hiragana_converter import KatakanaToHiraganaConverter
from katakana_to_romaji_converter import KatakanaToRomajiConverter
from sumibi_typical_convert_client import conversion_messages


CONVERTERS = {
    'romaji': KatakanaToRomajiConverter().convert,
    'hiragana': KatakanaToHiraganaConverter().convert,
    'katakana': lambda text: text,
}


def prompt_tokens(tokenizer, context, text):
    messages = conversion_messages(context + text, text)
    prompt = tokenizer.apply_chat_template(messages, tokenize=False,
                                           add_generation_prompt=True, enable_thinking=False)
    return tokenizer.encode(prompt, add_special_tokens=False)
