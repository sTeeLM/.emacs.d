#!/usr/bin/env python3
import sys
import json
import os
import datetime
from mutagen import File
from mutagen.mp3 import MP3
from mutagen.flac import FLAC
from mutagen.oggvorbis import OggVorbis
from mutagen.mp4 import MP4

def format_duration(seconds):
    """将秒数（浮点数）转换为 小时:分钟:秒:微秒 的格式"""
    if seconds is None or seconds == "":
        return ""
    
    # 提取总秒数和毫秒
    total_seconds = int(seconds)
    # 巧妙处理浮点数精度问题，防止四舍五入引发的误差
    microseconds = int(round((seconds - total_seconds) * 1000))
    
    # 如果毫秒进位到了 1000，手动进位给秒
    if microseconds >= 1000:
        total_seconds += 1
        microseconds -= 1000

    # 计算时、分、秒
    hours = total_seconds // 3600
    minutes = (total_seconds % 3600) // 60
    secs = total_seconds % 60
    
    # 格式化输出为 HH:MM:SS:fff
    return f"{hours:02d}:{minutes:02d}:{secs:02d}:{microseconds:03d}"

def get_audio_metadata(file_path):
    if not os.path.exists(file_path):
        return json.dumps({"error": f"File not found: {file_path}"}, ensure_ascii=False)

    metadata = {
        "title": "",
        "author": "",
        "album": "",
        "track": "",
        "year": "",
        "genre": "",
        "duration": ""  # 格式将变更为 小时:分钟:秒:微秒
    }

    try:
        audio = File(file_path)
        if audio is None:
            return json.dumps({"error": "Unsupported or invalid audio format"}, ensure_ascii=False)

        # 1. 提取时长并转换为目标格式
        if hasattr(audio, 'info') and hasattr(audio.info, 'length'):
            metadata["duration"] = format_duration(audio.info.length)

        # 2. 解析各格式对应的底层标签
        # MP3 格式
        if isinstance(audio, MP3) and audio.tags:
            tags = audio.tags
            metadata["title"] = str(tags.get('TIT2', ''))
            metadata["author"] = str(tags.get('TPE1', ''))
            metadata["album"] = str(tags.get('TALB', ''))
            metadata["track"] = str(tags.get('TRCK', ''))
            metadata["year"] = str(tags.get('TDRC', tags.get('TYER', '')))
            metadata["genre"] = str(tags.get('TCON', ''))

        # M4A 格式
        elif isinstance(audio, MP4) and audio.tags:
            tags = audio.tags
            metadata["title"] = "".join(tags.get('\xa9nam', []))
            metadata["author"] = "".join(tags.get('\xa9ART', []))
            metadata["album"] = "".join(tags.get('\xa9alb', []))
            track_info = tags.get('trkn', [(0, 0)])
            metadata["track"] = str(track_info[0][0]) if (track_info and track_info[0][0] > 0) else ""
            metadata["year"] = "".join(tags.get('\xa9day', []))
            metadata["genre"] = "".join(tags.get('\xa9gen', []))

        # FLAC 或 OGG 格式
        elif isinstance(audio, (FLAC, OggVorbis)):
            def get_vorbis(keys):
                for k in keys:
                    val = audio.get(k)
                    if val: return str(val[0])
                return ""

            metadata["title"] = get_vorbis(['title'])
            metadata["author"] = get_vorbis(['artist', 'author'])
            metadata["album"] = get_vorbis(['album'])
            metadata["track"] = get_vorbis(['tracknumber', 'track'])
            metadata["year"] = get_vorbis(['date', 'year'])
            metadata["genre"] = get_vorbis(['genre'])

    except Exception as e:
        return json.dumps({"error": f"Failed to parse metadata: {str(e)}"}, ensure_ascii=False)

    return json.dumps(metadata, ensure_ascii=False, indent=4)

# ─── 使用示例 ───
if __name__ == "__main__":
    json_output = get_audio_metadata(sys.argv[1])
    print(json_output)
