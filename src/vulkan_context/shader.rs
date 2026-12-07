use std::collections::HashSet;
use std::fs;
use std::io::Read;
use std::os::raw::c_char;
use std::path::{Path, PathBuf};
#[cfg(not(target_os = "android"))]
use std::process;

use crate::constants;
use crate::resource::resource;
use crate::utilities::system;
use crate::vulkan_context::debug_utils;
use ash::ext;
use ash::vk::Handle;
use ash::{Device, vk};
use regex::Regex;

pub fn spirv_file_path_with_defines(
    is_engine_resource: bool,
    shader_filename: &PathBuf,
    shader_defines: &[String],
) -> PathBuf {
    let ext = shader_filename.extension().unwrap();
    let mut just_filename = PathBuf::new();
    just_filename.push(shader_filename.parent().unwrap());
    just_filename.push(shader_filename.file_stem().unwrap());

    let mut spirv_file_path = PathBuf::new();
    if is_engine_resource {
        spirv_file_path.push(resource::ENGINE_RESOURCE_PATH);
    } else {
        spirv_file_path.push(resource::APPLICATION_RESOURCE_PATH)
    }
    spirv_file_path.push(resource::SHADER_CACHE_DIRECTORY);
    spirv_file_path.push(just_filename);

    let mut spirv_file_path_str: String = String::from(spirv_file_path.to_str().unwrap());
    if false == shader_defines.is_empty() {
        let mut combined_shader_define: String = shader_defines.join("_");
        combined_shader_define = combined_shader_define.replace("=", "");
        spirv_file_path_str.push_str("_");
        spirv_file_path_str.push_str(&combined_shader_define);
    }
    spirv_file_path_str.push('.');
    spirv_file_path_str.push_str(ext.to_str().unwrap());
    spirv_file_path_str.push_str(".spirv");
    PathBuf::from(spirv_file_path_str)
}

pub fn get_shader_module_name(shader_filename: &PathBuf, shader_defines: &[String]) -> PathBuf {
    let mut shader_module_name = PathBuf::new();
    shader_module_name.push(shader_filename.parent().unwrap());
    shader_module_name.push(shader_filename.file_stem().unwrap());

    if false == shader_defines.is_empty() {
        let mut combined_shader_define: String = shader_defines.join("_");
        combined_shader_define = combined_shader_define.replace("=", "");
        shader_module_name.push("_");
        shader_module_name.push(&combined_shader_define);
    }
    shader_module_name
}

pub fn get_shader_file_path(shader_filename: &PathBuf) -> (bool, PathBuf) {
    let engine_shader_file_path: PathBuf =
        PathBuf::from(resource::ENGINE_RESOURCE_PATH).join(resource::SHADER_DIRECTORY).join(shader_filename);
    let project_shader_file_path: PathBuf =
        PathBuf::from(resource::APPLICATION_RESOURCE_PATH).join(resource::SHADER_DIRECTORY).join(shader_filename);

    if engine_shader_file_path.is_file() && false == project_shader_file_path.is_file() {
        (true, engine_shader_file_path)
    } else {
        (false, project_shader_file_path)
    }
}

pub fn collect_transitive_include_files(root_shader_path: &Path) -> Vec<PathBuf> {
    let re_include = Regex::new(r#"^\s*#include\s+["<](.+?)[">]"#).unwrap();
    let mut visited: HashSet<PathBuf> = HashSet::new();
    let mut stack: Vec<PathBuf> = vec![root_shader_path.to_path_buf()];
    let mut included_files: Vec<PathBuf> = Vec::new();

    if let Ok(canon) = fs::canonicalize(root_shader_path) {
        visited.insert(canon);
    } else {
        visited.insert(root_shader_path.to_path_buf());
    }

    while let Some(current_path) = stack.pop() {
        let Ok(contents) = fs::read_to_string(&current_path) else {
            continue;
        };
        let Some(current_dir) = current_path.parent() else {
            continue;
        };
        for line in contents.lines() {
            if let Some(captures) = re_include.captures(line) {
                let raw_inc = captures[1].trim();
                let direct_candidate = current_dir.join(raw_inc);
                let resolved = if direct_candidate.is_file() {
                    direct_candidate
                } else {
                    let (_, fallback) = get_shader_file_path(&PathBuf::from(raw_inc));
                    if fallback.is_file() {
                        fallback
                    } else {
                        continue;
                    }
                };
                let key = fs::canonicalize(&resolved).unwrap_or_else(|_| resolved.clone());
                if visited.insert(key) {
                    included_files.push(resolved.clone());
                    stack.push(resolved);
                }
            }
        }
    }

    included_files
}

pub fn bytes_to_spirv_words(mut bytes: Vec<u8>) -> Vec<u32> {
    let pad = (4 - (bytes.len() % 4)) % 4;
    bytes.resize(bytes.len() + pad, 0);
    bytes.chunks_exact(4).map(|chunk| u32::from_ne_bytes([chunk[0], chunk[1], chunk[2], chunk[3]])).collect()
}

pub fn compile_glsl(
    shader_filename: &PathBuf,
    shader_defines: &[String],
    stage_flag: vk::ShaderStageFlags,
) -> Vec<u32> {
    let (is_engine_resource, shader_file_path) = get_shader_file_path(shader_filename);
    let spirv_file_path: PathBuf = spirv_file_path_with_defines(is_engine_resource, &shader_filename, &shader_defines);

    if constants::is_development() {
        if false == shader_file_path.is_file() {
            panic!("compileGLSL: {:?} does not exist.", shader_file_path);
        }

        let included_files = collect_transitive_include_files(&shader_file_path);

        // check need to compile across shader source and all transitive #include dependencies
        let need_to_compile: bool = if spirv_file_path.is_file() {
            let spirv_file_modified_time = fs::metadata(&spirv_file_path).unwrap().modified().unwrap();
            let mut recent_modified_time = fs::metadata(&shader_file_path).unwrap().modified().unwrap();
            for included_file_path in included_files.iter() {
                if let Ok(meta) = fs::metadata(included_file_path)
                    && let Ok(included_file_modified_time) = meta.modified()
                    && recent_modified_time < included_file_modified_time
                {
                    recent_modified_time = included_file_modified_time;
                }
            }
            spirv_file_modified_time < recent_modified_time
        } else {
            true
        };

        // compile glsl -> spirv
        #[cfg(not(target_os = "android"))]
        if need_to_compile {
            log::info!(
                "        compile shader: {:?} -> {:?}",
                shader_file_path,
                spirv_file_path
            );
            fs::create_dir_all(spirv_file_path.parent().unwrap()).expect("Failed to create directories.");
            let validator_exe = match which::which("glslangValidator") {
                Ok(path) => path,
                Err(_) => panic!(
                    "Cannot find glslangValidator executable.\nCheck if it is available in your $PATH\nRead more about it at https://www.khronos.org/opengles/sdk/tools/Reference-Compiler/"
                ),
            };

            let mut command = process::Command::new(validator_exe);
            command.arg("-V");
            command.arg("-o");
            command.arg(spirv_file_path.to_str().unwrap());
            command.arg(shader_file_path.to_str().unwrap());

            const SHADER_STAGE_FLAGS: [vk::ShaderStageFlags; 6] = [
                vk::ShaderStageFlags::VERTEX,
                vk::ShaderStageFlags::TESSELLATION_CONTROL,
                vk::ShaderStageFlags::TESSELLATION_EVALUATION,
                vk::ShaderStageFlags::GEOMETRY,
                vk::ShaderStageFlags::FRAGMENT,
                vk::ShaderStageFlags::COMPUTE,
            ];

            for shader_stage_flag in SHADER_STAGE_FLAGS.iter() {
                command.arg(format!("-D{:?}={:?}", shader_stage_flag, shader_stage_flag.as_raw()));
            }
            command.arg(format!("-DSHADER_STAGE_FLAG={:?}", stage_flag));

            let shader_define_args: Vec<String> = shader_defines
                .iter()
                .map(|shader_define| {
                    let mut arg = shader_define.clone().replace(" ", "");
                    arg.insert_str(0, "-D");
                    arg
                })
                .collect();

            for shader_define_arg in shader_define_args.iter() {
                command.arg(shader_define_arg);
            }

            command.current_dir(".");
            match command.output() {
                Ok(output) => {
                    let msg = String::from_utf8(output.stdout).unwrap();
                    if msg.contains("ERROR") {
                        panic!("Compile error: {}", msg);
                    }
                    if msg.trim() != shader_file_path.to_str().unwrap() {
                        log::error!("{}", msg);
                    }
                }
                Err(e) => panic!("failed to execute glslangValidator. {:?}", e),
            }
        }
    }

    // read spirv into 4-byte aligned Vec<u32>
    let mut f = system::load(&spirv_file_path);
    let mut buffer: Vec<u8> = Vec::new();
    f.read_to_end(&mut buffer).unwrap();
    bytes_to_spirv_words(buffer)
}

pub fn create_shader_stage_create_info<'a>(
    device: &Device,
    debug_utils_device: &ext::debug_utils::Device,
    shader_filename: &PathBuf,
    shader_defines: &[String],
    stage_flag: vk::ShaderStageFlags,
) -> vk::PipelineShaderStageCreateInfo<'a> {
    // ex) shaderDefines = ["STATIC_MESH", "RENDER_SHADOW=true", "SAMPLES=16"]
    let code_buffer = compile_glsl(shader_filename, shader_defines, stage_flag);
    let shader_module_create_info = vk::ShaderModuleCreateInfo {
        code_size: code_buffer.len() * std::mem::size_of::<u32>(),
        p_code: code_buffer.as_ptr(),
        ..Default::default()
    };
    unsafe {
        let shader_module =
            device.create_shader_module(&shader_module_create_info, None).expect("vkCreateShaderModule failed!");
        let shader_module_name: PathBuf = get_shader_module_name(&shader_filename, &shader_defines);
        debug_utils::set_object_debug_info(
            debug_utils_device,
            shader_module_name.to_str().unwrap(),
            vk::ObjectType::SHADER_MODULE,
            shader_module.as_raw(),
        );

        log::trace!(
            "    create_shader_module: {:#X} {:?}: {:?}",
            shader_module.as_raw(),
            stage_flag,
            shader_filename
        );
        let main: *const c_char = "main\0".as_ptr() as *const c_char;
        vk::PipelineShaderStageCreateInfo {
            stage: stage_flag,
            module: shader_module,
            p_name: main,
            ..Default::default()
        }
    }
}

pub fn destroy_shader_stage_create_info(device: &Device, shader_stage_create_info: &vk::PipelineShaderStageCreateInfo) {
    if 0 != shader_stage_create_info.module.as_raw() {
        log::debug!(
            "    destroy_shader_module : stage {:?}, module {:?}",
            shader_stage_create_info.stage,
            shader_stage_create_info.module
        );
        unsafe {
            device.destroy_shader_module(shader_stage_create_info.module, None);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_bytes_to_spirv_words_pads_and_aligns_correctly() {
        // 5 bytes -> pads 3 zero bytes -> 2 u32 words (never 1 byte like old `0..remain` bug)
        let words = bytes_to_spirv_words(vec![0x03, 0x02, 0x23, 0x07, 0xAB]);
        assert_eq!(words.len(), 2);
        assert_eq!(words[0], u32::from_ne_bytes([0x03, 0x02, 0x23, 0x07]));
        assert_eq!(words[1], u32::from_ne_bytes([0xAB, 0x00, 0x00, 0x00]));
        assert_eq!((words.as_ptr() as usize) % std::mem::align_of::<u32>(), 0);

        // Multiple of 4 adds no extra padding
        let exact = bytes_to_spirv_words(vec![1, 2, 3, 4]);
        assert_eq!(exact.len(), 1);
    }

    #[test]
    fn test_collect_transitive_include_files_handles_multi_level_and_cycles() {
        let dir = std::env::temp_dir().join(format!("rust_engine_3d_shader_inc_test_{}", uuid::Uuid::new_v4()));
        fs::create_dir_all(&dir).unwrap();
        let leaf = dir.join("leaf.frag");
        let mid = dir.join("mid.glsl");
        let deep = dir.join("deep.glsl");

        fs::write(&leaf, "#version 450\n#include \"mid.glsl\"\nvoid main() {}\n").unwrap();
        fs::write(&mid, "#include \"deep.glsl\"\n").unwrap();
        fs::write(&deep, "#include \"mid.glsl\"\n// cyclic guard\n").unwrap();

        let includes = collect_transitive_include_files(&leaf);
        let names: HashSet<String> =
            includes.iter().filter_map(|p| p.file_name().and_then(|n| n.to_str()).map(String::from)).collect();
        assert!(names.contains("mid.glsl"));
        assert!(names.contains("deep.glsl"));
        assert_eq!(names.len(), 2);

        let _ = fs::remove_dir_all(&dir);
    }
}
