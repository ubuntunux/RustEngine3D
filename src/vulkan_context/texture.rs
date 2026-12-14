use std::cmp::{max, min};
use std::mem::align_of;
use std::os::raw::c_void;

use crate::constants;
use crate::renderer::utility::find_memory_type_index;
use crate::vulkan_context::vulkan_context::{Layers, MipLevels, run_commands_once};
use crate::vulkan_context::{buffer, debug_utils};
use ash::ext;
use ash::util::Align;
use ash::vk::{Format, Handle};
use ash::{Device, Instance, vk};
use nalgebra::Vector4;

#[allow(non_camel_case_types)]
#[derive(Clone)]
pub enum TextureRawData {
    None,
    R32(Vec<f32>),
    R8G8B8A8_UNORM(Vec<Vector4<u8>>),
}

impl Default for TextureRawData {
    fn default() -> TextureRawData {
        TextureRawData::None
    }
}

#[derive(Debug, Clone)]
pub struct TextureCreateInfo<T> {
    pub _texture_name: String,
    pub _texture_width: u32,
    pub _texture_height: u32,
    pub _texture_layers: u32,
    pub _texture_format: vk::Format,
    pub _texture_view_type: vk::ImageViewType,
    pub _texture_samples: vk::SampleCountFlags,
    pub _texture_min_filter: vk::Filter,
    pub _texture_mag_filter: vk::Filter,
    pub _texture_wrap_mode: vk::SamplerAddressMode,
    pub _max_mip_levels: u32,
    pub _enable_mipmap: bool,
    pub _prebaked_mip_levels: u32,
    pub _enable_anisotropy: bool,
    pub _texture_initial_data_list: Vec<T>,
    pub _image_layout_transition: ImageLayoutTransition,
}

#[derive(Debug, Clone)]
pub struct TextureData {
    pub _texture_data_name: String,
    pub _image: vk::Image,
    pub _image_view: vk::ImageView,
    pub _image_info: vk::DescriptorImageInfo,
    pub _image_view_type: vk::ImageViewType,
    pub _image_sampler: vk::Sampler,
    pub _sub_image_views: Layers<MipLevels<vk::ImageView>>,
    pub _sub_image_infos: Layers<MipLevels<vk::DescriptorImageInfo>>,
    pub _sub_image_view_type: vk::ImageViewType,
    pub _image_memory: vk::DeviceMemory,
    pub _image_format: vk::Format,
    pub _image_width: u32,
    pub _image_height: u32,
    pub _image_layers: u32,
    pub _image_mip_levels: u32,
    pub _image_sample_count: vk::SampleCountFlags,
}

impl Default for TextureData {
    fn default() -> TextureData {
        TextureData {
            _texture_data_name: String::new(),
            _image: vk::Image::null(),
            _image_view: vk::ImageView::null(),
            _image_info: vk::DescriptorImageInfo::default(),
            _image_view_type: vk::ImageViewType::default(),
            _image_sampler: vk::Sampler::null(),
            _sub_image_views: Layers::new(),
            _sub_image_infos: Layers::new(),
            _sub_image_view_type: vk::ImageViewType::default(),
            _image_memory: vk::DeviceMemory::null(),
            _image_format: vk::Format::default(),
            _image_width: 0,
            _image_height: 0,
            _image_layers: 0,
            _image_mip_levels: 0,
            _image_sample_count: vk::SampleCountFlags::default(),
        }
    }
}

pub fn is_block_compressed_format(format: vk::Format) -> bool {
    matches!(
        format,
        vk::Format::BC1_RGB_UNORM_BLOCK
            | vk::Format::BC1_RGB_SRGB_BLOCK
            | vk::Format::BC1_RGBA_UNORM_BLOCK
            | vk::Format::BC1_RGBA_SRGB_BLOCK
            | vk::Format::BC2_UNORM_BLOCK
            | vk::Format::BC2_SRGB_BLOCK
            | vk::Format::BC3_UNORM_BLOCK
            | vk::Format::BC3_SRGB_BLOCK
            | vk::Format::BC4_UNORM_BLOCK
            | vk::Format::BC4_SNORM_BLOCK
            | vk::Format::BC5_UNORM_BLOCK
            | vk::Format::BC5_SNORM_BLOCK
            | vk::Format::BC6H_UFLOAT_BLOCK
            | vk::Format::BC6H_SFLOAT_BLOCK
            | vk::Format::BC7_UNORM_BLOCK
            | vk::Format::BC7_SRGB_BLOCK
    )
}

pub fn get_format_block_info(format: vk::Format) -> (u32, u32, usize) {
    match format {
        vk::Format::BC1_RGB_UNORM_BLOCK
        | vk::Format::BC1_RGB_SRGB_BLOCK
        | vk::Format::BC1_RGBA_UNORM_BLOCK
        | vk::Format::BC1_RGBA_SRGB_BLOCK
        | vk::Format::BC4_UNORM_BLOCK
        | vk::Format::BC4_SNORM_BLOCK => (4, 4, 8),
        vk::Format::BC2_UNORM_BLOCK
        | vk::Format::BC2_SRGB_BLOCK
        | vk::Format::BC3_UNORM_BLOCK
        | vk::Format::BC3_SRGB_BLOCK
        | vk::Format::BC5_UNORM_BLOCK
        | vk::Format::BC5_SNORM_BLOCK
        | vk::Format::BC6H_UFLOAT_BLOCK
        | vk::Format::BC6H_SFLOAT_BLOCK
        | vk::Format::BC7_UNORM_BLOCK
        | vk::Format::BC7_SRGB_BLOCK => (4, 4, 16),
        vk::Format::R8_UNORM | vk::Format::R8_SNORM | vk::Format::R8_UINT | vk::Format::R8_SINT => (1, 1, 1),
        vk::Format::R8G8_UNORM | vk::Format::R8G8_SNORM | vk::Format::R16_SFLOAT => (1, 1, 2),
        vk::Format::R8G8B8_UNORM | vk::Format::R8G8B8_SRGB => (1, 1, 3),
        vk::Format::R16G16B16A16_UNORM | vk::Format::R16G16B16A16_SFLOAT | vk::Format::R32G32_SFLOAT => (1, 1, 8),
        vk::Format::R32G32B32A32_SFLOAT => (1, 1, 16),
        _ => (1, 1, 4),
    }
}

pub fn calc_mip_level_byte_size(format: vk::Format, width: u32, height: u32, depth: u32) -> usize {
    let (block_w, block_h, block_bytes) = get_format_block_info(format);
    let blocks_x = width.max(1).div_ceil(block_w) as usize;
    let blocks_y = height.max(1).div_ceil(block_h) as usize;
    blocks_x * blocks_y * depth.max(1) as usize * block_bytes
}

impl TextureData {
    pub fn get_memory_usage_bytes(&self) -> usize {
        let base_size = calc_mip_level_byte_size(
            self._image_format,
            self._image_width,
            self._image_height,
            self._image_layers.max(1),
        );
        if self._image_mip_levels > 1 {
            (base_size * 4) / 3
        } else {
            base_size
        }
    }
}

pub struct ImageDataList {
    pub _image_view: vk::ImageView,
    pub _image_sampler: vk::Sampler,
    pub _image_info: vk::DescriptorImageInfo,
    pub _sub_image_views: Layers<MipLevels<vk::ImageView>>,
    pub _sub_image_infos: Layers<MipLevels<vk::DescriptorImageInfo>>,
    pub _sub_image_view_type: vk::ImageViewType,
}

#[derive(Clone, Debug, Copy, PartialEq)]
pub enum ImageLayoutTransition {
    None,
    TransferUndefToTransferDst,
    TransferDstToShaderReadOnly,
    TransferDstToTransferSrc,
    TransferUndefToDepthAttachement,
    TransferUndefToDepthStencilAttachement,
    TransferUndefToColorAttachement,
    TransferUndefToColorAttachementWithTransferSrc,
    TransferUndefToGeneral,
}

#[derive(Debug, Clone)]
pub struct TransitionDependent {
    pub _old_layout: vk::ImageLayout,
    pub _new_layout: vk::ImageLayout,
    pub _src_access_mask: vk::AccessFlags,
    pub _dst_access_mask: vk::AccessFlags,
    pub _src_stage_mask: vk::PipelineStageFlags,
    pub _dst_stage_mask: vk::PipelineStageFlags,
}

impl<T> Default for TextureCreateInfo<T> {
    fn default() -> TextureCreateInfo<T> {
        TextureCreateInfo {
            _texture_name: String::new(),
            _texture_width: 1,
            _texture_height: 1,
            _texture_layers: 1,
            _texture_format: vk::Format::R8G8B8A8_UNORM,
            _texture_view_type: vk::ImageViewType::TYPE_2D,
            _texture_samples: vk::SampleCountFlags::TYPE_1,
            _texture_min_filter: vk::Filter::LINEAR,
            _texture_mag_filter: vk::Filter::LINEAR,
            _texture_wrap_mode: vk::SamplerAddressMode::REPEAT,
            _max_mip_levels: constants::WHOLE_MIP_LEVELS,
            _enable_mipmap: false,
            _prebaked_mip_levels: 0,
            _enable_anisotropy: false,
            _texture_initial_data_list: Vec::new(),
            _image_layout_transition: ImageLayoutTransition::None,
        }
    }
}

impl TextureData {
    pub fn get_valid_layer(&self, layer: u32) -> u32 {
        if constants::WHOLE_LAYERS == layer {
            return 0;
        } else if self._image_layers <= layer {
            return self._image_layers - 1;
        }
        layer
    }

    pub fn get_valid_mip_level(&self, mip_level: u32) -> u32 {
        if constants::WHOLE_MIP_LEVELS == mip_level {
            return 0;
        } else if self._image_mip_levels <= mip_level {
            return self._image_mip_levels - 1;
        }
        mip_level
    }

    // Image Size
    pub fn get_image_size(&self, mip_level: u32) -> (u32, u32) {
        (
            max(1, self._image_width >> mip_level),
            max(1, self._image_height >> mip_level),
        )
    }

    pub fn get_default_image_size(&self) -> (u32, u32) {
        (max(1, self._image_width), max(1, self._image_height))
    }

    // Image view type
    pub fn get_image_view_type(&self) -> vk::ImageViewType {
        self._image_view_type
    }

    pub fn get_sub_image_view_type(&self) -> vk::ImageViewType {
        self._sub_image_view_type
    }

    // Default image view & info
    pub fn get_default_image_view(&self) -> vk::ImageView {
        self._image_view
    }

    pub fn get_default_image_info(&self) -> vk::DescriptorImageInfo {
        self._image_info
    }

    // Sub image view & info
    pub fn get_sub_image_view(&self, layer: u32, mip_level: u32) -> vk::ImageView {
        let layer = self.get_valid_layer(layer) as usize;
        let mip_level = self.get_valid_mip_level(mip_level) as usize;
        self._sub_image_views[layer][mip_level]
    }

    pub fn get_sub_image_info(&self, layer: u32, mip_level: u32) -> vk::DescriptorImageInfo {
        let layer = self.get_valid_layer(layer) as usize;
        let mip_level = self.get_valid_mip_level(mip_level) as usize;
        self._sub_image_infos[layer][mip_level]
    }
}

pub fn get_transition_dependent(image_layout_transition: ImageLayoutTransition) -> TransitionDependent {
    match image_layout_transition {
        ImageLayoutTransition::TransferUndefToTransferDst => TransitionDependent {
            _old_layout: vk::ImageLayout::UNDEFINED,
            _new_layout: vk::ImageLayout::TRANSFER_DST_OPTIMAL,
            _src_access_mask: vk::AccessFlags::empty(),
            _dst_access_mask: vk::AccessFlags::TRANSFER_WRITE,
            _src_stage_mask: vk::PipelineStageFlags::TOP_OF_PIPE,
            _dst_stage_mask: vk::PipelineStageFlags::TRANSFER,
        },
        ImageLayoutTransition::TransferDstToShaderReadOnly => TransitionDependent {
            _old_layout: vk::ImageLayout::TRANSFER_DST_OPTIMAL,
            _new_layout: vk::ImageLayout::SHADER_READ_ONLY_OPTIMAL,
            _src_access_mask: vk::AccessFlags::TRANSFER_WRITE,
            _dst_access_mask: vk::AccessFlags::SHADER_READ,
            _src_stage_mask: vk::PipelineStageFlags::TRANSFER,
            _dst_stage_mask: vk::PipelineStageFlags::ALL_GRAPHICS,
        },
        ImageLayoutTransition::TransferDstToTransferSrc => TransitionDependent {
            _old_layout: vk::ImageLayout::TRANSFER_DST_OPTIMAL,
            _new_layout: vk::ImageLayout::TRANSFER_SRC_OPTIMAL,
            _src_access_mask: vk::AccessFlags::TRANSFER_WRITE,
            _dst_access_mask: vk::AccessFlags::TRANSFER_READ,
            _src_stage_mask: vk::PipelineStageFlags::TRANSFER,
            _dst_stage_mask: vk::PipelineStageFlags::TRANSFER,
        },
        ImageLayoutTransition::TransferUndefToDepthAttachement => TransitionDependent {
            _old_layout: vk::ImageLayout::UNDEFINED,
            _new_layout: vk::ImageLayout::DEPTH_ATTACHMENT_OPTIMAL,
            _src_access_mask: vk::AccessFlags::empty(),
            _dst_access_mask: vk::AccessFlags::DEPTH_STENCIL_ATTACHMENT_READ
                | vk::AccessFlags::DEPTH_STENCIL_ATTACHMENT_WRITE,
            _src_stage_mask: vk::PipelineStageFlags::TOP_OF_PIPE,
            _dst_stage_mask: vk::PipelineStageFlags::EARLY_FRAGMENT_TESTS | vk::PipelineStageFlags::LATE_FRAGMENT_TESTS,
        },
        ImageLayoutTransition::TransferUndefToDepthStencilAttachement => TransitionDependent {
            _old_layout: vk::ImageLayout::UNDEFINED,
            _new_layout: vk::ImageLayout::DEPTH_STENCIL_ATTACHMENT_OPTIMAL,
            _src_access_mask: vk::AccessFlags::empty(),
            _dst_access_mask: vk::AccessFlags::DEPTH_STENCIL_ATTACHMENT_READ
                | vk::AccessFlags::DEPTH_STENCIL_ATTACHMENT_WRITE,
            _src_stage_mask: vk::PipelineStageFlags::TOP_OF_PIPE,
            _dst_stage_mask: vk::PipelineStageFlags::EARLY_FRAGMENT_TESTS | vk::PipelineStageFlags::LATE_FRAGMENT_TESTS,
        },
        ImageLayoutTransition::None | ImageLayoutTransition::TransferUndefToColorAttachement => TransitionDependent {
            _old_layout: vk::ImageLayout::UNDEFINED,
            _new_layout: vk::ImageLayout::COLOR_ATTACHMENT_OPTIMAL,
            _src_access_mask: vk::AccessFlags::empty(),
            _dst_access_mask: vk::AccessFlags::COLOR_ATTACHMENT_READ | vk::AccessFlags::COLOR_ATTACHMENT_WRITE,
            _src_stage_mask: vk::PipelineStageFlags::TOP_OF_PIPE,
            _dst_stage_mask: vk::PipelineStageFlags::COLOR_ATTACHMENT_OUTPUT,
        },
        ImageLayoutTransition::TransferUndefToColorAttachementWithTransferSrc => TransitionDependent {
            _old_layout: vk::ImageLayout::UNDEFINED,
            _new_layout: vk::ImageLayout::GENERAL,
            _src_access_mask: vk::AccessFlags::empty(),
            _dst_access_mask: vk::AccessFlags::COLOR_ATTACHMENT_READ
                | vk::AccessFlags::COLOR_ATTACHMENT_WRITE
                | vk::AccessFlags::TRANSFER_READ,
            _src_stage_mask: vk::PipelineStageFlags::TOP_OF_PIPE,
            _dst_stage_mask: vk::PipelineStageFlags::ALL_COMMANDS,
        },
        ImageLayoutTransition::TransferUndefToGeneral => TransitionDependent {
            _old_layout: vk::ImageLayout::UNDEFINED,
            _new_layout: vk::ImageLayout::GENERAL,
            _src_access_mask: vk::AccessFlags::empty(),
            _dst_access_mask: vk::AccessFlags::MEMORY_READ | vk::AccessFlags::MEMORY_WRITE,
            _src_stage_mask: vk::PipelineStageFlags::TOP_OF_PIPE,
            _dst_stage_mask: vk::PipelineStageFlags::ALL_COMMANDS,
        },
    }
}

pub fn default_render_target_layout_transition() -> ImageLayoutTransition {
    ImageLayoutTransition::TransferUndefToGeneral
}

pub fn image_view_type_to_image_type(image_view_type: vk::ImageViewType) -> vk::ImageType {
    match image_view_type {
        vk::ImageViewType::TYPE_1D => vk::ImageType::TYPE_1D,
        vk::ImageViewType::TYPE_2D => vk::ImageType::TYPE_2D,
        vk::ImageViewType::TYPE_2D_ARRAY => vk::ImageType::TYPE_2D,
        vk::ImageViewType::CUBE => vk::ImageType::TYPE_2D,
        vk::ImageViewType::CUBE_ARRAY => vk::ImageType::TYPE_2D,
        vk::ImageViewType::TYPE_3D => vk::ImageType::TYPE_3D,
        _ => vk::ImageType::TYPE_2D,
    }
}

pub fn next_mipmap_size(n: i32) -> i32 {
    if 1 < n { n / 2 } else { 1 }
}

pub fn calc_mip_levels(image_width: u32, image_height: u32, image_depth: u32, max_mip_levels: u32) -> u32 {
    let max_size: f32 = max(image_width, max(image_height, image_depth)) as f32;
    let mip_levels = max_size.log2().floor() as u32 + 1;
    if constants::WHOLE_MIP_LEVELS != max_mip_levels {
        return min(max_mip_levels, mip_levels);
    }
    mip_levels
}

pub fn get_image_aspect_by_format(image_format: vk::Format) -> vk::ImageAspectFlags {
    if constants::DEPTH_FORMATS.contains(&image_format) {
        vk::ImageAspectFlags::DEPTH
    } else if constants::DEPTH_STENCIL_FORMATS.contains(&image_format) {
        vk::ImageAspectFlags::DEPTH | vk::ImageAspectFlags::STENCIL
    } else {
        vk::ImageAspectFlags::COLOR
    }
}

pub fn image_barrier_struct<'a>(
    image: vk::Image,
    aspect_mask: vk::ImageAspectFlags,
    mip_level: u32,
    layer_count: u32,
    old_layout: vk::ImageLayout,
    new_layout: vk::ImageLayout,
    src_access_mask: vk::AccessFlags,
    dst_access_mask: vk::AccessFlags,
) -> vk::ImageMemoryBarrier<'a> {
    vk::ImageMemoryBarrier {
        old_layout,
        new_layout,
        src_queue_family_index: vk::QUEUE_FAMILY_IGNORED,
        dst_queue_family_index: vk::QUEUE_FAMILY_IGNORED,
        image,
        subresource_range: vk::ImageSubresourceRange {
            aspect_mask, // vk::ImageAspectFlags::COLOR,
            base_mip_level: mip_level,
            level_count: 1,
            base_array_layer: 0,
            layer_count,
            ..Default::default()
        },
        src_access_mask,
        dst_access_mask,
        ..Default::default()
    }
}

pub fn mip_image_blit_struct(
    image_aspect_mask: vk::ImageAspectFlags,
    mip_level: u32,
    src_width: i32,
    src_height: i32,
    src_depth: i32,
    layer_count: u32,
) -> vk::ImageBlit {
    vk::ImageBlit {
        src_offsets: [
            vk::Offset3D { x: 0, y: 0, z: 0 },
            vk::Offset3D {
                x: src_width,
                y: src_height,
                z: src_depth,
            },
        ],
        dst_offsets: [
            vk::Offset3D { x: 0, y: 0, z: 0 },
            vk::Offset3D {
                x: next_mipmap_size(src_width),
                y: next_mipmap_size(src_height),
                z: next_mipmap_size(src_depth),
            },
        ],
        src_subresource: vk::ImageSubresourceLayers {
            aspect_mask: image_aspect_mask,
            mip_level: mip_level - 1,
            base_array_layer: 0,
            layer_count,
        },
        dst_subresource: vk::ImageSubresourceLayers {
            aspect_mask: image_aspect_mask,
            mip_level,
            base_array_layer: 0,
            layer_count,
        },
        ..Default::default()
    }
}

pub fn create_mipmap(
    device: &Device,
    command_buffer: vk::CommandBuffer,
    image: vk::Image,
    aspect_mask: vk::ImageAspectFlags,
    mip_level: u32,
    src_width: i32,
    src_height: i32,
    src_depth: i32,
    layer_count: u32,
) {
    unsafe {
        let barriers: [vk::ImageMemoryBarrier; 1] = [image_barrier_struct(
            image,
            aspect_mask,
            mip_level - 1,
            layer_count,
            vk::ImageLayout::TRANSFER_DST_OPTIMAL,
            vk::ImageLayout::TRANSFER_SRC_OPTIMAL,
            vk::AccessFlags::TRANSFER_WRITE,
            vk::AccessFlags::TRANSFER_READ,
        )];
        device.cmd_pipeline_barrier(
            command_buffer,
            vk::PipelineStageFlags::TRANSFER,
            vk::PipelineStageFlags::TRANSFER,
            vk::DependencyFlags::empty(),
            &[],
            &[],
            &barriers,
        );

        let image_blits = [mip_image_blit_struct(
            aspect_mask,
            mip_level,
            src_width,
            src_height,
            src_depth,
            layer_count,
        )];
        device.cmd_blit_image(
            command_buffer,
            image,
            vk::ImageLayout::TRANSFER_SRC_OPTIMAL,
            image,
            vk::ImageLayout::TRANSFER_DST_OPTIMAL,
            &image_blits,
            vk::Filter::LINEAR,
        );

        let barriers: [vk::ImageMemoryBarrier; 1] = [image_barrier_struct(
            image,
            aspect_mask,
            mip_level - 1,
            layer_count,
            vk::ImageLayout::TRANSFER_SRC_OPTIMAL,
            vk::ImageLayout::SHADER_READ_ONLY_OPTIMAL,
            vk::AccessFlags::TRANSFER_READ,
            vk::AccessFlags::SHADER_READ,
        )];
        device.cmd_pipeline_barrier(
            command_buffer,
            vk::PipelineStageFlags::TRANSFER,
            vk::PipelineStageFlags::FRAGMENT_SHADER,
            vk::DependencyFlags::empty(),
            &[],
            &[],
            &barriers,
        );
    }
}

pub fn generate_mipmaps(
    instance: &Instance,
    device: &Device,
    physical_device: vk::PhysicalDevice,
    command_buffer: vk::CommandBuffer,
    image: vk::Image,
    aspect_mask: vk::ImageAspectFlags,
    format: vk::Format,
    width: i32,
    height: i32,
    depth: i32,
    mip_levels: u32,
    layer_count: u32,
) {
    unsafe {
        let format_properties: vk::FormatProperties =
            instance.get_physical_device_format_properties(physical_device, format);
        let supported = format_properties.optimal_tiling_features & vk::FormatFeatureFlags::SAMPLED_IMAGE_FILTER_LINEAR;
        if supported == vk::FormatFeatureFlags::empty() {
            panic!("texture image format does not support linear blitting!");
        }

        let mut mip_width: i32 = width;
        let mut mip_height: i32 = height;
        let mut mip_depth: i32 = depth;
        for mip_level in 1..mip_levels {
            create_mipmap(
                device,
                command_buffer,
                image,
                aspect_mask,
                mip_level,
                mip_width,
                mip_height,
                mip_depth,
                layer_count,
            );

            mip_width = next_mipmap_size(mip_width);
            mip_height = next_mipmap_size(mip_height);
            mip_depth = next_mipmap_size(mip_depth);
        }

        let barriers: [vk::ImageMemoryBarrier; 1] = [image_barrier_struct(
            image,
            aspect_mask,
            mip_levels - 1,
            layer_count,
            vk::ImageLayout::TRANSFER_DST_OPTIMAL,
            vk::ImageLayout::SHADER_READ_ONLY_OPTIMAL,
            vk::AccessFlags::TRANSFER_WRITE,
            vk::AccessFlags::SHADER_READ,
        )];
        device.cmd_pipeline_barrier(
            command_buffer,
            vk::PipelineStageFlags::TRANSFER,
            vk::PipelineStageFlags::FRAGMENT_SHADER,
            vk::DependencyFlags::empty(),
            &[],
            &[],
            &barriers,
        );
    }
}

pub fn find_supported_format(
    instance: &Instance,
    physical_device: vk::PhysicalDevice,
    require_format: vk::Format,
    tiling: vk::ImageTiling,
    features: vk::FormatFeatureFlags,
) -> vk::Format {
    unsafe {
        let candidates: Vec<vk::Format> = constants::DEPTH_FORMATS
            .iter()
            .filter(|__format| {
                let format_properties = instance.get_physical_device_format_properties(physical_device, require_format);
                match tiling {
                    vk::ImageTiling::LINEAR => (format_properties.linear_tiling_features & features) == features,
                    vk::ImageTiling::OPTIMAL => (format_properties.optimal_tiling_features & features) == features,
                    _ => false,
                }
            })
            .map(|format| *format)
            .collect();

        if 0 < candidates.len() {
            return if candidates.contains(&require_format) {
                require_format
            } else {
                candidates[0]
            };
        }
    }
    panic!("failed to find supported format");
}

pub fn create_image_sampler(
    device: &Device,
    debug_utils_device: &ext::debug_utils::Device,
    image_name: &str,
    mip_levels: u32,
    min_filter: vk::Filter,
    mag_filter: vk::Filter,
    sampler_address_mode: vk::SamplerAddressMode,
    anisotropy_enable: vk::Bool32,
) -> vk::Sampler {
    let sampler_create_info = vk::SamplerCreateInfo {
        min_filter,
        mag_filter,
        address_mode_u: sampler_address_mode,
        address_mode_v: sampler_address_mode,
        address_mode_w: sampler_address_mode,
        anisotropy_enable,
        max_anisotropy: 16.0,
        border_color: vk::BorderColor::INT_OPAQUE_BLACK,
        unnormalized_coordinates: vk::FALSE,
        compare_enable: vk::FALSE,
        compare_op: vk::CompareOp::NEVER,
        mipmap_mode: vk::SamplerMipmapMode::LINEAR,
        mip_lod_bias: 0.0,
        min_lod: 0.0,
        max_lod: mip_levels as f32,
        ..Default::default()
    };

    unsafe {
        let sampler = device.create_sampler(&sampler_create_info, None).expect("Failed to create sampler.");
        debug_utils::set_object_debug_info(
            debug_utils_device,
            image_name,
            vk::ObjectType::SAMPLER,
            sampler.as_raw(),
        );
        log::trace!("create_image_sampler: {:?}", sampler);
        sampler
    }
}

pub fn destroy_image_sampler(device: &Device, sampler: vk::Sampler) {
    unsafe {
        log::trace!("destroy_image_sampler: {:?}", sampler);
        device.destroy_sampler(sampler, None);
    }
}

pub fn create_image_view(
    device: &Device,
    debug_utils_device: &ext::debug_utils::Device,
    image_name: &str,
    image: vk::Image,
    view_type: vk::ImageViewType,
    format: vk::Format,
    aspect_flags: vk::ImageAspectFlags,
    base_mip_level: u32,
    level_count: u32,
    base_array_layer: u32,
    layer_count: u32,
) -> vk::ImageView {
    let create_view_info = vk::ImageViewCreateInfo {
        image,
        view_type,
        format,
        components: vk::ComponentMapping {
            r: vk::ComponentSwizzle::IDENTITY,
            g: vk::ComponentSwizzle::IDENTITY,
            b: vk::ComponentSwizzle::IDENTITY,
            a: vk::ComponentSwizzle::IDENTITY,
        },
        subresource_range: vk::ImageSubresourceRange {
            aspect_mask: aspect_flags,
            base_mip_level,
            level_count,
            base_array_layer,
            layer_count,
        },
        ..Default::default()
    };
    unsafe {
        let image_view = device.create_image_view(&create_view_info, None).expect("vkCreateImageView failed!");
        debug_utils::set_object_debug_info(
            debug_utils_device,
            image_name,
            vk::ObjectType::IMAGE_VIEW,
            image_view.as_raw(),
        );
        image_view
    }
}

pub fn destroy_image_view(device: &Device, image_view: vk::ImageView) {
    unsafe {
        device.destroy_image_view(image_view, None);
    }
}

pub fn create_image_data_list(
    device: &Device,
    debug_utils_device: &ext::debug_utils::Device,
    image_name: &str,
    image: vk::Image,
    image_view_type: vk::ImageViewType,
    image_format: vk::Format,
    image_aspect: vk::ImageAspectFlags,
    image_layout: vk::ImageLayout,
    min_filter: vk::Filter,
    mag_filter: vk::Filter,
    sampler_address_mode: vk::SamplerAddressMode,
    enable_anisotropy: vk::Bool32,
    base_mip_level: u32,
    mip_levels: u32,
    base_array_layer: u32,
    layer_count: u32,
    image_depth: u32,
) -> ImageDataList {
    // image sampler
    let image_sampler = create_image_sampler(
        device,
        debug_utils_device,
        image_name,
        mip_levels,
        min_filter,
        mag_filter,
        sampler_address_mode,
        enable_anisotropy,
    );

    // default image view and descriptor
    let image_view = create_image_view(
        device,
        debug_utils_device,
        image_name,
        image,
        image_view_type,
        image_format,
        image_aspect,
        base_mip_level,
        mip_levels,
        base_array_layer,
        layer_count,
    );

    let image_info = vk::DescriptorImageInfo {
        sampler: image_sampler,
        image_view,
        image_layout,
    };

    // sub image view and descriptor
    let mut sub_image_views: Layers<MipLevels<vk::ImageView>> = Layers::new();
    let mut sub_image_infos: Layers<MipLevels<vk::DescriptorImageInfo>> = Layers::new();
    let sub_image_view_type = match image_view_type {
        vk::ImageViewType::TYPE_1D | vk::ImageViewType::TYPE_1D_ARRAY => vk::ImageViewType::TYPE_1D,
        _ => vk::ImageViewType::TYPE_2D,
    };

    // NOTE : when create image view use layers for 3d texture
    let sub_image_layer_count = max(layer_count, image_depth);
    for layer in base_array_layer..sub_image_layer_count {
        let mut miplevel_sub_image_views: MipLevels<vk::ImageView> = MipLevels::new();
        let mut miplevel_sub_image_infos: MipLevels<vk::DescriptorImageInfo> = MipLevels::new();
        for sub_image_mip_level in base_mip_level..mip_levels {
            let sub_image_base_array_layer = if image_view_type == vk::ImageViewType::TYPE_3D {
                base_array_layer
            } else {
                layer
            };
            let sub_image_level_count = 1;
            let sub_image_layer_count = 1;
            let sub_image_view = create_image_view(
                device,
                debug_utils_device,
                image_name,
                image,
                sub_image_view_type,
                image_format,
                image_aspect,
                sub_image_mip_level,
                sub_image_level_count,
                sub_image_base_array_layer,
                sub_image_layer_count,
            );
            let sub_image_info = vk::DescriptorImageInfo {
                sampler: image_sampler,
                image_view: sub_image_view,
                image_layout,
            };
            miplevel_sub_image_views.push(sub_image_view);
            miplevel_sub_image_infos.push(sub_image_info);
        }
        sub_image_views.push(miplevel_sub_image_views);
        sub_image_infos.push(miplevel_sub_image_infos);
    }

    ImageDataList {
        _image_view: image_view,
        _image_sampler: image_sampler,
        _image_info: image_info,
        _sub_image_views: sub_image_views,
        _sub_image_infos: sub_image_infos,
        _sub_image_view_type: sub_image_view_type,
    }
}

pub fn transition_image_layout(
    device: &Device,
    command_buffer: vk::CommandBuffer,
    image: vk::Image,
    aspect_mask: vk::ImageAspectFlags,
    transition: ImageLayoutTransition,
    base_mip_level: u32,
    level_count: u32,
    base_array_layer: u32,
    layer_count: u32,
) {
    let transition_dependent = get_transition_dependent(transition);
    let barriers: [vk::ImageMemoryBarrier; 1] = [vk::ImageMemoryBarrier {
        old_layout: transition_dependent._old_layout,
        new_layout: transition_dependent._new_layout,
        src_queue_family_index: vk::QUEUE_FAMILY_IGNORED,
        dst_queue_family_index: vk::QUEUE_FAMILY_IGNORED,
        image,
        subresource_range: vk::ImageSubresourceRange {
            aspect_mask,
            base_mip_level,
            level_count,
            base_array_layer,
            layer_count,
            ..Default::default()
        },
        src_access_mask: transition_dependent._src_access_mask,
        dst_access_mask: transition_dependent._dst_access_mask,
        ..Default::default()
    }];
    unsafe {
        device.cmd_pipeline_barrier(
            command_buffer,
            transition_dependent._src_stage_mask,
            transition_dependent._dst_stage_mask,
            vk::DependencyFlags::empty(),
            &[],
            &[],
            &barriers,
        );
    }
}

pub fn create_image(
    instance: &Instance,
    device: &Device,
    physical_device: vk::PhysicalDevice,
    memory_properties: &vk::PhysicalDeviceMemoryProperties,
    image_type: vk::ImageType,
    width: u32,
    height: u32,
    depth: u32,
    layer_count: u32,
    mip_levels: u32,
    samples: vk::SampleCountFlags,
    format: vk::Format,
    tiling: vk::ImageTiling,
    usage: vk::ImageUsageFlags,
    image_create_flags: vk::ImageCreateFlags,
    memory_property_flags: vk::MemoryPropertyFlags,
) -> (vk::DeviceMemory, vk::Image) {
    unsafe {
        let image_create_info = vk::ImageCreateInfo {
            flags: image_create_flags,
            image_type,
            extent: vk::Extent3D { width, height, depth },
            mip_levels,
            array_layers: layer_count,
            format,
            tiling,
            initial_layout: vk::ImageLayout::UNDEFINED,
            usage,
            sharing_mode: vk::SharingMode::EXCLUSIVE,
            samples,
            ..Default::default()
        };

        let _image_format_properties = instance
            .get_physical_device_image_format_properties(
                physical_device,
                format,
                image_type,
                tiling,
                usage,
                image_create_flags,
            )
            .expect("vkGetPhysicalDeviceImageFormatProperties failed!");

        let image = device.create_image(&image_create_info, None).expect("vkCreateImage failed!");
        let memory_requirements = device.get_image_memory_requirements(image);
        let memory_type_index =
            find_memory_type_index(&memory_requirements, memory_properties, memory_property_flags).unwrap();
        let image_allocate_info = vk::MemoryAllocateInfo {
            allocation_size: memory_requirements.size,
            memory_type_index,
            ..Default::default()
        };
        let image_memory = device.allocate_memory(&image_allocate_info, None).expect("vkAllocateMemory failed!");
        device.bind_image_memory(image, image_memory, 0).expect("vkBindImageMemory failed!");
        (image_memory, image)
    }
}

pub fn destroy_image(device: &Device, image: vk::Image, image_memory: vk::DeviceMemory) {
    unsafe {
        device.destroy_image(image, None);
        device.free_memory(image_memory, None);
    }
}

pub fn copy_buffer_to_image(
    device: &Device,
    command_pool: vk::CommandPool,
    command_queue: vk::Queue,
    buffer: vk::Buffer,
    image: vk::Image,
    image_aspect: vk::ImageAspectFlags,
    width: u32,
    height: u32,
    depth: u32,
    layer_count: u32,
) {
    let regions: [vk::BufferImageCopy; 1] = [vk::BufferImageCopy {
        buffer_offset: 0,
        buffer_row_length: 0,
        buffer_image_height: 0,
        image_subresource: vk::ImageSubresourceLayers {
            aspect_mask: image_aspect,
            mip_level: 0,
            base_array_layer: 0,
            layer_count,
        },
        image_offset: vk::Offset3D { x: 0, y: 0, z: 0 },
        image_extent: vk::Extent3D { width, height, depth },
        ..Default::default()
    }];
    run_commands_once(
        device,
        command_pool,
        command_queue,
        |device: &Device, command_buffer: vk::CommandBuffer| unsafe {
            device.cmd_copy_buffer_to_image(
                command_buffer,
                buffer,
                image,
                vk::ImageLayout::TRANSFER_DST_OPTIMAL,
                &regions,
            );
        },
    );
}

pub fn copy_buffer_to_image_with_mips(
    device: &Device,
    command_pool: vk::CommandPool,
    command_queue: vk::Queue,
    buffer: vk::Buffer,
    image: vk::Image,
    image_aspect: vk::ImageAspectFlags,
    image_format: vk::Format,
    width: u32,
    height: u32,
    depth: u32,
    layer_count: u32,
    mip_levels: u32,
    buffer_size: u64,
) {
    let mut regions: Vec<vk::BufferImageCopy> = Vec::with_capacity((layer_count * mip_levels) as usize);
    let mut current_offset: u64 = 0;

    // DDS stores subresources in layer-major, mip-minor order
    for layer in 0..layer_count {
        for mip in 0..mip_levels {
            let mip_w = (width >> mip).max(1);
            let mip_h = (height >> mip).max(1);
            let mip_d = (depth >> mip).max(1);
            let mip_bytes = calc_mip_level_byte_size(image_format, mip_w, mip_h, mip_d) as u64;
            if current_offset + mip_bytes > buffer_size {
                log::error!(
                    "Prebaked mip copy exceeds staging buffer size: layer={}, mip={}, offset={}, mip_bytes={}, buffer_size={}",
                    layer,
                    mip,
                    current_offset,
                    mip_bytes,
                    buffer_size
                );
                break;
            }
            regions.push(vk::BufferImageCopy {
                buffer_offset: current_offset,
                buffer_row_length: 0,
                buffer_image_height: 0,
                image_subresource: vk::ImageSubresourceLayers {
                    aspect_mask: image_aspect,
                    mip_level: mip,
                    base_array_layer: layer,
                    layer_count: 1,
                },
                image_offset: vk::Offset3D { x: 0, y: 0, z: 0 },
                image_extent: vk::Extent3D {
                    width: mip_w,
                    height: mip_h,
                    depth: mip_d,
                },
            });
            current_offset += mip_bytes;
        }
    }

    run_commands_once(
        device,
        command_pool,
        command_queue,
        |device: &Device, command_buffer: vk::CommandBuffer| {
            unsafe {
                device.cmd_copy_buffer_to_image(
                    command_buffer,
                    buffer,
                    image,
                    vk::ImageLayout::TRANSFER_DST_OPTIMAL,
                    &regions,
                );
            }
            transition_image_layout(
                device,
                command_buffer,
                image,
                image_aspect,
                ImageLayoutTransition::TransferDstToShaderReadOnly,
                0,
                mip_levels,
                0,
                layer_count,
            );
        },
    );
}

pub fn copy_image_to_buffer(
    device: &Device,
    command_pool: vk::CommandPool,
    command_queue: vk::Queue,
    image: vk::Image,
    image_aspect: vk::ImageAspectFlags,
    image_layout: vk::ImageLayout,
    width: u32,
    height: u32,
    depth: u32,
    layer_count: u32,
    buffer: vk::Buffer,
) {
    let regions: [vk::BufferImageCopy; 1] = [vk::BufferImageCopy {
        buffer_offset: 0,
        buffer_row_length: 0,
        buffer_image_height: 0,
        image_subresource: vk::ImageSubresourceLayers {
            aspect_mask: image_aspect,
            mip_level: 0,
            base_array_layer: 0,
            layer_count,
        },
        image_offset: vk::Offset3D { x: 0, y: 0, z: 0 },
        image_extent: vk::Extent3D { width, height, depth },
        ..Default::default()
    }];
    let need_transition =
        image_layout != vk::ImageLayout::TRANSFER_SRC_OPTIMAL && image_layout != vk::ImageLayout::GENERAL;
    let copy_image_layout = if need_transition {
        vk::ImageLayout::TRANSFER_SRC_OPTIMAL
    } else {
        image_layout
    };
    run_commands_once(
        device,
        command_pool,
        command_queue,
        |device: &Device, command_buffer: vk::CommandBuffer| unsafe {
            if need_transition {
                let barrier = vk::ImageMemoryBarrier {
                    old_layout: image_layout,
                    new_layout: vk::ImageLayout::TRANSFER_SRC_OPTIMAL,
                    src_queue_family_index: vk::QUEUE_FAMILY_IGNORED,
                    dst_queue_family_index: vk::QUEUE_FAMILY_IGNORED,
                    image,
                    subresource_range: vk::ImageSubresourceRange {
                        aspect_mask: image_aspect,
                        base_mip_level: 0,
                        level_count: 1,
                        base_array_layer: 0,
                        layer_count,
                    },
                    src_access_mask: vk::AccessFlags::MEMORY_READ | vk::AccessFlags::MEMORY_WRITE,
                    dst_access_mask: vk::AccessFlags::TRANSFER_READ,
                    ..Default::default()
                };
                device.cmd_pipeline_barrier(
                    command_buffer,
                    vk::PipelineStageFlags::ALL_COMMANDS,
                    vk::PipelineStageFlags::TRANSFER,
                    vk::DependencyFlags::empty(),
                    &[],
                    &[],
                    &[barrier],
                );
            }

            device.cmd_copy_image_to_buffer(command_buffer, image, copy_image_layout, buffer, &regions);

            if need_transition {
                let barrier = vk::ImageMemoryBarrier {
                    old_layout: vk::ImageLayout::TRANSFER_SRC_OPTIMAL,
                    new_layout: image_layout,
                    src_queue_family_index: vk::QUEUE_FAMILY_IGNORED,
                    dst_queue_family_index: vk::QUEUE_FAMILY_IGNORED,
                    image,
                    subresource_range: vk::ImageSubresourceRange {
                        aspect_mask: image_aspect,
                        base_mip_level: 0,
                        level_count: 1,
                        base_array_layer: 0,
                        layer_count,
                    },
                    src_access_mask: vk::AccessFlags::TRANSFER_READ,
                    dst_access_mask: vk::AccessFlags::MEMORY_READ | vk::AccessFlags::MEMORY_WRITE,
                    ..Default::default()
                };
                device.cmd_pipeline_barrier(
                    command_buffer,
                    vk::PipelineStageFlags::TRANSFER,
                    vk::PipelineStageFlags::ALL_COMMANDS,
                    vk::DependencyFlags::empty(),
                    &[],
                    &[],
                    &[barrier],
                );
            }
        },
    );
}

pub fn create_render_target<T: Copy>(
    instance: &Instance,
    device: &Device,
    physical_device: vk::PhysicalDevice,
    memory_properties: &vk::PhysicalDeviceMemoryProperties,
    command_pool: vk::CommandPool,
    command_queue: vk::Queue,
    debug_utils_device: &ext::debug_utils::Device,
    texture_create_info: &TextureCreateInfo<T>,
) -> TextureData {
    let is_render_target = true;
    create_texture_data_inner(
        instance,
        device,
        physical_device,
        memory_properties,
        command_pool,
        command_queue,
        debug_utils_device,
        texture_create_info,
        is_render_target,
    )
}

pub fn create_texture_data<T: Copy>(
    instance: &Instance,
    device: &Device,
    physical_device: vk::PhysicalDevice,
    memory_properties: &vk::PhysicalDeviceMemoryProperties,
    command_pool: vk::CommandPool,
    command_queue: vk::Queue,
    debug_utils_device: &ext::debug_utils::Device,
    texture_create_info: &TextureCreateInfo<T>,
) -> TextureData {
    let is_render_target = false;
    create_texture_data_inner(
        instance,
        device,
        physical_device,
        memory_properties,
        command_pool,
        command_queue,
        debug_utils_device,
        texture_create_info,
        is_render_target,
    )
}

fn create_texture_data_inner<T: Copy>(
    instance: &Instance,
    device: &Device,
    physical_device: vk::PhysicalDevice,
    memory_properties: &vk::PhysicalDeviceMemoryProperties,
    command_pool: vk::CommandPool,
    command_queue: vk::Queue,
    debug_utils_device: &ext::debug_utils::Device,
    texture_create_info: &TextureCreateInfo<T>,
    is_render_target: bool,
) -> TextureData {
    let image_data_list = &texture_create_info._texture_initial_data_list;
    let buffer_size = (image_data_list.len() * std::mem::size_of::<T>()) as vk::DeviceSize;
    let has_initial_data_list = 0 < buffer_size;
    let enable_anisotropy = match texture_create_info._enable_anisotropy {
        true => vk::TRUE,
        _ => vk::FALSE,
    };
    let (texture_create_flags, layer_count, texture_depth) = match texture_create_info._texture_view_type {
        vk::ImageViewType::CUBE => (vk::ImageCreateFlags::CUBE_COMPATIBLE, 6, 1),
        vk::ImageViewType::TYPE_2D_ARRAY => (vk::ImageCreateFlags::empty(), texture_create_info._texture_layers, 1),
        vk::ImageViewType::TYPE_3D => (
            vk::ImageCreateFlags::TYPE_2D_ARRAY_COMPATIBLE,
            1,
            texture_create_info._texture_layers,
        ),
        _ => (vk::ImageCreateFlags::empty(), 1, 1),
    };
    let has_prebaked_mips = texture_create_info._prebaked_mip_levels > 0;
    let mip_levels = if has_prebaked_mips {
        texture_create_info._prebaked_mip_levels
    } else if texture_create_info._enable_mipmap {
        calc_mip_levels(
            texture_create_info._texture_width,
            texture_create_info._texture_height,
            texture_depth,
            texture_create_info._max_mip_levels,
        )
    } else {
        1
    };

    let common_usage = if has_prebaked_mips && is_block_compressed_format(texture_create_info._texture_format) {
        vk::ImageUsageFlags::SAMPLED | vk::ImageUsageFlags::TRANSFER_DST
    } else {
        vk::ImageUsageFlags::SAMPLED | vk::ImageUsageFlags::TRANSFER_SRC | vk::ImageUsageFlags::TRANSFER_DST
    };
    let (image_usage, image_aspect, image_layout_transition, image_format, image_layout) = if is_render_target {
        // Render targets declare GENERAL in their descriptor image infos and are consumed
        // directly by compute/transfer/LOAD passes without guaranteed prior render-pass transitions.
        let default_rt_transition = default_render_target_layout_transition();
        if constants::DEPTH_FORMATS.contains(&texture_create_info._texture_format) {
            (
                common_usage | vk::ImageUsageFlags::INPUT_ATTACHMENT | vk::ImageUsageFlags::DEPTH_STENCIL_ATTACHMENT,
                vk::ImageAspectFlags::DEPTH,
                default_rt_transition,
                find_supported_format(
                    instance,
                    physical_device,
                    texture_create_info._texture_format,
                    vk::ImageTiling::OPTIMAL,
                    vk::FormatFeatureFlags::DEPTH_STENCIL_ATTACHMENT,
                ),
                vk::ImageLayout::GENERAL,
            )
        } else if constants::DEPTH_STENCIL_FORMATS.contains(&texture_create_info._texture_format) {
            (
                common_usage | vk::ImageUsageFlags::INPUT_ATTACHMENT | vk::ImageUsageFlags::DEPTH_STENCIL_ATTACHMENT,
                vk::ImageAspectFlags::DEPTH | vk::ImageAspectFlags::STENCIL,
                default_rt_transition,
                find_supported_format(
                    instance,
                    physical_device,
                    texture_create_info._texture_format,
                    vk::ImageTiling::OPTIMAL,
                    vk::FormatFeatureFlags::DEPTH_STENCIL_ATTACHMENT,
                ),
                vk::ImageLayout::GENERAL,
            )
        } else {
            let format_properties = unsafe {
                instance.get_physical_device_format_properties(physical_device, texture_create_info._texture_format)
            };
            let mut color_usage =
                common_usage | vk::ImageUsageFlags::INPUT_ATTACHMENT | vk::ImageUsageFlags::COLOR_ATTACHMENT;
            if format_properties.optimal_tiling_features.contains(vk::FormatFeatureFlags::STORAGE_IMAGE) {
                color_usage |= vk::ImageUsageFlags::STORAGE;
            }
            (
                color_usage,
                vk::ImageAspectFlags::COLOR,
                default_rt_transition,
                texture_create_info._texture_format,
                vk::ImageLayout::GENERAL,
            )
        }
    } else {
        (
            common_usage,
            vk::ImageAspectFlags::COLOR,
            ImageLayoutTransition::TransferUndefToTransferDst,
            texture_create_info._texture_format,
            vk::ImageLayout::SHADER_READ_ONLY_OPTIMAL,
        )
    };
    let image_layout_transition = if texture_create_info._image_layout_transition != ImageLayoutTransition::None {
        texture_create_info._image_layout_transition
    } else {
        image_layout_transition
    };
    let image_type = image_view_type_to_image_type(texture_create_info._texture_view_type);

    // we don't need to access the vk::DeviceMemory of the image, copyBufferToImage works with the vk::Image
    let (image_memory, image) = create_image(
        instance,
        device,
        physical_device,
        memory_properties,
        image_type,
        texture_create_info._texture_width,
        texture_create_info._texture_height,
        texture_depth,
        layer_count,
        mip_levels,
        texture_create_info._texture_samples,
        image_format,
        vk::ImageTiling::OPTIMAL,
        image_usage,
        texture_create_flags,
        vk::MemoryPropertyFlags::DEVICE_LOCAL,
    );

    debug_utils::set_object_debug_info(
        debug_utils_device,
        texture_create_info._texture_name.as_str(),
        vk::ObjectType::IMAGE,
        image.as_raw(),
    );

    run_commands_once(
        device,
        command_pool,
        command_queue,
        |device: &Device, command_buffer: vk::CommandBuffer| {
            transition_image_layout(
                device,
                command_buffer,
                image,
                image_aspect,
                image_layout_transition,
                0,
                mip_levels,
                0,
                layer_count,
            );
        },
    );

    if has_initial_data_list {
        // create temporary staging buffer
        let staging_buffer_usage_flags = vk::BufferUsageFlags::TRANSFER_SRC;
        let staging_buffer_memory_property_flags =
            vk::MemoryPropertyFlags::HOST_VISIBLE | vk::MemoryPropertyFlags::HOST_COHERENT;
        let staging_buffer_data: buffer::BufferData = buffer::create_buffer_data(
            device,
            memory_properties,
            debug_utils_device,
            texture_create_info._texture_name.as_str(),
            buffer_size,
            staging_buffer_usage_flags,
            staging_buffer_memory_property_flags,
        );

        unsafe {
            // upload data
            let stageing_buffer_ptr: *mut c_void = device
                .map_memory(
                    staging_buffer_data._buffer_memory,
                    0,
                    buffer_size,
                    vk::MemoryMapFlags::empty(),
                )
                .expect("Failed to map_memory!");
            let mut stageing_buffer_slice = Align::new(
                stageing_buffer_ptr,
                align_of::<T>() as u64,
                staging_buffer_data._buffer_memory_requirements.size,
            );
            stageing_buffer_slice.copy_from_slice(image_data_list);
            device.unmap_memory(staging_buffer_data._buffer_memory);
        }

        if has_prebaked_mips {
            copy_buffer_to_image_with_mips(
                device,
                command_pool,
                command_queue,
                staging_buffer_data._buffer,
                image,
                image_aspect,
                image_format,
                texture_create_info._texture_width,
                texture_create_info._texture_height,
                texture_depth,
                layer_count,
                mip_levels,
                buffer_size,
            );
        } else {
            copy_buffer_to_image(
                device,
                command_pool,
                command_queue,
                staging_buffer_data._buffer,
                image,
                image_aspect,
                texture_create_info._texture_width,
                texture_create_info._texture_height,
                texture_depth,
                layer_count,
            );

            // generateMipmaps does this as a side effect:
            // transitionImageLayout image VK_FORMAT_R8G8B8A8_UNORM TransferDst_ShaderReadOnly mipLevels
            run_commands_once(
                device,
                command_pool,
                command_queue,
                |device: &Device, command_buffer: vk::CommandBuffer| {
                    generate_mipmaps(
                        instance,
                        device,
                        physical_device,
                        command_buffer,
                        image,
                        image_aspect,
                        texture_create_info._texture_format,
                        texture_create_info._texture_width as i32,
                        texture_create_info._texture_height as i32,
                        texture_depth as i32,
                        mip_levels,
                        layer_count,
                    );
                },
            );
        }

        // destroy staging buffer
        buffer::destroy_buffer_data(device, &staging_buffer_data);
    } else if !is_render_target
        && image_layout == vk::ImageLayout::SHADER_READ_ONLY_OPTIMAL
        && texture_create_info._image_layout_transition == ImageLayoutTransition::None
    {
        // Empty sampled textures (e.g. dynamic font atlases) still need TRANSFER_DST -> SHADER_READ_ONLY transition
        run_commands_once(
            device,
            command_pool,
            command_queue,
            |device: &Device, command_buffer: vk::CommandBuffer| {
                transition_image_layout(
                    device,
                    command_buffer,
                    image,
                    image_aspect,
                    ImageLayoutTransition::TransferDstToShaderReadOnly,
                    0,
                    mip_levels,
                    0,
                    layer_count,
                );
            },
        );
    }

    // create image view, sampler, descriptor
    let image_data_list = create_image_data_list(
        device,
        debug_utils_device,
        texture_create_info._texture_name.as_str(),
        image,
        texture_create_info._texture_view_type,
        image_format,
        image_aspect,
        image_layout,
        texture_create_info._texture_min_filter,
        texture_create_info._texture_mag_filter,
        texture_create_info._texture_wrap_mode,
        enable_anisotropy,
        0,
        mip_levels,
        0,
        layer_count,
        texture_depth,
    );

    log::debug!(
        "{}: {} {:?} {:?} {} {} {}",
        if is_render_target {
            "create_render_target"
        } else {
            "create_texture_data"
        },
        texture_create_info._texture_name,
        texture_create_info._texture_view_type,
        image_format,
        texture_create_info._texture_width,
        texture_create_info._texture_height,
        texture_create_info._texture_layers,
    );
    log::trace!(
        "    TextureData: image: {:?}, image_view: {:?}, image_memory: {:?}, sampler: {:?}",
        image,
        image_data_list._image_view,
        image_memory,
        image_data_list._image_sampler
    );
    if false == image_data_list._sub_image_views.is_empty() {
        log::trace!(
            "                 sub_image_views: {:?}",
            image_data_list._sub_image_views
        );
    }

    TextureData {
        _texture_data_name: texture_create_info._texture_name.clone(),
        _image: image,
        _image_view: image_data_list._image_view,
        _image_info: image_data_list._image_info,
        _image_view_type: texture_create_info._texture_view_type,
        _image_sampler: image_data_list._image_sampler,
        _sub_image_views: image_data_list._sub_image_views,
        _sub_image_infos: image_data_list._sub_image_infos,
        _sub_image_view_type: image_data_list._sub_image_view_type,
        _image_memory: image_memory,
        _image_format: image_format,
        _image_width: texture_create_info._texture_width,
        _image_height: texture_create_info._texture_height,
        _image_layers: texture_create_info._texture_layers,
        _image_mip_levels: mip_levels,
        _image_sample_count: texture_create_info._texture_samples,
    }
}

fn prepare_texture_region_staging_buffer<T: Copy>(
    device: &Device,
    memory_properties: &vk::PhysicalDeviceMemoryProperties,
    debug_utils_device: &ext::debug_utils::Device,
    offset_x: u32,
    offset_y: u32,
    width: u32,
    height: u32,
    data: &[T],
    row_pitch_pixels: u32,
    zero_pixel: T,
) -> Option<buffer::BufferData> {
    if width == 0 || height == 0 || data.is_empty() {
        return None;
    }

    let sub_pixel_count = (width * height) as usize;
    let buffer_size = (sub_pixel_count * std::mem::size_of::<T>()) as vk::DeviceSize;
    let mut packed_pixels: Vec<T> = Vec::with_capacity(sub_pixel_count);
    for y in 0..height {
        let row_start = ((offset_y + y) * row_pitch_pixels + offset_x) as usize;
        let row_end = row_start + width as usize;
        if row_end <= data.len() {
            packed_pixels.extend_from_slice(&data[row_start..row_end]);
        } else {
            packed_pixels.resize(packed_pixels.len() + width as usize, zero_pixel);
        }
    }

    let staging_buffer_data: buffer::BufferData = buffer::create_buffer_data(
        device,
        memory_properties,
        debug_utils_device,
        "update_texture_staging_buffer",
        buffer_size,
        vk::BufferUsageFlags::TRANSFER_SRC,
        vk::MemoryPropertyFlags::HOST_VISIBLE | vk::MemoryPropertyFlags::HOST_COHERENT,
    );

    unsafe {
        let staging_buffer_ptr: *mut c_void = device
            .map_memory(
                staging_buffer_data._buffer_memory,
                0,
                buffer_size,
                vk::MemoryMapFlags::empty(),
            )
            .expect("Failed to map_memory!");
        let mut staging_buffer_slice = Align::new(
            staging_buffer_ptr,
            align_of::<T>() as u64,
            staging_buffer_data._buffer_memory_requirements.size,
        );
        staging_buffer_slice.copy_from_slice(&packed_pixels);
        device.unmap_memory(staging_buffer_data._buffer_memory);
    }

    Some(staging_buffer_data)
}

unsafe fn record_texture_region_copy_commands(
    device: &Device,
    command_buffer: vk::CommandBuffer,
    texture_data: &TextureData,
    offset_x: u32,
    offset_y: u32,
    width: u32,
    height: u32,
    staging_buffer: vk::Buffer,
) {
    let image_aspect = get_image_aspect_by_format(texture_data._image_format);
    let target_layout = texture_data._image_info.image_layout;

    let barrier = vk::ImageMemoryBarrier {
        s_type: vk::StructureType::IMAGE_MEMORY_BARRIER,
        src_access_mask: vk::AccessFlags::SHADER_READ,
        dst_access_mask: vk::AccessFlags::TRANSFER_WRITE,
        old_layout: target_layout,
        new_layout: vk::ImageLayout::TRANSFER_DST_OPTIMAL,
        src_queue_family_index: vk::QUEUE_FAMILY_IGNORED,
        dst_queue_family_index: vk::QUEUE_FAMILY_IGNORED,
        image: texture_data._image,
        subresource_range: vk::ImageSubresourceRange {
            aspect_mask: image_aspect,
            base_mip_level: 0,
            level_count: 1,
            base_array_layer: 0,
            layer_count: 1,
        },
        ..Default::default()
    };
    unsafe {
        device.cmd_pipeline_barrier(
            command_buffer,
            vk::PipelineStageFlags::FRAGMENT_SHADER,
            vk::PipelineStageFlags::TRANSFER,
            vk::DependencyFlags::empty(),
            &[],
            &[],
            &[barrier],
        );

        let regions: [vk::BufferImageCopy; 1] = [vk::BufferImageCopy {
            buffer_offset: 0,
            buffer_row_length: 0,
            buffer_image_height: 0,
            image_subresource: vk::ImageSubresourceLayers {
                aspect_mask: image_aspect,
                mip_level: 0,
                base_array_layer: 0,
                layer_count: 1,
            },
            image_offset: vk::Offset3D {
                x: offset_x as i32,
                y: offset_y as i32,
                z: 0,
            },
            image_extent: vk::Extent3D {
                width,
                height,
                depth: 1,
            },
        }];

        device.cmd_copy_buffer_to_image(
            command_buffer,
            staging_buffer,
            texture_data._image,
            vk::ImageLayout::TRANSFER_DST_OPTIMAL,
            &regions,
        );

        let barrier_back = vk::ImageMemoryBarrier {
            s_type: vk::StructureType::IMAGE_MEMORY_BARRIER,
            src_access_mask: vk::AccessFlags::TRANSFER_WRITE,
            dst_access_mask: vk::AccessFlags::SHADER_READ,
            old_layout: vk::ImageLayout::TRANSFER_DST_OPTIMAL,
            new_layout: target_layout,
            src_queue_family_index: vk::QUEUE_FAMILY_IGNORED,
            dst_queue_family_index: vk::QUEUE_FAMILY_IGNORED,
            image: texture_data._image,
            subresource_range: vk::ImageSubresourceRange {
                aspect_mask: image_aspect,
                base_mip_level: 0,
                level_count: 1,
                base_array_layer: 0,
                layer_count: 1,
            },
            ..Default::default()
        };
        device.cmd_pipeline_barrier(
            command_buffer,
            vk::PipelineStageFlags::TRANSFER,
            vk::PipelineStageFlags::FRAGMENT_SHADER,
            vk::DependencyFlags::empty(),
            &[],
            &[],
            &[barrier_back],
        );
    }
}

fn update_texture_data_region_typed<T: Copy>(
    device: &Device,
    command_pool: vk::CommandPool,
    command_queue: vk::Queue,
    memory_properties: &vk::PhysicalDeviceMemoryProperties,
    debug_utils_device: &ext::debug_utils::Device,
    texture_data: &TextureData,
    offset_x: u32,
    offset_y: u32,
    width: u32,
    height: u32,
    data: &[T],
    row_pitch_pixels: u32,
    zero_pixel: T,
) {
    let Some(staging_buffer_data) = prepare_texture_region_staging_buffer(
        device,
        memory_properties,
        debug_utils_device,
        offset_x,
        offset_y,
        width,
        height,
        data,
        row_pitch_pixels,
        zero_pixel,
    ) else {
        return;
    };

    run_commands_once(
        device,
        command_pool,
        command_queue,
        |device: &Device, command_buffer: vk::CommandBuffer| unsafe {
            record_texture_region_copy_commands(
                device,
                command_buffer,
                texture_data,
                offset_x,
                offset_y,
                width,
                height,
                staging_buffer_data._buffer,
            );
        },
    );

    buffer::destroy_buffer_data(device, &staging_buffer_data);
}

/// Records an inline R8 sub-region upload onto an active primary command buffer (outside any render pass)
/// and returns the staging buffer so the caller can defer its destruction until the frame fence completes.
pub fn record_update_texture_data_region_r8(
    device: &Device,
    command_buffer: vk::CommandBuffer,
    memory_properties: &vk::PhysicalDeviceMemoryProperties,
    debug_utils_device: &ext::debug_utils::Device,
    texture_data: &TextureData,
    offset_x: u32,
    offset_y: u32,
    width: u32,
    height: u32,
    data: &[u8],
    row_pitch_pixels: u32,
) -> Option<buffer::BufferData> {
    let staging_buffer_data = prepare_texture_region_staging_buffer(
        device,
        memory_properties,
        debug_utils_device,
        offset_x,
        offset_y,
        width,
        height,
        data,
        row_pitch_pixels,
        0u8,
    )?;
    unsafe {
        record_texture_region_copy_commands(
            device,
            command_buffer,
            texture_data,
            offset_x,
            offset_y,
            width,
            height,
            staging_buffer_data._buffer,
        );
    }
    Some(staging_buffer_data)
}

pub fn update_texture_data_region(
    device: &Device,
    command_pool: vk::CommandPool,
    command_queue: vk::Queue,
    memory_properties: &vk::PhysicalDeviceMemoryProperties,
    debug_utils_device: &ext::debug_utils::Device,
    texture_data: &TextureData,
    offset_x: u32,
    offset_y: u32,
    width: u32,
    height: u32,
    data: &[Vector4<u8>],
    row_pitch_pixels: u32,
) {
    update_texture_data_region_typed(
        device,
        command_pool,
        command_queue,
        memory_properties,
        debug_utils_device,
        texture_data,
        offset_x,
        offset_y,
        width,
        height,
        data,
        row_pitch_pixels,
        Vector4::new(0, 0, 0, 0),
    );
}

pub fn update_texture_data_region_r8(
    device: &Device,
    command_pool: vk::CommandPool,
    command_queue: vk::Queue,
    memory_properties: &vk::PhysicalDeviceMemoryProperties,
    debug_utils_device: &ext::debug_utils::Device,
    texture_data: &TextureData,
    offset_x: u32,
    offset_y: u32,
    width: u32,
    height: u32,
    data: &[u8],
    row_pitch_pixels: u32,
) {
    update_texture_data_region_typed(
        device,
        command_pool,
        command_queue,
        memory_properties,
        debug_utils_device,
        texture_data,
        offset_x,
        offset_y,
        width,
        height,
        data,
        row_pitch_pixels,
        0u8,
    );
}

pub fn destroy_texture_data(device: &Device, texture_data: &TextureData) {
    unsafe {
        log::debug!(
            "destroy_texture_data({}): image: {:?}, image_view: {:?}, image_memory: {:?}, sampler: {:?}",
            texture_data._texture_data_name,
            texture_data._image,
            texture_data._image_view,
            texture_data._image_memory,
            texture_data._image_sampler
        );

        if false == texture_data._sub_image_views.is_empty() {
            log::trace!("    sub_image_views: {:?}", texture_data._sub_image_views);
        }

        device.destroy_sampler(texture_data._image_sampler, None);
        device.destroy_image_view(texture_data._image_view, None);
        for rendertarget_views in texture_data._sub_image_views.iter() {
            for rendertarget_view in rendertarget_views.iter() {
                device.destroy_image_view(*rendertarget_view, None);
            }
        }

        destroy_image(device, texture_data._image, texture_data._image_memory);
    }
}

pub fn read_texture_data(
    device: &Device,
    command_pool: vk::CommandPool,
    command_queue: vk::Queue,
    memory_properties: &vk::PhysicalDeviceMemoryProperties,
    debug_utils_device: &ext::debug_utils::Device,
    texture_data: &TextureData,
) -> TextureRawData {
    let buffer_size = unsafe { device.get_image_memory_requirements(texture_data._image).size };

    // create temporary staging buffer
    let staging_buffer_usage_flags = vk::BufferUsageFlags::TRANSFER_DST;
    let staging_buffer_memory_property_flags =
        vk::MemoryPropertyFlags::HOST_VISIBLE | vk::MemoryPropertyFlags::HOST_COHERENT;
    let staging_buffer_data: buffer::BufferData = buffer::create_buffer_data(
        device,
        memory_properties,
        debug_utils_device,
        texture_data._texture_data_name.as_str(),
        buffer_size,
        staging_buffer_usage_flags,
        staging_buffer_memory_property_flags,
    );

    let (layer_count, image_depth) = match texture_data._image_view_type {
        vk::ImageViewType::TYPE_3D => (1, texture_data._image_layers),
        _ => (texture_data._image_layers, 1),
    };

    copy_image_to_buffer(
        device,
        command_pool,
        command_queue,
        texture_data._image,
        get_image_aspect_by_format(texture_data._image_format),
        texture_data._image_info.image_layout,
        texture_data._image_width,
        texture_data._image_height,
        image_depth,
        layer_count,
        staging_buffer_data._buffer,
    );

    // read back texture data
    let texture_raw_data;
    let element_count = texture_data._image_width * texture_data._image_height;
    match texture_data._image_format {
        Format::D32_SFLOAT | Format::R32_SFLOAT => {
            let mut read_data: Vec<f32> = vec![0.0; element_count as usize];
            buffer::read_buffer_data(device, &staging_buffer_data, 0, &mut *read_data);
            texture_raw_data = TextureRawData::R32(read_data);
        }
        Format::R8G8B8A8_UNORM => {
            let mut read_data: Vec<Vector4<u8>> = vec![Vector4::zeros(); element_count as usize];
            buffer::read_buffer_data(device, &staging_buffer_data, 0, &mut *read_data);
            texture_raw_data = TextureRawData::R8G8B8A8_UNORM(read_data);
        }
        _ => {
            panic!("Not implemented yet: {:?}", texture_data._image_format);
        }
    }

    // destroy staging buffer
    buffer::destroy_buffer_data(device, &staging_buffer_data);

    texture_raw_data
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_default_render_target_layout_transition_matches_general_descriptor_layout() {
        let transition = default_render_target_layout_transition();
        let dependent = get_transition_dependent(transition);
        assert_eq!(dependent._old_layout, vk::ImageLayout::UNDEFINED);
        assert_eq!(dependent._new_layout, vk::ImageLayout::GENERAL);
        assert_eq!(dependent._src_stage_mask, vk::PipelineStageFlags::TOP_OF_PIPE);
        assert_eq!(dependent._dst_stage_mask, vk::PipelineStageFlags::ALL_COMMANDS);
        assert!(dependent._dst_access_mask.contains(vk::AccessFlags::MEMORY_READ));
        assert!(dependent._dst_access_mask.contains(vk::AccessFlags::MEMORY_WRITE));
    }
}
